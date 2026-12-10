defmodule Aprsme.PacketPipeline.WriterTest do
  # async: false - tests flip the global :packet_pipeline and :env application
  # env and saturate the shared broadcast pool counter.
  use Aprsme.DataCase, async: false

  import ExUnit.CaptureLog

  alias Aprsme.BroadcastTaskSupervisor
  alias Aprsme.Packet
  alias Aprsme.PacketPipeline.Writer

  defp event(sender, attrs \\ %{}) do
    Map.merge(
      %{
        sender: sender,
        base_callsign: sender,
        data_type: "position",
        lat: 35.0,
        lon: -75.0,
        destination: "APRS",
        path: "WIDE1-1",
        raw_packet: "#{sender}>APRS:!3500.00N/07500.00W-t",
        received_at: DateTime.truncate(DateTime.utc_now(), :second)
      },
      attrs
    )
  end

  defp invalid_event, do: %{sender: nil, raw_packet: "not a packet"}

  defp station_senders(senders) do
    %{rows: rows} = Repo.query!("SELECT sender FROM stations WHERE sender = ANY($1) ORDER BY sender", [senders])
    Enum.map(rows, fn [sender] -> sender end)
  end

  defp stored?(sender), do: Repo.exists?(from p in Packet, where: p.sender == ^sender)

  defp weather_station_row(base_callsign) do
    %{rows: rows} =
      Repo.query!(
        "SELECT sender, temperature, humidity FROM weather_stations WHERE base_callsign = $1",
        [base_callsign]
      )

    case rows do
      [[sender, temperature, humidity]] -> %{sender: sender, temperature: temperature, humidity: humidity}
      [] -> nil
    end
  end

  defp attach_batch_telemetry do
    test_pid = self()
    handler = {__MODULE__, make_ref()}

    :telemetry.attach(
      handler,
      [:aprsme, :packet_pipeline, :batch],
      fn _event, measurements, _metadata, pid -> send(pid, {:batch_telemetry, measurements}) end,
      test_pid
    )

    on_exit(fn -> :telemetry.detach(handler) end)
  end

  defp put_pipeline_batch_size(size) do
    original = Application.get_env(:aprsme, :packet_pipeline)
    Application.put_env(:aprsme, :packet_pipeline, Keyword.put(original || [], :batch_size, size))

    on_exit(fn ->
      if original,
        do: Application.put_env(:aprsme, :packet_pipeline, original),
        else: Application.delete_env(:aprsme, :packet_pipeline)
    end)
  end

  describe "process_batch/1 totals" do
    test "sums inserted and invalid counts across every chunk" do
      put_pipeline_batch_size(2)

      packets = [
        event("WRT-1"),
        event("WRT-2"),
        invalid_event(),
        event("WRT-3"),
        invalid_event(),
        event("WRT-4"),
        event("WRT-5")
      ]

      assert Writer.process_batch(packets) == {5, 2}
      assert Repo.aggregate(from(p in Packet, where: like(p.sender, "WRT-%")), :count) == 5
    end

    test "reports the batch outcome through telemetry" do
      attach_batch_telemetry()

      assert Writer.process_batch([event("TEL-1"), invalid_event(), event("TEL-2")]) == {2, 1}

      assert_received {:batch_telemetry, measurements}
      assert measurements.count == 3
      assert measurements.success == 2
      assert measurements.error == 1
      assert is_integer(measurements.duration_ms) and measurements.duration_ms >= 0
      assert is_integer(measurements.memory_diff)
    end

    test "advances the station table for the stored senders" do
      assert Writer.process_batch([event("ups-1"), event("UPS-2")]) == {2, 0}

      assert station_senders(["UPS-1", "UPS-2"]) == ["UPS-1", "UPS-2"]
    end

    test "maintains the weather snapshot from real ingest attrs" do
      received_at = DateTime.truncate(DateTime.utc_now(), :second)

      packet =
        event("WXW-1", %{
          base_callsign: "WXW",
          received_at: received_at,
          temperature: 72,
          humidity: 45
        })

      assert Writer.process_batch([packet]) == {1, 0}
      assert %{sender: "WXW-1", temperature: 72.0, humidity: 45.0} = weather_station_row("WXW")
    end

    test "an older replayed weather packet does not overwrite the snapshot" do
      received_at = DateTime.truncate(DateTime.utc_now(), :second)
      older = DateTime.shift(received_at, minute: -5)

      assert Writer.process_batch([event("WXR-1", %{base_callsign: "WXR", received_at: received_at, temperature: 72})]) ==
               {1, 0}

      assert Writer.process_batch([event("WXR-2", %{base_callsign: "WXR", received_at: older, temperature: 40})]) ==
               {1, 0}

      assert %{sender: "WXR-1", temperature: 72.0} = weather_station_row("WXR")
    end
  end

  describe "process_batch/1 memory guard" do
    test "forces a collection and warns when the process holds more than 100 MB" do
      log =
        capture_log(fn ->
          {memory_after, result} =
            fn ->
              # One 128 MB list, dropped at once: the heap stays large until a collection.
              _ = List.duplicate(:x, 8_000_000)
              result = Writer.process_batch([])
              {:memory, memory_after} = Process.info(self(), :memory)
              {memory_after, result}
            end
            |> Task.async()
            |> Task.await(30_000)

          assert result == {0, 0}
          assert memory_after < 50_000_000
        end)

      assert log =~ "High memory usage detected"
    end

    test "stays quiet for a normal sized process" do
      log =
        capture_log(fn ->
          assert Task.await(Task.async(fn -> Writer.process_batch([]) end)) == {0, 0}
        end)

      refute log =~ "High memory usage detected"
    end
  end

  describe "batch insert failure fallback" do
    test "counts rows by what the individual inserts reported" do
      test_pid = self()
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "postgres:aprsme_packets")

      # The batch statement is rejected; per row: FB-A and FB-D insert, FB-B is a
      # conflict, FB-C raises a row error.
      Process.put(:packet_insert_fun, fn _schema, attrs, opts ->
        case {opts[:returning], attrs} do
          {false, [%{sender: "FB-B"}]} ->
            {0, nil}

          {false, [%{sender: "FB-C"}]} ->
            raise ArgumentError, "bad row"

          {false, [%{sender: sender}]} ->
            send(test_pid, {:inserted, sender})
            {1, nil}

          _batch ->
            raise ArgumentError, "bad batch"
        end
      end)

      packets = [event("FB-A"), event("FB-B"), event("FB-C"), event("FB-D"), invalid_event()]

      capture_log(fn -> assert Writer.process_batch(packets) == {2, 2} end)

      assert_received {:inserted, "FB-A"}
      assert_received {:inserted, "FB-D"}
      assert station_senders(["FB-A", "FB-B", "FB-C", "FB-D"]) == ["FB-A", "FB-B", "FB-D"]

      assert_received {:postgres_packet, %{original_sender: "FB-A"}}
      assert_received {:postgres_packet, %{original_sender: "FB-D"}}
      refute_received {:postgres_packet, _}
    end

    test "a database-wide failure drops the chunk and counts every row as an error" do
      Process.put(:packet_insert_fun, fn _schema, _attrs, _opts -> raise "database is gone" end)

      capture_log(fn -> assert Writer.process_batch([event("DB-1"), event("DB-2")]) == {0, 2} end)
    end
  end

  describe "insert retry backoff" do
    test "waits at least the base backoff before the second attempt" do
      test_pid = self()

      Process.put(:packet_insert_fun, fn schema, attrs, opts ->
        send(test_pid, {:attempt, System.monotonic_time(:millisecond)})

        if Process.get(:already_failed) do
          Repo.insert_all(schema, attrs, opts)
        else
          Process.put(:already_failed, true)
          raise DBConnection.ConnectionError, "connection not available"
        end
      end)

      capture_log(fn -> assert Writer.process_batch([event("BACK-1")]) == {1, 0} end)

      assert_received {:attempt, first_at}
      assert_received {:attempt, second_at}
      assert second_at - first_at >= 100
      assert stored?("BACK-1")
    end
  end

  describe "insert retry limit" do
    test "gives up after three attempts and drops the chunk" do
      test_pid = self()

      Process.put(:packet_insert_fun, fn _schema, _attrs, _opts ->
        send(test_pid, :attempt)
        raise DBConnection.ConnectionError, "connection not available"
      end)

      capture_log(fn -> assert Writer.process_batch([event("LIMIT-1")]) == {0, 1} end)

      for _ <- 1..3, do: assert_received(:attempt)
      refute_received :attempt
      refute stored?("LIMIT-1")
    end

    test "backs off longer before each further attempt" do
      test_pid = self()

      Process.put(:packet_insert_fun, fn schema, attrs, opts ->
        send(test_pid, {:attempt, System.monotonic_time(:millisecond)})
        failures = Process.get(:failures, 0)

        if failures < 2 do
          Process.put(:failures, failures + 1)
          raise DBConnection.ConnectionError, "connection not available"
        else
          Repo.insert_all(schema, attrs, opts)
        end
      end)

      capture_log(fn -> assert Writer.process_batch([event("LIMIT-2")]) == {1, 0} end)

      assert_received {:attempt, first_at}
      assert_received {:attempt, second_at}
      assert_received {:attempt, third_at}
      refute_received {:attempt, _}
      # Backoff is 100 ms times the attempt number, plus up to 100 ms of jitter.
      assert second_at - first_at >= 100
      assert third_at - second_at >= 200
      assert stored?("LIMIT-2")
    end
  end

  describe "broadcast topics" do
    test "a stored packet is published on the firehose and its callsign topic" do
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "postgres:aprsme_packets")
      Writer.process_batch([event("TOP-1")])

      assert_received {:postgres_packet, %{original_sender: "TOP-1"}}
    end

    test "the callsign topic carries the packet under the upcased routing callsign" do
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "packets:TOP-2")
      Writer.process_batch([event("top-2")])

      assert_received {:postgres_packet, %{original_sender: "top-2"}}
    end

    test "a weather packet is also published on the weather topic" do
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "weather:WXT-1")
      Writer.process_batch([event("WXT-1", %{temperature: 72.0})])

      assert_received {:weather_packet, %{original_sender: "WXT-1"}}
    end

    test "a packet without weather is not published on the weather topic" do
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "weather:NOWX-1")
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "packets:NOWX-1")
      Writer.process_batch([event("NOWX-1")])

      assert_received {:postgres_packet, %{original_sender: "NOWX-1"}}
      refute_received {:weather_packet, _}
    end

    test "a replayed packet is not broadcast a second time" do
      packet = event("REPLAY-1")
      Writer.process_batch([packet])

      Phoenix.PubSub.subscribe(Aprsme.PubSub, "postgres:aprsme_packets")

      assert Writer.process_batch([packet]) == {0, 0}
      refute_received {:postgres_packet, _}
    end
  end

  describe "broadcast dispatch" do
    setup do
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "postgres:aprsme_packets")
      original_env = Application.get_env(:aprsme, :env)
      on_exit(fn -> Application.put_env(:aprsme, :env, original_env) end)
      :ok
    end

    # PubSub delivers from the calling process, so a send trace shows which
    # process ran the broadcast. A process cannot receive its own trace
    # messages, so a helper process collects them.
    defp traced_broadcasts(fun) do
      me = self()
      tracer = spawn_link(fn -> collect_traced_packets([]) end)
      :erlang.trace(me, true, [:send, {:tracer, tracer}])

      try do
        fun.()
      after
        :erlang.trace(me, false, [:send])
      end

      ref = make_ref()
      send(tracer, {:flush, ref, me})
      assert_receive {:flushed, ^ref, packets}
      packets
    end

    defp collect_traced_packets(acc) do
      receive do
        {:trace, _pid, :send, {:postgres_packet, packet}, _to} -> collect_traced_packets([packet | acc])
        {:trace, _pid, _tag, _msg, _to} -> collect_traced_packets(acc)
        {:flush, ref, from} -> send(from, {:flushed, ref, Enum.reverse(acc)})
      end
    end

    test "in the test env the broadcast runs in the calling process" do
      sent = traced_broadcasts(fn -> Writer.process_batch([event("INLINE-1")]) end)

      assert [%{original_sender: "INLINE-1"}] = sent
    end

    test "outside the test env the broadcast runs in the task pool" do
      Application.put_env(:aprsme, :env, :dev)

      sent = traced_broadcasts(fn -> Writer.process_batch([event("POOL-1")]) end)

      assert sent == []
      assert_receive {:postgres_packet, %{original_sender: "POOL-1"}}
    end

    test "a broadcast shed by a saturated pool runs in the calling process instead" do
      Application.put_env(:aprsme, :env, :dev)
      in_flight = :persistent_term.get({BroadcastTaskSupervisor, :in_flight})
      pool_size = :persistent_term.get({BroadcastTaskSupervisor, :pool_size})
      :atomics.add(in_flight, 1, pool_size)

      try do
        {sent, log} =
          with_log(fn ->
            traced_broadcasts(fn -> Writer.process_batch([event("SHED-1")]) end)
          end)

        assert [%{original_sender: "SHED-1"}] = sent
        assert log =~ "Packet broadcast shed by task pool"
      after
        :atomics.sub(in_flight, 1, pool_size)
      end
    end
  end
end
