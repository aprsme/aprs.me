defmodule AprsmeWeb.MapLive.PacketBatcherTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.MapLive.PacketBatcher

  setup do
    # Trap exits so linked batcher doesn't crash the test process
    Process.flag(:trap_exit, true)
    :ok
  end

  describe "start_link/1" do
    test "starts a batcher process" do
      {:ok, pid} = PacketBatcher.start_link(self())
      assert Process.alive?(pid)
      GenServer.stop(pid)
    end
  end

  describe "batching behavior" do
    test "rejects stale and duplicate timestamped packets for a sender" do
      {:ok, pid} = PacketBatcher.start_link(self())
      newer_at = ~U[2026-01-02 00:00:00Z]
      older_at = ~U[2026-01-01 00:00:00Z]

      PacketBatcher.add_packet(pid, %{sender: "ORDER-1", received_at: newer_at})
      PacketBatcher.add_packet(pid, %{sender: "ORDER-1", received_at: older_at})
      PacketBatcher.add_packet(pid, %{sender: "ORDER-1", received_at: newer_at})

      # The 100ms batch timer drains the buffer; no explicit flush API exists.
      assert_receive {:packet_batch, [%{received_at: ^newer_at}]}, 1_000
      refute_receive {:packet_batch, _}, 100

      GenServer.stop(pid)
    end

    test "sender dedupe map stays bounded for many senders" do
      {:ok, pid} = PacketBatcher.start_link(self())

      # The dedupe table retains one packet per sender for the LiveView's
      # lifetime; it must cap rather than grow without bound.
      cap = 5_000

      for i <- 1..(cap + 500 + 101) do
        PacketBatcher.add_packet(pid, %{
          sender: "SENDER-#{i}",
          received_at: DateTime.utc_now(),
          id: i
        })
      end

      # Let all casts drain (they overflow batches of 10 into parent messages).
      # Bound is cap + prune margin (500): pruning fires 500 past the cap and
      # drops to the cap, so size can never exceed cap + margin.
      state = :sys.get_state(pid)
      assert map_size(state.latest_by_sender) <= cap + 500

      GenServer.stop(pid)

      # Drain the thousands of batch messages so later assertions see nothing.
      flush_all()
    end

    test "delivers packets in batch after timeout" do
      {:ok, pid} = PacketBatcher.start_link(self())

      PacketBatcher.add_packet(pid, %{sender: "TEST-1"})
      PacketBatcher.add_packet(pid, %{sender: "TEST-2"})

      # Should receive batch after the 100ms timeout
      assert_receive {:packet_batch, packets}, 1000
      assert length(packets) == 2
      assert Enum.at(packets, 0).sender == "TEST-1"
      assert Enum.at(packets, 1).sender == "TEST-2"

      GenServer.stop(pid)
    end

    test "delivers immediately when batch size reached" do
      {:ok, pid} = PacketBatcher.start_link(self())

      # Send 10 packets (batch size threshold)
      for i <- 1..10 do
        PacketBatcher.add_packet(pid, %{sender: "TEST-#{i}"})
      end

      # Should receive immediately (not waiting for timeout)
      assert_receive {:packet_batch, packets}, 1000
      assert length(packets) == 10

      GenServer.stop(pid)
    end
  end

  describe "batch timeout messages" do
    # Process.cancel_timer/1 cannot retract a timeout that already reached the
    # mailbox, so the timeout carries its timer reference and only the active
    # one may flush.
    test "the active timer's timeout flushes the buffer" do
      timer_ref = make_ref()

      state = %PacketBatcher{
        parent_pid: self(),
        buffer: [%{sender: "LIVE-1"}],
        buffer_size: 1,
        timer_ref: timer_ref
      }

      assert {:noreply, new_state} = PacketBatcher.handle_info({:timeout, timer_ref, :batch_timeout}, state)
      assert_receive {:packet_batch, [%{sender: "LIVE-1"}]}
      assert new_state.buffer == []
      assert new_state.buffer_size == 0
      assert new_state.timer_ref == nil
    end

    test "a cancelled timer's timeout leaves the filling batch alone" do
      state = %PacketBatcher{
        parent_pid: self(),
        buffer: [%{sender: "STALE-1"}],
        buffer_size: 1,
        timer_ref: make_ref()
      }

      assert {:noreply, ^state} = PacketBatcher.handle_info({:timeout, make_ref(), :batch_timeout}, state)
      refute_receive {:packet_batch, _}, 100
    end
  end

  describe "flush thresholds" do
    defp empty_state, do: %PacketBatcher{parent_pid: self(), buffer: [], buffer_size: 0, timer_ref: nil}

    defp add(state, packet) do
      assert {:noreply, new_state} = PacketBatcher.handle_cast({:add_packet, packet}, state)
      new_state
    end

    test "the 10th packet flushes the buffer without waiting for the timer" do
      state = Enum.reduce(1..10, empty_state(), fn i, acc -> add(acc, %{sender: "SIZE-#{i}"}) end)

      assert state.buffer == []
      assert state.buffer_size == 0
      assert state.timer_ref == nil
      assert_received {:packet_batch, packets}
      assert Enum.map(packets, & &1.sender) == Enum.map(1..10, &"SIZE-#{&1}")
    end

    test "the 9th packet stays buffered with a timer armed" do
      state = Enum.reduce(1..9, empty_state(), fn i, acc -> add(acc, %{sender: "SIZE-#{i}"}) end)

      assert state.buffer_size == 9
      assert is_reference(state.timer_ref)
      refute_received {:packet_batch, _}
      _ = Process.cancel_timer(state.timer_ref)
    end

    test "an empty buffer sends nothing when its timer fires" do
      ref = make_ref()
      state = %{empty_state() | timer_ref: ref}

      assert {:noreply, new_state} = PacketBatcher.handle_info({:timeout, ref, :batch_timeout}, state)
      assert new_state.buffer_size == 0
      refute_received {:packet_batch, _}
    end
  end

  describe "dedupe rules" do
    test "a packet with a non-binary sender is buffered even though it has a timestamp" do
      state = add(empty_state(), %{sender: nil, received_at: ~U[2026-01-01 00:00:00Z]})

      assert state.buffer_size == 1
      _ = Process.cancel_timer(state.timer_ref)
    end

    test "a packet without a timestamp is buffered every time" do
      state = empty_state() |> add(%{sender: "NOTS-1"}) |> add(%{sender: "NOTS-1"})

      assert state.buffer_size == 2
      _ = Process.cancel_timer(state.timer_ref)
    end

    test "a redelivered packet with the same id and timestamp is rejected" do
      at = ~U[2026-01-01 00:00:00Z]

      state =
        empty_state()
        |> add(%{sender: "ID-1", id: "a", received_at: at})
        |> add(%{sender: "ID-1", id: "a", received_at: at})

      assert state.buffer_size == 1
      _ = Process.cancel_timer(state.timer_ref)
    end

    test "a different packet id at the same timestamp is accepted" do
      at = ~U[2026-01-01 00:00:00Z]

      state =
        empty_state()
        |> add(%{sender: "ID-2", id: "a", received_at: at})
        |> add(%{sender: "ID-2", id: "b", received_at: at})

      assert state.buffer_size == 2
      _ = Process.cancel_timer(state.timer_ref)
    end

    test "identical packets without ids at the same timestamp are rejected" do
      packet = %{sender: "NOID-1", received_at: ~U[2026-01-01 00:00:00Z]}
      state = empty_state() |> add(packet) |> add(packet)

      assert state.buffer_size == 1
      _ = Process.cancel_timer(state.timer_ref)
    end

    test "different packets without ids at the same timestamp are accepted" do
      at = ~U[2026-01-01 00:00:00Z]

      state =
        empty_state()
        |> add(%{sender: "NOID-2", received_at: at, comment: "one"})
        |> add(%{sender: "NOID-2", received_at: at, comment: "two"})

      assert state.buffer_size == 2
      _ = Process.cancel_timer(state.timer_ref)
    end
  end

  describe "crash recovery" do
    test "batcher stops when parent dies" do
      # Start a temporary parent process that traps exits
      parent =
        spawn(fn ->
          Process.flag(:trap_exit, true)

          receive do
            :stop -> :ok
          end
        end)

      # Assert on the link, not a monitor. start_link has linked the batcher
      # to this (exit-trapping) process before it returns, so the :EXIT always
      # carries the real reason. Process.monitor/1 is an asynchronous signal:
      # the parent's :DOWN, sent by a different process, can reach the batcher
      # first, the batcher stops, and the monitor then reports :noproc.
      {:ok, batcher_pid} = PacketBatcher.start_link(parent)

      Process.exit(parent, :kill)

      assert_receive {:EXIT, ^batcher_pid, :normal}
    end
  end

  defp flush_all do
    receive do
      {:packet_batch, _} -> flush_all()
    after
      0 -> :ok
    end
  end
end
