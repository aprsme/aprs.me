defmodule Aprsme.IsTest do
  @moduledoc """
  Tests for Aprsme.Is GenServer — APRS-IS connection management.
  """
  # async: false — starts Aprsme.Is under its module name, mutates the global :env and
  # :disable_aprs_connection application env, and truncates the packets table.
  use ExUnit.Case, async: false
  use Aprsme.DataCase

  import ExUnit.CaptureLog

  alias Ecto.Adapters.SQL.Sandbox

  setup do
    # dispatch/1 stores parse failures in the shared broadcast task pool. Some
    # inputs used by otherwise unrelated dispatch tests can take that branch,
    # so always drain the pool before DataCase releases this test's DB owner.
    on_exit(&wait_for_broadcast_tasks/0)
    :ok
  end

  # Helper to build a default GenServer state for direct callback testing
  defp build_state(overrides \\ %{}) do
    timer = Process.send_after(self(), :noop_timer, to_timeout(minute: 5))
    keepalive_timer = Process.send_after(self(), :noop_keepalive, to_timeout(minute: 5))

    base = %{
      server: "mock.aprs.test",
      port: 14_580,
      socket: nil,
      timer: timer,
      timer_token: make_ref(),
      keepalive_timer: keepalive_timer,
      keepalive_token: make_ref(),
      connected_at: DateTime.utc_now(),
      packet_stats: %{
        total_packets: 0,
        last_packet_at: nil,
        packets_per_second: 0,
        last_second_count: 0,
        last_second_timestamp: System.system_time(:second)
      },
      buffer: "",
      login_params: %{
        user_id: "TEST",
        passcode: "-1",
        filter: "r/33/-96/100"
      },
      backpressure_active: false,
      safety_valve_timer: nil,
      failure_started_at: nil,
      shutting_down: false
    }

    Map.merge(base, overrides)
  end

  # dispatch/1 is private. Drive it the way production does: hand a complete,
  # newline-terminated line to the TCP data callback.
  defp feed(raw) do
    {:noreply, _state} =
      Aprsme.Is.handle_info({:tcp, :fake_port, raw <> "\r\n"}, build_state(%{socket: :fake_port}))

    :ok
  end

  describe "init/1" do
    test "stops in test environment" do
      assert {:stop, :test_environment_disabled} = Aprsme.Is.init([])
    end

    test "start_link returns error in test environment" do
      Process.flag(:trap_exit, true)
      result = Aprsme.Is.start_link([])
      assert {:error, :test_environment_disabled} = result
    end
  end

  # dispatch/1 is private; these exercise it through the real TCP data path.
  describe "line dispatch via handle_info({:tcp, ...})" do
    test "handles unverified login response" do
      log = capture_log(fn -> feed("# logresp TEST unverified, server T2TEXAS") end)

      assert log =~ "APRS-IS login unverified"
    end

    test "handles accepted login response" do
      log = capture_log(fn -> feed("# logresp TEST verified, server T2TEXAS") end)

      assert log =~ "APRS-IS login accepted"
    end

    test "handles comment lines" do
      log = capture_log(fn -> feed("# some server comment") end)

      assert log =~ "COMMENT"
    end

    test "blank lines are skipped instead of dispatched" do
      state = build_state(%{socket: :fake_port})

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, "\r\n"}, state)
        assert new_state.buffer == ""
      end)
    end

    test "dispatches valid APRS position packet" do
      # A real APRS position packet
      raw = "W5ISP-1>APRS,TCPIP*:!3300.00N/09600.00W#PHG2360 Testing"

      log = capture_log(fn -> feed(raw) end)

      # Should not log a parse error
      refute log =~ "PARSE ERROR"
    end

    test "dispatches invalid packet and stores bad packet" do
      log = capture_log(fn -> feed("totally invalid data that cannot be parsed") end)

      wait_for_broadcast_tasks()

      # Should not crash — the function handles errors gracefully
      assert log =~ "PARSE ERROR"
    end

    test "stores a line the parser rejects with an atom reason as a bad packet" do
      # A complete line over the parser's size limit comes back as
      # {:error, :packet_too_large}, not a string.
      raw = "W1ABC>APRS:" <> String.duplicate("x", 9_000)

      capture_log(fn ->
        feed(raw)
        wait_for_broadcast_tasks()
      end)

      assert %Aprsme.BadPacket{error_message: message} = Repo.one(from b in Aprsme.BadPacket, limit: 1)
      assert message =~ "packet_too_large"
    end

    test "emits a parse_error event for every malformed line" do
      attach_is_events()

      capture_log(fn ->
        feed("unparseable line for parse_error counter #{System.unique_integer([:positive])}")
        wait_for_broadcast_tasks()
      end)

      assert_received {:is_event, [:aprsme, :is, :parse_error], %{count: 1}}
      refute_received {:is_event, [:aprsme, :is, :task_pool_drop], _}
    end

    test "emits a task_pool_drop event when the task pool sheds the bad packet" do
      attach_is_events()
      in_flight = :persistent_term.get({Aprsme.BroadcastTaskSupervisor, :in_flight})
      pool_size = :persistent_term.get({Aprsme.BroadcastTaskSupervisor, :pool_size})
      previous = :atomics.get(in_flight, 1)
      :atomics.put(in_flight, 1, pool_size)

      try do
        capture_log(fn ->
          feed("unparseable line for pool drop counter #{System.unique_integer([:positive])}")
        end)
      after
        :atomics.put(in_flight, 1, previous)
      end

      assert_received {:is_event, [:aprsme, :is, :parse_error], %{count: 1}}
      assert_received {:is_event, [:aprsme, :is, :task_pool_drop], %{count: 1}}
    end

    test "handles minimal valid APRS packet with empty body" do
      # "X>Y:" is a minimal valid APRS packet (sender X, destination Y, empty body).
      # Aprs.parse/1 returns {:ok, ...} for this input, so no PARSE ERROR is emitted.
      log = capture_log(fn -> feed("X>Y:") end)

      refute log =~ "PARSE ERROR"
    end
  end

  describe "handle_call(:get_status, ...)" do
    test "returns status when connected (socket present)" do
      connected_at = DateTime.utc_now()

      state =
        build_state(%{
          socket: :fake_socket,
          connected_at: connected_at
        })

      {:reply, status, ^state} = Aprsme.Is.handle_call(:get_status, {self(), make_ref()}, state)

      assert status.connected == true
      assert status.server == "mock.aprs.test"
      assert status.port == 14_580
      assert status.login_id == "TEST"
      assert status.filter == "r/33/-96/100"
      assert status.connected_at == connected_at
      assert status.uptime_seconds >= 0
      assert status.packet_stats.total_packets == 0
    end

    test "returns disconnected status when socket is nil" do
      state = build_state(%{socket: nil})

      {:reply, status, ^state} = Aprsme.Is.handle_call(:get_status, {self(), make_ref()}, state)

      assert status.connected == false
      assert status.uptime_seconds == 0
      assert status.connected_at == nil
    end

    test "converts charlist server to string in status" do
      state = build_state(%{server: ~c"dallas.aprs2.net"})

      {:reply, status, _state} = Aprsme.Is.handle_call(:get_status, {self(), make_ref()}, state)

      assert status.server == "dallas.aprs2.net"
    end
  end

  describe "init/1 disable_connection branch in non-test env" do
    test "init with non-test env + disable_connection=true returns {:stop, :test_environment_disabled}" do
      original_env = Application.get_env(:aprsme, :env)
      original_disable = Application.get_env(:aprsme, :disable_aprs_connection)

      try do
        Application.put_env(:aprsme, :env, :prod)
        Application.put_env(:aprsme, :disable_aprs_connection, true)

        # Hits do_init(:prod, true) — line 60 Logger.warning + {:stop, _}.
        assert {:stop, :test_environment_disabled} = Aprsme.Is.init([])
      after
        Application.put_env(:aprsme, :env, original_env)
        Application.put_env(:aprsme, :disable_aprs_connection, original_disable)
      end
    end
  end

  describe "start_link/1 in test env" do
    test "starts and immediately returns an error due to {:stop, _} from init" do
      # The GenServer link will exit when init returns {:stop, _}, so we run
      # it in a temporarily trap-exit task to avoid taking down the test pid.
      Process.flag(:trap_exit, true)

      try do
        result = Aprsme.Is.start_link([])

        assert match?({:error, _}, result)
      catch
        :exit, _ -> :ok
      after
        Process.flag(:trap_exit, false)
      end
    end
  end

  describe "handle_info(:aprsme_no_message_timeout, ...)" do
    test "ignores timeout when socket is nil" do
      state = build_state(%{socket: nil})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:aprsme_no_message_timeout, state.timer_token}, state)
    end

    test "stops when socket is present (timeout detected)" do
      state = build_state(%{socket: :fake_socket})

      log =
        capture_log(fn ->
          assert {:stop, :aprsme_timeout, ^state} =
                   Aprsme.Is.handle_info({:aprsme_no_message_timeout, state.timer_token}, state)
        end)

      assert log =~ "Socket timeout detected"
    end

    test "ignores a stale timeout whose token no longer matches" do
      state = build_state(%{socket: :fake_socket})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:aprsme_no_message_timeout, make_ref()}, state)
    end
  end

  describe "handle_info(:send_keepalive, ...)" do
    test "does not reschedule keepalive when socket is nil" do
      state = build_state(%{socket: nil})

      assert {:noreply, new_state} =
               Aprsme.Is.handle_info({:send_keepalive, state.keepalive_token}, state)

      assert new_state.socket == nil
      # The keepalive chain stops while disconnected; reconnect starts a fresh one.
      assert new_state.keepalive_timer == nil
      assert new_state.keepalive_token == nil
    end

    test "ignores a stale keepalive whose token no longer matches" do
      state = build_state(%{socket: :fake_socket})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:send_keepalive, make_ref()}, state)
    end
  end

  describe "handle_info({:tcp, ...}, ...)" do
    test "processes complete lines from TCP data" do
      state = build_state(%{socket: :fake_port})

      data = "W1ABC>APRS,TCPIP*:>status\r\n"

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, data}, state)

        # Buffer should be empty after processing complete line
        assert new_state.buffer == ""
        # Timer should be reset
        assert new_state.timer != state.timer
        # Packet stats should be updated
        assert new_state.packet_stats.total_packets == 1
      end)
    end

    test "buffers incomplete lines" do
      state = build_state(%{socket: :fake_port})

      # Send data without a newline
      data = "# incomplete line"

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, data}, state)

        assert new_state.buffer == "# incomplete line"
      end)
    end

    test "does not reset liveness timer on newline-free chunk" do
      state = build_state(%{socket: :fake_port})

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, "# partial"}, state)

        # No complete frame arrived, so the liveness timer must be untouched.
        assert new_state.timer == state.timer
        assert new_state.buffer == "# partial"
      end)
    end

    test "drops connection when incomplete line exceeds max length" do
      {client, _listen, cleanup} = loopback_socket()
      on_exit(cleanup)
      state = build_state(%{socket: client})
      oversized = String.duplicate("a", 600)

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, client, oversized}, state)

        assert new_state.buffer == ""
        assert new_state.socket == nil
        assert new_state.timer == nil
        assert new_state.keepalive_timer == nil
      end)
    end

    test "handles multi-line data" do
      state = build_state(%{socket: :fake_port})

      data = "# line1\r\n# line2\r\n"

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, data}, state)

        assert new_state.buffer == ""
      end)
    end

    test "handles split lines across multiple TCP messages" do
      state = build_state(%{socket: :fake_port})

      # First chunk with incomplete line
      data1 = "# partial"

      capture_log(fn ->
        {:noreply, state2} = Aprsme.Is.handle_info({:tcp, :fake_port, data1}, state)
        assert state2.buffer == "# partial"

        # Second chunk completes the line
        data2 = " line\r\n"
        {:noreply, state3} = Aprsme.Is.handle_info({:tcp, :fake_port, data2}, state2)
        assert state3.buffer == ""
      end)
    end

    test "skips empty lines" do
      state = build_state(%{socket: :fake_port})

      data = "\r\n\r\n# real line\r\n"

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, data}, state)
        assert new_state.buffer == ""
      end)
    end

    test "updates packet stats with per-second counter" do
      state = build_state(%{socket: :fake_port})

      data = "W1ABC>APRS,TCPIP*:>status\r\n"

      capture_log(fn ->
        {:noreply, state2} = Aprsme.Is.handle_info({:tcp, :fake_port, data}, state)
        assert state2.packet_stats.total_packets == 1
        assert state2.packet_stats.last_packet_at

        # Send another in the same second
        {:noreply, state3} = Aprsme.Is.handle_info({:tcp, :fake_port, data}, state2)
        assert state3.packet_stats.total_packets == 2
      end)
    end

    test "ignores data from a stale socket" do
      state = build_state(%{socket: :current_socket})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:tcp, :old_socket, "# stale\r\n"}, state)
    end
  end

  # SSL handler was removed — connection uses :gen_tcp, not SSL (TODO #25)

  describe "handle_info({:tcp_closed, ...}, ...)" do
    test "schedules reconnect and clears socket" do
      state = build_state(%{socket: :fake_socket})

      {:noreply, new_state} = Aprsme.Is.handle_info({:tcp_closed, :fake_socket}, state)

      assert new_state.socket == nil
      assert new_state.timer == nil
      assert new_state.keepalive_timer == nil
    end

    test "drops the partial line left over from the closed connection" do
      state = build_state(%{socket: :fake_socket, buffer: "W1ABC>APRS:!42"})

      {:noreply, new_state} = Aprsme.Is.handle_info({:tcp_closed, :fake_socket}, state)

      assert new_state.buffer == ""
    end

    test "ignores tcp_closed from a stale socket" do
      state = build_state(%{socket: :current_socket})

      assert {:noreply, ^state} = Aprsme.Is.handle_info({:tcp_closed, :old_socket}, state)
    end

    # Production state is the %Aprsme.Is{} struct, which does not implement
    # Access, so the teardown path must not use bracket access on it.
    test "tears down a real %Aprsme.Is{} struct without raising" do
      state = struct(Aprsme.Is, build_state(%{socket: :fake_socket}))

      {:noreply, new_state} = Aprsme.Is.handle_info({:tcp_closed, :fake_socket}, state)

      assert %Aprsme.Is{socket: nil, shutting_down: false} = new_state
    end

    test "tears down a shutting-down %Aprsme.Is{} struct without raising" do
      state = struct(Aprsme.Is, build_state(%{socket: :fake_socket, shutting_down: true}))

      {:noreply, new_state} = Aprsme.Is.handle_info({:tcp_closed, :fake_socket}, state)

      assert %Aprsme.Is{socket: nil, shutting_down: true} = new_state
    end
  end

  describe "shutdown disconnect" do
    test "disconnect_for_shutdown marks the struct shutting down and clears the socket" do
      state = struct(Aprsme.Is, build_state(%{socket: nil}))

      assert {:noreply, %Aprsme.Is{shutting_down: true, socket: nil}} =
               Aprsme.Is.handle_cast(:disconnect_for_shutdown, state)
    end

    test "reconnect is suppressed once shutting down" do
      state = struct(Aprsme.Is, build_state(%{socket: nil, shutting_down: true}))

      assert {:noreply, ^state} = Aprsme.Is.handle_info(:reconnect, state)
    end
  end

  describe "handle_info({:tcp_error, ...}, ...)" do
    test "schedules reconnect on error" do
      state = build_state(%{socket: :fake_socket})

      {:noreply, new_state} =
        Aprsme.Is.handle_info({:tcp_error, :fake_socket, :econnrefused}, state)

      assert new_state.socket == nil
      assert new_state.timer == nil
      assert new_state.keepalive_timer == nil
    end

    test "ignores tcp_error from a stale socket" do
      state = build_state(%{socket: :current_socket})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:tcp_error, :old_socket, :econnreset}, state)
    end
  end

  describe "handle_info(:reconnect, ...)" do
    test "reconnect attempt is blocked in test environment" do
      state = build_state()

      {:noreply, new_state} = Aprsme.Is.handle_info(:reconnect, state)

      # Socket should remain nil since connection is blocked in test env
      assert new_state.socket == nil
    end

    test "is a no-op when already connected" do
      state = build_state(%{socket: :fake_socket})

      capture_log(fn ->
        assert {:noreply, ^state} = Aprsme.Is.handle_info(:reconnect, state)
      end)
    end
  end

  describe "line dispatch with various APRS formats" do
    setup do
      :ok
    end

    test "dispatches a position-with-timestamp packet" do
      log = capture_log(fn -> feed("N0CALL>APRS,WIDE1-1:/092345z3300.00N/09600.00W>Test") end)

      refute log =~ "PARSE ERROR"
    end

    test "dispatches a telemetry packet" do
      log = capture_log(fn -> feed("N0CALL>APRS,WIDE1-1:T#001,000,000,000,000,000,00000000") end)

      refute log =~ "PARSE ERROR"
    end

    test "dispatches a status packet" do
      log = capture_log(fn -> feed("N0CALL>APRS,WIDE1-1:>Status update text") end)

      refute log =~ "PARSE ERROR"
    end

    test "dispatches a message packet" do
      log = capture_log(fn -> feed("N0CALL>APRS,WIDE1-1::KE5ABC   :Hello{001") end)

      refute log =~ "PARSE ERROR"
    end

    test "dispatches an object packet" do
      log = capture_log(fn -> feed("N0CALL>APRS,WIDE1-1:;MyObj    *111111z3300.00N/09600.00W-") end)

      refute log =~ "PARSE ERROR"
    end

    test "dispatches an item packet" do
      log = capture_log(fn -> feed("N0CALL>APRS,WIDE1-1:)MyItem!3300.00N/09600.00W-") end)

      refute log =~ "PARSE ERROR"
    end

    test "dispatches a comment (starts with #)" do
      log = capture_log(fn -> feed("# server comment") end)

      refute log =~ "PARSE ERROR"
    end
  end

  describe "handle_info({:tcp, socket, data}, state) buffer edge cases" do
    test "routes a single newline-terminated line through dispatch" do
      state = build_state(%{socket: :fake_socket})

      raw_line = "N0CALL>APRS,WIDE1-1:>Hello\r\n"

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_socket, raw_line}, state)
        assert new_state.buffer == ""
      end)
    end

    test "keeps incomplete trailing data in buffer" do
      state = build_state(%{socket: :fake_socket})

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_socket, "partial"}, state)
        assert new_state.buffer == "partial"
      end)
    end

    test "concatenates previous buffer + new data for a complete line" do
      state = build_state(%{socket: :fake_socket, buffer: "prefix"})

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_socket, "suffix\n"}, state)
        assert new_state.buffer == ""
      end)
    end
  end

  describe "terminate/2" do
    test "terminates cleanly with nil socket" do
      state = build_state(%{socket: nil})

      result = Aprsme.Is.terminate(:normal, state)
      assert result == :normal
    end

    test "terminates cleanly with incomplete buffer data" do
      state = build_state(%{socket: nil, buffer: "incomplete data"})

      result = Aprsme.Is.terminate(:normal, state)
      assert result == :normal
    end

    test "terminates cleanly with empty buffer" do
      state = build_state(%{socket: nil, buffer: ""})

      result = Aprsme.Is.terminate(:normal, state)
      assert result == :normal
    end

    test "handles state without buffer key" do
      # terminate uses Map.get with default, so missing :buffer should be fine
      state = Map.delete(build_state(), :buffer)

      capture_log(fn ->
        assert Aprsme.Is.terminate(:shutdown, state) == :normal
      end)
    end

    test "cancels timers on terminate" do
      timer = Process.send_after(self(), :timer_test, to_timeout(minute: 5))
      keepalive = Process.send_after(self(), :keepalive_test, to_timeout(minute: 5))

      state = build_state(%{socket: nil, timer: timer, keepalive_timer: keepalive})

      capture_log(fn ->
        Aprsme.Is.terminate(:normal, state)
      end)

      # Timers should have been cancelled
      assert Process.cancel_timer(timer) == false
      assert Process.cancel_timer(keepalive) == false
    end

    test "closes an active socket on terminate" do
      {client, listen, cleanup} = loopback_socket()
      state = build_state(%{socket: client, buffer: ""})

      capture_log(fn ->
        assert Aprsme.Is.terminate(:normal, state) == :normal
      end)

      # Socket should be closed after terminate
      assert :gen_tcp.send(client, "X") == {:error, :closed}

      :gen_tcp.close(listen)
      cleanup.()
    end

    test "records a disconnected event when stopping with an open socket" do
      {client, listen, cleanup} = loopback_socket()
      state = build_state(%{socket: client, buffer: ""})

      capture_log(fn ->
        assert Aprsme.Is.terminate(:shutdown, state) == :normal
      end)

      assert %Aprsme.ConnectionEvent{event: :disconnected, reason: reason} =
               Repo.one(from e in Aprsme.ConnectionEvent, order_by: [desc: e.inserted_at], limit: 1)

      assert reason =~ "process terminating"

      :gen_tcp.close(listen)
      cleanup.()
    end

    test "records no event when stopping without a socket" do
      state = build_state(%{socket: nil})

      capture_log(fn ->
        assert Aprsme.Is.terminate(:normal, state) == :normal
      end)

      assert Repo.aggregate(Aprsme.ConnectionEvent, :count) == 0
    end

    test "cancels safety_valve_timer on terminate" do
      safety_timer = Process.send_after(self(), :safety, to_timeout(minute: 5))
      state = build_state(%{socket: nil, safety_valve_timer: safety_timer})

      capture_log(fn ->
        assert Aprsme.Is.terminate(:normal, state) == :normal
      end)

      assert Process.cancel_timer(safety_timer) == false
    end
  end

  describe "code_change/3" do
    test "returns state unchanged" do
      state = build_state()
      assert {:ok, ^state} = Aprsme.Is.code_change("1.0.0", state, [])
    end
  end

  # Local loopback TCP socket that exercises the active-socket branches.
  # The server side just accepts and discards; the client's send/setopts calls
  # still go through the real kernel. Returns {listen_sock, client_sock}.
  defp loopback_socket do
    {:ok, listen} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
    {:ok, port} = :inet.port(listen)

    # Accept on a spawned process so connect doesn't block.
    test_pid = self()

    spawn_link(fn ->
      case :gen_tcp.accept(listen, 5_000) do
        {:ok, server_sock} -> send(test_pid, {:server_sock, server_sock})
        _ -> :ok
      end
    end)

    {:ok, client} = :gen_tcp.connect(~c"127.0.0.1", port, [:binary, active: false])

    receive do
      {:server_sock, _s} -> :ok
    after
      1_000 -> :ok
    end

    on_exit = fn ->
      _ = :gen_tcp.close(client)
      _ = :gen_tcp.close(listen)
    end

    {client, listen, on_exit}
  end

  describe "handle_info(:send_keepalive) with active socket" do
    setup do
      {client, _listen, cleanup} = loopback_socket()
      on_exit(cleanup)
      {:ok, socket: client}
    end

    test "sends keepalive and schedules next", %{socket: socket} do
      state = build_state(%{socket: socket, keepalive_timer: nil})

      capture_log(fn ->
        assert {:noreply, new_state} =
                 Aprsme.Is.handle_info({:send_keepalive, state.keepalive_token}, state)

        assert is_reference(new_state.keepalive_timer)
        Process.cancel_timer(new_state.keepalive_timer)
      end)
    end

    test "stops on send error", %{socket: socket} do
      :gen_tcp.close(socket)
      state = build_state(%{socket: socket})

      capture_log(fn ->
        assert {:stop, :normal, _state} =
                 Aprsme.Is.handle_info({:send_keepalive, state.keepalive_token}, state)
      end)
    end
  end

  describe "handle_info(:reconnect) with mocked connection" do
    # Start a listener, temporarily swap APRS-IS config to point at it,
    # then trigger :reconnect so Aprsme.Is opens a real TCP connection.
    setup do
      {:ok, listen} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
      {:ok, port} = :inet.port(listen)

      # Spawn an acceptor that reads the login string and closes.
      spawn_link(fn ->
        case :gen_tcp.accept(listen, 5_000) do
          {:ok, srv} ->
            _ = :gen_tcp.recv(srv, 0, 1_000)
            _ = :gen_tcp.close(srv)

          _ ->
            :ok
        end
      end)

      original_disabled = Application.get_env(:aprsme, :disable_aprs_connection, false)
      original_env = Application.get_env(:aprsme, :env)

      Application.put_env(:aprsme, :disable_aprs_connection, false)
      Application.put_env(:aprsme, :env, :dev)

      on_exit(fn ->
        Application.put_env(:aprsme, :disable_aprs_connection, original_disabled)
        Application.put_env(:aprsme, :env, original_env)
        _ = :gen_tcp.close(listen)
      end)

      {:ok, port: port}
    end

    test "reconnect succeeds and updates socket/timers", %{port: port} do
      state =
        build_state(%{
          server: ~c"127.0.0.1",
          port: port,
          socket: nil,
          timer: nil,
          keepalive_timer: nil,
          connected_at: DateTime.shift(DateTime.utc_now(), hour: -1)
        })

      capture_log(fn ->
        assert {:noreply, new_state} = Aprsme.Is.handle_info(:reconnect, state)

        assert new_state.socket
        assert is_reference(new_state.timer)
        assert is_reference(new_state.keepalive_timer)

        # Uptime counts from this connection, not from when the process started.
        assert DateTime.after?(new_state.connected_at, state.connected_at)
        refute new_state.backpressure_active

        # Cleanup
        :gen_tcp.close(new_state.socket)
        if new_state.timer, do: Process.cancel_timer(new_state.timer)
        if new_state.keepalive_timer, do: Process.cancel_timer(new_state.keepalive_timer)
      end)
    end

    test "reconnect notifies PacketProducer to re-sync backpressure state", %{port: port} do
      state =
        build_state(%{
          server: ~c"127.0.0.1",
          port: port,
          socket: nil,
          timer: nil,
          keepalive_timer: nil,
          backpressure_active: true
        })

      Process.register(self(), Aprsme.PacketProducer)

      try do
        capture_log(fn ->
          assert {:noreply, new_state} = Aprsme.Is.handle_info(:reconnect, state)

          assert_receive {:"$gen_cast", :reset_backpressure}

          # Cleanup
          :gen_tcp.close(new_state.socket)
          if new_state.timer, do: Process.cancel_timer(new_state.timer)
          if new_state.keepalive_timer, do: Process.cancel_timer(new_state.keepalive_timer)
        end)
      after
        Process.unregister(Aprsme.PacketProducer)
      end
    end

    test "successful reconnect clears fallback latch and keeps the connected server", %{port: port} do
      Application.put_env(:aprsme, :aprs_is_using_fallback, true)

      on_exit(fn ->
        Application.delete_env(:aprsme, :aprs_is_using_fallback)
      end)

      state =
        build_state(%{
          server: ~c"127.0.0.1",
          port: port,
          socket: nil,
          timer: nil,
          keepalive_timer: nil,
          failure_started_at: DateTime.shift(DateTime.utc_now(), second: -301)
        })

      capture_log(fn ->
        assert {:noreply, new_state} = Aprsme.Is.handle_info(:reconnect, state)

        assert Application.get_env(:aprsme, :aprs_is_using_fallback) == nil
        # The reported server is the one actually connected to — not the
        # configured primary — so a fallback connection isn't mislabeled.
        assert new_state.server == ~c"127.0.0.1"

        # Cleanup
        :gen_tcp.close(new_state.socket)
        if new_state.timer, do: Process.cancel_timer(new_state.timer)
        if new_state.keepalive_timer, do: Process.cancel_timer(new_state.keepalive_timer)
      end)
    end
  end

  describe "init/1 with real TCP connection (not :test env)" do
    test "connects and sets up timers on successful login" do
      {:ok, listen} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
      {:ok, port} = :inet.port(listen)

      spawn_link(fn ->
        case :gen_tcp.accept(listen, 5_000) do
          {:ok, srv} ->
            _ = :gen_tcp.recv(srv, 0, 1_000)
            _ = :gen_tcp.close(srv)

          _ ->
            :ok
        end
      end)

      original_disabled = Application.get_env(:aprsme, :disable_aprs_connection, false)
      original_env = Application.get_env(:aprsme, :env)
      original_server = Application.get_env(:aprsme, :aprs_is_server)
      original_port = Application.get_env(:aprsme, :aprs_is_port)

      Application.put_env(:aprsme, :disable_aprs_connection, false)
      Application.put_env(:aprsme, :env, :dev)
      Application.put_env(:aprsme, :aprs_is_server, ~c"127.0.0.1")
      Application.put_env(:aprsme, :aprs_is_port, port)

      try do
        capture_log(fn ->
          assert {:ok, state} = Aprsme.Is.init([])
          # Socket should be set after successful connect.
          assert is_port(state.socket)
          assert is_reference(state.timer)
          assert is_reference(state.keepalive_timer)

          # Cleanup
          if state.socket, do: :gen_tcp.close(state.socket)
          if state.timer, do: Process.cancel_timer(state.timer)
          if state.keepalive_timer, do: Process.cancel_timer(state.keepalive_timer)
        end)
      after
        Application.put_env(:aprsme, :disable_aprs_connection, original_disabled)
        Application.put_env(:aprsme, :env, original_env)
        if original_server, do: Application.put_env(:aprsme, :aprs_is_server, original_server)
        if original_port, do: Application.put_env(:aprsme, :aprs_is_port, original_port)
        _ = :gen_tcp.close(listen)
      end
    end

    test "handles connect failure gracefully" do
      original_disabled = Application.get_env(:aprsme, :disable_aprs_connection, false)
      original_env = Application.get_env(:aprsme, :env)
      original_server = Application.get_env(:aprsme, :aprs_is_server)
      original_port = Application.get_env(:aprsme, :aprs_is_port)

      Application.put_env(:aprsme, :disable_aprs_connection, false)
      Application.put_env(:aprsme, :env, :dev)
      Application.put_env(:aprsme, :aprs_is_server, ~c"127.0.0.1")
      # Port 1 → connection refused.
      Application.put_env(:aprsme, :aprs_is_port, 1)

      try do
        capture_log(fn ->
          assert {:ok, state} = Aprsme.Is.init([])
          # Connection failed — socket stays nil but state is still returned.
          assert is_nil(state.socket)
        end)
      after
        Application.put_env(:aprsme, :disable_aprs_connection, original_disabled)
        Application.put_env(:aprsme, :env, original_env)
        if original_server, do: Application.put_env(:aprsme, :aprs_is_server, original_server)
        if original_port, do: Application.put_env(:aprsme, :aprs_is_port, original_port)
      end
    end
  end

  describe "handle_info(:reconnect) when connect fails" do
    test "schedules another reconnect attempt on connection error" do
      # Port 1 should always refuse or fail — triggers the connect-error branch.
      original_disabled = Application.get_env(:aprsme, :disable_aprs_connection, false)
      original_env = Application.get_env(:aprsme, :env)

      Application.put_env(:aprsme, :disable_aprs_connection, false)
      Application.put_env(:aprsme, :env, :dev)

      on_exit(fn ->
        Application.put_env(:aprsme, :disable_aprs_connection, original_disabled)
        Application.put_env(:aprsme, :env, original_env)
      end)

      state = build_state(%{server: ~c"127.0.0.1", port: 1, socket: nil, timer: nil, keepalive_timer: nil})

      capture_log(fn ->
        assert {:noreply, same_state} = Aprsme.Is.handle_info(:reconnect, state)
        assert same_state.failure_started_at
      end)
    end
  end

  describe "handle_info({:backpressure, _}) with active socket" do
    setup do
      {client, _listen, cleanup} = loopback_socket()
      on_exit(cleanup)
      {:ok, socket: client}
    end

    test "activate sets backpressure and installs safety valve", %{socket: socket} do
      state = build_state(%{socket: socket, backpressure_active: false})

      capture_log(fn ->
        assert {:noreply, new_state} =
                 Aprsme.Is.handle_info({:backpressure, :activate}, state)

        assert new_state.backpressure_active
        assert is_reference(new_state.safety_valve_timer)
        Process.cancel_timer(new_state.safety_valve_timer)
      end)
    end

    test "deactivate clears backpressure and restores timer", %{socket: socket} do
      state = build_state(%{socket: socket, backpressure_active: true, safety_valve_timer: nil})

      capture_log(fn ->
        assert {:noreply, new_state} =
                 Aprsme.Is.handle_info({:backpressure, :deactivate}, state)

        refute new_state.backpressure_active
        assert is_reference(new_state.timer)
        Process.cancel_timer(new_state.timer)
      end)
    end

    test "safety_valve forces resume when socket is active", %{socket: socket} do
      state = build_state(%{socket: socket, backpressure_active: true, safety_valve_timer: nil})

      capture_log(fn ->
        assert {:noreply, new_state} =
                 Aprsme.Is.handle_info(:backpressure_safety_valve, state)

        refute new_state.backpressure_active
        assert is_reference(new_state.timer)
        Process.cancel_timer(new_state.timer)
      end)
    end

    test "deactivate cancels an orphaned no-message timer", %{socket: socket} do
      orphan = Process.send_after(self(), :orphaned_timeout, 50)

      state =
        build_state(%{
          socket: socket,
          backpressure_active: true,
          safety_valve_timer: nil,
          timer: orphan
        })

      capture_log(fn ->
        assert {:noreply, new_state} =
                 Aprsme.Is.handle_info({:backpressure, :deactivate}, state)

        refute new_state.timer == orphan
        assert is_reference(new_state.timer)
        Process.cancel_timer(new_state.timer)
        refute_receive :orphaned_timeout, 100
      end)
    end

    test "safety_valve cancels an orphaned no-message timer", %{socket: socket} do
      orphan = Process.send_after(self(), :orphaned_timeout, 50)

      state =
        build_state(%{
          socket: socket,
          backpressure_active: true,
          safety_valve_timer: nil,
          timer: orphan
        })

      capture_log(fn ->
        assert {:noreply, new_state} =
                 Aprsme.Is.handle_info(:backpressure_safety_valve, state)

        refute new_state.timer == orphan
        assert is_reference(new_state.timer)
        Process.cancel_timer(new_state.timer)
        refute_receive :orphaned_timeout, 100
      end)
    end

    test "activate is a no-op when backpressure is already active", %{socket: socket} do
      state = build_state(%{socket: socket, backpressure_active: true})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:backpressure, :activate}, state)
    end

    test "activate is a no-op when there is no socket" do
      state = build_state(%{socket: nil, backpressure_active: false})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:backpressure, :activate}, state)
    end

    test "deactivate is a no-op when backpressure is already inactive" do
      state = build_state(%{socket: nil, backpressure_active: false})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:backpressure, :deactivate}, state)
    end
  end

  describe "backpressure handling" do
    test "activate with nil socket is a no-op" do
      state = build_state(%{socket: nil, backpressure_active: false})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:backpressure, :activate}, state)
    end

    test "activate when already active is a no-op" do
      state = build_state(%{socket: nil, backpressure_active: true})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:backpressure, :activate}, state)
    end

    test "deactivate when already inactive is a no-op" do
      state = build_state(%{socket: nil, backpressure_active: false})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info({:backpressure, :deactivate}, state)
    end

    test "deactivate with nil socket clears flag but doesn't touch socket" do
      state = build_state(%{socket: nil, backpressure_active: true})

      assert {:noreply, new_state} =
               Aprsme.Is.handle_info({:backpressure, :deactivate}, state)

      refute new_state.backpressure_active
      assert is_nil(new_state.safety_valve_timer)
    end

    test "safety_valve when not active is a no-op" do
      state = build_state(%{backpressure_active: false})

      assert {:noreply, ^state} =
               Aprsme.Is.handle_info(:backpressure_safety_valve, state)
    end

    test "safety_valve with nil socket clears flag" do
      state = build_state(%{socket: nil, backpressure_active: true, safety_valve_timer: nil})

      assert {:noreply, new_state} =
               Aprsme.Is.handle_info(:backpressure_safety_valve, state)

      refute new_state.backpressure_active
      assert is_nil(new_state.safety_valve_timer)
    end
  end

  describe "APRS-IS mock functionality" do
    setup do
      case GenServer.start_link(AprsIsMock, [], name: AprsIsMock) do
        {:ok, pid} ->
          on_exit(fn ->
            if Process.alive?(pid), do: GenServer.stop(pid, :normal)
          end)

          {:ok, mock_pid: pid}

        {:error, {:already_started, pid}} ->
          on_exit(fn ->
            if Process.alive?(pid), do: GenServer.stop(pid, :normal)
          end)

          {:ok, mock_pid: pid}
      end
    end

    test "mock should provide status without external connections", %{mock_pid: _pid} do
      status = AprsIsMock.get_status()

      assert status.connected == false
      assert status.server == "mock.aprs.test"
      assert status.port == 14_580
      assert status.login_id == "TEST"
      assert status.packet_stats.total_packets == 0
    end

    test "mock should handle message sending safely", %{mock_pid: _pid} do
      assert AprsIsMock.send_message("test message") == :ok
      assert AprsIsMock.send_message("TEST", "DEST", "hello") == :ok
      assert AprsIsMock.set_filter("r/0/0/1") == :ok
      assert AprsIsMock.list_active_filters() == :ok
    end

    test "mock can simulate packet reception for testing", %{mock_pid: _pid} do
      test_packet = %{
        sender: "TEST-1",
        destination: "APRS",
        path: ["WIDE1-1", "WIDE2-1"],
        data_type: :position,
        latitude: 33.0,
        longitude: -96.0
      }

      assert AprsIsMock.simulate_packet(test_packet) == :ok
    end

    test "mock can simulate connection state changes", %{mock_pid: _pid} do
      assert AprsIsMock.simulate_connection_state(true) == :ok
      status = AprsIsMock.get_status()
      assert status.connected == true
      assert status.connected_at

      assert AprsIsMock.simulate_connection_state(false) == :ok
      status = AprsIsMock.get_status()
      assert status.connected == false
      assert status.connected_at == nil
    end
  end

  describe "network isolation verification" do
    test "no external network calls should be made during test runs" do
      forbidden_servers = [
        "rotate.aprs2.net",
        "dallas.aprs2.net",
        "seattle.aprs2.net",
        "chicago.aprs2.net",
        "atlanta.aprs2.net"
      ]

      current_server = Application.get_env(:aprsme, :aprsme_is_server)

      if current_server do
        server_str = to_string(current_server)

        refute Enum.any?(forbidden_servers, fn forbidden ->
                 String.contains?(server_str, forbidden)
               end),
               "Test environment should not be configured with real APRS servers"
      end

      # Verify Aprsme.Is returns disconnected status without network calls
      status = Aprsme.Is.get_status()
      assert status.connected == false
    end

    test "test environment and connection config are properly set" do
      assert Mix.env() == :test
      assert Application.get_env(:aprsme, :env) == :test
      assert Application.get_env(:aprsme, :disable_aprs_connection) == true

      # Verify Aprsme.Is respects the test-only configuration
      assert Aprsme.Is.init([]) == {:stop, :test_environment_disabled}
    end
  end

  describe "get_status/0 when GenServer is not running" do
    test "returns disconnected status" do
      # Aprsme.Is is not started in test env, so get_status should handle nil process
      status = Aprsme.Is.get_status()

      assert status.connected == false
      assert status.uptime_seconds == 0
      assert status.connected_at == nil
      assert status.packet_stats.total_packets == 0
    end

    test "includes configured server info" do
      status = Aprsme.Is.get_status()

      assert status.port == 14_580
      assert status.login_id == "TEST"
      assert status.filter == "r/33/-96/100"
    end

    test "returns fallback packet storage stats when called from a non-owner process" do
      parent = self()

      owner =
        spawn(fn ->
          :ok = Sandbox.checkout(Aprsme.Repo)
          send(parent, :sandbox_owner_ready)

          receive do
            :stop -> :ok
          end
        end)

      assert_receive :sandbox_owner_ready

      task =
        Task.async(fn ->
          receive do
            :query_status -> Aprsme.Is.get_status()
          end
        end)

      Sandbox.allow(Aprsme.Repo, owner, task.pid)
      send(owner, :stop)
      send(task.pid, :query_status)
      status = Task.await(task)

      assert status.connected == false
      assert status.stored_packet_count == 0
      assert status.oldest_packet_timestamp == nil
    end
  end

  describe "buffer line extraction via TCP data" do
    test "handles \\n line endings" do
      state = build_state(%{socket: :fake_port})
      data = "# line1\n# line2\n"

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, data}, state)
        assert new_state.buffer == ""
      end)
    end

    test "handles mixed \\r\\n and \\n line endings" do
      state = build_state(%{socket: :fake_port})
      data = "# line1\r\n# line2\n"

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, data}, state)
        assert new_state.buffer == ""
      end)
    end

    test "preserves partial line in buffer across chunks" do
      state = build_state(%{socket: :fake_port})

      capture_log(fn ->
        {:noreply, s1} = Aprsme.Is.handle_info({:tcp, :fake_port, "# complete\r\npartial"}, state)
        assert s1.buffer == "partial"

        {:noreply, s2} = Aprsme.Is.handle_info({:tcp, :fake_port, " data\r\n"}, s1)
        assert s2.buffer == ""
      end)
    end
  end

  describe "packet stats update via TCP data" do
    @packet_line "W1ABC>APRS,TCPIP*:>status"

    test "counts packet lines per data message" do
      state = build_state(%{socket: :fake_port})

      capture_log(fn ->
        {:noreply, s1} = Aprsme.Is.handle_info({:tcp, :fake_port, @packet_line <> "\r\n"}, state)
        assert s1.packet_stats.total_packets == 1

        {:noreply, s2} = Aprsme.Is.handle_info({:tcp, :fake_port, @packet_line <> "\r\n" <> @packet_line <> "\r\n"}, s1)
        assert s2.packet_stats.total_packets == 3
      end)
    end

    test "server comment and keepalive lines are not packets" do
      state = build_state(%{socket: :fake_port})

      capture_log(fn ->
        {:noreply, new_state} =
          Aprsme.Is.handle_info({:tcp, :fake_port, "# aprsc 2.1.19\r\n# logresp W1ABC verified\r\n"}, state)

        assert new_state.packet_stats.total_packets == 0
        assert new_state.packet_stats.last_packet_at == nil
      end)
    end

    test "records last_packet_at timestamp" do
      state = build_state(%{socket: :fake_port})

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, @packet_line <> "\r\n"}, state)
        assert %DateTime{} = new_state.packet_stats.last_packet_at
      end)
    end

    test "a quiet feed reads 0 packets per second, not the last busy second" do
      busy_second = System.system_time(:second) - 30

      state =
        build_state(%{
          socket: :fake_port,
          packet_stats: %{
            total_packets: 500,
            last_packet_at: DateTime.utc_now(),
            packets_per_second: 40,
            last_second_count: 40,
            last_second_timestamp: busy_second
          }
        })

      {:reply, status, _state} = Aprsme.Is.handle_call(:get_status, {self(), make_ref()}, state)

      assert status.packet_stats.packets_per_second == 0
      assert status.packet_stats.total_packets == 500
    end
  end

  describe "line dispatch with APRS packets" do
    test "dispatches a valid position packet without crashing" do
      log = capture_log(fn -> feed("N0CALL>APRS,TCPIP*:!3300.00N/09600.00W#Test station") end)

      refute log =~ "PARSE ERROR"
    end

    test "dispatches a weather packet" do
      log =
        capture_log(fn -> feed("N0CALL>APRS,TCPIP*:@092345z3300.00N/09600.00W_090/000g005t077") end)

      refute log =~ "PARSE ERROR"
    end

    test "handles rescue in dispatch when packet processing raises" do
      log = capture_log(fn -> feed("???") end)

      wait_for_broadcast_tasks()

      assert log =~ "PARSE ERROR"
    end

    test "stores bad packet asynchronously on parse error without blocking the socket callback" do
      Repo.delete_all(Aprsme.BadPacket)

      raw = "not a valid aprs packet at all"

      log = capture_log(fn -> feed(raw) end)

      assert log =~ "PARSE ERROR"

      # store_bad_packet is fired via Aprsme.BroadcastTaskSupervisor.async_execute/1.
      # Wait for it explicitly so the sandbox owner cannot exit while the task
      # still holds its database connection.
      wait_for_broadcast_tasks()

      bad_packet = Repo.get_by(Aprsme.BadPacket, raw_packet: raw)
      assert %Aprsme.BadPacket{raw_packet: ^raw} = bad_packet
      assert bad_packet.error_type == "ParseError"
    end

    test "dispatches a status packet" do
      log = capture_log(fn -> feed("N0CALL>APRS,TCPIP*:>Test status message") end)

      refute log =~ "PARSE ERROR"
    end

    test "handles comment with only whitespace after hash" do
      log = capture_log(fn -> feed("#   ") end)

      refute log =~ "PARSE ERROR"
    end
  end

  describe "malformed packet flood" do
    setup do
      Repo.delete_all(Aprsme.BadPacket)

      unique = Base.url_encode64(:crypto.strong_rand_bytes(8), padding: false)

      original_key = Application.get_env(:aprsme, :bad_packet_global_key)
      original_limit = Application.get_env(:aprsme, :bad_packet_global_limit)

      Application.put_env(:aprsme, :bad_packet_global_key, "badpacket:global:is_test:#{unique}")
      Application.put_env(:aprsme, :bad_packet_global_limit, 3)

      on_exit(fn ->
        restore_env(:bad_packet_global_key, original_key)
        restore_env(:bad_packet_global_limit, original_limit)
      end)

      %{unique: unique}
    end

    test "sheds distinct malformed lines beyond the budget", %{unique: unique} do
      capture_log(fn ->
        for i <- 1..20 do
          feed("totally invalid data #{unique} #{i}")
        end
      end)

      wait_for_broadcast_tasks()

      assert Repo.aggregate(Aprsme.BadPacket, :count) == 3
    end

    test "stores an identical malformed line only once", %{unique: unique} do
      raw = "totally invalid data #{unique} repeated"

      capture_log(fn ->
        for _ <- 1..5 do
          feed(raw)
        end
      end)

      wait_for_broadcast_tasks()

      assert Repo.aggregate(Aprsme.BadPacket, :count) == 1
    end

    test "well-formed packets still reach the producer while the budget is exhausted", %{unique: unique} do
      flood_log =
        capture_log(fn ->
          for i <- 1..20 do
            feed("totally invalid data #{unique} #{i}")
          end
        end)

      valid_log =
        capture_log(fn -> feed("W5ISP-1>APRS,TCPIP*:!3300.00N/09600.00W#PHG2360 Testing") end)

      wait_for_broadcast_tasks()

      # The flood was seen and reported, but only the admitted evidence persisted.
      assert flood_log =~ "PARSE ERROR"
      refute valid_log =~ "PARSE ERROR"
      assert Repo.aggregate(Aprsme.BadPacket, :count) == 3
    end
  end

  defp attach_is_events do
    handler = "is-test-#{System.unique_integer([:positive])}"
    test_pid = self()

    :ok =
      :telemetry.attach_many(
        handler,
        [[:aprsme, :is, :parse_error], [:aprsme, :is, :task_pool_drop]],
        fn event, measurements, _meta, _config -> send(test_pid, {:is_event, event, measurements}) end,
        nil
      )

    on_exit(fn -> :telemetry.detach(handler) end)
    handler
  end

  defp wait_for_broadcast_tasks do
    :broadcast_task_pool
    |> Task.Supervisor.children()
    |> Enum.each(fn pid ->
      ref = Process.monitor(pid)

      receive do
        {:DOWN, ^ref, :process, ^pid, _reason} -> :ok
      after
        1_000 -> flunk("broadcast task did not finish")
      end
    end)
  end

  defp restore_env(key, nil), do: Application.delete_env(:aprsme, key)
  defp restore_env(key, value), do: Application.put_env(:aprsme, key, value)

  describe "handle_info({:tcp_closed, ...}) with nil timers" do
    test "handles tcp_closed when timers are already nil" do
      state = build_state(%{socket: :fake_socket, timer: nil, keepalive_timer: nil})

      {:noreply, new_state} = Aprsme.Is.handle_info({:tcp_closed, :fake_socket}, state)

      assert new_state.socket == nil
      assert new_state.timer == nil
      assert new_state.keepalive_timer == nil
    end
  end

  describe "handle_info({:tcp_error, ...}) with nil timers" do
    test "handles tcp_error when timers are already nil" do
      state = build_state(%{socket: :fake_socket, timer: nil, keepalive_timer: nil})

      {:noreply, new_state} =
        Aprsme.Is.handle_info({:tcp_error, :fake_socket, :econnreset}, state)

      assert new_state.socket == nil
    end
  end

  describe "handle_call(:get_status, ...) server_to_string edge cases" do
    test "handles non-string non-charlist server via to_string fallback" do
      state = build_state(%{server: :some_atom_server})

      {:reply, status, _state} = Aprsme.Is.handle_call(:get_status, {self(), make_ref()}, state)

      assert status.server == "some_atom_server"
    end
  end

  describe "TCP data with real APRS packets" do
    test "processes a complete APRS packet arriving via TCP" do
      state = build_state(%{socket: :fake_port})
      raw = "W5ISP-1>APRS,TCPIP*:!3300.00N/09600.00W#Test\r\n"

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, raw}, state)

        assert new_state.buffer == ""
        assert new_state.packet_stats.total_packets == 1
      end)
    end

    test "processes multiple APRS packets in single TCP message" do
      state = build_state(%{socket: :fake_port})

      data =
        "# server comment\r\nW5ISP-1>APRS,TCPIP*:!3300.00N/09600.00W#Test\r\n# another comment\r\n"

      capture_log(fn ->
        {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, data}, state)

        assert new_state.buffer == ""
        # The two `#` server comments are not packets.
        assert new_state.packet_stats.total_packets == 1
      end)
    end
  end

  describe "get_status/0 with a running process under the module name" do
    test "falls back to the disconnected status when the GenServer doesn't respond" do
      # Register a minimal process under the Aprsme.Is name that doesn't know
      # how to handle :get_status. GenServer.call/3 to a non-GenServer raises
      # :exit — status_from/1 catches it and returns disconnected_status with
      # the rotate.aprs2.net fallback.
      parent = self()

      pid =
        spawn(fn ->
          receive do
            :stop -> :ok
          after
            200 -> :ok
          end

          send(parent, :done)
        end)

      # Unregister any prior registration first.
      if Process.whereis(Aprsme.Is) do
        :erlang.unregister(Aprsme.Is)
      end

      true = Process.register(pid, Aprsme.Is)

      try do
        # Trap exits so the :exit from GenServer.call doesn't kill us.
        Process.flag(:trap_exit, true)

        # capture_log because disconnected_status logs nothing, but be defensive.
        status = Aprsme.Is.get_status()

        assert status.connected == false
        # disconnected_status/1 reads the configured :aprs_is_server, overriding
        # the fallback argument — test config sets it to "mock.aprs.test".
        assert status.server == "mock.aprs.test"
      after
        if Process.whereis(Aprsme.Is) == pid do
          :erlang.unregister(Aprsme.Is)
        end

        send(pid, :stop)
      end
    end
  end

  describe "login filter fallback" do
    # The config always stores `aprs_is_default_filter` (nil when APRS_FILTER
    # is unset), which defeats the get_env/3 default, so the connect path
    # resolves the filter explicitly and the status payload reports it.
    test "login frame carries the documented default filter when APRS_FILTER is unset" do
      {:ok, listen} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
      {:ok, port} = :inet.port(listen)

      test_pid = self()

      spawn_link(fn ->
        case :gen_tcp.accept(listen, 5_000) do
          {:ok, srv} ->
            case :gen_tcp.recv(srv, 0, 5_000) do
              {:ok, line} -> send(test_pid, {:login_line, line})
              _ -> :ok
            end

            _ = :gen_tcp.close(srv)

          _ ->
            :ok
        end
      end)

      keys = [
        :env,
        :disable_aprs_connection,
        :aprs_is_server,
        :aprs_is_port,
        :aprs_is_default_filter,
        :aprs_is_login_id,
        :aprs_is_password
      ]

      originals = Map.new(keys, &{&1, Application.get_env(:aprsme, &1)})

      on_exit(fn ->
        Enum.each(originals, fn {key, value} -> Application.put_env(:aprsme, key, value) end)
        _ = :gen_tcp.close(listen)
      end)

      Application.put_env(:aprsme, :env, :dev)
      Application.put_env(:aprsme, :disable_aprs_connection, false)
      Application.put_env(:aprsme, :aprs_is_server, "127.0.0.1")
      Application.put_env(:aprsme, :aprs_is_port, port)
      Application.put_env(:aprsme, :aprs_is_default_filter, nil)
      Application.put_env(:aprsme, :aprs_is_login_id, "TEST")
      Application.put_env(:aprsme, :aprs_is_password, "-1")

      capture_log(fn ->
        {:ok, pid} = Aprsme.Is.start_link([])
        Process.unlink(pid)

        assert_receive {:login_line, line}, 5_000
        assert line =~ "user TEST pass -1"
        assert line =~ "filter r/33/-96/100"

        assert Aprsme.Is.get_status().filter == "r/33/-96/100"

        GenServer.stop(pid)
      end)
    end
  end

  describe "connection event recording" do
    # Simulates a drop and a reconnect end to end: handle_info runs in the test
    # process, so the ConnectionEvents.insert lands inside the sandbox.
    setup do
      {:ok, listen} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
      {:ok, port} = :inet.port(listen)

      spawn_link(fn ->
        case :gen_tcp.accept(listen, 5_000) do
          {:ok, srv} ->
            _ = :gen_tcp.recv(srv, 0, 1_000)
            _ = :gen_tcp.close(srv)

          _ ->
            :ok
        end
      end)

      original_disabled = Application.get_env(:aprsme, :disable_aprs_connection, false)
      original_env = Application.get_env(:aprsme, :env)

      Application.put_env(:aprsme, :disable_aprs_connection, false)
      Application.put_env(:aprsme, :env, :dev)

      on_exit(fn ->
        Application.put_env(:aprsme, :disable_aprs_connection, original_disabled)
        Application.put_env(:aprsme, :env, original_env)
        _ = :gen_tcp.close(listen)
      end)

      {:ok, port: port}
    end

    test "tcp_closed then reconnect appends disconnected and connected rows", %{port: port} do
      state =
        build_state(%{
          server: ~c"127.0.0.1",
          port: port,
          socket: :fake_socket
        })

      capture_log(fn ->
        send(self(), {:tcp_closed_result, Aprsme.Is.handle_info({:tcp_closed, :fake_socket}, state)})
      end)

      {:noreply, state} =
        receive do
          {:tcp_closed_result, result} -> result
        after
          1_000 -> raise "handle_info(:tcp_closed) did not run"
        end

      disconnect =
        Aprsme.Repo.one(
          from e in Aprsme.ConnectionEvent,
            where: e.event == :disconnected,
            order_by: [desc: e.inserted_at],
            limit: 1
        )

      assert %Aprsme.ConnectionEvent{} = disconnect
      assert disconnect.reason == "tcp_closed"

      capture_log(fn ->
        send(self(), {:reconnect_result, Aprsme.Is.handle_info(:reconnect, state)})
      end)

      {:noreply, new_state} =
        receive do
          {:reconnect_result, result} -> result
        after
          5_000 -> raise "handle_info(:reconnect) did not run"
        end

      connect =
        Aprsme.Repo.one(
          from e in Aprsme.ConnectionEvent,
            where: e.event == :connected,
            order_by: [desc: e.inserted_at],
            limit: 1
        )

      assert %Aprsme.ConnectionEvent{} = connect
      assert connect.reason == "reconnect"
      assert DateTime.after?(connect.inserted_at, disconnect.inserted_at)

      outage = Aprsme.ConnectionEvents.last_outage()
      refute outage.ongoing
      assert outage.duration_seconds >= 0

      if new_state.socket, do: :gen_tcp.close(new_state.socket)
      if new_state.timer, do: Process.cancel_timer(new_state.timer)
      if new_state.keepalive_timer, do: Process.cancel_timer(new_state.keepalive_timer)
    end
  end

  # Restores an application env key on exit, whether or not it was set before.
  defp put_env_for_test(key, value) do
    original = Application.fetch_env(:aprsme, key)
    Application.put_env(:aprsme, key, value)

    on_exit(fn ->
      case original do
        {:ok, previous} -> Application.put_env(:aprsme, key, previous)
        :error -> Application.delete_env(:aprsme, key)
      end
    end)
  end

  # Process.send_after/3 timers cannot be inspected, and the delays under test
  # (5 to 10 seconds) are too long to wait out, so trace the calls instead.
  # Returns the {delay_ms, message} pairs the traced function scheduled for the
  # calling process.
  defp scheduled_messages(fun) do
    me = self()
    tracer = spawn_link(fn -> collect_send_afters([]) end)
    :erlang.trace_pattern({:erlang, :send_after, 4}, true, [:global])
    :erlang.trace(me, true, [:call, {:tracer, tracer}])

    try do
      fun.()
    after
      :erlang.trace(me, false, [:call])
      :erlang.trace_pattern({:erlang, :send_after, 4}, false, [:global])
    end

    ref = make_ref()
    send(tracer, {:flush, ref, me})
    assert_receive {:flushed, ^ref, calls}

    for {delay, ^me, message} <- calls, do: {delay, message}
  end

  defp collect_send_afters(acc) do
    receive do
      {:trace, _pid, :call, {:erlang, :send_after, [delay, dest, message, _opts]}} ->
        collect_send_afters([{delay, dest, message} | acc])

      {:trace, _pid, _tag, _data} ->
        collect_send_afters(acc)

      {:flush, ref, from} ->
        send(from, {:flushed, ref, Enum.reverse(acc)})
    end
  end

  describe "init/1 outside the test env" do
    setup do
      put_env_for_test(:disable_aprs_connection, false)
      put_env_for_test(:env, :dev)
      put_env_for_test(:aprs_is_server, ~c"127.0.0.1")
      # Port 1 refuses the connection, so init takes its retry path.
      put_env_for_test(:aprs_is_port, 1)
      :ok
    end

    test "traps exits so shutdown runs terminate/2" do
      capture_log(fn -> assert {:ok, _state} = Aprsme.Is.init([]) end)

      assert Process.info(self(), :trap_exit) == {:trap_exit, true}
    end

    test "waits the configured init delay before connecting" do
      put_env_for_test(:is_init_delay_ms, 100)
      started = System.monotonic_time(:millisecond)

      capture_log(fn -> assert {:ok, _state} = Aprsme.Is.init([]) end)

      assert System.monotonic_time(:millisecond) - started >= 100
    end

    test "connects to the configured server when no fallback is latched" do
      capture_log(fn -> assert {:ok, %{server: "127.0.0.1"}} = Aprsme.Is.init([]) end)
    end

    test "schedules a reconnect in 5 seconds when the first connection fails" do
      scheduled =
        scheduled_messages(fn ->
          capture_log(fn -> assert {:ok, %{socket: nil}} = Aprsme.Is.init([]) end)
        end)

      assert {5000, :reconnect} in scheduled
    end
  end

  describe "reconnect scheduling after a lost connection" do
    test "a dropped socket schedules a reconnect in 5 seconds" do
      state = build_state(%{socket: :fake_socket})

      scheduled =
        scheduled_messages(fn ->
          assert {:noreply, %{socket: nil}} = Aprsme.Is.handle_info({:tcp_closed, :fake_socket}, state)
        end)

      assert {5000, :reconnect} in scheduled
    end

    test "a dropped socket during shutdown schedules no reconnect" do
      state = build_state(%{socket: :fake_socket, shutting_down: true})

      scheduled =
        scheduled_messages(fn ->
          assert {:noreply, %{socket: nil}} = Aprsme.Is.handle_info({:tcp_closed, :fake_socket}, state)
        end)

      refute Enum.any?(scheduled, fn {_delay, message} -> message == :reconnect end)
    end

    test "a dropped socket clears backpressure" do
      state = build_state(%{socket: :fake_socket, backpressure_active: true})

      assert {:noreply, %{backpressure_active: false}} = Aprsme.Is.handle_info({:tcp_closed, :fake_socket}, state)
    end
  end

  describe "default filter resolution" do
    test "a blank configured filter falls back to the regional default" do
      for blank <- ["", "   ", nil] do
        put_env_for_test(:aprs_is_default_filter, blank)

        assert Aprsme.Is.get_status().filter == "r/33/-96/100"
      end
    end

    test "a configured filter is reported as is" do
      put_env_for_test(:aprs_is_default_filter, "r/10/20/30")

      assert Aprsme.Is.get_status().filter == "r/10/20/30"
    end
  end

  describe "disconnect_for_shutdown closes the socket" do
    test "the open socket is closed and cleared" do
      {client, _listen, cleanup} = loopback_socket()
      on_exit(cleanup)
      state = build_state(%{socket: client})
      assert {:ok, _port} = :inet.port(client)

      capture_log(fn ->
        assert {:noreply, %{socket: nil, shutting_down: true}} = Aprsme.Is.handle_cast(:disconnect_for_shutdown, state)
      end)

      assert :inet.port(client) == {:error, :einval}
    end
  end

  describe "incomplete line limit" do
    test "an incomplete line of exactly 512 bytes is still buffered" do
      {client, _listen, cleanup} = loopback_socket()
      on_exit(cleanup)
      state = build_state(%{socket: client})
      line = String.duplicate("a", 512)

      capture_log(fn ->
        assert {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, client, line}, state)

        assert new_state.buffer == line
        assert new_state.socket == client
      end)
    end

    test "an incomplete line of 513 bytes drops the connection" do
      {client, _listen, cleanup} = loopback_socket()
      on_exit(cleanup)
      state = build_state(%{socket: client})

      capture_log(fn ->
        assert {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, client, String.duplicate("a", 513)}, state)

        assert new_state.buffer == ""
        assert new_state.socket == nil
      end)
    end
  end

  describe "liveness timer on framed data" do
    test "a complete line cancels the previous liveness timer and arms a new one" do
      old_timer = Process.send_after(self(), :old_liveness_timer, to_timeout(minute: 5))
      state = build_state(%{socket: :fake_port, timer: old_timer})

      capture_log(fn ->
        assert {:noreply, new_state} = Aprsme.Is.handle_info({:tcp, :fake_port, "# aprsc\r\n"}, state)

        assert Process.read_timer(old_timer) == false
        assert is_reference(new_state.timer)
        assert new_state.timer != old_timer
        Process.cancel_timer(new_state.timer)
      end)
    end
  end

  describe "fallback server switch" do
    setup do
      put_env_for_test(:aprs_is_using_fallback, false)
      :ok
    end

    test "switches to the fallback server after exactly 300 seconds of failures" do
      started = DateTime.shift(DateTime.utc_now(), minute: -5)
      state = build_state(%{socket: nil, failure_started_at: started})

      capture_log(fn ->
        assert {:noreply, new_state} = Aprsme.Is.handle_info(:reconnect, state)

        assert new_state.server == "noam.aprs2.net"
        assert new_state.failure_started_at == started
      end)

      assert Application.get_env(:aprsme, :aprs_is_using_fallback) == true
    end

    test "keeps the primary server before 300 seconds of failures" do
      started = DateTime.shift(DateTime.utc_now(), second: -299)
      state = build_state(%{socket: nil, failure_started_at: started})

      capture_log(fn ->
        assert {:noreply, new_state} = Aprsme.Is.handle_info(:reconnect, state)

        assert new_state.server == "mock.aprs.test"
        assert new_state.failure_started_at == started
      end)

      assert Application.get_env(:aprsme, :aprs_is_using_fallback) == false
    end
  end
end
