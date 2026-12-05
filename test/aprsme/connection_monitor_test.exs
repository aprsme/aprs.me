defmodule Aprsme.ConnectionMonitorTest do
  # async: false — starts Aprsme.ConnectionMonitor under its module name and mutates the
  # global :cluster_enabled application env.
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  alias Aprsme.ConnectionMonitor

  describe "cluster disabled (default test config)" do
    test "init/1 returns :ignore when cluster disabled" do
      assert ConnectionMonitor.init([]) == :ignore
    end

    test "accepting_connections?/0 returns true when cluster disabled" do
      assert ConnectionMonitor.accepting_connections?() == true
    end

    test "get_stats/0 returns default stats when cluster disabled" do
      assert ConnectionMonitor.get_stats() == %{connections: 0, cpu: 0.0, memory: 0.0}
    end
  end

  describe "cluster enabled without a running monitor" do
    setup do
      Application.put_env(:aprsme, :cluster_enabled, true)

      on_exit(fn ->
        Application.put_env(:aprsme, :cluster_enabled, false)
      end)
    end

    test "get_stats/0 returns default stats instead of crashing" do
      assert ConnectionMonitor.get_stats() == %{connections: 0, cpu: 0.0, memory: 0.0}
    end

    test "accepting_connections?/0 returns true instead of crashing" do
      assert ConnectionMonitor.accepting_connections?() == true
    end

    test "init/1 schedules the first :check_load" do
      test_pid = self()
      :erlang.trace_pattern({Process, :send_after, 3}, true, [:local])
      on_exit(fn -> :erlang.trace_pattern({Process, :send_after, 3}, false, [:local]) end)

      initializer =
        spawn_link(fn ->
          receive do
            :go -> send(test_pid, {:initialized, ConnectionMonitor.init([])})
          end
        end)

      :erlang.trace(initializer, true, [:call])
      send(initializer, :go)

      assert_receive {:initialized, {:ok, %ConnectionMonitor{}}}
      assert_receive {:trace, ^initializer, :call, {Process, :send_after, [^initializer, :check_load, 30_000]}}
    end
  end

  describe "cluster disabled with a running monitor" do
    test "accepting_connections?/0 ignores the monitor's draining state" do
      Application.put_env(:aprsme, :cluster_enabled, true)
      {:ok, pid} = ConnectionMonitor.start_link([])
      :sys.replace_state(pid, fn state -> %{state | draining: true} end)
      Application.put_env(:aprsme, :cluster_enabled, false)

      on_exit(fn ->
        if Process.alive?(pid), do: GenServer.stop(pid)
        Application.put_env(:aprsme, :cluster_enabled, false)
      end)

      assert ConnectionMonitor.accepting_connections?() == true
    end
  end

  describe "cluster enabled" do
    setup do
      Application.put_env(:aprsme, :cluster_enabled, true)
      {:ok, pid} = ConnectionMonitor.start_link([])

      on_exit(fn ->
        if Process.alive?(pid) do
          try do
            GenServer.stop(pid)
          catch
            :exit, _ -> :ok
          end
        end

        Application.put_env(:aprsme, :cluster_enabled, false)
      end)

      %{pid: pid}
    end

    test "register_connection/0 increments connections" do
      ConnectionMonitor.register_connection()
      # Allow the cast to be processed
      stats = ConnectionMonitor.get_stats()
      assert stats.connections == 1
    end

    test "unregister_connection/0 decrements connections" do
      ConnectionMonitor.register_connection()
      ConnectionMonitor.register_connection()
      ConnectionMonitor.unregister_connection()
      stats = ConnectionMonitor.get_stats()
      assert stats.connections == 1
    end

    test "unregister_connection/0 does not go below 0" do
      ConnectionMonitor.unregister_connection()
      stats = ConnectionMonitor.get_stats()
      assert stats.connections == 0
    end

    test "accepting_connections?/0 returns true when not draining" do
      assert ConnectionMonitor.accepting_connections?() == true
    end

    test "accepting_connections?/0 returns false when draining", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | draining: true} end)
      assert ConnectionMonitor.accepting_connections?() == false
    end

    test "a single node never drains even at high CPU", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | local_connections: 10} end)

      GenServer.cast(pid, {:load_check_complete, %{Node.self() => %{connections: 10, cpu: 0.9}}})

      # get_stats/0 queues behind the cast, so draining reflects the analysis.
      assert ConnectionMonitor.get_stats().draining == false
    end

    test "the busy node drains when a lighter peer exists", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | local_connections: 10} end)

      node_stats = %{
        Node.self() => %{connections: 10, cpu: 0.1},
        :peer@host => %{connections: 0, cpu: 0.1}
      }

      GenServer.cast(pid, {:load_check_complete, node_stats})

      assert ConnectionMonitor.get_stats().draining == true
    end

    test "a busy node does not drain when every peer is saturated", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | local_connections: 10} end)

      node_stats = %{
        Node.self() => %{connections: 10, cpu: 0.9},
        :peer@host => %{connections: 2, cpu: 0.85}
      }

      GenServer.cast(pid, {:load_check_complete, node_stats})

      assert ConnectionMonitor.get_stats().draining == false
    end

    test "get_stats/0 reports memory as a fraction strictly between 0 and 1" do
      %{memory: memory} = ConnectionMonitor.get_stats()

      assert is_float(memory)
      assert memory > 0.0
      assert memory < 1.0
    end

    test "unregister_connection/0 demonitors the caller once its last registration is gone", %{pid: pid} do
      ConnectionMonitor.register_connection()
      ConnectionMonitor.register_connection()
      _ = ConnectionMonitor.get_stats()
      {:monitored_by, monitors} = Process.info(self(), :monitored_by)
      assert pid in monitors

      ConnectionMonitor.unregister_connection()
      _ = ConnectionMonitor.get_stats()
      {:monitored_by, monitors} = Process.info(self(), :monitored_by)
      assert pid in monitors

      ConnectionMonitor.unregister_connection()
      _ = ConnectionMonitor.get_stats()
      {:monitored_by, monitors} = Process.info(self(), :monitored_by)
      refute pid in monitors
    end

    test "registrations of one process are counted per call", %{pid: pid} do
      helper = spawn(fn -> Process.sleep(:infinity) end)
      on_exit(fn -> Process.exit(helper, :kill) end)

      for _ <- 1..3, do: GenServer.cast(pid, {:register_connection, helper})

      assert %{connections: 3} = ConnectionMonitor.get_stats()
      assert {_ref, 3} = :sys.get_state(pid).monitors[helper]
    end

    test "a monitored process going down drops all of its registrations", %{pid: pid} do
      helper = spawn(fn -> Process.sleep(:infinity) end)
      on_exit(fn -> Process.exit(helper, :kill) end)

      ConnectionMonitor.register_connection()
      for _ <- 1..3, do: GenServer.cast(pid, {:register_connection, helper})
      assert %{connections: 4} = ConnectionMonitor.get_stats()
      {ref, 3} = :sys.get_state(pid).monitors[helper]

      send(pid, {:DOWN, ref, :process, helper, :killed})

      state = :sys.get_state(pid)
      assert state.local_connections == 1
      refute Map.has_key?(state.monitors, helper)
    end

    test ":DOWN with a stale reference leaves the registration untouched", %{pid: pid} do
      helper = spawn(fn -> Process.sleep(:infinity) end)
      on_exit(fn -> Process.exit(helper, :kill) end)

      GenServer.cast(pid, {:register_connection, helper})
      assert %{connections: 1} = ConnectionMonitor.get_stats()

      send(pid, {:DOWN, make_ref(), :process, helper, :killed})

      state = :sys.get_state(pid)
      assert state.local_connections == 1
      assert Map.has_key?(state.monitors, helper)
    end

    test ":DOWN for an unregistered process is ignored", %{pid: pid} do
      send(pid, {:DOWN, make_ref(), :process, self(), :killed})
      _ = :sys.get_state(pid)

      assert ConnectionMonitor.get_stats().connections == 0
    end

    test "high CPU alone triggers draining when a peer can absorb", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | local_connections: 1} end)

      node_stats = %{
        Node.self() => %{connections: 1, cpu: 0.9},
        :peer@host => %{connections: 1, cpu: 0.1}
      }

      log =
        capture_log(fn ->
          GenServer.cast(pid, {:load_check_complete, node_stats})
          assert ConnectionMonitor.get_stats().draining == true
        end)

      assert log =~ "CPU usage high: 90.0%"
    end

    test "CPU exactly at the threshold does not trigger draining", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | local_connections: 1} end)

      node_stats = %{
        Node.self() => %{connections: 1, cpu: 0.7},
        :peer@host => %{connections: 1, cpu: 0.1}
      }

      GenServer.cast(pid, {:load_check_complete, node_stats})

      assert ConnectionMonitor.get_stats().draining == false
    end

    test "low CPU and balanced connections do not trigger draining", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | local_connections: 3} end)

      node_stats = %{
        Node.self() => %{connections: 3, cpu: 0.1},
        :peer@host => %{connections: 2, cpu: 0.1}
      }

      GenServer.cast(pid, {:load_check_complete, node_stats})

      assert ConnectionMonitor.get_stats().draining == false
    end

    test "connections exactly at twice the peer average do not trigger draining", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | local_connections: 4} end)

      node_stats = %{
        Node.self() => %{connections: 4, cpu: 0.1},
        :peer@host => %{connections: 2, cpu: 0.1}
      }

      GenServer.cast(pid, {:load_check_complete, node_stats})

      assert ConnectionMonitor.get_stats().draining == false
    end

    test "connections above twice the peer average trigger draining", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | local_connections: 5} end)

      node_stats = %{
        Node.self() => %{connections: 5, cpu: 0.1},
        :peer@host => %{connections: 2, cpu: 0.1}
      }

      log =
        capture_log(fn ->
          GenServer.cast(pid, {:load_check_complete, node_stats})
          assert ConnectionMonitor.get_stats().draining == true
        end)

      assert log =~ "has 5 connections, peer avg: 2.0"
    end

    test ":check_load handler keeps process alive", %{pid: pid} do
      send(pid, :check_load)
      # Give it time to process
      _ = ConnectionMonitor.get_stats()
      assert Process.alive?(pid)
    end

    test ":check_load measures CPU over the interval, crossing the threshold under saturation", %{pid: pid} do
      # Start the interval now so earlier idle time does not dilute it.
      send(pid, :check_load)
      _ = :sys.get_state(pid)

      spinners =
        for _ <- 1..System.schedulers_online() do
          spawn(fn -> spin() end)
        end

      Process.sleep(500)
      send(pid, :check_load)
      busy_cpu = :sys.get_state(pid).cpu_usage
      Enum.each(spinners, &Process.exit(&1, :kill))

      assert busy_cpu > 0.7
      # get_stats/0 reports the value measured at the last check.
      assert ConnectionMonitor.get_stats().cpu == busy_cpu

      # An idle interval right after the spike reads low: not a lifetime average.
      Process.sleep(200)
      send(pid, :check_load)
      assert :sys.get_state(pid).cpu_usage < 0.5
    end

    test "get_stats/0 returns cpu and memory fields", %{pid: _pid} do
      stats = ConnectionMonitor.get_stats()

      assert Map.has_key?(stats, :cpu)
      assert Map.has_key?(stats, :memory)
      assert is_number(stats.cpu)
      assert is_number(stats.memory)
    end

    test "draining triggers when connections exceed imbalance ratio", %{pid: pid} do
      # Simulate having many connections to trigger draining analysis
      for _ <- 1..20 do
        ConnectionMonitor.register_connection()
      end

      # Force a load check which will gather stats and analyze
      send(pid, :check_load)
      # No sleep: ConnectionMonitor.get_stats/0 and :sys.get_state/1 are both
      # GenServer calls, so they queue behind the :check_load message above.

      assert Process.alive?(pid)
      stats = ConnectionMonitor.get_stats()
      assert stats.connections == 20
    end

    test "register_connection/0 is a no-op when cluster disabled" do
      Application.put_env(:aprsme, :cluster_enabled, false)

      # Should not crash even though the GenServer is running
      assert ConnectionMonitor.register_connection() == nil

      Application.put_env(:aprsme, :cluster_enabled, true)
    end

    test "unregister_connection/0 is a no-op when cluster disabled" do
      Application.put_env(:aprsme, :cluster_enabled, false)

      assert ConnectionMonitor.unregister_connection() == nil

      Application.put_env(:aprsme, :cluster_enabled, true)
    end

    test "draining is set to true when state has high connections", %{pid: pid} do
      # Set up state with draining true and connections > 0 to trigger drain broadcast
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "connection:drain:#{Node.self()}")

      :sys.replace_state(pid, fn state ->
        %{state | draining: true, local_connections: 50}
      end)

      # Trigger check_load to run the full analysis pipeline
      send(pid, :check_load)
      # No sleep: ConnectionMonitor.get_stats/0 and :sys.get_state/1 are both
      # GenServer calls, so they queue behind the :check_load message above.

      assert Process.alive?(pid)
      assert %{connections: 50} = ConnectionMonitor.get_stats()
    end

    test "get_stats returns draining field", %{pid: pid} do
      :sys.replace_state(pid, fn state -> %{state | draining: true} end)
      stats = ConnectionMonitor.get_stats()
      assert stats.draining == true
    end

    test "gather_cluster_stats includes local node stats without deadlock", %{pid: pid} do
      ConnectionMonitor.register_connection()
      ConnectionMonitor.register_connection()

      # Trigger check_load which gathers cluster stats in a Task and casts the
      # result back via {:load_check_complete, node_stats}. The GenServer stays
      # responsive while the gather runs, so poll until the stats land.
      send(pid, :check_load)

      state =
        Enum.reduce_while(1..50, nil, fn _, _acc ->
          state = :sys.get_state(pid)

          if Map.has_key?(state.node_stats, Node.self()) do
            {:halt, state}
          else
            Process.sleep(20)
            {:cont, state}
          end
        end)

      # Local node stats must always be present
      assert Map.has_key?(state.node_stats, Node.self())
      assert state.node_stats[Node.self()].connections == 2
    end
  end

  defp spin, do: spin()
end
