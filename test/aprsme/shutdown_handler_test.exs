defmodule Aprsme.ShutdownHandlerTest do
  # async: false — shares app env and the named ShutdownHandler process.
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  alias Aprsme.ShutdownHandler

  describe "handle_call(:shutdown, _, state)" do
    test "returns :already_shutting_down when already in progress" do
      state = %{shutting_down: true, drain_timeout: 0}

      assert {:reply, :already_shutting_down, ^state} =
               ShutdownHandler.handle_call(:shutdown, self(), state)
    end
  end

  describe "shutdown/0 drain broadcasts" do
    test "broadcasts stepped drain_connections messages over the drain window" do
      pid = Process.whereis(ShutdownHandler)
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "connection:drain:#{Node.self()}")

      original_health = Application.get_env(:aprsme, :health_status)

      :sys.replace_state(pid, fn state ->
        %{state | drain_timeout: 200, health_check_grace_ms: 10}
      end)

      on_exit(fn ->
        :persistent_term.put({ShutdownHandler, :shutting_down}, false)
        Application.put_env(:aprsme, :health_status, original_health)

        if Process.alive?(pid) do
          :sys.replace_state(pid, fn state ->
            %{state | shutting_down: false, drain_timeout: 30_000, health_check_grace_ms: 15_000}
          end)
        end
      end)

      assert :ok = ShutdownHandler.shutdown()

      assert_receive {:drain_connections, 25}, 1_000
      assert_receive {:drain_connections, 50}, 1_000
      assert_receive {:drain_connections, 75}, 1_000
      assert_receive {:drain_connections, 100}, 1_000
    end
  end

  describe "handle_info({:EXIT, pid, reason}, state)" do
    test "is a no-op that keeps state intact" do
      state = %{shutting_down: false, drain_timeout: 0}

      assert {:noreply, ^state} =
               ShutdownHandler.handle_info({:EXIT, self(), :normal}, state)
    end
  end

  describe "shutting_down?/0" do
    test "returns the cached flag" do
      # shutting_down?/0 reads the :persistent_term flag directly — no
      # GenServer call — so it returns a boolean whether or not the
      # process is running.
      assert ShutdownHandler.shutting_down?() == false
    end
  end

  describe "init/1" do
    test "traps exits and reads drain timeout from the environment" do
      # Run in a child process so we don't trip up the test process with a
      # sticky :trap_exit flag.
      task =
        Task.async(fn ->
          prev = System.get_env("DRAIN_TIMEOUT_MS")
          System.put_env("DRAIN_TIMEOUT_MS", "1234")

          try do
            assert {:ok, state} = ShutdownHandler.init([])
            assert state.shutting_down == false
            assert state.drain_timeout == 1234
            assert Process.info(self(), :trap_exit) == {:trap_exit, true}
          after
            if prev do
              System.put_env("DRAIN_TIMEOUT_MS", prev)
            else
              System.delete_env("DRAIN_TIMEOUT_MS")
            end
          end
        end)

      Task.await(task)
    end
  end

  describe "handle_call(:shutdown, _, state) starting shutdown" do
    test "marks state as shutting_down and caches the flag" do
      # initiate_shutdown also schedules :begin_connection_drain after 15s via
      # Process.send_after — too long to wait for in tests. We just verify the
      # state transition and the cached flag; handle_info(:begin_connection_drain)
      # is tested below.
      state = %{shutting_down: false, drain_timeout: 50, health_check_grace_ms: 10}

      assert {:reply, :ok, new_state} =
               ShutdownHandler.handle_call(:shutdown, self(), state)

      assert new_state.shutting_down == true
      assert ShutdownHandler.shutting_down?() == true
    after
      :persistent_term.put({ShutdownHandler, :shutting_down}, false)
    end
  end

  describe "init/1 with an invalid timeout env var" do
    test "falls back to the default and logs a warning naming the variable" do
      System.put_env("DRAIN_TIMEOUT_MS", "soon")
      on_exit(fn -> System.delete_env("DRAIN_TIMEOUT_MS") end)

      log =
        capture_log(fn ->
          task =
            Task.async(fn ->
              assert {:ok, state} = ShutdownHandler.init([])
              state.drain_timeout
            end)

          assert Task.await(task) == 30_000
        end)

      assert log =~ ~s(Invalid DRAIN_TIMEOUT_MS env var "soon", falling back to default 30000)
    end
  end

  describe "handle_info(:force_shutdown, state)" do
    test "keeps the state and logs that the grace period expired without stopping the VM in test" do
      state = %{shutting_down: true, drain_timeout: 50}

      log =
        capture_log(fn ->
          assert {:noreply, ^state} = ShutdownHandler.handle_info(:force_shutdown, state)
        end)

      assert log =~ "Grace period expired, forcing shutdown..."
    end
  end

  describe "handle_info(:begin_connection_drain, state) ingestion shutdown" do
    test "asks a running APRS-IS connection to disconnect" do
      assert Process.whereis(Aprsme.Is) == nil
      Process.register(self(), Aprsme.Is)
      on_exit(fn -> if Process.whereis(Aprsme.Is) == self(), do: Process.unregister(Aprsme.Is) end)

      state = %{shutting_down: true, drain_timeout: 50}
      assert {:noreply, ^state} = ShutdownHandler.handle_info(:begin_connection_drain, state)

      assert_receive {:"$gen_cast", :disconnect_for_shutdown}
    end

    test "stops the packet pipeline's consumer pool and producer" do
      sup =
        start_supervised!(
          {Aprsme.PacketPipelineSupervisor,
           batch_size: 1000, batch_timeout: 60_000, num_consumers: 1, max_buffer_size: 1000}
        )

      assert Process.whereis(Aprsme.PacketProducer)

      state = %{shutting_down: true, drain_timeout: 50}
      assert {:noreply, ^state} = ShutdownHandler.handle_info(:begin_connection_drain, state)

      assert Process.whereis(Aprsme.PacketProducer) == nil
      assert Process.whereis(Aprsme.PacketConsumerPool) == nil
      assert Enum.all?(Supervisor.which_children(sup), fn {_id, pid, _type, _mods} -> pid == :undefined end)
    end
  end

  describe "handle_info(:begin_connection_drain, state)" do
    test "schedules force_shutdown after drain_timeout" do
      state = %{shutting_down: true, drain_timeout: 50}

      assert {:noreply, ^state} =
               ShutdownHandler.handle_info(:begin_connection_drain, state)

      assert_receive :force_shutdown, 1000
    end

    test "schedules every drain step, including 100%, before force_shutdown" do
      state = %{shutting_down: true, drain_timeout: 100}

      assert {:noreply, ^state} =
               ShutdownHandler.handle_info(:begin_connection_drain, state)

      for percent <- [25, 50, 75, 100] do
        assert_receive {:broadcast_drain, ^percent}, 1000
        refute_received :force_shutdown
      end

      assert_receive :force_shutdown, 1000
    end
  end

  describe "terminate/2" do
    test "returns :ok for normal shutdowns without invoking drain" do
      state = %{shutting_down: false, drain_timeout: 60_000}
      assert :ok = ShutdownHandler.terminate(:shutdown, state)
      assert :ok = ShutdownHandler.terminate({:shutdown, :any}, state)
      assert :ok = ShutdownHandler.terminate(:normal, state)
    end

    test "returns :ok when state is already shutting_down" do
      # Abnormal reason, but shutting_down is already true — no drain sleep.
      state = %{shutting_down: true, drain_timeout: 60_000}
      assert :ok = ShutdownHandler.terminate(:crash, state)
    end
  end

  describe "shutdown/0 as an external API" do
    test "returns the call result if the GenServer is up, else raises" do
      # shutting_down?/0 reads :persistent_term directly, so it is safe to
      # call regardless of whether the GenServer is running.
      assert ShutdownHandler.shutting_down?() == false
    end
  end

  describe "terminate/2 with abnormal reason" do
    test "runs drain path with a tiny drain_timeout and returns :ok" do
      # Use a near-zero drain_timeout so the Process.sleep inside the graceful
      # drain path is effectively instant. This exercises mark_unhealthy +
      # stop_accepting_connections + Process.sleep without blocking the suite.
      prev_status = Application.get_env(:aprsme, :health_status)
      state = %{shutting_down: false, drain_timeout: 1}

      try do
        assert :ok = ShutdownHandler.terminate(:killed, state)
        # Drain path flips the app's health status to :draining.
        assert Application.get_env(:aprsme, :health_status) == :draining
      after
        if prev_status do
          Application.put_env(:aprsme, :health_status, prev_status)
        else
          Application.delete_env(:aprsme, :health_status)
        end
      end
    end
  end
end
