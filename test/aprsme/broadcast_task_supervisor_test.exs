defmodule Aprsme.BroadcastTaskSupervisorTest do
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog

  alias Aprsme.BroadcastTaskSupervisor

  describe "async_execute/1" do
    test "executes arbitrary functions asynchronously" do
      test_pid = self()

      BroadcastTaskSupervisor.async_execute(fn ->
        send(test_pid, :function_executed)
      end)

      assert_receive :function_executed, 1000
    end

    test "handles errors in async functions gracefully" do
      # Capture logs to suppress the expected error output
      capture_log(fn ->
        # This should not crash the supervisor
        {:ok, _pid} =
          BroadcastTaskSupervisor.async_execute(fn ->
            raise "Test error"
          end)

        # Give it time to fail - reduced from 50ms to 10ms
        Process.sleep(10)
      end)

      # Supervisor should still be running and admitting work
      assert {:ok, _pid} = BroadcastTaskSupervisor.async_execute(fn -> :ok end)
    end

    test "sheds once the advertised concurrency ceiling is reached" do
      test_pid = self()
      original_pool_size = :persistent_term.get({BroadcastTaskSupervisor, :pool_size}, 0)
      :persistent_term.put({BroadcastTaskSupervisor, :pool_size}, 2)

      blocker = fn ->
        fn ->
          send(test_pid, {:started, self()})

          receive do
            :release -> :ok
          after
            5_000 -> :ok
          end
        end
      end

      try do
        assert {:ok, _} = BroadcastTaskSupervisor.async_execute(blocker.())
        assert {:ok, _} = BroadcastTaskSupervisor.async_execute(blocker.())

        assert_receive {:started, first}, 1_000
        assert_receive {:started, second}, 1_000

        # Ceiling reached: further work is shed rather than queued or blocked.
        assert :dropped = BroadcastTaskSupervisor.async_execute(fn -> send(test_pid, :leaked) end)
        refute_receive :leaked, 100

        # Freeing a slot restores admission.
        send(first, :release)
        send(second, :release)

        wait_until_in_flight_below(2)

        assert {:ok, _} = BroadcastTaskSupervisor.async_execute(fn -> send(test_pid, :admitted) end)
        assert_receive :admitted, 1_000
      after
        :persistent_term.put({BroadcastTaskSupervisor, :pool_size}, original_pool_size)
      end
    end

    test "releases its slot when the function raises" do
      capture_log(fn ->
        before = in_flight()

        {:ok, _pid} = BroadcastTaskSupervisor.async_execute(fn -> raise "Test error" end)

        wait_until_in_flight_below(before + 1)

        assert in_flight() <= before
      end)
    end
  end

  # The pool's in-flight counter is an :atomics ref published to
  # :persistent_term by the supervisor's init/1.
  defp in_flight do
    :atomics.get(:persistent_term.get({BroadcastTaskSupervisor, :in_flight}), 1)
  end

  # Poll until fewer than `target` async_execute slots are held. Slot release
  # happens in the task's `after` block, so it is observable but not immediate.
  defp wait_until_in_flight_below(target, attempts \\ 100) do
    cond do
      in_flight() < target ->
        :ok

      attempts == 0 ->
        flunk("async_execute slots were never released")

      true ->
        Process.sleep(10)
        wait_until_in_flight_below(target, attempts - 1)
    end
  end
end
