defmodule Aprsme.CircuitBreakerTest do
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog

  alias Aprsme.CircuitBreaker

  # Use unique service names per test to avoid cross-test interference
  # since CircuitBreaker is already started by the application.

  describe "state transitions" do
    test "admits calls for an unknown service" do
      assert {:ok, :admitted} = probe(:cb_test_closed)
    end

    test "rejects calls after reaching the failure threshold" do
      trip(:cb_test_open)

      assert {:error, :circuit_open} = probe(:cb_test_open)
    end

    test "still admits calls while below the failure threshold" do
      fail(:cb_test_below, 4)

      assert {:ok, :admitted} = probe(:cb_test_below)
    end

    test "resets failure count on success" do
      fail(:cb_test_reset_count, 3)

      assert {:ok, :admitted} = probe(:cb_test_reset_count)

      state = service_state(:cb_test_reset_count)
      assert state.failure_count == 0
      assert state.state == :closed
    end
  end

  describe "half-open state persistence" do
    test "the open -> half_open transition is persisted so concurrent callers agree" do
      trip(:cb_test_persist_ho)
      assert service_state(:cb_test_persist_ho).state == :open

      expire_recovery_timeout(:cb_test_persist_ho)

      # Hold one call in flight. The breaker resolves and persists half_open
      # before the work runs, so the transition is observable mid-call.
      test_pid = self()

      caller =
        Task.async(fn ->
          CircuitBreaker.call(:cb_test_persist_ho, fn ->
            # The breaker runs `fun` in its own task, so hand back that pid.
            send(test_pid, {:in_flight, self()})

            receive do
              :release -> :recovered
            after
              5_000 -> :timeout
            end
          end)
        end)

      assert_receive {:in_flight, worker}, 1_000

      # Persisted, not recalculated: a concurrent caller sees the in-flight
      # half-open probe and is rejected rather than admitted as a second probe.
      assert service_state(:cb_test_persist_ho).state == :half_open
      assert {:error, :circuit_open} = probe(:cb_test_persist_ho)

      send(worker, :release)
      assert {:ok, :recovered} = Task.await(caller, 5_000)
    end
  end

  describe "call/3" do
    test "returns {:ok, result} on success" do
      assert {:ok, 42} = CircuitBreaker.call(:cb_test_call_ok, fn -> 42 end)
    end

    test "returns {:error, :circuit_open} when circuit is open" do
      trip(:cb_test_call_open)

      capture_log(fn ->
        assert {:error, :circuit_open} = CircuitBreaker.call(:cb_test_call_open, fn -> :ok end)
      end)
    end

    test "allows calls in half_open state and closes on success" do
      trip(:cb_test_ho_call)
      expire_recovery_timeout(:cb_test_ho_call)

      assert {:ok, :recovered} = CircuitBreaker.call(:cb_test_ho_call, fn -> :recovered end)

      assert service_state(:cb_test_ho_call).state == :closed
      assert service_state(:cb_test_ho_call).failure_count == 0
    end
  end

  # The GenServer keeps one service_state struct per service name. Reading it
  # with :sys.get_state/1 is the only way to observe the persisted state now
  # that the breaker exposes just call/3.
  defp service_state(service_name) do
    CircuitBreaker |> :sys.get_state() |> Map.get(service_name)
  end

  # Drives one call through the public API and reports whether the breaker
  # admitted it. Admission records a success, so use this as a terminal probe.
  defp probe(service_name) do
    {result, _log} = with_log(fn -> CircuitBreaker.call(service_name, fn -> :admitted end) end)
    result
  end

  defp fail(service_name, times) do
    capture_log(fn -> Enum.each(1..times, fn _ -> fail_once(service_name) end) end)

    :ok
  end

  defp fail_once(service_name) do
    CircuitBreaker.call(service_name, fn -> raise "fail" end)
  end

  # Default failure_threshold is 5.
  defp trip(service_name), do: fail(service_name, 5)

  defp expire_recovery_timeout(service_name) do
    :sys.replace_state(CircuitBreaker, fn services ->
      updated =
        services
        |> Map.fetch!(service_name)
        |> Map.put(:last_failure_time, DateTime.shift(DateTime.utc_now(), minute: -1))

      Map.put(services, service_name, updated)
    end)

    :ok
  end
end
