defmodule Aprsme.CircuitBreaker do
  @moduledoc """
  Circuit breaker implementation for external service calls to prevent cascading failures
  """
  use GenServer

  alias Aprsme.LogSanitizer

  require Logger

  @type state :: :closed | :open | :half_open

  @default_failure_threshold 5
  @default_timeout 5000
  @default_recovery_timeout 30_000

  defstruct state: :closed,
            failure_count: 0,
            failure_threshold: @default_failure_threshold,
            timeout: @default_timeout,
            last_failure_time: nil,
            recovery_timeout: @default_recovery_timeout,
            half_open_probe: nil

  @type service_state :: %__MODULE__{
          state: state(),
          failure_count: non_neg_integer(),
          failure_threshold: pos_integer(),
          timeout: pos_integer(),
          last_failure_time: DateTime.t() | nil,
          recovery_timeout: pos_integer(),
          half_open_probe: pid() | nil
        }

  # Public API

  @doc """
  Start the circuit breaker GenServer
  """
  def start_link(opts \\ []) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @doc """
  Execute a function with circuit breaker protection
  """
  @spec call(atom(), function(), non_neg_integer()) :: {:ok, any()} | {:error, :circuit_open | :timeout | any()}
  def call(service_name, fun, timeout \\ @default_timeout) when is_function(fun, 0) do
    case get_state(service_name) do
      :open ->
        Logger.warning("Circuit breaker open for service",
          circuit_breaker:
            LogSanitizer.log_data(
              service: service_name,
              state: :open,
              action: :rejected
            )
        )

        {:error, :circuit_open}

      state when state in [:closed, :half_open] ->
        attempt_call(service_name, fun, timeout)
    end
  end

  # GenServer implementation

  @impl true
  def init(_opts) do
    {:ok, %{}}
  end

  @impl true
  def handle_call({:get_state, service_name}, {caller_pid, _}, services) do
    service_state = get_service_state(services, service_name)
    current_state = calculate_current_state(service_state)

    # Persist state transitions (e.g., :open -> :half_open) so that
    # concurrent callers see the same state and don't all independently
    # enter half_open.
    {reply, service_state} =
      case current_state do
        :half_open -> admit_half_open_probe(service_state, caller_pid)
        state -> {state, %{service_state | state: state}}
      end

    {:reply, reply, Map.put(services, service_name, service_state)}
  end

  @impl true
  def handle_call({:record_success, service_name}, {caller_pid, _}, services) do
    service_state = get_service_state(services, service_name)

    updated_state =
      case service_state.state do
        :half_open ->
          # Only the admitted probe's success closes the circuit; a stale
          # success from a pre-open call leaves the probe in flight.
          if service_state.half_open_probe == caller_pid do
            %{service_state | failure_count: 0, state: :closed, half_open_probe: nil}
          else
            service_state
          end

        :closed ->
          %{service_state | failure_count: 0}

        :open ->
          # A late success from a call admitted before the breaker opened
          # must not discard the open period.
          service_state
      end

    {:reply, :ok, Map.put(services, service_name, updated_state)}
  end

  @impl true
  def handle_call({:record_failure, service_name}, _from, services) do
    service_state = get_service_state(services, service_name)
    new_failure_count = service_state.failure_count + 1

    new_state =
      if service_state.state == :half_open or new_failure_count >= service_state.failure_threshold do
        :open
      else
        service_state.state
      end

    updated_state = %{
      service_state
      | failure_count: new_failure_count,
        state: new_state,
        last_failure_time: DateTime.utc_now(),
        half_open_probe: nil
    }

    if new_state == :open do
      Logger.warning("Circuit breaker opened due to failure threshold",
        circuit_breaker:
          LogSanitizer.log_data(
            service: service_name,
            failure_count: new_failure_count,
            threshold: service_state.failure_threshold,
            state: :open
          )
      )
    end

    new_services = Map.put(services, service_name, updated_state)
    {:reply, :ok, new_services}
  end

  # Private functions

  @spec get_state(atom()) :: state()
  defp get_state(service_name) do
    GenServer.call(__MODULE__, {:get_state, service_name})
  end

  defp attempt_call(service_name, fun, timeout) do
    task = Task.Supervisor.async_nolink(Aprsme.CircuitBreaker.TaskSupervisor, fn -> fun.() end)

    case Task.yield(task, timeout) || Task.shutdown(task, :brutal_kill) do
      {:ok, {:error, _}} = task_result ->
        # The task finished but reported a soft failure (HTTP error status,
        # transport error). Count it, otherwise a perpetually failing
        # upstream never opens the circuit.
        record_failure(service_name)
        task_result

      {:ok, result} ->
        record_success(service_name)
        {:ok, result}

      {:exit, reason} ->
        record_failure(service_name)

        Logger.error("Service call failed",
          circuit_breaker:
            LogSanitizer.log_data(
              service: service_name,
              error_kind: :exit,
              error: LogSanitizer.sanitize(reason)
            )
        )

        {:error, reason}

      nil ->
        record_failure(service_name)

        Logger.warning("Service call timed out",
          circuit_breaker:
            LogSanitizer.log_data(
              service: service_name,
              timeout_ms: timeout,
              action: :timeout_failure
            )
        )

        {:error, :timeout}
    end
  end

  defp record_success(service_name) do
    GenServer.call(__MODULE__, {:record_success, service_name})
  end

  defp record_failure(service_name) do
    GenServer.call(__MODULE__, {:record_failure, service_name})
  end

  defp get_service_state(services, service_name) do
    Map.get(services, service_name, default_service_state())
  end

  defp default_service_state do
    %__MODULE__{}
  end

  defp calculate_current_state(%{
         state: :open,
         last_failure_time: last_failure_time,
         recovery_timeout: recovery_timeout
       }) do
    if last_failure_time && DateTime.diff(DateTime.utc_now(), last_failure_time, :millisecond) >= recovery_timeout do
      :half_open
    else
      :open
    end
  end

  defp calculate_current_state(%{state: state}), do: state

  # Half-open admits a single probe: the first caller to observe :half_open is
  # admitted and recorded as the in-flight probe; everyone else is rejected
  # until that probe records a result. A dead probe pid (caller crashed before
  # recording) releases the slot so the breaker cannot wedge half-open.
  defp admit_half_open_probe(%{half_open_probe: probe_pid} = service_state, caller_pid) when is_pid(probe_pid) do
    if Process.alive?(probe_pid) do
      {:open, service_state}
    else
      {:half_open, %{service_state | state: :half_open, half_open_probe: caller_pid}}
    end
  end

  defp admit_half_open_probe(service_state, caller_pid) do
    {:half_open, %{service_state | state: :half_open, half_open_probe: caller_pid}}
  end
end
