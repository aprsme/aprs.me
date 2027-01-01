defmodule Aprsme.ShutdownHandler do
  @moduledoc """
  Handles graceful shutdown of the application, ensuring connections are properly drained
  before the process terminates.
  """

  use GenServer

  require Logger

  # 30 seconds
  @default_drain_timeout_ms 30_000
  # 15 seconds to mark unhealthy - gives load balancer more time to detect
  @health_check_grace_ms 15_000
  # Staged drop probabilities broadcast over the drain window
  @drain_steps [25, 50, 75, 100]

  @shutting_down_key {__MODULE__, :shutting_down}

  def start_link(opts) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  def init(_opts) do
    # Trap exit signals to handle shutdown gracefully
    Process.flag(:trap_exit, true)

    # Register for SIGTERM handling
    # Note: In Elixir/OTP, we handle this through the application shutdown
    # The VM will send terminate callbacks when receiving SIGTERM

    :persistent_term.put(@shutting_down_key, false)

    state = %{
      shutting_down: false,
      drain_timeout: timeout_from_env("DRAIN_TIMEOUT_MS", @default_drain_timeout_ms),
      health_check_grace_ms: timeout_from_env("HEALTH_CHECK_GRACE_MS", @health_check_grace_ms)
    }

    {:ok, state}
  end

  defp timeout_from_env(name, default) do
    case System.get_env(name) do
      nil ->
        default

      value ->
        case Integer.parse(value) do
          {timeout, ""} ->
            timeout

          _ ->
            Logger.warning("Invalid #{name} env var #{inspect(value)}, falling back to default #{default}")

            default
        end
    end
  end

  @doc """
  Initiates graceful shutdown process
  """
  def shutdown do
    GenServer.call(__MODULE__, :shutdown, :infinity)
  end

  @doc """
  Check if the application is shutting down
  """
  def shutting_down? do
    # Read from :persistent_term rather than calling this GenServer: health
    # checks consult the flag on every probe, and a synchronous call here
    # would serialise concurrent probes on this process. The term is written
    # once at boot and once more when shutdown begins.
    :persistent_term.get(@shutting_down_key, false)
  end

  # Server callbacks

  def handle_call(:shutdown, _from, %{shutting_down: true} = state) do
    {:reply, :already_shutting_down, state}
  end

  def handle_call(:shutdown, _from, state) do
    Logger.info("Initiating graceful shutdown...")
    {:reply, :ok, initiate_shutdown(state)}
  end

  # Handle terminate callback from OTP when SIGTERM is received.
  def terminate(reason, state) do
    Logger.info("ShutdownHandler terminating: #{inspect(reason)}")
    maybe_graceful_drain(graceful_shutdown_needed?(reason), state)
    :ok
  end

  # Normal exits don't need the drain-and-sleep dance.
  defp graceful_shutdown_needed?(:shutdown), do: false
  defp graceful_shutdown_needed?({:shutdown, _reason}), do: false
  defp graceful_shutdown_needed?(:normal), do: false
  defp graceful_shutdown_needed?(_abnormal), do: true

  # Mark unhealthy so load balancers stop sending traffic, then broadcast
  # the stepped drain inline. Process.send_after is pointless inside
  # terminate/2 (no messages are processed during termination), so the
  # same steps run here with sleeps.
  defp maybe_graceful_drain(true, %{shutting_down: false} = state) do
    mark_unhealthy()
    drain_and_wait(state.drain_timeout)
  end

  defp maybe_graceful_drain(_, _state), do: :ok

  defp drain_and_wait(drain_timeout) do
    interval = div(drain_timeout, length(@drain_steps))

    Enum.each(@drain_steps, fn percent ->
      _ = broadcast_drain(percent)
      Process.sleep(interval)
    end)
  end

  def handle_info({:EXIT, _pid, reason}, state) do
    Logger.debug("Received EXIT signal: #{inspect(reason)}")
    {:noreply, state}
  end

  def handle_info(:begin_connection_drain, state) do
    Logger.info("Beginning connection drain phase...")

    # Stop ingestion first: closing APRS-IS and stopping the pipeline lets
    # the producer queue and consumer batches flush to the database while
    # connections drain instead of dying with the VM.
    stop_ingestion()

    # Each LiveView treats the broadcast percent as a drop probability, so a
    # rising staircase moves viewers to the new pod over the whole drain
    # window instead of stampeding it in the same second. The window is cut
    # into one more slice than there are steps so the final 100% lands a full
    # interval before :force_shutdown, giving the last quarter of viewers time
    # to disconnect instead of being torn down with the supervision tree.
    interval = drain_interval(state.drain_timeout)

    @drain_steps
    |> Enum.with_index(1)
    |> Enum.each(fn {percent, step} ->
      Process.send_after(self(), {:broadcast_drain, percent}, interval * step)
    end)

    Process.send_after(self(), :force_shutdown, state.drain_timeout)

    {:noreply, state}
  end

  def handle_info({:broadcast_drain, percent}, state) do
    _ = broadcast_drain(percent)
    {:noreply, state}
  end

  def handle_info(:force_shutdown, state) do
    Logger.info("Grace period expired, forcing shutdown...")

    if !test_env?(), do: System.stop(0)

    {:noreply, state}
  end

  # Private functions

  # Stops packet ingestion so the drain window flushes what is in flight
  # instead of discarding it. The producer terminate writes its queue and
  # each consumer terminate flushes its pending batch; each logs what it
  # wrote and what it dropped.
  #
  # The pool goes first: stopping the producer first would cancel every
  # consumer subscription, the pool would restart consumers that cannot
  # subscribe to a missing producer, and the restart would escalate to the
  # pipeline supervisor, which recreates the producer mid-drain. The station
  # buffer goes last so it flushes what both of them recorded.
  defp stop_ingestion do
    if is_pid(Process.whereis(Aprsme.Is)) do
      Aprsme.Is.disconnect_for_shutdown()
    end

    stop_pipeline(Aprsme.PacketPipelineSupervisor)
  end

  @doc false
  # Exposed for tests: stops the consumer pool, the producer, then the station
  # buffer under the given pipeline supervisor.
  @spec stop_pipeline(Supervisor.supervisor()) :: :ok
  def stop_pipeline(supervisor) do
    terminate_child(supervisor, Aprsme.PacketConsumerPool)
    terminate_child(supervisor, Aprsme.PacketProducer)
    terminate_child(supervisor, Aprsme.PacketPipeline.StationBuffer)
    :ok
  end

  defp terminate_child(supervisor, child_id) do
    case GenServer.whereis(supervisor) do
      nil ->
        :ok

      pid ->
        case Supervisor.terminate_child(pid, child_id) do
          :ok -> Logger.info("Stopped #{inspect(child_id)} for shutdown drain")
          {:error, reason} -> Logger.debug("Could not stop #{inspect(child_id)}: #{inspect(reason)}")
        end
    end
  end

  defp drain_interval(drain_timeout), do: div(drain_timeout, length(@drain_steps) + 1)

  defp initiate_shutdown(state) do
    # Mark as shutting down
    :persistent_term.put(@shutting_down_key, true)
    new_state = %{state | shutting_down: true}

    # First, mark the application as unhealthy for load balancer
    mark_unhealthy()

    # Give load balancer time to stop sending new requests
    Process.send_after(self(), :begin_connection_drain, state.health_check_grace_ms)

    new_state
  end

  defp mark_unhealthy do
    # This will cause health checks to fail, prompting the load balancer
    # to stop sending new traffic to this instance
    Application.put_env(:aprsme, :health_status, :draining)
    Logger.info("Marked application as unhealthy for load balancer")
  end

  # Viewers subscribe to this topic and drop themselves when their random
  # draw lands under the broadcast percent (see ConnectionMonitor).
  defp broadcast_drain(percent) do
    Phoenix.PubSub.broadcast(
      Aprsme.PubSub,
      "connection:drain:#{Node.self()}",
      {:drain_connections, percent}
    )
  end

  defp test_env?, do: Application.get_env(:aprsme, :env) == :test
end
