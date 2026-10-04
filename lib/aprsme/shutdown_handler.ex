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
      drain_timeout: drain_timeout_from_env()
    }

    {:ok, state}
  end

  defp drain_timeout_from_env do
    case System.get_env("DRAIN_TIMEOUT_MS") do
      nil ->
        @default_drain_timeout_ms

      value ->
        case Integer.parse(value) do
          {timeout, ""} ->
            timeout

          _ ->
            Logger.warning(
              "Invalid DRAIN_TIMEOUT_MS env var #{inspect(value)}, falling back to default #{@default_drain_timeout_ms}"
            )

            @default_drain_timeout_ms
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

  # Mark unhealthy so load balancers stop sending traffic, then block for
  # drain_timeout to let existing connections finish. Process.send_after
  # is pointless inside terminate/2 — no messages are processed during
  # termination, so we sleep directly.
  defp maybe_graceful_drain(true, %{shutting_down: false} = state) do
    mark_unhealthy()
    stop_accepting_connections()
    Process.sleep(state.drain_timeout)
  end

  defp maybe_graceful_drain(_, _state), do: :ok

  def handle_info({:EXIT, _pid, reason}, state) do
    Logger.debug("Received EXIT signal: #{inspect(reason)}")
    {:noreply, state}
  end

  def handle_info(:begin_connection_drain, state) do
    Logger.info("Beginning connection drain phase...")

    # Stop accepting new connections
    stop_accepting_connections()

    # Don't notify users - let connections drain naturally
    # Only broadcast to internal systems if needed

    # Give connections time to drain
    Process.send_after(self(), :force_shutdown, state.drain_timeout)

    {:noreply, state}
  end

  def handle_info(:force_shutdown, state) do
    Logger.info("Grace period expired, forcing shutdown...")

    # Get connection stats before shutdown
    log_connection_stats()

    # Terminate remaining connections
    _ = terminate_remaining_connections()

    # Exit the application
    System.stop(0)

    {:noreply, state}
  end

  # Private functions

  defp initiate_shutdown(state) do
    # Mark as shutting down
    :persistent_term.put(@shutting_down_key, true)
    new_state = %{state | shutting_down: true}

    # First, mark the application as unhealthy for load balancer
    mark_unhealthy()

    # Give load balancer time to stop sending new requests
    Process.send_after(self(), :begin_connection_drain, @health_check_grace_ms)

    new_state
  end

  defp mark_unhealthy do
    # This will cause health checks to fail, prompting the load balancer
    # to stop sending new traffic to this instance
    Application.put_env(:aprsme, :health_status, :draining)
    Logger.info("Marked application as unhealthy for load balancer")
  end

  defp stop_accepting_connections do
    # Stop the endpoint from accepting new connections
    # Existing connections continue to be served
    if Application.get_env(:aprsme, AprsmeWeb.Endpoint)[:server] do
      # Find and suspend the acceptor processes
      AprsmeWeb.Endpoint
      |> Process.whereis()
      |> suspend_acceptors()
    else
      :ok
    end
  end

  defp suspend_acceptors(nil), do: :ok

  defp suspend_acceptors(_endpoint_pid) do
    # With Bandit (not Ranch), we need a different approach
    # We'll use the health check to stop new connections
    Logger.info("New connection acceptance disabled via health checks")
    :ok
  end

  defp log_connection_stats do
    # Log current connection statistics
    active_count = count_active_connections()

    Logger.info("Current active connections: #{active_count}")
  end

  # Estimate active connections via endpoint supervisor children
  defp count_active_connections do
    endpoint_pid = Process.whereis(AprsmeWeb.Endpoint)

    if endpoint_pid do
      Supervisor.count_children(endpoint_pid).active
    else
      0
    end
  rescue
    _ -> 0
  end

  defp terminate_remaining_connections do
    Logger.info("Terminating remaining connections...")

    # Don't broadcast to users - just terminate quietly
    # The load balancer should have already moved traffic to other pods

    # Give a brief moment for final cleanup
    Process.sleep(500)

    # Application.stop(:aprsme) was removed: it was a synchronous
    # application_controller call made from inside the tree being stopped,
    # which deadlocked this handler (its own supervisor waits on it while it
    # waits on the application stop) and prevented System.stop(0) from ever
    # running. System.stop/1 alone halts the VM after stopping every
    # application in order.
    :ok
  end
end
