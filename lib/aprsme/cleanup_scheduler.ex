defmodule Aprsme.CleanupScheduler do
  @moduledoc """
  GenServer that schedules periodic packet cleanup tasks.

  This scheduler runs cleanup tasks directly every 6 hours by default
  without requiring external job queues.
  """

  use GenServer

  alias Aprsme.Accounts
  alias Aprsme.WeatherCache
  alias Aprsme.Workers.PacketCleanupWorker

  require Logger

  def start_link(opts) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @impl true
  def init(_opts) do
    config = Application.get_env(:aprsme, :cleanup_scheduler, [])
    enabled = Keyword.get(config, :enabled, true)
    # 6 hours
    interval = Keyword.get(config, :interval, 6 * 60 * 60 * 1000)
    # First cleanup runs shortly after boot so a pod replaced within one
    # interval still performs it; later runs keep the full interval.
    initial_delay = Keyword.get(config, :initial_delay, to_timeout(minute: 1))

    if enabled do
      Logger.info("Starting packet cleanup scheduler with #{interval}ms interval")
      schedule_next_cleanup(initial_delay)
      {:ok, %{interval: interval}}
    else
      Logger.info("Packet cleanup scheduler disabled")
      {:ok, %{interval: nil}}
    end
  end

  @impl true
  def handle_info(:schedule_cleanup, %{interval: interval} = state) when is_integer(interval) do
    Logger.info("Running bad-packet cleanup task")
    _ = PacketCleanupWorker.perform(%{})
    _ = WeatherCache.evict_expired()
    _ = purge_unconfirmed_users()

    schedule_next_cleanup(interval)
    {:noreply, state}
  end

  @impl true
  def handle_info(:schedule_cleanup, state) do
    # Scheduler is disabled
    {:noreply, state}
  end

  defp schedule_next_cleanup(interval) do
    Process.send_after(self(), :schedule_cleanup, interval)
  end

  defp purge_unconfirmed_users do
    Accounts.purge_unconfirmed_users()
  rescue
    error ->
      Logger.error("Unconfirmed-account purge failed: #{inspect(error)}")
      0
  end
end
