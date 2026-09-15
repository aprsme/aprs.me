defmodule Aprsme.DeploymentNotifier do
  @moduledoc """
  Notifies connected clients about deployment changes.

  The release entrypoint exports the image build time as `DEPLOYED_AT`. This
  server broadcasts that timestamp on the `"deployment_events"` topic shortly after boot.
  """

  use GenServer

  require Logger

  def start_link(opts \\ []) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @impl true
  def init(_opts) do
    _ =
      if System.get_env("DEPLOYED_AT"),
        do: Process.send_after(self(), :notify_deployment, 10_000)

    {:ok, %{}}
  end

  @impl true
  def handle_info(:notify_deployment, state) do
    deployed_at = Aprsme.Release.deployed_at()
    :ok = notify_deployment(deployed_at)
    Logger.info("Deployment notification sent for timestamp: #{deployed_at}")
    {:noreply, state}
  end

  # Fans the deployment timestamp out to every subscribed LiveView; map_live
  # picks it up in handle_info({:new_deployment, _}, socket).
  defp notify_deployment(deployed_at) do
    Phoenix.PubSub.broadcast(
      Aprsme.PubSub,
      "deployment_events",
      {:new_deployment, %{deployed_at: deployed_at}}
    )
  end
end
