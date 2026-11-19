defmodule AprsmeWeb.MobileAnalytics do
  @moduledoc """
  Product analytics for the mobile websocket channel.

  Every client-initiated op (subscribe, search, bounds update) reports to
  both Plausible (product analytics) and ApiMetrics (internal counters).
  Extracted from `MobileChannel` so the channel file stays focused on the
  protocol; the peer IP / user agent come from socket assigns.
  """

  alias Aprsme.ApiMetrics
  alias Aprsme.PlausibleAnalytics

  @request_path "/mobile/websocket"

  @doc """
  Track `event_name` for the socket's peer. `assigns` may be a channel
  socket's assigns map (or any map carrying `:peer_ip`/`:user_agent`).
  """
  @spec track(map(), String.t()) :: :ok
  def track(assigns, event_name) when is_map(assigns) do
    ip = Map.get(assigns, :peer_ip, "unknown")
    ua = Map.get(assigns, :user_agent, "unknown")

    PlausibleAnalytics.track(
      %{user_agent: ua, remote_ip: ip, request_path: @request_path},
      event_name
    )

    ApiMetrics.track(%{}, event_name)
  end
end
