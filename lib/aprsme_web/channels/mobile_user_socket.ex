defmodule AprsmeWeb.MobileUserSocket do
  @moduledoc """
  Socket for mobile applications (iOS/Android) to receive real-time APRS packets.

  Connections are anonymous but rate-limited per peer IP to prevent a single
  client from opening unbounded connections and exhausting server resources.
  """
  use Phoenix.Socket

  alias AprsmeWeb.Plugs.RemoteIp

  require Logger

  # Channels
  channel "mobile:packets", AprsmeWeb.MobileChannel

  # 30 new connections per IP per minute — well above normal reconnect churn
  # but tight enough to stop a script from floodting the socket layer.
  @connect_limit 30
  @connect_scale 60_000

  @impl true
  def connect(_params, socket, connect_info) do
    ip = peer_ip(connect_info)

    if test_env?() or allow_connect?(ip) do
      ua = connect_info[:user_agent] || "unknown"

      socket =
        socket
        |> assign(:peer_ip, ip)
        |> assign(:user_agent, ua)

      # Track connection for analytics (fire-and-forget)
      Aprsme.PlausibleAnalytics.track(
        %{user_agent: ua, remote_ip: ip, request_path: "/mobile/websocket"},
        "ws_connect"
      )

      Aprsme.ApiMetrics.track(%{}, "ws_connect")

      {:ok, socket}
    else
      Logger.warning("Mobile socket connect rate-limited for ip=#{ip}")
      :error
    end
  end

  defp allow_connect?(ip) do
    case Aprsme.RateLimiter.hit("mobile_socket_connect:#{ip}", @connect_scale, @connect_limit) do
      {:allow, _count} -> true
      {:deny, _retry_after} -> false
    end
  end

  defp test_env?, do: Application.get_env(:aprsme, :env) == :test

  @impl true
  def id(_socket), do: nil

  # Raw TCP peer is always computed first. Forwarded headers (x_headers) are
  # only trusted when the raw peer itself is a configured trusted proxy —
  # otherwise an arbitrary client could spoof its IP via CF-Connecting-IP /
  # X-Forwarded-For / X-Real-IP and dodge or frame other clients for the
  # per-IP connect rate limit above. Resolution is delegated to RemoteIp,
  # which walks the X-Forwarded-For chain right-to-left.
  defp peer_ip(%{peer_data: %{address: address}} = connect_info) when not is_nil(address) do
    address
    |> RemoteIp.resolve_client_ip(List.wrap(connect_info[:x_headers]))
    |> :inet.ntoa()
    |> to_string()
  end

  defp peer_ip(_), do: "unknown"
end
