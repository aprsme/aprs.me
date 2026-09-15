defmodule AprsmeWeb.Plugs.IPGeolocation do
  @moduledoc """
  Plug that extracts geolocation from Cloudflare's CF-IPLatitude and CF-IPLongitude
  headers on initial page load. Results are stored in the session to avoid repeated parsing.
  """
  @behaviour Plug

  import Plug.Conn

  alias AprsmeWeb.Plugs.RemoteIp

  require Logger

  @impl true
  def init(opts), do: opts

  @impl true
  def call(%{method: "GET"} = conn, _opts) do
    conn
    |> get_session(:ip_geolocation)
    |> handle_geolocation(conn)
  end

  def call(conn, _opts), do: conn

  defp handle_geolocation(nil, conn), do: extract_cf_headers(conn)
  defp handle_geolocation(_cached, conn), do: conn

  defp extract_cf_headers(conn) do
    if trusted_peer?(conn) do
      lat_header = get_req_header(conn, "cf-iplatitude")
      lng_header = get_req_header(conn, "cf-iplongitude")

      Logger.debug(
        "Cloudflare geolocation headers: cf-iplatitude=#{inspect(lat_header)}, cf-iplongitude=#{inspect(lng_header)}"
      )

      with [lat_str] <- lat_header,
           [lng_str] <- lng_header,
           {lat, ""} <- Float.parse(lat_str),
           {lng, ""} <- Float.parse(lng_str),
           true <- lat >= -90 and lat <= 90 and lng >= -180 and lng <= 180 do
        Logger.debug("IP geolocation resolved: lat=#{lat}, lng=#{lng}")
        put_session(conn, :ip_geolocation, %{"lat" => lat, "lng" => lng})
      else
        _ ->
          Logger.debug("No valid Cloudflare geolocation headers found")
          conn
      end
    else
      Logger.debug("Ignoring Cloudflare geolocation headers from untrusted peer")
      conn
    end
  end

  # Cloudflare geo headers are only trustworthy when they were set by
  # Cloudflare itself, i.e. when the raw TCP peer connecting to this server
  # is a trusted proxy. `conn.remote_ip` may already have been rewritten by
  # the earlier RemoteIp plug, so the raw transport peer must be checked here.
  defp trusted_peer?(conn) do
    case Plug.Conn.get_peer_data(conn) do
      %{address: address} when not is_nil(address) -> RemoteIp.trusted_peer?(address)
      _ -> false
    end
  end
end
