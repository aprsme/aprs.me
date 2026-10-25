defmodule AprsmeWeb.Plugs.RemoteIp do
  @moduledoc """
  Plug that resolves the real client IP from trusted proxy headers and sets
  `conn.remote_ip` so downstream rate limiting and logging key on the actual
  client address rather than a shared proxy peer.

  ## Trust model

  Forwarded headers are only respected when the **TCP peer IP** (the actual
  connecting IP, before any header rewriting) is within a configured list of
  proxy CIDRs. There are two kinds:

    * `:trusted_proxies` — hops we operate (the ingress-nginx pods). They only
      forward; they never originate a client address.
    * `:cdn_proxies` — the CDN edge (Cloudflare). Its address ranges are shared
      with every customer, including Workers and anything else that can make a
      request *from* a Cloudflare address while sending arbitrary headers.

  If the connecting peer is in neither list, the forwarded headers are ignored
  and the TCP peer IP is used as-is.

  ## Resolution

  The client address is resolved by walking the `X-Forwarded-For` chain from
  right to left (closest hop to furthest), skipping `:trusted_proxies`. The
  first remaining address decides the client:

    * a normal address is the client. This is spoof-resistant as long as every
      trusted hop appends the true peer, because a forged leftmost entry is
      shadowed by the real hop that follows it in the chain;
    * a `:cdn_proxies` address means the request came through the CDN, and
      everything left of it is whatever the CDN's own client chose to send. The
      client is then `CF-Connecting-IP`, which the CDN sets itself, and the walk
      stops. Without a usable header (WebSocket upgrades only carry `x-*`
      headers) the CDN hop is skipped and the walk continues, so the address
      next to the edge is used rather than the shared edge address.

  `CF-Connecting-IP` and `X-Real-IP` are used only as fallbacks when
  `X-Forwarded-For` is absent.

  Configure via Application environment or plug options:

      config :aprsme, AprsmeWeb.Plugs.RemoteIp,
        trusted_proxies: ["10.0.0.0/8", "172.16.0.0/12"],
        cdn_proxies: ["173.245.48.0/20"]

  Or inline in the endpoint pipeline:

      plug AprsmeWeb.Plugs.RemoteIp, trusted_proxies: ["10.0.0.0/8"], cdn_proxies: ["103.21.244.0/22"]

  When neither list is configured, **no peer is trusted** and all forwarded
  headers are ignored — the safest default.
  """
  @behaviour Plug

  import Plug.Conn

  require Logger

  @default_trusted_proxies []
  @default_cdn_proxies []

  @type proxies :: %{trusted_proxies: [term()], cdn_proxies: [term()]}

  @impl true
  def init(opts) do
    configured = configured_proxies()

    %{
      trusted_proxies: opt_cidrs(opts, :trusted_proxies, configured.trusted_proxies),
      cdn_proxies: opt_cidrs(opts, :cdn_proxies, configured.cdn_proxies)
    }
  end

  defp opt_cidrs(opts, key, default) do
    case Keyword.get(opts, key) do
      nil -> default
      cidrs -> parse_cidrs(cidrs)
    end
  end

  @doc """
  Returns whether `peer_ip` (an `:inet.ip_address()` tuple) is within the
  configured trusted or CDN proxy CIDRs. Reads the same Application config used by
  `init/1`'s default resolution — use this when deciding, outside the plug
  pipeline (channels, other plugs), whether forwarded headers from a given
  peer should be trusted.
  """
  @spec trusted_peer?(:inet.ip_address()) :: boolean()
  def trusted_peer?(peer_ip), do: peer_trusted?(peer_ip, configured_proxies())

  @doc """
  Resolve the client IP from a raw peer address and forwarded headers.

  `headers` is a list of `{name, value}` tuples with lowercased names, matching
  Phoenix's `:x_headers` socket connect_info (or `Plug.Conn.req_headers`). Uses
  the configured trusted proxies.
  """
  @spec resolve_client_ip(:inet.ip_address(), [{String.t(), String.t()}]) :: :inet.ip_address()
  def resolve_client_ip(peer_ip, headers) do
    resolve_client_ip(peer_ip, headers, configured_proxies())
  end

  @spec resolve_client_ip(:inet.ip_address(), [{String.t(), String.t()}], proxies()) ::
          :inet.ip_address()
  defp resolve_client_ip(peer_ip, headers, proxies) do
    if peer_trusted?(peer_ip, proxies) do
      resolve_from_headers(peer_ip, headers, proxies)
    else
      peer_ip
    end
  end

  @impl true
  def call(conn, proxies) do
    conn = %{conn | remote_ip: resolve_client_ip(conn.remote_ip, conn.req_headers, proxies)}

    user_agent =
      case get_req_header(conn, "user-agent") do
        [ua | _] -> ua
        [] -> "-"
      end

    Logger.metadata(
      remote_ip: conn.remote_ip |> :inet.ntoa() |> to_string(),
      user_agent: user_agent
    )

    conn
  end

  defp in_cidrs?(ip, cidrs) do
    Enum.any?(cidrs, fn cidr -> InetCidr.contains?(cidr, ip) end)
  end

  defp peer_trusted?(ip, %{trusted_proxies: trusted, cdn_proxies: cdn}) do
    in_cidrs?(ip, trusted) or in_cidrs?(ip, cdn)
  end

  defp configured_proxies do
    config = Application.get_env(:aprsme, __MODULE__, [])

    %{
      trusted_proxies: config |> Keyword.get(:trusted_proxies, @default_trusted_proxies) |> parse_cidrs(),
      cdn_proxies: config |> Keyword.get(:cdn_proxies, @default_cdn_proxies) |> parse_cidrs()
    }
  end

  defp parse_cidrs(trusted_proxies) do
    trusted_proxies
    |> Enum.map(&InetCidr.parse_cidr/1)
    |> Enum.filter(fn
      {:ok, _cidr} ->
        true

      {:error, reason} ->
        Logger.warning("Invalid CIDR in RemoteIp trusted_proxies: #{inspect(reason)}")
        false
    end)
    |> Enum.map(fn {:ok, cidr} -> cidr end)
  end

  defp resolve_from_headers(peer_ip, headers, proxies) do
    case header(headers, "x-forwarded-for") do
      nil -> fallback_ip(headers, peer_ip)
      value -> resolve_xff(value, headers, proxies) || fallback_ip(headers, peer_ip)
    end
  end

  # Walk the X-Forwarded-For chain right-to-left (closest hop first), skipping
  # our own proxies. The first other address is the client — unless it belongs
  # to the CDN, in which case the rest of the chain is client-controlled and
  # the CDN's own CF-Connecting-IP is authoritative.
  defp resolve_xff(value, headers, %{trusted_proxies: trusted, cdn_proxies: cdn}) do
    value
    |> String.split(",")
    |> Enum.reverse()
    |> Enum.find_value(&client_from_hop(&1, headers, trusted, cdn))
  end

  defp client_from_hop(entry, headers, trusted, cdn) do
    with {:ok, ip} <- parse_ip(entry),
         false <- in_cidrs?(ip, trusted) do
      if in_cidrs?(ip, cdn), do: cdn_client_ip(headers), else: ip
    else
      _ -> nil
    end
  end

  # nil (no usable CF-Connecting-IP) skips the CDN hop and keeps walking. The
  # WebSocket endpoints only receive `x-*` headers, never CF-Connecting-IP; for
  # them the chain still resolves to the client next to the edge, as it did when
  # the edge was just another trusted proxy, instead of every Cloudflare user
  # collapsing into the shared edge address.
  defp cdn_client_ip(headers) do
    with value when is_binary(value) <- header(headers, "cf-connecting-ip"),
         {:ok, ip} <- parse_ip(value) do
      ip
    else
      _ -> nil
    end
  end

  defp fallback_ip(headers, peer_ip) do
    case Enum.find_value(~w(cf-connecting-ip x-real-ip), &header(headers, &1)) do
      nil -> peer_ip
      value -> parse_ip_or(value, peer_ip)
    end
  end

  defp parse_ip_or(value, default) do
    case parse_ip(value) do
      {:ok, ip} -> ip
      :error -> default
    end
  end

  defp header(headers, name) do
    case List.keyfind(headers, name, 0) do
      {^name, value} -> value
      nil -> nil
    end
  end

  defp parse_ip(ip_str) do
    case ip_str |> String.trim() |> String.to_charlist() |> :inet.parse_address() do
      {:ok, ip} -> {:ok, ip}
      {:error, _} -> :error
    end
  end
end
