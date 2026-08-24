defmodule AprsmeWeb.Plugs.RemoteIp do
  @moduledoc """
  Plug that resolves the real client IP from trusted proxy headers and sets
  `conn.remote_ip` so downstream rate limiting and logging key on the actual
  client address rather than a shared proxy peer.

  ## Trust model

  Forwarded headers are only respected when the **TCP peer IP** (the actual
  connecting IP, before any header rewriting) is within a configured list of
  trusted proxy CIDRs — typically the immediate ingress proxy (ingress-nginx
  pods) and the edge proxy (Cloudflare). If the connecting peer is untrusted,
  the forwarded headers are ignored and the TCP peer IP is used as-is.

  ## Resolution

  The client address is resolved by walking the `X-Forwarded-For` chain from
  right to left (closest hop to furthest), skipping trusted proxies; the first
  untrusted address is the client. This is spoof-resistant as long as every
  trusted hop appends the true peer, because a forged leftmost entry is shadowed
  by the real, untrusted hop that follows it in the chain. `CF-Connecting-IP`
  and `X-Real-IP` are used only as fallbacks when `X-Forwarded-For` is absent.

  Configure via Application environment or plug options:

      config :aprsme, AprsmeWeb.Plugs.RemoteIp,
        trusted_proxies: ["10.0.0.0/8", "172.16.0.0/12"]

  Or inline in the endpoint pipeline:

      plug AprsmeWeb.Plugs.RemoteIp, trusted_proxies: ["103.21.244.0/22"]

  When no trusted proxies are configured, **no peer is trusted** and all
  forwarded headers are ignored — the safest default.
  """
  @behaviour Plug

  import Plug.Conn

  require Logger

  @default_trusted_proxies []

  @impl true
  def init(opts) do
    cidrs =
      case Keyword.get(opts, :trusted_proxies) do
        nil -> configured_cidrs()
        trusted_proxies -> parse_cidrs(trusted_proxies)
      end

    %{trusted_proxies: cidrs}
  end

  @doc """
  Returns whether `peer_ip` (an `:inet.ip_address()` tuple) is within the
  configured trusted proxy CIDRs. Reads the same Application config used by
  `init/1`'s default resolution — use this when deciding, outside the plug
  pipeline (channels, other plugs), whether forwarded headers from a given
  peer should be trusted.
  """
  @spec trusted_peer?(:inet.ip_address()) :: boolean()
  def trusted_peer?(peer_ip), do: trusted_peer?(peer_ip, configured_cidrs())

  @doc """
  Resolve the client IP from a raw peer address and forwarded headers.

  `headers` is a list of `{name, value}` tuples with lowercased names, matching
  Phoenix's `:x_headers` socket connect_info (or `Plug.Conn.req_headers`). Uses
  the configured trusted proxies; see `resolve_client_ip/3` to pass an explicit
  list.
  """
  @spec resolve_client_ip(:inet.ip_address(), [{String.t(), String.t()}]) :: :inet.ip_address()
  def resolve_client_ip(peer_ip, headers) do
    resolve_client_ip(peer_ip, headers, configured_cidrs())
  end

  @spec resolve_client_ip(:inet.ip_address(), [{String.t(), String.t()}], [term()]) ::
          :inet.ip_address()
  def resolve_client_ip(peer_ip, headers, cidrs) do
    if trusted_peer?(peer_ip, cidrs) do
      resolve_from_headers(peer_ip, headers, cidrs)
    else
      peer_ip
    end
  end

  @impl true
  def call(conn, %{trusted_proxies: cidrs}) do
    conn = %{conn | remote_ip: resolve_client_ip(conn.remote_ip, conn.req_headers, cidrs)}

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

  defp trusted_peer?(peer_ip, cidrs) do
    Enum.any?(cidrs, fn cidr -> InetCidr.contains?(cidr, peer_ip) end)
  end

  defp configured_cidrs do
    :aprsme
    |> Application.get_env(__MODULE__, [])
    |> Keyword.get(:trusted_proxies, @default_trusted_proxies)
    |> parse_cidrs()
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

  defp resolve_from_headers(peer_ip, headers, cidrs) do
    case header(headers, "x-forwarded-for") do
      nil -> fallback_ip(headers, peer_ip)
      value -> resolve_xff(value, cidrs) || fallback_ip(headers, peer_ip)
    end
  end

  # Walk the X-Forwarded-For chain right-to-left (closest hop first), skipping
  # trusted proxies; the first untrusted address is the client.
  defp resolve_xff(value, cidrs) do
    value
    |> String.split(",")
    |> Enum.reverse()
    |> Enum.find_value(&untrusted_client_ip(&1, cidrs))
  end

  defp untrusted_client_ip(entry, cidrs) do
    with {:ok, ip} <- parse_ip(entry),
         false <- trusted_peer?(ip, cidrs) do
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
