defmodule AprsmeWeb.Plugs.RateLimiter do
  @moduledoc """
  Rate limiting plug to prevent DoS attacks
  """
  import Phoenix.Controller
  import Plug.Conn

  alias AprsmeWeb.Plugs.RemoteIp

  @type key_type :: :ip | :user_agent | (Plug.Conn.t() -> String.t()) | String.t()
  @type init_opts :: [
          scale: integer(),
          limit: integer(),
          key: key_type(),
          prefix: String.t(),
          error_message: String.t()
        ]

  @spec init(Keyword.t()) :: init_opts()
  def init(opts) do
    # Default options
    Keyword.merge(
      [
        # 1 minute
        scale: 60_000,
        # 100 requests per minute
        limit: 100,
        # Rate limit by IP address
        key: :ip,
        # Prefix for ETS key namespace
        prefix: "rate_limit",
        error_message: "Too many requests"
      ],
      opts
    )
  end

  @spec call(Plug.Conn.t(), init_opts()) :: Plug.Conn.t()
  def call(conn, opts) do
    key = get_key(conn, opts[:key])
    scale = opts[:scale]
    limit = opts[:limit]
    prefix = opts[:prefix]
    error_message = opts[:error_message]

    case Aprsme.RateLimiter.hit("#{prefix}:#{key}", scale, limit) do
      {:allow, _count} ->
        conn

      {:deny, retry_after} ->
        conn
        |> put_resp_header("retry-after", retry_after_seconds(retry_after))
        |> put_status(:too_many_requests)
        |> json(%{error: %{message: error_message, code: "rate_limited"}})
        |> halt()
    end
  end

  # Retry-After is whole seconds; the limiter reports milliseconds.
  defp retry_after_seconds(retry_after_ms) do
    retry_after_ms |> Kernel./(1000) |> Float.ceil() |> trunc() |> Integer.to_string()
  end

  # ---------------------------------------------------------------------------
  # Public helpers for use outside the plug pipeline (LiveViews, channels, etc.)
  # ---------------------------------------------------------------------------

  @doc """
  Returns the client IP address from a LiveView socket.

  Uses `get_connect_info/2` to extract `:peer_data` and `:x_headers` — ensure
  the endpoint socket declaration includes both in its `connect_info` list.
  The address is resolved via `RemoteIp.resolve_client_ip/2` so it matches the
  HTTP path and cannot key on a shared proxy peer. Falls back to `"unknown"`
  when peer_data is unavailable.
  """
  @spec extract_socket_ip(Phoenix.LiveView.Socket.t()) :: String.t()
  def extract_socket_ip(socket) do
    peer_data = Phoenix.LiveView.get_connect_info(socket, :peer_data)
    x_headers = Phoenix.LiveView.get_connect_info(socket, :x_headers) || []

    case peer_data do
      %{address: address} when not is_nil(address) ->
        # bucket_ip keeps this consistent with the plug key above: an IPv6
        # client otherwise gets a full-address bucket here (LiveView events,
        # mobile channel) and a /64 bucket on the HTTP side.
        address
        |> RemoteIp.resolve_client_ip(x_headers)
        |> Aprsme.RateLimiter.bucket_ip()

      _ ->
        # Fall back to socket assign set during mount (dead render path)
        Map.get(socket.assigns, :client_ip, "unknown")
    end
  end

  @doc """
  Minimal rate-limit check for use in LiveView event handlers and channels.

  Returns `{:allow, count}` or `{:deny, retry_after_ms}`.
  """
  @spec check_rate_limit(String.t(), integer(), integer()) ::
          {:allow, non_neg_integer()} | {:deny, non_neg_integer()}
  def check_rate_limit(key, scale, limit) do
    Aprsme.RateLimiter.hit(key, scale, limit)
  end

  # ---------------------------------------------------------------------------
  # Private key-extraction helpers
  # ---------------------------------------------------------------------------

  @spec get_key(Plug.Conn.t(), key_type()) :: String.t()
  defp get_key(conn, :ip) do
    # By the time this plug runs (mounted after AprsmeWeb.Plugs.RemoteIp in
    # the router pipeline), conn.remote_ip is already the trusted-proxy-aware
    # resolved client IP. Reading raw forwarded headers here would let an
    # untrusted client spoof its rate-limit bucket.
    Aprsme.RateLimiter.bucket_ip(conn.remote_ip)
  end

  defp get_key(conn, :user_agent) do
    case get_req_header(conn, "user-agent") do
      [ua | _] -> ua
      [] -> "unknown"
    end
  end

  defp get_key(conn, custom_key) when is_function(custom_key) do
    custom_key.(conn)
  end

  defp get_key(_conn, key) when is_binary(key) do
    key
  end
end
