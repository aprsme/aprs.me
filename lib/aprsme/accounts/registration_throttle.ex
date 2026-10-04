defmodule Aprsme.Accounts.RegistrationThrottle do
  @moduledoc """
  Rate limits account registrations per source.

  Registration sends a confirmation email to an arbitrary address, and the
  form travels over the WebSocket LiveView path where the router's HTTP rate
  limiters never see the submit. Left unbounded, one client can register
  accounts in a loop and turn the site into a confirmation-mail relay.

  The bucket is a fixed window in the ETS-backed `Aprsme.RateLimiter`, keyed
  on a truncated digest of the client IP so raw addresses never land in ETS,
  logs or telemetry. A denied source MUST be rendered by callers exactly
  like an accepted registration.
  """

  alias Aprsme.RateLimiter

  require Logger

  @window to_timeout(hour: 1)
  # Denial is the cheap path (no DB, no mail), so one looping client must
  # not be able to write unbounded WARN volume — the log is capped at one
  # line per bucket per window.
  @notify_limit 1

  @type client_ip :: :inet.ip_address() | String.t() | nil

  @doc """
  Consumes one unit of the source's registration budget.

  Returns `:ok` or `:throttled`. A throttled result must be rendered exactly
  like an accepted registration.
  """
  @spec check(client_ip()) :: :ok | :throttled
  def check(client_ip) do
    key = ip_key(normalize_ip(client_ip))

    case RateLimiter.hit(key, @window, ip_limit()) do
      {:allow, _count} ->
        :ok

      {:deny, _retry_after_ms} ->
        log_denial(key)
        :throttled
    end
  end

  # Configurable rather than a module attribute: shared egress (CGNAT, office
  # NAT) puts many real people behind one bucket, and a raise must not wait
  # for a release.
  defp ip_limit do
    Application.get_env(:aprsme, :registration_ip_limit, 20)
  end

  # The refusal is deliberately rendered like a success, so this log is the
  # only signal a throttle is eating real registrations (a trusted-proxy
  # regression collapsing all clients onto one ingress IP looks exactly like
  # a quiet hour otherwise). Gated to one line per window per bucket, like
  # LoginThrottle's account notify gate — the loop keeps hammering, the log
  # does not — and it carries the digest key only, never the raw address.
  defp log_denial(key) do
    if match?({:allow, _}, RateLimiter.hit("register:notify:#{key}", @window, @notify_limit)) do
      Logger.warning("registration throttled bucket=#{key}")
    end
  end

  defp ip_key(ip), do: "register:ip:#{ip_hash(ip)}"

  # Truncated digest: enough to separate sources without storing the address.
  defp ip_hash(ip) do
    :sha256
    |> :crypto.hash(ip)
    |> Base.url_encode64(padding: false)
    |> binary_part(0, 16)
  end

  # Rate-limit keys use the /64-masked bucket form so an IPv6 client cannot
  # rotate through fresh addresses to dodge the per-IP limit.
  defp normalize_ip(ip), do: RateLimiter.bucket_ip(ip)
end
