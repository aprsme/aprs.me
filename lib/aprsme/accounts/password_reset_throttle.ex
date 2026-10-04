defmodule Aprsme.Accounts.PasswordResetThrottle do
  @moduledoc """
  Rate limits password-reset-instruction requests.

  The reset form is anonymous: it accepts an arbitrary email address and, for a
  registered account, mints a reset token and sends mail. Left unbounded, that
  is a mail-and-token spam vector against arbitrary addresses — and because
  LiveView events travel over `/live`, the router's HTTP rate limiters never
  see the submit.

  Buckets are fixed windows in the ETS-backed `Aprsme.RateLimiter`, consulted
  *before* any database lookup so they behave identically for registered and
  unregistered addresses. Email addresses are hashed into bucket keys so raw
  addresses never land in ETS, logs or telemetry.

    * `ip` — one source's reset budget across all addresses.
    * `email` — resets for one address across all sources.

  Either bucket exhausting its limit refuses the request; callers MUST render a
  refused request identically to an accepted one so address existence is never
  observable.
  """

  alias Aprsme.RateLimiter

  @window to_timeout(hour: 1)

  @ip_limit 5
  @email_limit 3

  @type client_ip :: :inet.ip_address() | String.t() | nil

  @doc """
  Consumes one unit of the source budget and, if that is granted, one unit of
  the address budget.

  Returns `:ok` or `:throttled`. A throttled result must be rendered exactly
  like an accepted request.

  The source bucket is checked first and short-circuits, so a client that has
  already spent its own budget cannot go on spending the shared per-address
  budget of an account it does not own.
  """
  @spec check(client_ip(), String.t()) :: :ok | :throttled
  def check(client_ip, email) do
    case RateLimiter.hit(ip_key(normalize_ip(client_ip)), @window, @ip_limit) do
      {:deny, _retry_after_ms} -> :throttled
      {:allow, _count} -> check_address(email_hash(email))
    end
  end

  defp check_address(hash) do
    case RateLimiter.hit(email_key(hash), @window, @email_limit) do
      {:allow, _count} -> :ok
      {:deny, _retry_after_ms} -> :throttled
    end
  end

  defp ip_key(ip), do: "pwreset:ip:#{ip}"
  defp email_key(hash), do: "pwreset:email:#{hash}"

  # Truncated digest: enough to separate addresses without storing the raw one.
  defp email_hash(email) do
    :sha256
    |> :crypto.hash(normalize_email(email))
    |> Base.url_encode64(padding: false)
    |> binary_part(0, 16)
  end

  # Normalized email, matching the form used for bucket keys.
  defp normalize_email(email) when is_binary(email), do: email |> String.trim() |> String.downcase()

  # Rate-limit keys use the /64-masked bucket form so an IPv6 client cannot
  # rotate through fresh addresses to dodge the per-IP limit.
  defp normalize_ip(ip), do: RateLimiter.bucket_ip(ip)
end
