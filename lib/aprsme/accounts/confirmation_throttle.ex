defmodule Aprsme.Accounts.ConfirmationThrottle do
  @moduledoc """
  Rate limits confirmation-instruction resends.

  The resend form is anonymous: it accepts an arbitrary email address and, for
  an unconfirmed account, mints a confirmation token and sends mail. Left
  unbounded, that is a mail-and-token spam vector against arbitrary addresses.

  Buckets are fixed windows in the ETS-backed `Aprsme.RateLimiter`, consulted
  *before* any database lookup so they behave identically for registered and
  unregistered addresses. Email addresses are hashed into bucket keys so raw
  addresses never land in ETS, logs or telemetry.

    * `ip` — one source's resend budget across all addresses.
    * `email` — resends for one address across all sources.

  Either bucket exhausting its limit refuses the resend; callers MUST render a
  refused resend identically to an accepted one so address existence is never
  observable.
  """

  alias Aprsme.RateLimiter

  @window to_timeout(hour: 1)

  @ip_limit 10
  @email_limit 3

  @type client_ip :: :inet.ip_address() | String.t() | nil

  @doc """
  Consumes one unit of the source budget and, if that is granted, one unit of
  the address budget.

  Returns `:ok` or `:throttled`. A throttled result must be rendered exactly
  like an accepted resend.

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

  @doc "Normalized email, matching the form used for bucket keys."
  @spec normalize_email(String.t()) :: String.t()
  def normalize_email(email) when is_binary(email), do: email |> String.trim() |> String.downcase()

  @doc "Resends allowed per source, per window."
  @spec ip_limit() :: unquote(@ip_limit)
  def ip_limit, do: @ip_limit

  @doc "Resends allowed per address, per window, across all sources."
  @spec email_limit() :: unquote(@email_limit)
  def email_limit, do: @email_limit

  defp ip_key(ip), do: "confirm:ip:#{ip}"
  defp email_key(hash), do: "confirm:email:#{hash}"

  # Truncated digest: enough to separate addresses without storing the raw one.
  defp email_hash(email) do
    :sha256
    |> :crypto.hash(normalize_email(email))
    |> Base.url_encode64(padding: false)
    |> binary_part(0, 16)
  end

  defp normalize_ip(ip) when is_tuple(ip), do: ip |> :inet.ntoa() |> to_string()
  defp normalize_ip(ip) when is_binary(ip), do: ip
  defp normalize_ip(nil), do: "unknown"
end
