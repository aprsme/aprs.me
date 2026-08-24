defmodule Aprsme.Accounts.SettingsThrottle do
  @moduledoc """
  One shared attempt budget for every password-verifying settings operation.

  Changing an email, callsign or password all require the current password, and
  each verification is a deliberately expensive Bcrypt hash. Without a shared
  budget an authenticated client can spread attempts across the three
  operations and multiply the work it forces the server to do.

  The bucket is a fixed window in the ETS-backed `Aprsme.RateLimiter`, keyed on
  `(sanitized client IP, user id)`:

    * Keying on the user id means one client cannot spend another account's
      budget.
    * Keying on the client IP means one client cannot deny the account owner
      from elsewhere.
    * A single bucket shared by all three operations means the budget is a
      bound on total bcrypt work, not on work per endpoint.

  `consume/2` is the authoritative gate and lives in the domain layer, so any
  caller — not just the settings LiveView — is bound by it. Because it is a
  single atomic ETS counter update, it also bounds *concurrent* verifications:
  at most `@limit` can ever start in a window however many arrive at once.
  `check/2` is a cheap non-consuming peek for callers that want to refuse
  before doing any other work.
  """

  alias Aprsme.RateLimiter

  @window to_timeout(minute: 15)
  @limit 10

  @default_delay_step_ms 150
  @delay_max_ms 1_500

  @type client_ip :: :inet.ip_address() | String.t() | nil

  @doc """
  Non-consuming peek at the shared budget.

  Returns `:ok` or `:throttled`. Callers use this to refuse before doing any
  other work; `consume/2` remains the authoritative gate.
  """
  @spec check(client_ip(), integer()) :: :ok | :throttled
  def check(client_ip, user_id) do
    if RateLimiter.get(key(client_ip, user_id), @window) >= @limit do
      :throttled
    else
      :ok
    end
  end

  @doc """
  Claims one unit of the shared budget before a password verification.

  Returns `:ok` or `:throttled`. Every attempt costs one unit whatever its
  outcome; `reset/2` gives the budget back once the password is proven.
  """
  @spec consume(client_ip(), integer()) :: :ok | :throttled
  def consume(client_ip, user_id) do
    case RateLimiter.hit(key(client_ip, user_id), @window, @limit) do
      {:allow, _count} -> :ok
      {:deny, _retry_after_ms} -> :throttled
    end
  end

  @doc """
  Applies bounded backoff after a failed password verification.

  The delay is derived from the client's own consumption, so a client that
  keeps guessing only ever slows itself down. The step is configurable and set
  to `0` in test.
  """
  @spec backoff(client_ip(), integer()) :: :ok
  def backoff(client_ip, user_id) do
    case delay_for_failure(client_ip, user_id) do
      0 -> :ok
      delay -> Process.sleep(delay)
    end
  end

  @doc """
  Releases the budget after a successful password verification, so a user who
  mistyped a few times is not left throttled.

  Hammer's `set/3` contract takes a positive count, so a cleared bucket lands
  on 1 rather than 0: a client that has just proved possession of the password
  gets effectively the whole budget back.
  """
  @spec reset(client_ip(), integer()) :: :ok
  def reset(client_ip, user_id) do
    bucket = key(client_ip, user_id)

    case RateLimiter.get(bucket, @window) do
      0 ->
        :ok

      _recorded ->
        _count = RateLimiter.set(bucket, @window, 1)
        :ok
    end
  end

  @doc """
  Bounded backoff for the given client, in milliseconds.
  """
  @spec delay_for_failure(client_ip(), integer()) :: non_neg_integer()
  def delay_for_failure(client_ip, user_id) do
    count = RateLimiter.get(key(client_ip, user_id), @window)
    min(count * delay_step_ms(), @delay_max_ms)
  end

  @doc "Attempts allowed per client, per account, per window."
  @spec limit() :: unquote(@limit)
  def limit, do: @limit

  defp key(client_ip, user_id), do: "settings:credential:#{normalize_ip(client_ip)}:#{user_id}"

  defp delay_step_ms do
    Application.get_env(:aprsme, :settings_delay_step_ms, @default_delay_step_ms)
  end

  defp normalize_ip(ip) when is_tuple(ip), do: ip |> :inet.ntoa() |> to_string()
  defp normalize_ip(ip) when is_binary(ip), do: ip
  defp normalize_ip(nil), do: "unknown"
end
