defmodule Aprsme.Accounts.LoginThrottle do
  @moduledoc """
  Layered, ephemeral throttling for failed login attempts.

  Replaces the previous persistent per-account lock (`users.locked_until`),
  which any anonymous client could set for an account whose email it merely
  guessed: five forged failures denied service to the real owner for fifteen
  minutes, and the resulting "account locked" response also confirmed that the
  address was registered.

  ## Buckets

  All buckets are fixed windows in the ETS-backed `Aprsme.RateLimiter`, keyed on
  a truncated SHA-256 of the normalized email so raw addresses never land in ETS
  keys, logs or telemetry.

  * `ip_account` — one source's failure budget against one account. **Denies.**
    Because the key includes the client IP, exhausting it blocks only that
    (source, account) pair; the owner signing in from anywhere else is
    unaffected, so no client can reach an account-wide denial threshold.
  * `ip` — one source's failure budget across all accounts. **Denies.** Bounds
    spraying many accounts from a single origin.
  * `account` — failures against one account from all sources. **Never denies**
    — it only triggers an owner notification. Keeping it advisory is what
    guarantees the account itself can never be thrown into a denied state.

  ## Indistinguishability

  Buckets are consulted before any database lookup and are keyed only on
  attacker-supplied input, so they behave identically for registered and
  unregistered addresses. `check/2` returning `:throttled` must be rendered by
  callers exactly like a wrong password.

  ## Progressive delay

  `delay_for_failure/2` returns a bounded backoff derived from the *source's*
  own failure count, so a client that keeps guessing only ever slows itself
  down. It never depends on account-wide state, so it cannot be used to slow a
  victim's own sign-in. The step is configurable and set to `0` in test.
  """

  alias Aprsme.RateLimiter

  require Logger

  @window to_timeout(minute: 15)

  # Failures from one source against one account before that pair is refused.
  @ip_account_limit 10

  # Failures from one source across all accounts before the source is refused.
  @ip_limit 30

  # Failures against one account from all sources before the owner is told.
  # Advisory only: crossing it never blocks a sign-in.
  @account_notify_threshold 25

  # At most one notification per account per hour, so an attacker cannot turn
  # the alert into a mail flood against the owner.
  @notify_window to_timeout(hour: 1)
  @notify_limit 1

  @default_delay_step_ms 150
  @delay_max_ms 1_500

  @type client_ip :: :inet.ip_address() | String.t() | nil

  @doc """
  Whether this (source, account) pair may attempt a password verification.

  Returns `:ok` or `:throttled`. Callers MUST render `:throttled` identically to
  a failed credential check.
  """
  @spec check(client_ip(), String.t()) :: :ok | :throttled
  def check(client_ip, email) do
    ip = normalize_ip(client_ip)
    hash = email_hash(email)

    if reached?(ip_account_key(ip, hash), @ip_account_limit) or reached?(ip_key(ip), @ip_limit) do
      :throttled
    else
      :ok
    end
  end

  @doc """
  Records a failed attempt against every bucket.

  `notify` is invoked with no arguments when the account crosses the
  notification threshold and no notification has gone out this hour. It is the
  caller's job to make that delivery asynchronous — a synchronous send would
  only add latency for registered addresses and reintroduce an enumeration
  oracle.
  """
  @spec record_failure(client_ip(), String.t(), (-> any())) :: :ok
  def record_failure(client_ip, email, notify) when is_function(notify, 0) do
    ip = normalize_ip(client_ip)
    hash = email_hash(email)

    RateLimiter.inc(ip_account_key(ip, hash), @window)
    RateLimiter.inc(ip_key(ip), @window)
    account_failures = RateLimiter.inc(account_key(hash), @window)

    if account_failures >= @account_notify_threshold and notify_allowed?(hash) do
      Logger.warning("Login failure threshold reached for account #{hash}; notifying owner")
      notify.()
    end

    :ok
  end

  @doc """
  Clears the (source, account) pair bucket after a successful password
  verification, so a legitimate user who mistyped a few times is not left
  throttled on their own account.

  The source-wide `ip` bucket is deliberately NOT cleared: it is the only
  counter that bounds password spraying across many accounts from one origin.
  Resetting it on every success would let an attacker who owns any account
  interleave self logins to reset the spray budget indefinitely. It expires
  with its normal window instead.

  Hammer's `set/3` contract takes a positive count, so a cleared bucket lands
  on 1 rather than 0. Buckets with nothing recorded are left absent rather
  than seeded with a count.

  The account-wide counter is deliberately left alone: it is advisory, and
  resetting it on any successful sign-in would let an attacker who also
  controls a valid account suppress notifications for another.
  """
  @spec reset(client_ip(), String.t()) :: :ok
  def reset(client_ip, email) do
    ip = normalize_ip(client_ip)
    hash = email_hash(email)

    clear(ip_account_key(ip, hash))

    :ok
  end

  @doc """
  Bounded backoff for a source that just failed, in milliseconds.

  Derived from that source's own `ip_account` failure count only.
  """
  @spec delay_for_failure(client_ip(), String.t()) :: non_neg_integer()
  def delay_for_failure(client_ip, email) do
    count =
      RateLimiter.get(
        ip_account_key(normalize_ip(client_ip), email_hash(email)),
        @window
      )

    min(count * delay_step_ms(), @delay_max_ms)
  end

  # Normalized email, matching the form used for bucket keys.
  defp normalize_email(email) when is_binary(email), do: email |> String.trim() |> String.downcase()

  defp ip_account_key(ip, hash), do: "login:ip_account:#{ip}:#{hash}"
  defp ip_key(ip), do: "login:ip:#{ip}"
  defp account_key(hash), do: "login:account:#{hash}"

  defp reached?(key, limit), do: RateLimiter.get(key, @window) >= limit

  defp clear(key) do
    case RateLimiter.get(key, @window) do
      0 ->
        :ok

      _recorded ->
        _count = RateLimiter.set(key, @window, 1)
        :ok
    end
  end

  defp notify_allowed?(hash) do
    match?({:allow, _}, RateLimiter.hit("login:notify:#{hash}", @notify_window, @notify_limit))
  end

  defp delay_step_ms do
    Application.get_env(:aprsme, :login_delay_step_ms, @default_delay_step_ms)
  end

  # Truncated digest: enough to separate accounts without storing the address.
  defp email_hash(email) do
    :sha256
    |> :crypto.hash(normalize_email(email))
    |> Base.url_encode64(padding: false)
    |> binary_part(0, 16)
  end

  # Rate-limit keys use the /64-masked bucket form so an IPv6 client cannot
  # rotate through fresh addresses to dodge the per-IP limit.
  defp normalize_ip(ip), do: RateLimiter.bucket_ip(ip)
end
