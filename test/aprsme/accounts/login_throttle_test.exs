defmodule Aprsme.Accounts.LoginThrottleTest do
  use ExUnit.Case, async: true

  alias Aprsme.Accounts.LoginThrottle

  # Each test needs its own source and account so it does not share the ETS
  # buckets with the rest of the async suite. These are unique, not random:
  # two random bytes is only 65,536 sources, so concurrent tests collided and
  # spent each other's budget (or cleared it — record_failure/clear act on the
  # shared per-source bucket). System.unique_integer/1 costs the same and
  # cannot collide.
  setup do
    <<a, b, c>> = <<System.unique_integer([:positive, :monotonic])::24>>

    %{ip: {198, a, b, c}, email: "throttle-#{System.unique_integer([:positive])}@example.com"}
  end

  defp noop, do: fn -> :ok end

  describe "check/2" do
    test "allows a fresh source", %{ip: ip, email: email} do
      assert LoginThrottle.check(ip, email) == :ok
    end

    test "refuses a source after ten failures against one account", %{ip: ip, email: email} do
      for _ <- 1..9 do
        LoginThrottle.record_failure(ip, email, noop())
      end

      assert LoginThrottle.check(ip, email) == :ok

      LoginThrottle.record_failure(ip, email, noop())
      assert LoginThrottle.check(ip, email) == :throttled
    end

    test "refusal is scoped to the (source, account) pair", %{ip: ip, email: email} do
      for _ <- 1..10, do: LoginThrottle.record_failure(ip, email, noop())
      assert LoginThrottle.check(ip, email) == :throttled

      # Same account, different source: unaffected. This is the property that
      # stops an attacker from denying the owner.
      assert LoginThrottle.check({203, 0, 113, 7}, email) == :ok
    end

    test "refuses a source spraying many accounts", %{ip: ip} do
      # 30 failures spread over accounts this source has never touched more
      # than a handful of times each.
      for n <- 1..30 do
        LoginThrottle.record_failure(ip, "spray-#{n}-#{inspect(ip)}@example.com", noop())
      end

      assert LoginThrottle.check(ip, "another-#{inspect(ip)}@example.com") == :throttled
    end

    test "behaves identically regardless of whether the address exists", %{ip: ip} do
      # check/2 never touches the database, so no account-existence signal can
      # reach it.
      for _ <- 1..10 do
        LoginThrottle.record_failure(ip, "a-#{inspect(ip)}@example.com", noop())
      end

      assert LoginThrottle.check(ip, "a-#{inspect(ip)}@example.com") == :throttled
    end

    test "normalizes email case and surrounding whitespace", %{ip: ip, email: email} do
      for _ <- 1..10, do: LoginThrottle.record_failure(ip, email, noop())

      assert LoginThrottle.check(ip, "  #{String.upcase(email)}  ") == :throttled
    end
  end

  describe "reset/2" do
    test "clears the source's budget", %{ip: ip, email: email} do
      for _ <- 1..10, do: LoginThrottle.record_failure(ip, email, noop())
      assert LoginThrottle.check(ip, email) == :throttled

      assert LoginThrottle.reset(ip, email) == :ok
      assert LoginThrottle.check(ip, email) == :ok
    end

    test "does not clear the source-wide bucket", %{ip: ip} do
      # The ip bucket is the only bound on password spraying across many
      # accounts from one origin. If reset/2 cleared it, an attacker who owns
      # any account could interleave self logins to wipe the spray budget.
      # 29 spray failures put the source one below the 30-hit limit; a success
      # on an owned account must not refill it.
      for n <- 1..29 do
        LoginThrottle.record_failure(ip, "spray-#{n}-#{inspect(ip)}@example.com", noop())
      end

      assert LoginThrottle.reset(ip, "owned-#{inspect(ip)}@example.com") == :ok

      LoginThrottle.record_failure(ip, "victim-#{inspect(ip)}@example.com", noop())
      assert LoginThrottle.check(ip, "another-#{inspect(ip)}@example.com") == :throttled
    end
  end

  describe "record_failure/3" do
    test "returns :ok", %{ip: ip, email: email} do
      assert LoginThrottle.record_failure(ip, email, noop()) == :ok
    end

    test "notifies on the 25th failure and not on the 24th", %{email: email} do
      parent = self()
      notify = fn -> send(parent, :notified) end

      for n <- 1..24, do: LoginThrottle.record_failure({203, 0, 114, n}, email, notify)
      refute_received :notified

      LoginThrottle.record_failure({203, 0, 114, 25}, email, notify)
      assert_received :notified
    end

    test "does not notify below the account threshold", %{ip: ip, email: email} do
      parent = self()
      notify = fn -> send(parent, :notified) end

      for _ <- 1..10, do: LoginThrottle.record_failure(ip, email, notify)

      refute_received :notified
    end

    test "notifies once when the account threshold is crossed", %{email: email} do
      parent = self()
      notify = fn -> send(parent, :notified) end

      # Spread across distinct sources so the per-source budget never denies —
      # the account counter is what we are exercising.
      for n <- 1..30 do
        LoginThrottle.record_failure({203, 0, 113, n}, email, notify)
      end

      assert_received :notified
      # Hourly notification cap: exactly one alert, no mail flood.
      refute_received :notified
    end
  end

  describe "delay_for_failure/2" do
    setup do
      previous = Application.get_env(:aprsme, :login_delay_step_ms)
      Application.put_env(:aprsme, :login_delay_step_ms, 150)

      on_exit(fn ->
        if is_nil(previous) do
          Application.delete_env(:aprsme, :login_delay_step_ms)
        else
          Application.put_env(:aprsme, :login_delay_step_ms, previous)
        end
      end)

      :ok
    end

    test "is zero for a fresh source", %{ip: ip, email: email} do
      assert LoginThrottle.delay_for_failure(ip, email) == 0
    end

    test "grows with the source's own failure count", %{ip: ip, email: email} do
      LoginThrottle.record_failure(ip, email, noop())
      assert LoginThrottle.delay_for_failure(ip, email) == 150

      LoginThrottle.record_failure(ip, email, noop())
      assert LoginThrottle.delay_for_failure(ip, email) == 300
    end

    test "is capped", %{ip: ip, email: email} do
      for _ <- 1..40, do: LoginThrottle.record_failure(ip, email, noop())

      assert LoginThrottle.delay_for_failure(ip, email) == 1_500
    end

    test "ignores failures from other sources against the same account", %{ip: ip, email: email} do
      for n <- 1..20, do: LoginThrottle.record_failure({203, 0, 113, n}, email, noop())

      # A victim cannot be slowed down by someone else's guessing.
      assert LoginThrottle.delay_for_failure(ip, email) == 0
    end
  end

  describe "normalize_ip" do
    test "accepts tuples, strings and nil without leaking across sources", %{email: email} do
      for _ <- 1..10, do: LoginThrottle.record_failure({198, 51, 100, 200}, email, noop())

      assert LoginThrottle.check("198.51.100.200", email) == :throttled
      assert LoginThrottle.check(nil, email) == :ok
    end
  end
end
