defmodule Aprsme.Accounts.RegistrationThrottleTest do
  # Env-agnostic on purpose: the limit knob (:registration_ip_limit) is
  # global Application env owned by UserRegistrationLiveTest's setup, so an
  # async module must neither mutate it nor assume the default — the budget
  # is spent by looping until the first refusal instead. Exact-limit
  # semantics belong to the LiveView knob test.
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog

  alias Aprsme.Accounts.RegistrationThrottle

  # Unique per-test source so the ETS buckets are not shared with the rest of
  # the async suite (see LoginThrottleTest for the collision arithmetic).
  setup do
    <<a, b, c>> = <<System.unique_integer([:positive, :monotonic])::24>>

    %{ip: {198, a, b, c}, ip_text: "198.#{a}.#{b}.#{c}"}
  end

  # Spend the budget without assuming its size: the limit is 20 by default
  # but 2 while the LiveView knob test runs concurrently.
  defp spend_budget(ip) do
    Enum.reduce_while(1..100, :ok, fn _n, :ok ->
      case RegistrationThrottle.check(ip) do
        :ok -> {:cont, :ok}
        :throttled -> {:halt, :throttled}
      end
    end)
  end

  describe "check/1" do
    test "allows a fresh source", %{ip: ip} do
      assert RegistrationThrottle.check(ip) == :ok
    end

    test "refuses a source once its budget is spent, and keeps refusing", %{ip: ip} do
      assert :throttled = spend_budget(ip)

      assert RegistrationThrottle.check(ip) == :throttled
    end

    test "refusal is scoped to the source", %{ip: ip} do
      <<a, b, c>> = <<System.unique_integer([:positive, :monotonic])::24>>

      assert :throttled = spend_budget(ip)
      assert RegistrationThrottle.check({203, a, b, c}) == :ok
    end

    test "accepts binary and nil sources", %{ip_text: ip_text} do
      assert RegistrationThrottle.check(ip_text) == :ok
      assert RegistrationThrottle.check(nil) == :ok
    end

    test "a denied loop logs one line per window, not one per submit", %{ip: ip} do
      logs =
        capture_log(fn ->
          assert :throttled = spend_budget(ip)

          for _ <- 1..5, do: assert(:throttled = RegistrationThrottle.check(ip))
        end)

      assert length(Regex.scan(~r/registration throttled/, logs)) == 1
    end

    test "the denial log carries a digest bucket key, never the raw address", %{
      ip: ip,
      ip_text: ip_text
    } do
      logs =
        capture_log(fn ->
          assert :throttled = spend_budget(ip)
        end)

      refute logs =~ ip_text
      assert Regex.match?(~r/bucket=register:ip:[A-Za-z0-9_-]{16}/, logs)
    end
  end
end
