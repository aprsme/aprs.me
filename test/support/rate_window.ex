defmodule Aprsme.RateWindow do
  @moduledoc """
  Keeps rate-limit tests from straddling a window boundary.

  `Aprsme.RateLimiter` counts in fixed windows aligned to the wall clock, so
  every counter drops to zero when the minute rolls over. A test that fills a
  bucket and then expects a denial fails if that happens between the two steps.
  """

  @window to_timeout(minute: 1)

  # Longer than any of the tests using this takes to fill and check a bucket.
  @margin to_timeout(second: 5)

  @doc """
  Sleeps past the next minute boundary if it is less than five seconds away.
  Usable as `setup :avoid_rate_window_rollover`.
  """
  @spec avoid_rate_window_rollover(map()) :: :ok
  def avoid_rate_window_rollover(_context \\ %{}) do
    remaining = @window - rem(System.system_time(:millisecond), @window)
    if remaining < @margin, do: Process.sleep(remaining)
    :ok
  end
end
