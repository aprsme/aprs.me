defmodule Aprsme.WeatherCacheTest do
  use ExUnit.Case, async: true

  alias Aprsme.WeatherCache

  # The :weather_cache table is public and shared, so every test uses its own key.
  defp unique_key, do: "WXTEST#{System.unique_integer([:positive])}"

  defp put_entry(key, value, offset_ms) do
    expires_at = System.monotonic_time(:millisecond) + offset_ms
    :ets.insert(:weather_cache, {key, value, expires_at})
  end

  describe "weather_callsign?/1" do
    test "returns :unknown for a callsign that was never cached" do
      assert WeatherCache.weather_callsign?(unique_key()) == :unknown
    end

    test "returns true for an unexpired entry flagged as weather" do
      key = unique_key()
      put_entry(key, true, 60_000)

      assert WeatherCache.weather_callsign?(key) == true
    end

    test "returns false for an unexpired entry flagged as not weather" do
      key = unique_key()
      put_entry(key, false, 60_000)

      assert WeatherCache.weather_callsign?(key) == false
    end

    test "normalizes the callsign to trimmed upper case" do
      key = unique_key()
      put_entry(key, true, 60_000)

      assert WeatherCache.weather_callsign?("  " <> String.downcase(key) <> " ") == true
    end

    test "returns :unknown for an expired entry" do
      key = unique_key()
      put_entry(key, true, -1_000)

      assert WeatherCache.weather_callsign?(key) == :unknown
    end

    test "deletes an expired entry when it is looked up" do
      key = unique_key()
      put_entry(key, true, -1_000)

      WeatherCache.weather_callsign?(key)

      assert :ets.lookup(:weather_cache, key) == []
    end

    test "keeps an unexpired entry after a lookup" do
      key = unique_key()
      put_entry(key, true, 60_000)

      WeatherCache.weather_callsign?(key)

      assert [{^key, true, _expires_at}] = :ets.lookup(:weather_cache, key)
    end
  end
end
