defmodule Aprsme.RegexCacheTest do
  # async: false — the cache is a singleton GenServer owning a named ETS table
  # shared across the whole application. Parallel tests would see each other.
  use ExUnit.Case, async: false

  alias Aprsme.RegexCache

  # Each test gets a unique pattern to avoid cross-test pollution of the
  # shared cache (we can't safely clear it without racing other callers).
  defp unique_pattern(tag) do
    suffix = System.unique_integer([:positive, :monotonic])
    "#{tag}_#{suffix}"
  end

  describe "get_or_compile/1" do
    test "compiles and returns a Regex on first call" do
      pattern = unique_pattern("hello")
      assert {:ok, regex} = RegexCache.get_or_compile(pattern)
      assert %Regex{} = regex
      assert Regex.match?(regex, pattern)
    end

    test "returns the same compiled regex on subsequent calls" do
      pattern = unique_pattern("same")
      assert {:ok, r1} = RegexCache.get_or_compile(pattern)
      assert {:ok, r2} = RegexCache.get_or_compile(pattern)
      assert r1 == r2
    end

    test "returns {:error, _} for invalid patterns" do
      assert {:error, _reason} = RegexCache.get_or_compile("[")
      assert {:error, _reason} = RegexCache.get_or_compile("(unbalanced")
    end

    test "does not cache failed compilations" do
      assert {:error, _} = RegexCache.get_or_compile("[bad")
      # Still an error on retry — error path didn't poison the cache with nil.
      assert {:error, _} = RegexCache.get_or_compile("[bad")
    end

    test "distinct patterns produce distinct regexes" do
      p1 = unique_pattern("a")
      p2 = unique_pattern("b")
      assert {:ok, r1} = RegexCache.get_or_compile(p1)
      assert {:ok, r2} = RegexCache.get_or_compile(p2)
      refute r1 == r2
    end

    test "compiled regex actually matches as expected" do
      pattern = unique_pattern("match") <> "\\d+"
      assert {:ok, regex} = RegexCache.get_or_compile(pattern)

      base = String.trim_trailing(pattern, "\\d+")

      assert Regex.match?(regex, "#{base}123")
      refute Regex.match?(regex, "nope")
    end

    test "caches many different patterns without losing recent hits" do
      # Exercise the handle_call path for cache hits + misses across many patterns.
      patterns = for i <- 1..50, do: "bulk_pattern_#{System.unique_integer()}_#{i}"

      for p <- patterns do
        assert {:ok, %Regex{}} = RegexCache.get_or_compile(p)
      end

      # All patterns should still be retrievable.
      for p <- patterns do
        assert {:ok, %Regex{}} = RegexCache.get_or_compile(p)
      end
    end

    test "exercises LRU eviction when cache grows past the max-size threshold" do
      # Generate enough patterns to push past @max_cache_size (1000).
      # Existing cache entries count too, so overshoot by ~150 to be safe.
      patterns = for i <- 1..1_200, do: "lru_pattern_#{System.unique_integer()}_#{i}"

      for p <- patterns do
        assert {:ok, %Regex{}} = RegexCache.get_or_compile(p)
      end

      # The first few patterns should likely be evicted, but still compile fine
      # on re-request (no caching contract violation).
      [first | _] = patterns
      assert {:ok, %Regex{}} = RegexCache.get_or_compile(first)
    end
  end

  describe "access counters and eviction (ETS table :regex_cache)" do
    @max_cache_size 1000

    defp cache_size, do: :ets.info(:regex_cache, :size)

    defp counter_for(pattern) do
      [{^pattern, _regex, counter}] = :ets.lookup(:regex_cache, pattern)
      counter
    end

    defp fill_to_max do
      if cache_size() < @max_cache_size do
        {:ok, _} = RegexCache.get_or_compile(unique_pattern("fill"))
        fill_to_max()
      end
    end

    test "each new pattern is stamped with a higher access counter" do
      first = unique_pattern("counter_first")
      second = unique_pattern("counter_second")
      {:ok, _} = RegexCache.get_or_compile(first)
      {:ok, _} = RegexCache.get_or_compile(second)

      assert counter_for(second) > counter_for(first)
    end

    test "a cache hit refreshes the pattern's access counter" do
      first = unique_pattern("refresh_first")
      second = unique_pattern("refresh_second")
      {:ok, _} = RegexCache.get_or_compile(first)
      {:ok, _} = RegexCache.get_or_compile(second)
      stale = counter_for(first)

      {:ok, _} = RegexCache.get_or_compile(first)

      assert counter_for(first) > counter_for(second)
      assert counter_for(first) > stale
    end

    test "inserting into a full cache evicts the oldest tenth" do
      fill_to_max()
      assert cache_size() == @max_cache_size

      by_age =
        :regex_cache |> :ets.tab2list() |> Enum.sort_by(fn {_key, _regex, last} -> last end) |> Enum.map(&elem(&1, 0))

      {evicted, kept} = Enum.split(by_age, 100)
      newest = unique_pattern("after_full")

      assert {:ok, _} = RegexCache.get_or_compile(newest)

      assert cache_size() == @max_cache_size - 100 + 1
      assert Enum.all?(evicted, &(:ets.lookup(:regex_cache, &1) == []))
      assert Enum.all?(kept, &(:ets.lookup(:regex_cache, &1) != []))
      assert :ets.lookup(:regex_cache, newest) != []
    end

    test "inserting below the maximum size evicts nothing" do
      if cache_size() == @max_cache_size, do: {:ok, _} = RegexCache.get_or_compile(unique_pattern("make_room"))
      existing = :regex_cache |> :ets.tab2list() |> Enum.map(&elem(&1, 0))
      size_before = cache_size()

      assert {:ok, _} = RegexCache.get_or_compile(unique_pattern("no_eviction"))

      assert cache_size() == size_before + 1
      assert Enum.all?(existing, &(:ets.lookup(:regex_cache, &1) != []))
    end
  end
end
