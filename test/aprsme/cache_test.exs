defmodule Aprsme.CacheTest do
  use ExUnit.Case, async: true

  alias Aprsme.Cache

  @table_name :cache_test_table

  setup do
    :ets.new(@table_name, [:set, :public, :named_table])

    on_exit(fn ->
      try do
        :ets.delete(@table_name)
      rescue
        ArgumentError -> :ok
      end
    end)

    :ok
  end

  describe "put/4 and get/2" do
    test "stores and retrieves a value" do
      assert {:ok, true} = Cache.put(@table_name, :key, "value")
      assert {:ok, "value"} = Cache.get(@table_name, :key)
    end

    test "returns nil for missing keys" do
      assert {:ok, nil} = Cache.get(@table_name, :missing)
    end

    test "overwrites existing values" do
      Cache.put(@table_name, :key, "first")
      Cache.put(@table_name, :key, "second")
      assert {:ok, "second"} = Cache.get(@table_name, :key)
    end
  end

  describe "TTL support" do
    test "entry with TTL is returned before expiry" do
      Cache.put(@table_name, :key, "value", ttl: 60_000)
      assert {:ok, "value"} = Cache.get(@table_name, :key)
    end

    test "entry with expired TTL returns nil" do
      # Use a TTL of 1ms and sleep briefly
      Cache.put(@table_name, :key, "value", ttl: 1)
      Process.sleep(5)
      assert {:ok, nil} = Cache.get(@table_name, :key)
    end

    test "entry without TTL never expires" do
      Cache.put(@table_name, :key, "value")
      assert {:ok, "value"} = Cache.get(@table_name, :key)
    end

    test "expired entry is lazily deleted from ETS" do
      Cache.put(@table_name, :key, "value", ttl: 1)
      Process.sleep(5)

      # First get triggers lazy deletion
      Cache.get(@table_name, :key)

      # Verify entry is gone from ETS
      assert [] = :ets.lookup(@table_name, :key)
    end
  end

  describe "to_timeout/1" do
    test "converts time units to milliseconds" do
      assert Cache.to_timeout(hour: 1) == 3_600_000
      assert Cache.to_timeout(minute: 30) == 1_800_000
      assert Cache.to_timeout(day: 1) == 86_400_000
      assert Cache.to_timeout(second: 5) == 5_000
      assert Cache.to_timeout(hours: 2, minutes: 30) == 9_000_000
    end

    test "supports :millisecond/:milliseconds keys" do
      assert Cache.to_timeout(millisecond: 500) == 500
      assert Cache.to_timeout(milliseconds: 250) == 250
    end
  end

  describe "error handling" do
    test "get returns error for non-existent table" do
      assert {:error, :no_cache} = Cache.get(:nonexistent_table, :key)
    end

    test "put returns error for non-existent table" do
      assert {:error, :no_cache} = Cache.put(:nonexistent_table, :key, "value")
    end
  end

  describe "legacy 2-element tuple lookups" do
    test "get handles tuples that lack an expires_at" do
      :ets.insert(@table_name, {:legacy_key, "legacy_value"})
      assert {:ok, "legacy_value"} = Cache.get(@table_name, :legacy_key)
    end
  end

  describe "invalid TTL values" do
    test "ignores invalid TTL values in put/4" do
      # Negative TTL → :infinity under the clause that matches `_ -> :infinity`.
      assert {:ok, true} = Cache.put(@table_name, :inf_key, "val", ttl: -1)
      assert {:ok, "val"} = Cache.get(@table_name, :inf_key)
      assert [{:inf_key, "val", :infinity}] = :ets.lookup(@table_name, :inf_key)
    end
  end
end
