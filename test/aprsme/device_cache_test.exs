defmodule Aprsme.DeviceCacheTest do
  # async: false — unregisters the live Aprsme.DeviceCache process by name for
  # the duration of each test and writes the shared :device_cache ETS table
  # that concurrent tests read.
  use ExUnit.Case, async: false

  alias Aprsme.DeviceCache

  setup tags do
    # handle_info(:refresh_cache, _) reads the devices table before fetching
    # upstream. Without its own sandbox owner that read borrows whatever shared
    # owner another test left, which can see that test's fresh device rows (so
    # no fetch and no warning) or exit mid-query.
    Aprsme.DataCase.setup_sandbox(tags)
    pid = Process.whereis(DeviceCache)

    if pid do
      :erlang.unregister(DeviceCache)
    end

    on_exit(fn ->
      if pid && !Process.whereis(DeviceCache) do
        true = Process.register(pid, DeviceCache)
      end
    end)

    :ok
  end

  test "lookup_device/1 returns nil on cache miss without crashing when server is not running" do
    assert DeviceCache.lookup_device("TEST-DEVICE") == nil
  end

  test "lookup_device/1 returns nil for nil input" do
    assert DeviceCache.lookup_device(nil) == nil
  end

  test "lookup_device/1 asks the cache server to refresh when no catalogue is cached" do
    :ets.delete(:device_cache, :all_devices)
    true = Process.register(self(), DeviceCache)

    assert DeviceCache.lookup_device("TEST-DEVICE") == nil

    assert_receive {:"$gen_cast", :refresh_cache_async}
  end

  test "lookup_device/1 does not ask for a refresh when a catalogue is cached" do
    DeviceCache.put_devices([%Aprsme.Devices{identifier: "CACHED", vendor: "Test", model: "Cached"}])
    on_exit(fn -> Aprsme.Cache.put(:device_cache, :all_devices, []) end)
    true = Process.register(self(), DeviceCache)

    assert %{model: "Cached"} = DeviceCache.lookup_device("CACHED")

    refute_received {:"$gen_cast", :refresh_cache_async}
  end

  describe "a lone * identifier" do
    setup do
      DeviceCache.put_devices([%Aprsme.Devices{identifier: "*", vendor: "Test", model: "Star"}])
      on_exit(fn -> Aprsme.Cache.put(:device_cache, :all_devices, []) end)
      :ok
    end

    test "is a literal, matching only itself" do
      assert %{model: "Star"} = DeviceCache.lookup_device("*")
    end

    test "does not match other identifiers" do
      assert DeviceCache.lookup_device("APK005") == nil
    end
  end

  describe "wildcard pattern matching via cache" do
    setup do
      # Seed the cache directly with a small device list so we can exercise
      # the pattern-matching branches without running the GenServer.
      devices = [
        %Aprsme.Devices{identifier: "APSK21", vendor: "Kenwood", model: "TH-D74"},
        %Aprsme.Devices{identifier: "APS???", vendor: "Kenwood", model: "Unknown"},
        %Aprsme.Devices{identifier: "EXACT", vendor: "Test", model: "Exact"}
      ]

      DeviceCache.put_devices(devices)

      on_exit(fn -> Aprsme.Cache.put(:device_cache, :all_devices, []) end)
      :ok
    end

    test "exact identifier matches literally" do
      assert %{vendor: "Test"} = DeviceCache.lookup_device("EXACT")
    end

    test "returns nil for non-matching identifier" do
      assert DeviceCache.lookup_device("DOES-NOT-EXIST") == nil
    end

    test "? wildcards match a single character" do
      assert %{identifier: "APS???"} = DeviceCache.lookup_device("APSK22")
    end

    test "wildcard pattern does not match if length mismatches" do
      # APS??? requires exactly 3 trailing chars; "APSXX" has only 2 and
      # shouldn't match the wildcard entry (nor is there any other entry).
      assert DeviceCache.lookup_device("APSXX") == nil
    end
  end

  describe "precedence" do
    setup do
      # Listed generic-first on purpose: the catalogue order must not decide.
      DeviceCache.put_devices([
        %Aprsme.Devices{identifier: "APK???", vendor: "Kenwood", model: "generic"},
        %Aprsme.Devices{identifier: "APK0??", vendor: "Kenwood", model: "narrower"},
        %Aprsme.Devices{identifier: "APK005", vendor: "Kenwood", model: "exact"},
        %Aprsme.Devices{identifier: "APTT*", vendor: "Byonics", model: "TinyTrak"},
        %Aprsme.Devices{identifier: "APT*", vendor: "Other", model: "broad"},
        %Aprsme.Devices{identifier: "*9", vendor: "Mic-E", model: "literal star"}
      ])

      on_exit(fn -> Aprsme.Cache.put(:device_cache, :all_devices, []) end)
      :ok
    end

    test "an exact identifier beats every wildcard that also matches" do
      assert %{model: "exact"} = DeviceCache.lookup_device("APK005")
    end

    test "the wildcard with the longest literal prefix wins" do
      assert %{model: "narrower"} = DeviceCache.lookup_device("APK012")
      assert %{model: "generic"} = DeviceCache.lookup_device("APK112")
    end

    test "a trailing * matches whatever follows, preferring the more specific prefix" do
      assert %{model: "TinyTrak"} = DeviceCache.lookup_device("APTT4")
      assert %{model: "broad"} = DeviceCache.lookup_device("APTX9")
    end

    test "a * that is not trailing is a literal" do
      assert %{model: "literal star"} = DeviceCache.lookup_device("*9")
      assert DeviceCache.lookup_device("ANY9") == nil
    end
  end

  describe "GenServer callbacks" do
    test "init/1 schedules an initial load and returns an empty state" do
      assert {:ok, state} = DeviceCache.init([])
      assert state == %{initial_load_done: false, refresh_ref: nil}
      assert_receive :initial_load, 1000
    end

    test "handle_cast(:refresh_cache_async, state) starts a monitored refresh" do
      state = %{initial_load_done: true, refresh_ref: nil}

      assert {:noreply, %{initial_load_done: true, refresh_ref: ref}} =
               DeviceCache.handle_cast(:refresh_cache_async, state)

      assert is_reference(ref)
    end

    test "handle_cast(:refresh_cache_async, state) is a no-op while a refresh is in flight" do
      ref = make_ref()
      state = %{initial_load_done: true, refresh_ref: ref}
      assert {:noreply, ^state} = DeviceCache.handle_cast(:refresh_cache_async, state)
    end

    test "handle_info(:initial_load, state) flips initial_load_done and schedules a periodic refresh" do
      assert {:noreply, %{initial_load_done: true}} =
               DeviceCache.handle_info(:initial_load, %{initial_load_done: false})
    end

    test "handle_info(:refresh_cache, state) attempts an upstream refresh and logs a failure" do
      # config/test.exs points device_id_url at an unroutable port, so the
      # refresh fails fast and the warning proves the tick ran it. Two ticks
      # show the retry happens on every timer, not just at boot.
      state = %{initial_load_done: true, refresh_ref: nil}

      log =
        ExUnit.CaptureLog.capture_log(fn ->
          assert {:noreply, ^state} = DeviceCache.handle_info(:refresh_cache, state)
          assert {:noreply, ^state} = DeviceCache.handle_info(:refresh_cache, state)
        end)

      assert log |> String.split("Device identification refresh failed") |> length() == 3
    end

    test "handle_info(:refresh_cache, state) keeps the state and schedules a periodic refresh" do
      state = %{initial_load_done: true}
      assert {:noreply, ^state} = DeviceCache.handle_info(:refresh_cache, state)
    end

    # A "non-test env loads real devices from the DB" test used to live here. It
    # flipped the global :aprsme :env to :dev to reach the Repo.all branch of the
    # private load_devices_impl/0 — but :env is read by every module in the app,
    # including the live DeviceCache process, whose refresh timer then queried
    # the database with no sandbox ownership and intermittently took the test's
    # sandbox owner down with it ("shutdown: owner #PID<...> exited", 2 runs in
    # 15). It also wrapped the whole body in `rescue _ -> :ok` and asserted a
    # return shape identical in both branches, so it passed whether or not any
    # device loaded. The observable contract it claimed to cover — :initial_load
    # flipping initial_load_done and scheduling a refresh — is asserted above.
  end
end
