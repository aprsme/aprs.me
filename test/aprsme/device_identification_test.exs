defmodule Aprsme.DeviceIdentificationTest do
  # async: false so the sandbox runs in shared mode — the device refresh runs
  # its HTTP + upsert work inside a Task under Aprsme.CircuitBreaker, which
  # needs to borrow this test's connection.
  use Aprsme.DataCase, async: false

  alias Aprsme.DeviceIdentification
  alias Aprsme.Devices
  alias Aprsme.Repo

  @feed_url "https://example.test/devices.json"

  describe "maybe_refresh_devices/0" do
    setup do
      # Failed feeds now count toward the circuit breaker failure threshold;
      # reset between tests so one test's 503s cannot open the circuit and
      # change what the next test observes.
      :sys.replace_state(Aprsme.CircuitBreaker, fn _state -> %{} end)
      :ok
    end

    test "replaces every row in the devices table with the fetched feed" do
      Repo.delete_all(Devices)

      # Stale, so maybe_refresh_devices/0 takes the refresh branch.
      Repo.insert!(%Devices{
        identifier: "WILLBEWIPED",
        vendor: "Old",
        model: "Old",
        inserted_at: stale_timestamp(),
        updated_at: stale_timestamp()
      })

      json = %{
        "tocalls" => %{
          "APXYZ" => %{"vendor" => "NewVendor", "model" => "NewModel", "features" => ["a", "b"]}
        },
        "mice" => %{
          "]=" => %{"vendor" => "KenwoodMice", "model" => "TH-D7", "features" => "single"}
        },
        "micelegacy" => %{
          "`_#" => %{"vendor" => "Legacy", "model" => "MB"}
        }
      }

      with_feed(respond_json(json), fn ->
        assert :ok == DeviceIdentification.maybe_refresh_devices()
      end)

      # The previous row is gone; every feed group was inserted.
      assert Repo.get_by(Devices, identifier: "WILLBEWIPED") == nil

      assert %Devices{vendor: "NewVendor", model: "NewModel", features: ["a", "b"]} =
               Repo.get_by(Devices, identifier: "APXYZ")

      # A single-string feature is wrapped into a list.
      assert %Devices{features: ["single"]} = Repo.get_by(Devices, identifier: "]=")
      assert %Devices{vendor: "Legacy"} = Repo.get_by(Devices, identifier: "`_#")
    end

    test "keeps only whitelisted JSON keys and tolerates a nil features value" do
      Repo.delete_all(Devices)

      json = %{
        "tocalls" => %{
          "APRS" => %{
            "vendor" => "V",
            "model" => "M",
            "garbage" => "should-be-dropped",
            "unused_field" => 42
          },
          "APNIL" => %{"vendor" => "V", "model" => "M", "features" => nil}
        }
      }

      with_feed(respond_json(json), fn ->
        assert :ok == DeviceIdentification.maybe_refresh_devices()
      end)

      assert %Devices{vendor: "V", model: "M"} = Repo.get_by(Devices, identifier: "APRS")
      assert is_nil(Repo.get_by(Devices, identifier: "APNIL").features)
    end

    test "refuses an empty feed without wiping the devices table" do
      Repo.delete_all(Devices)

      with_feed(respond_json(%{}), fn ->
        assert {:error, :empty_device_payload} = DeviceIdentification.maybe_refresh_devices()
      end)

      assert Repo.all(Devices) == []
    end

    test "does not fetch when the newest device is fresh" do
      Repo.delete_all(Devices)
      now = NaiveDateTime.utc_now(:second)

      Repo.insert!(%Devices{
        identifier: "FRESHROW",
        vendor: "v",
        model: "m",
        inserted_at: now,
        updated_at: now
      })

      test_pid = self()

      with_feed(announcing_plug(test_pid), fn ->
        assert :ok == DeviceIdentification.maybe_refresh_devices()
      end)

      refute_receive :feed_fetched, 100
      assert %Devices{identifier: "FRESHROW"} = Repo.get_by(Devices, identifier: "FRESHROW")
    end

    test "refreshes when the newest device is older than one week" do
      Repo.delete_all(Devices)

      Repo.insert!(%Devices{
        identifier: "STALEROW",
        vendor: "v",
        model: "m",
        inserted_at: stale_timestamp(),
        updated_at: stale_timestamp()
      })

      json = %{"tocalls" => %{"APFRESH" => %{"vendor" => "V", "model" => "M"}}}

      with_feed(respond_json(json), fn ->
        assert :ok == DeviceIdentification.maybe_refresh_devices()
      end)

      assert Repo.get_by(Devices, identifier: "STALEROW") == nil
      assert %Devices{vendor: "V"} = Repo.get_by(Devices, identifier: "APFRESH")
    end

    test "reports an http error and leaves the devices table alone" do
      Repo.delete_all(Devices)

      plug = fn conn ->
        conn
        |> Plug.Conn.put_resp_content_type("text/plain")
        |> Plug.Conn.send_resp(404, "not found")
      end

      with_feed(plug, fn ->
        assert {:error, {:http_error, 404}} = DeviceIdentification.maybe_refresh_devices()
      end)

      assert Repo.all(Devices) == []
    end

    test "reports a transport error when the feed is unreachable" do
      Repo.delete_all(Devices)

      original_url = Application.get_env(:aprsme, :device_id_url)
      Application.put_env(:aprsme, :device_id_url, "http://invalid.local.test.invalid:1/404")

      on_exit(fn -> restore_env(:device_id_url, original_url) end)

      assert {:error, _reason} = DeviceIdentification.maybe_refresh_devices()
      assert Repo.all(Devices) == []
    end

    test "logs a warning when the refresh fails" do
      Repo.delete_all(Devices)

      plug = fn conn ->
        conn
        |> Plug.Conn.put_resp_content_type("text/plain")
        |> Plug.Conn.send_resp(503, "unavailable")
      end

      log =
        ExUnit.CaptureLog.capture_log(fn ->
          # Req retries 5xx by default; retry: false keeps the stub fast.
          with_feed(plug, [retry: false], fn ->
            assert {:error, {:http_error, 503}} = DeviceIdentification.maybe_refresh_devices()
          end)
        end)

      assert log =~ "Device identification refresh failed"
    end

    test "failed refresh attempts count toward the circuit breaker" do
      Repo.delete_all(Devices)

      plug = fn conn ->
        conn
        |> Plug.Conn.put_resp_content_type("text/plain")
        |> Plug.Conn.send_resp(503, "unavailable")
      end

      with_feed(plug, [retry: false], fn ->
        for _ <- 1..5 do
          assert {:error, {:http_error, 503}} = DeviceIdentification.maybe_refresh_devices()
        end

        # After the failure threshold the breaker opens instead of calling out.
        assert {:error, :circuit_open} = DeviceIdentification.maybe_refresh_devices()
      end)
    end
  end

  describe "lookup_device_by_identifier/1" do
    test "matches with a multi-character ? wildcard pattern" do
      seed_cache([%Devices{identifier: "APS???", vendor: "TestVendor", model: "TestModel"}])

      # 'APSK21' has 6 characters, matching 'APS???'.
      assert %Devices{identifier: "APS???"} = DeviceIdentification.lookup_device_by_identifier("APSK21")
      # 'APS' alone is too short.
      refute DeviceIdentification.lookup_device_by_identifier("APS")
      # Different prefix should not match.
      refute DeviceIdentification.lookup_device_by_identifier("ZZZK21")
    end

    test "patterns with regex metacharacters are escaped properly" do
      seed_cache([%Devices{identifier: "A.B+C*", vendor: "Regex", model: "Edge"}])

      # The dot/plus/star should be treated as literals (no ? in pattern
      # means exact match is used).
      assert %Devices{identifier: "A.B+C*"} =
               DeviceIdentification.lookup_device_by_identifier("A.B+C*")

      # A string that would "match" if dot/plus/star were regex metachars
      # must NOT match — they're literals.
      refute DeviceIdentification.lookup_device_by_identifier("AXBCC")
    end

    test "handles non-wildcard exact match" do
      seed_cache([%Devices{identifier: "EXACTMATCH", vendor: "Vendor", model: "Model"}])

      found = DeviceIdentification.lookup_device_by_identifier("EXACTMATCH")
      assert %Devices{} = found
      assert found.identifier == "EXACTMATCH"

      refute DeviceIdentification.lookup_device_by_identifier("NOTEXACTMATCH")
    end

    test "returns nil for nil input" do
      assert DeviceIdentification.lookup_device_by_identifier(nil) == nil
    end

    test "matches a Mic-E device identifier from the seeded catalogue" do
      Aprsme.DevicesSeeder.seed_from_json()
      Aprsme.Cache.put(:device_cache, :all_devices, Repo.all(Devices))
      on_exit(fn -> Aprsme.Cache.put(:device_cache, :all_devices, []) end)

      found = DeviceIdentification.lookup_device_by_identifier("]=")
      assert %Devices{identifier: "]="} = found
      assert found.model
      assert found.vendor
    end
  end

  # Older than the module's one-week refresh window.
  defp stale_timestamp do
    DateTime.utc_now()
    |> DateTime.shift(day: -10)
    |> DateTime.to_naive()
    |> NaiveDateTime.truncate(:second)
  end

  # Points the refresh at a stubbed feed for the duration of `fun`.
  defp with_feed(plug, fun), do: with_feed(plug, [], fun)

  defp with_feed(plug, extra_req_opts, fun) do
    original_url = Application.get_env(:aprsme, :device_id_url)
    original_opts = Application.get_env(:aprsme, :device_id_req_opts)

    Application.put_env(:aprsme, :device_id_url, @feed_url)
    Application.put_env(:aprsme, :device_id_req_opts, [plug: plug] ++ extra_req_opts)

    try do
      fun.()
    after
      restore_env(:device_id_url, original_url)
      restore_env(:device_id_req_opts, original_opts)
    end
  end

  defp respond_json(payload) do
    body = Jason.encode!(payload)

    fn conn ->
      conn
      |> Plug.Conn.put_resp_content_type("application/json")
      |> Plug.Conn.send_resp(200, body)
    end
  end

  defp announcing_plug(test_pid) do
    fn conn ->
      send(test_pid, :feed_fetched)

      conn
      |> Plug.Conn.put_resp_content_type("application/json")
      |> Plug.Conn.send_resp(200, ~s({"tocalls": {}}))
    end
  end

  defp restore_env(key, nil), do: Application.delete_env(:aprsme, key)
  defp restore_env(key, value), do: Application.put_env(:aprsme, key, value)

  defp seed_cache(devices) do
    Repo.delete_all(Devices)
    Enum.each(devices, &Repo.insert!/1)
    Aprsme.Cache.put(:device_cache, :all_devices, Repo.all(Devices))
    on_exit(fn -> Aprsme.Cache.put(:device_cache, :all_devices, []) end)
    :ok
  end
end
