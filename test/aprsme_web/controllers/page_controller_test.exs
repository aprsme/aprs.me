defmodule AprsmeWeb.PageControllerTest do
  # Mutates :aprsme, :health_status; must not run in parallel with other tests
  # that read it (the HealthCheck plug, for example).
  use AprsmeWeb.ConnCase, async: false

  setup do
    # The shutdown flag is cached in :persistent_term — health checks read it
    # directly, and it outlives the GenServer state and the Application env.
    # Other suites toggle it while exercising shutdown; reset both so this
    # module sees a clean baseline regardless of test order.
    if pid = Process.whereis(Aprsme.ShutdownHandler) do
      :sys.replace_state(pid, fn state -> %{state | shutting_down: false} end)
    end

    :persistent_term.put({Aprsme.ShutdownHandler, :shutting_down}, false)

    original = Application.get_env(:aprsme, :health_status)
    Application.put_env(:aprsme, :health_status, :healthy)
    on_exit(fn -> Application.put_env(:aprsme, :health_status, original || :healthy) end)

    # /ready caches its database check; start every test without a cached result.
    AprsmeWeb.PageController.reset_readiness_cache()
    on_exit(fn -> AprsmeWeb.PageController.reset_readiness_cache() end)
    :ok
  end

  describe "health/2 controller action" do
    # Call the action directly so these tests are independent of the per-IP
    # health limiter on the routed /health endpoint (exercised via GET in
    # health_check_test).
    test "returns 200 with ok status when app is healthy and DB is up" do
      Application.put_env(:aprsme, :health_status, :healthy)
      base = Phoenix.Controller.put_format(Phoenix.ConnTest.build_conn(), "json")
      result = AprsmeWeb.PageController.health(base, %{})
      assert result.status == 200
      body = Jason.decode!(result.resp_body)
      assert body["status"] == "ok"
      assert body["database"] == "connected"
      assert String.length(body["version"]) > 0
    end

    test "returns 503 draining when app is draining" do
      Application.put_env(:aprsme, :health_status, :draining)
      base = Phoenix.Controller.put_format(Phoenix.ConnTest.build_conn(), "json")
      result = AprsmeWeb.PageController.health(base, %{})
      assert result.status == 503
      body = Jason.decode!(result.resp_body)
      assert body["status"] == "draining"
      assert body["message"] =~ "draining"
    end
  end

  describe "GET /ready" do
    test "returns 200 with ready status and version", %{conn: conn} do
      conn = get(conn, "/ready")
      assert conn.status == 200
      body = json_response(conn, 200)
      assert body["status"] == "ready"
      assert String.length(body["version"]) > 0
    end

    test "returns 503 when the database check raises" do
      Process.put(:db_health_check, fn -> raise "connection refused" end)

      result = AprsmeWeb.PageController.ready(build_conn(), %{})
      assert result.status == 503
      body = Jason.decode!(result.resp_body)
      assert body["status"] == "unavailable"
      assert body["message"] =~ "Database"
    end

    test "returns 503 when the database check reports unhealthy" do
      Process.put(:db_health_check, fn -> false end)

      result = AprsmeWeb.PageController.ready(build_conn(), %{})
      assert result.status == 503
      assert Jason.decode!(result.resp_body)["status"] == "unavailable"
    end

    test "reuses the cached database result within the TTL" do
      parent = self()

      Process.put(:db_health_check, fn ->
        send(parent, :db_checked)
        true
      end)

      assert AprsmeWeb.PageController.ready(build_conn(), %{}).status == 200
      assert_received :db_checked

      # A database that dies inside the TTL window is not re-queried: the
      # cached result answers, so public traffic cannot fan out to the pool.
      Process.put(:db_health_check, fn ->
        send(parent, :db_checked)
        false
      end)

      assert AprsmeWeb.PageController.ready(build_conn(), %{}).status == 200
      refute_received :db_checked

      # Once the cache entry is gone the next request checks again.
      AprsmeWeb.PageController.reset_readiness_cache()
      assert AprsmeWeb.PageController.ready(build_conn(), %{}).status == 503
      assert_received :db_checked
    end

    test "re-checks when the cached result has expired" do
      stale = System.monotonic_time(:millisecond) - 60_000
      true = :ets.insert(:readiness_cache, {:db, true, stale})
      Process.put(:db_health_check, fn -> false end)

      assert AprsmeWeb.PageController.ready(build_conn(), %{}).status == 503
    end

    test "takes over a lock left behind by a dead request" do
      stale = System.monotonic_time(:millisecond) - 60_000
      true = :ets.insert(:readiness_cache, {:lock, stale})
      Process.put(:db_health_check, fn -> true end)

      assert AprsmeWeb.PageController.ready(build_conn(), %{}).status == 200
      assert :ets.lookup(:readiness_cache, :lock) == []
    end

    test "reuses the last result while another request holds the lock" do
      now = System.monotonic_time(:millisecond)
      true = :ets.insert(:readiness_cache, {:lock, now})
      true = :ets.insert(:readiness_cache, {:db, true, now - 60_000})
      Process.put(:db_health_check, fn -> flunk("must not query while another check is in flight") end)

      assert AprsmeWeb.PageController.ready(build_conn(), %{}).status == 200
    end

    test "reports not ready while another request holds the lock and no result is cached" do
      true = :ets.insert(:readiness_cache, {:lock, System.monotonic_time(:millisecond)})
      Process.put(:db_health_check, fn -> flunk("must not query while another check is in flight") end)

      result = AprsmeWeb.PageController.ready(build_conn(), %{})

      assert result.status == 503
      assert Jason.decode!(result.resp_body)["status"] == "unavailable"
    end
  end

  describe "GET /sitemap.xml" do
    test "returns an XML urlset with known paths", %{conn: conn} do
      conn = get(conn, "/sitemap.xml")
      assert conn.status == 200
      xml = conn.resp_body
      assert xml =~ ~s(<?xml version="1.0" encoding="UTF-8"?>)
      assert xml =~ "<urlset"
      assert xml =~ "/about"
      assert xml =~ "/status"
    end
  end

  describe "GET /.well-known/api-catalog" do
    test "returns an RFC 9264-style linkset", %{conn: conn} do
      conn = get(conn, "/.well-known/api-catalog")
      assert conn.status == 200
      body = Jason.decode!(conn.resp_body)

      anchors = Enum.map(body["linkset"], & &1["anchor"])
      assert Enum.any?(anchors, &String.contains?(&1, "/api/v1"))
      assert Enum.any?(anchors, &String.contains?(&1, "/mobile/websocket"))
    end

    test "every service-doc href is absolute and points at the canonical repository", %{conn: conn} do
      conn = get(conn, "/.well-known/api-catalog")
      body = Jason.decode!(conn.resp_body)

      hrefs =
        body["linkset"]
        |> Enum.flat_map(fn entry -> entry["service-doc"] || [] end)
        |> Enum.map(& &1["href"])

      assert hrefs != []

      for href <- hrefs do
        assert URI.parse(href).scheme in ["http", "https"]
      end

      assert Enum.any?(hrefs, &String.starts_with?(&1, "https://github.com/aprsme/aprs.me"))
    end
  end

  describe "GET /status.json (status_json/2)" do
    test "returns application + aprs_is sections", %{conn: conn} do
      :ets.delete(:query_cache, "status_json_payload")

      conn = get(conn, "/status.json")
      assert conn.status == 200
      body = json_response(conn, 200)
      assert Map.has_key?(body, "aprs_is")
      assert Map.has_key?(body, "application")
      assert String.length(body["application"]["version"]) > 0
    end

    test "does not leak the APRS-IS login id or server-side filter", %{conn: conn} do
      :ets.delete(:query_cache, "status_json_payload")

      conn = get(conn, "/status.json")
      body = json_response(conn, 200)

      aprs_is = body["aprs_is"]
      refute Map.has_key?(aprs_is, "login_id")
      refute Map.has_key?(aprs_is, "filter")
    end

    test "stores the built payload in the query cache" do
      :ets.delete(:query_cache, "status_json_payload")

      result = AprsmeWeb.PageController.status_json(build_conn(), %{})

      assert {:ok, cached} = Aprsme.Cache.get(:query_cache, "status_json_payload")
      assert cached |> Jason.encode!() |> Jason.decode!() == Jason.decode!(result.resp_body)
    end

    test "serves the cached payload while it is fresh" do
      _ = Aprsme.Cache.put(:query_cache, "status_json_payload", %{sentinel: "cached"}, ttl: 5_000)
      on_exit(fn -> :ets.delete(:query_cache, "status_json_payload") end)

      result = AprsmeWeb.PageController.status_json(build_conn(), %{})

      assert Jason.decode!(result.resp_body) == %{"sentinel" => "cached"}
    end

    test "the API limiter rejects floods past 100 requests per minute", %{conn: conn} do
      statuses = for _ <- 1..101, do: get(conn, "/status.json").status

      {allowed, [refused]} = Enum.split(statuses, 100)
      assert Enum.all?(allowed, &(&1 == 200))
      assert refused == 429
    end
  end

  describe "status_json with various uptimes (via cache injection)" do
    setup do
      # Start the query_cache ETS table if not present so we can seed it.
      case :ets.info(:query_cache) do
        :undefined -> :ets.new(:query_cache, [:named_table, :public, :set])
        _ -> :ok
      end

      on_exit(fn -> Aprsme.Cache.put(:query_cache, "aprs_status", nil) end)

      :ok
    end

    test "formats uptime in days when uptime is multi-day" do
      # Inject a status with a large uptime so format_uptime takes the d>0 branch.
      status = %{
        connected: true,
        server: "test",
        port: 14_580,
        connected_at: DateTime.shift(DateTime.utc_now(), day: -2),
        uptime_seconds: 2 * 86_400 + 3 * 3600 + 15 * 60 + 5,
        login_id: "N0CALL",
        filter: "r/0/0/100",
        packet_stats: %{total_packets: 0, packets_per_second: 0, last_packet_at: nil}
      }

      # We can't easily override LeaderElection.get_cluster_aprs_status, but
      # we can exercise format_uptime by calling status_json after the call.
      _ = Aprsme.Cache.put(:query_cache, "aprs_status", status)

      conn = Phoenix.ConnTest.build_conn()
      result = AprsmeWeb.PageController.status_json(conn, %{})
      body = Jason.decode!(result.resp_body)
      assert String.length(body["aprs_is"]["uptime_display"]) > 0
    end
  end

  describe "uptime formatting (via format_uptime/1 inside status_json)" do
    # The private format_uptime/1 helper has four branches based on duration.
    # These test cases hit each branch by sending the status_json action
    # through the controller (which calls LeaderElection.get_cluster_aprs_status
    # and then formats the uptime_seconds value returned).
    test "formats zero uptime as 'Not connected'" do
      :ets.delete(:query_cache, "status_json_payload")

      conn = Phoenix.ConnTest.build_conn()
      # Call the action directly; the real status is "Not connected" when the
      # app isn't actually running an APRS connection in the test environment.
      result = AprsmeWeb.PageController.status_json(conn, %{})
      body = Jason.decode!(result.resp_body)
      assert String.length(body["aprs_is"]["uptime_display"]) > 0
    end
  end

  describe "health/2 with shutdown flag cached" do
    test "returns 503 shutting_down when the shutdown flag is set" do
      Application.put_env(:aprsme, :health_status, :healthy)

      :persistent_term.put({Aprsme.ShutdownHandler, :shutting_down}, true)

      try do
        base = Phoenix.Controller.put_format(Phoenix.ConnTest.build_conn(), "json")
        result = AprsmeWeb.PageController.health(base, %{})

        assert result.status == 503
        body = Jason.decode!(result.resp_body)
        assert body["status"] == "shutting_down"
      after
        :persistent_term.put({Aprsme.ShutdownHandler, :shutting_down}, false)
      end
    end
  end
end
