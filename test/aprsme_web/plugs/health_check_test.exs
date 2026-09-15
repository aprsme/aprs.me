defmodule AprsmeWeb.Plugs.HealthCheckTest do
  # :health_status is an app-wide env var the plug reads, so these tests can't
  # safely run in parallel with anything else that might touch it.
  use AprsmeWeb.ConnCase, async: false

  alias AprsmeWeb.Plugs.HealthCheck

  setup do
    original = Application.get_env(:aprsme, :health_status, :healthy)
    Application.put_env(:aprsme, :health_status, :healthy)

    on_exit(fn -> Application.put_env(:aprsme, :health_status, original) end)
  end

  describe "call/2 liveness probes" do
    test "answers /live with 200 text and halts", %{conn: conn} do
      result = HealthCheck.call(%{conn | request_path: "/live"}, [])
      assert result.status == 200
      assert result.resp_body == "OK"
      assert result.halted
    end

    test "answers /startup with 200 text and halts", %{conn: conn} do
      result = HealthCheck.call(%{conn | request_path: "/startup"}, [])
      assert result.status == 200
      assert result.resp_body == "OK"
      assert result.halted
    end

    test "returns 200 even while the app is draining", %{conn: conn} do
      Application.put_env(:aprsme, :health_status, :draining)

      try do
        result = HealthCheck.call(%{conn | request_path: "/live"}, [])
        assert result.status == 200
      after
        Application.put_env(:aprsme, :health_status, :healthy)
      end
    end
  end

  describe "call/2 pass-through" do
    test "leaves non-probe paths (including /health) for the router", %{conn: conn} do
      for path <- ["/something-else", "/health", "/health/db"] do
        conn = %{conn | request_path: path}
        result = HealthCheck.call(conn, [])
        assert result == conn
        refute result.halted
      end
    end
  end

  describe "GET /health (router)" do
    test "returns 200 with database status when healthy", %{conn: conn} do
      conn = get(conn, "/health")

      assert conn.status == 200
      assert %{"status" => "ok", "database" => "connected"} = json_response(conn, 200)
    end

    test "returns 503 shutting_down when the shutdown flag is cached", %{conn: conn} do
      :persistent_term.put({Aprsme.ShutdownHandler, :shutting_down}, true)

      try do
        conn = get(conn, "/health")

        assert conn.status == 503
        assert %{"status" => "shutting_down"} = json_response(conn, 503)
      after
        :persistent_term.put({Aprsme.ShutdownHandler, :shutting_down}, false)
      end
    end

    test "the health limiter rejects floods past 30 requests per minute", %{conn: conn} do
      # Same conn → same remote_ip → one bucket. The first 30 requests are
      # served; the 31st is rejected without touching the database.
      statuses = for _ <- 1..31, do: get(conn, "/health").status

      {allowed, [refused]} = Enum.split(statuses, 30)
      assert Enum.all?(allowed, &(&1 == 200))
      assert refused == 429
    end
  end
end
