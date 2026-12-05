defmodule Aprsme.PlausibleAnalyticsTest do
  # async: false: routes every Req request through Req.Test by setting Req's global default options.
  use ExUnit.Case, async: false

  alias Aprsme.PlausibleAnalytics

  setup do
    original = Req.default_options()
    Req.default_options(plug: {Req.Test, __MODULE__})
    on_exit(fn -> Req.default_options(original) end)

    test_pid = self()

    Req.Test.stub(__MODULE__, fn conn ->
      {:ok, body, conn} = Plug.Conn.read_body(conn)
      send(test_pid, {:plausible_request, conn, Jason.decode!(body)})
      Req.Test.json(conn, %{"ok" => true})
    end)

    :ok
  end

  describe "track/3 with a metadata map" do
    test "posts the event to the configured endpoint" do
      endpoint = Application.get_env(:aprsme, :plausible_analytics)[:endpoint]
      domain = Application.get_env(:aprsme, :plausible_analytics)[:domain]

      assert :ok = PlausibleAnalytics.track(%{request_path: "/map", user_agent: "TestAgent/1.0"}, "ws_subscribe_bounds")

      assert_receive {:plausible_request, conn, body}, 1_000
      assert conn.method == "POST"
      assert "https://#{conn.host}#{conn.request_path}" == endpoint
      assert body == %{"name" => "ws_subscribe_bounds", "domain" => domain, "url" => "https://aprs.me/map"}
    end

    test "includes props when given" do
      PlausibleAnalytics.track(%{request_path: "/api"}, "api_callsign_lookup", %{callsign: "N0CALL"})

      assert_receive {:plausible_request, _conn, body}, 1_000
      assert body["props"] == %{"callsign" => "N0CALL"}
    end

    test "forwards the client address and user agent as headers" do
      PlausibleAnalytics.track(%{request_path: "/", user_agent: "TestAgent/1.0", remote_ip: "203.0.113.9"}, "pageview")

      assert_receive {:plausible_request, conn, _body}, 1_000
      assert Plug.Conn.get_req_header(conn, "x-forwarded-for") == ["203.0.113.9"]
      assert Plug.Conn.get_req_header(conn, "user-agent") == ["TestAgent/1.0"]
    end

    test "omits the forwarded-for header without a client address" do
      PlausibleAnalytics.track(%{request_path: "/"}, "pageview")

      assert_receive {:plausible_request, conn, _body}, 1_000
      assert Plug.Conn.get_req_header(conn, "x-forwarded-for") == []
    end
  end
end
