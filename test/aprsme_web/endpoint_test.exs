defmodule AprsmeWeb.EndpointTest do
  use AprsmeWeb.ConnCase, async: true

  alias AprsmeWeb.Endpoint
  alias Phoenix.LiveDashboard.RequestLogger

  describe "session_options/0" do
    test "exposes the cookie session settings used by the socket and the session plug" do
      options = Endpoint.session_options()

      assert options[:store] == :cookie
      assert options[:key] == "_aprs_key"
      assert options[:http_only] == true
      assert options[:same_site] == "Lax"
    end
  end

  describe "request pipeline" do
    test "enables the LiveDashboard request logger with its param and cookie keys", %{conn: conn} do
      conn = get(conn, "/live")

      assert RequestLogger.param_key(conn) == {"request_logger", "request_logger"}
    end

    test "resolves the client address from forwarded headers sent by a trusted proxy", %{conn: conn} do
      conn =
        conn
        |> Map.put(:remote_ip, {127, 0, 0, 1})
        |> put_req_header("x-forwarded-for", "203.0.113.9")
        |> get("/live")

      assert conn.remote_ip == {203, 0, 113, 9}
    end
  end
end
