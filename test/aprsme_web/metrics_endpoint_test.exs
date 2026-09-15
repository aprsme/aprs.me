defmodule AprsmeWeb.MetricsEndpointTest do
  use AprsmeWeb.ConnCase, async: true

  test "the public endpoint does not expose Prometheus metrics", %{conn: conn} do
    conn = get(conn, "/metrics")

    response = html_response(conn, 200)
    assert response =~ "<!DOCTYPE html>"
    refute response =~ "# TYPE "
  end
end
