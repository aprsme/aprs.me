defmodule AprsmeWeb.Plugs.RedactTokenPathTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures
  import ExUnit.CaptureLog

  test "request log replaces the token segment", %{conn: conn} do
    log =
      capture_log(fn ->
        get(conn, "/users/reset_password/s3cr3t-t0ken")
      end)

    refute log =~ "s3cr3t-t0ken"
    assert log =~ "/users/reset_password/[FILTERED]"
  end

  test "token pages render without the analytics script", %{conn: conn} do
    user = user_fixture()

    token =
      extract_user_token(fn url ->
        Aprsme.Accounts.deliver_user_reset_password_instructions(user, url)
      end)

    conn = get(conn, "/users/reset_password/#{token}")
    html = html_response(conn, 200)
    refute html =~ "a.w5isp.com"
    refute html =~ "neatstats.net"
  end

  test "ordinary pages keep the analytics script", %{conn: conn} do
    conn = get(conn, "/users/log_in")
    html = html_response(conn, 200)
    assert html =~ "a.w5isp.com"
    assert html =~ "neatstats.net"
  end
end
