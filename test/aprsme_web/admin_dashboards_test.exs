defmodule AprsmeWeb.AdminDashboardsTest do
  # async: false — ErrorTracker's dashboard and LiveDashboard read shared
  # application state (telemetry metrics storage, error tracker config).
  use AprsmeWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  setup %{conn: conn} do
    user = Aprsme.AccountsFixtures.user_fixture()
    {:ok, admin} = Aprsme.Accounts.set_user_role(user, :admin)
    %{conn: log_in_user(conn, admin), admin: admin}
  end

  for path <- ["/dashboard/home", "/errors"] do
    test "#{path} inline scripts carry the nonce from the response CSP", %{conn: conn} do
      conn = get(conn, unquote(path))
      html = html_response(conn, 200)

      [csp] = get_resp_header(conn, "content-security-policy")
      [_, nonce] = Regex.run(~r/script-src[^;]*'nonce-([^']+)'/, csp)

      assert html =~ ~s(nonce="#{nonce}")
    end

    test "#{path} refuses the live connection once the user is no longer an admin", %{conn: conn, admin: admin} do
      conn = get(conn, unquote(path))
      assert html_response(conn, 200)

      {:ok, _} = Aprsme.Accounts.set_user_role(admin, :user)

      assert {:error, {:redirect, %{to: "/"}}} = live(conn)
    end
  end
end
