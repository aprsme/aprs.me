defmodule AprsmeWeb.UserLoginLiveTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures
  import Phoenix.LiveViewTest

  test "renders an empty form on a fresh visit", %{conn: conn} do
    {:ok, _lv, html} = live(conn, ~p"/users/log_in", on_error: :warn)

    assert html =~ ~s(id="login_form")
    refute html =~ ~s(value="user-)
  end

  test "a failed login comes back with the submitted email filled in", %{conn: conn} do
    user = user_fixture()

    conn =
      conn
      |> post(~p"/users/log_in", %{"user" => %{"email" => user.email, "password" => "wrong password"}})
      |> recycle()
      |> get(~p"/users/log_in")

    assert html_response(conn, 200) =~ ~s(value="#{user.email}")
  end
end
