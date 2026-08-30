defmodule AprsmeWeb.UserForgotPasswordLiveTest do
  use AprsmeWeb.ConnCase

  import Aprsme.AccountsFixtures
  import Phoenix.LiveViewTest

  alias Aprsme.Accounts
  alias Aprsme.Repo

  setup do
    case :ets.info(Aprsme.RateLimiter) do
      :undefined -> :ok
      _ -> :ets.delete_all_objects(Aprsme.RateLimiter)
    end

    :ok
  end

  describe "Forgot password page" do
    test "renders email page", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/users/reset_password", on_error: :warn)

      assert html =~ "Forgot your password?"
      assert html =~ "Log in"
      assert html =~ "Register"
      assert html =~ ~s(for="user_email")
      assert html =~ ~s(id="user_email")
      assert html =~ ~s(autocomplete="email")
    end
  end

  describe "Reset link" do
    setup do
      %{user: user_fixture()}
    end

    test "sends a new reset password token for a known email", %{conn: conn, user: user} do
      {:ok, lv, _html} = live(conn, ~p"/users/reset_password", on_error: :warn)

      {:ok, conn} =
        lv
        |> form("#reset_password_form", user: %{"email" => user.email})
        |> render_submit()
        |> follow_redirect(conn, "/")

      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "If your email is in our system"

      assert Repo.get_by!(Accounts.UserToken, user_id: user.id).context == "reset_password"
    end

    test "does not send reset password token for an unknown email", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/reset_password", on_error: :warn)

      {:ok, conn} =
        lv
        |> form("#reset_password_form", user: %{"email" => "unknown@example.com"})
        |> render_submit()
        |> follow_redirect(conn, "/")

      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "If your email is in our system"
      assert Repo.all(Accounts.UserToken) == []
    end
  end
end
