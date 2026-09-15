defmodule AprsmeWeb.UserForgotPasswordLiveTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures
  import Phoenix.LiveViewTest

  alias Aprsme.Accounts
  alias Aprsme.Repo

  # Mirrors the private per-address limit in Aprsme.Accounts.PasswordResetThrottle.
  @reset_email_limit 3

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
      {:ok, conn} = request_reset(conn, user.email)

      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "If your email is in our system"

      assert Repo.get_by!(Accounts.UserToken, user_id: user.id).context == "reset_password"
    end

    test "does not send reset password token for an unknown email", %{conn: conn} do
      {:ok, conn} = request_reset(conn, "unknown@example.com")

      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "If your email is in our system"
      assert Repo.all(Accounts.UserToken) == []
    end

    test "unknown and registered addresses get identical responses", %{conn: conn, user: user} do
      unknown = "nobody-#{System.unique_integer([:positive])}@example.com"

      responses = for email <- [user.email, unknown], do: response_for(conn, email)

      # Status, flash and navigation are the same in both cases, so the
      # response says nothing about whether the address is registered.
      assert [_single_response] = Enum.uniq(responses)
    end

    test "repeated requests for one address are refused by the cooldown", %{conn: conn, user: user} do
      responses = for _ <- 1..@reset_email_limit, do: response_for(conn, user.email)

      settled = Repo.get_by!(Accounts.UserToken, user_id: user.id, context: "reset_password")

      # Past the cooldown the response is unchanged, but no further token is
      # minted.
      refused = for _ <- 1..3, do: response_for(conn, user.email)

      assert [_single_response] = Enum.uniq(responses ++ refused)
      assert Repo.get_by!(Accounts.UserToken, user_id: user.id, context: "reset_password").id == settled.id
    end
  end

  defp request_reset(conn, email) do
    {:ok, lv, _html} = live(conn, ~p"/users/reset_password", on_error: :warn)

    lv
    |> form("#reset_password_form", user: %{"email" => email})
    |> render_submit()
    |> follow_redirect(conn, "/")
  end

  # Everything a client can observe about a request: the status, both flash
  # kinds, and the path it was sent to (asserted by `follow_redirect/3`).
  defp response_for(conn, email) do
    {:ok, redirected} = request_reset(conn, email)

    {redirected.status, Phoenix.Flash.get(redirected.assigns.flash, :info),
     Phoenix.Flash.get(redirected.assigns.flash, :error)}
  end
end
