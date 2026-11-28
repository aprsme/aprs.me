defmodule AprsmeWeb.UserConfirmationInstructionsLiveTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures
  import Ecto.Query
  import Phoenix.LiveViewTest

  alias Aprsme.Accounts.UserToken
  alias Aprsme.Repo

  # Mirrors the private per-address limit in Aprsme.Accounts.ConfirmationThrottle.
  @confirm_email_limit 3

  describe "Resend confirmation instructions page" do
    test "renders the page", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/users/confirm", on_error: :warn)

      assert html =~ "Resend confirmation instructions"
      assert html =~ "Log in"
      assert html =~ "Register"
      assert html =~ ~s(for="user_email")
      assert html =~ ~s(id="user_email")
      assert html =~ ~s(autocomplete="email")
    end
  end

  describe "Resend confirmation" do
    setup do
      %{user: unconfirmed_user_fixture()}
    end

    test "sends a new confirmation token for an unconfirmed user", %{conn: conn, user: user} do
      {:ok, conn} = resend(conn, user.email)

      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "If your email is in our system"

      assert [%UserToken{context: "confirm"}] = Repo.all(from(t in UserToken, where: t.user_id == ^user.id))
    end

    test "does not send confirmation token for unknown email", %{conn: conn} do
      {:ok, conn} = resend(conn, "unknown@example.com")

      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "If your email is in our system"
      assert Repo.all(UserToken) == []
    end

    test "does not send confirmation token for an already-confirmed account", %{conn: conn} do
      confirmed = user_fixture()

      {:ok, conn} = resend(conn, confirmed.email)

      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "If your email is in our system"
      assert Repo.all(UserToken) == []
    end

    test "unknown, confirmed and unconfirmed addresses get identical responses", %{conn: conn, user: user} do
      confirmed = user_fixture()
      unknown = "nobody-#{System.unique_integer([:positive])}@example.com"

      responses = for email <- [user.email, confirmed.email, unknown], do: response_for(conn, email)

      # Status, flash and navigation are the same in all three cases, so the
      # response says nothing about whether the address is registered or
      # already confirmed.
      assert [_single_response] = Enum.uniq(responses)
    end

    test "repeated resends for one address are refused by the cooldown", %{conn: conn, user: user} do
      responses = for _ <- 1..@confirm_email_limit, do: response_for(conn, user.email)

      settled = newest_confirm_token_id(user)

      # Past the cooldown the response is unchanged, but no further token is
      # minted and no further mail is sent.
      refused = for _ <- 1..3, do: response_for(conn, user.email)

      assert [_single_response] = Enum.uniq(responses ++ refused)
      assert newest_confirm_token_id(user) == settled
    end
  end

  # Deliveries settle in unlinked tasks, so older tokens may still be present
  # while one is in flight; the newest id shows whether anything was minted.
  defp newest_confirm_token_id(user) do
    Repo.one!(from(t in UserToken, where: t.user_id == ^user.id and t.context == "confirm", select: max(t.id)))
  end

  defp resend(conn, email) do
    {:ok, lv, _html} = live(conn, ~p"/users/confirm", on_error: :warn)

    lv
    |> form("#resend_confirmation_form", user: %{email: email})
    |> render_submit()
    |> follow_redirect(conn, "/")
  end

  # Everything a client can observe about a resend: the status, both flash
  # kinds, and the path it was sent to (asserted by `follow_redirect/3`).
  defp response_for(conn, email) do
    {:ok, redirected} = resend(conn, email)

    {redirected.status, Phoenix.Flash.get(redirected.assigns.flash, :info),
     Phoenix.Flash.get(redirected.assigns.flash, :error)}
  end
end
