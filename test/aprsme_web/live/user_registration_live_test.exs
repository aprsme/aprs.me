defmodule AprsmeWeb.UserRegistrationLiveTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures
  import Phoenix.LiveViewTest

  alias Aprsme.Accounts

  # The budget test drives the limit through the config knob rather than a
  # hardcoded count, so it also covers the raise-without-a-release escape
  # hatch for shared-egress sources (CGNAT, office NAT).
  @register_ip_limit 2

  setup do
    Application.put_env(:aprsme, :registration_ip_limit, @register_ip_limit)
    on_exit(fn -> Application.delete_env(:aprsme, :registration_ip_limit) end)
    :ok
  end

  describe "Registration page" do
    test "renders registration page", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/users/register", on_error: :warn)

      assert html =~ "Register"
      assert html =~ "Log in"
    end

    test "every field label is associated with its control", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/users/register", on_error: :warn)

      for id <- ["user_email", "user_callsign", "user_password"] do
        assert html =~ ~s(for="#{id}")
        assert length(Regex.scan(~r/id="#{id}"/, html)) == 1
      end

      refute html =~ ~s(aria-invalid="true")
    end

    test "redirects if already logged in", %{conn: conn} do
      result =
        conn
        |> log_in_user(user_fixture())
        |> live(~p"/users/register")
        |> follow_redirect(conn, "/")

      assert {:ok, _conn} = result
    end

    test "renders errors for invalid data", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/register", on_error: :warn)

      result =
        lv
        |> element("#registration_form")
        |> render_change(user: %{"email" => "with spaces", "password" => "too short", "callsign" => "INVALID"})

      assert result =~ "Register"
      assert result =~ "must have the @ sign and no spaces"
      assert result =~ "should be at least 12 character"
      assert result =~ "must be a valid amateur radio callsign"
      assert result =~ ~s(aria-invalid="true")
      assert result =~ ~s(aria-describedby="user_email-error")
      assert result =~ ~s(id="user_email-error")
      assert result =~ ~s(aria-describedby="user_callsign-error")
      assert result =~ ~s(aria-describedby="user_password-error")
    end
  end

  describe "register user" do
    test "creates account and redirects to login without logging in", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/register", on_error: :warn)

      email = unique_user_email()

      {:ok, conn} =
        lv
        |> form("#registration_form", user: valid_user_attributes(email: email))
        |> render_submit()
        |> follow_redirect(conn, ~p"/users/log_in")

      # Registration no longer auto-logs in; the account must be confirmed first.
      refute get_session(conn, :user_token)

      user = Accounts.get_user_by_email(email)
      assert user.email == email
      refute user.confirmed_at

      # Mail is sent off the request path; it still has to arrive.
      assert_receive {:email, %Swoosh.Email{to: [{_, ^email}], subject: "Confirmation instructions"}}
      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "Check your inbox to confirm your account"
    end

    test "does not disclose duplicate email", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/register", on_error: :warn)

      user = user_fixture(%{email: "test@email.com"})

      {:ok, conn} =
        lv
        |> form("#registration_form",
          user: %{"email" => user.email, "password" => valid_user_password(), "callsign" => unique_user_callsign()}
        )
        |> render_submit()
        |> follow_redirect(conn, ~p"/users/log_in")

      refute get_session(conn, :user_token)
      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "Check your inbox to confirm your account"
      existing_email = user.email
      refute_receive {:email, %Swoosh.Email{to: [{_, ^existing_email}]}}, 100
    end

    test "shows a field error for a taken callsign (case-insensitive)", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/register", on_error: :warn)

      _user = user_fixture(%{callsign: "W1AW"})
      email = unique_user_email()

      result =
        lv
        |> form("#registration_form",
          user: %{
            "email" => email,
            "callsign" => "w1aw",
            "password" => valid_user_password()
          }
        )
        |> render_submit()

      # No redirect, no account, no mail: the conflict renders on the field.
      assert result =~ ~s(id="user_callsign-error")
      assert result =~ "has already been taken"
      refute Accounts.get_user_by_email(email)
      refute_receive {:email, %Swoosh.Email{to: [{_, ^email}]}}, 100
    end

    test "refuses further registrations once the source budget is spent", %{conn: conn} do
      # Each test gets a unique loopback IP, so this budget belongs to this
      # test alone.
      emails = for _ <- 1..@register_ip_limit, do: unique_user_email()

      for email <- emails do
        {:ok, lv, _html} = live(conn, ~p"/users/register", on_error: :warn)

        {:ok, conn} =
          lv
          |> form("#registration_form", user: valid_user_attributes(email: email))
          |> render_submit()
          |> follow_redirect(conn, ~p"/users/log_in")

        assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "Check your inbox to confirm your account"
      end

      refused_email = unique_user_email()
      {:ok, lv, _html} = live(conn, ~p"/users/register", on_error: :warn)

      {:ok, conn} =
        lv
        |> form("#registration_form", user: valid_user_attributes(email: refused_email))
        |> render_submit()
        |> follow_redirect(conn, ~p"/users/log_in")

      # The refusal is indistinguishable from an accepted registration, and
      # no account (or confirmation mail) was created for it.
      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "Check your inbox to confirm your account"
      assert Phoenix.Flash.get(conn.assigns.flash, :error) == nil
      assert Accounts.get_user_by_email(refused_email) == nil
    end
  end

  describe "registration navigation" do
    test "redirects to login page when the Log in button is clicked", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/register", on_error: :warn)

      {:ok, _login_live, login_html} =
        lv
        |> element(~s|main a[href="/users/log_in"]|)
        |> render_click()
        |> follow_redirect(conn, ~p"/users/log_in")

      assert login_html =~ "Log in"
    end
  end
end
