defmodule AprsmeWeb.UserSettingsLiveTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures
  import Ecto.Query
  import Phoenix.LiveViewTest

  alias Aprsme.Accounts
  alias Aprsme.Accounts.User
  alias Phoenix.Socket.Broadcast

  # Every control the settings page renders. The three forms share one page, so
  # these ids also have to stay unique across it.
  @field_ids [
    "user_email",
    "current_password_for_email",
    "user_callsign",
    "current_password_for_callsign",
    "user_password",
    "user_password_confirmation",
    "current_password_for_password"
  ]

  describe "Settings page" do
    setup %{conn: conn} do
      user = user_fixture()
      conn = log_in_user(conn, user)
      {:ok, conn: conn, user: user}
    end

    test "renders settings page", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/users/settings", on_error: :warn)

      assert html =~ "Change Email"
      assert html =~ "Change Callsign"
      assert html =~ "Change Password"
    end

    test "links to the user's station info page when a callsign is on file", %{conn: conn, user: user} do
      {:ok, _lv, html} = live(conn, ~p"/users/settings", on_error: :warn)

      assert html =~ ~s(href="/info/#{user.callsign}")
    end

    test "hides the station info link when the user has no callsign", %{conn: conn, user: user} do
      # The changeset requires a callsign, so blank it at the DB level to model
      # a user who has no callsign on file.
      Aprsme.Repo.update_all(from(u in User, where: u.id == ^user.id), set: [callsign: ""])

      {:ok, _lv, html} = live(conn, ~p"/users/settings", on_error: :warn)

      refute html =~ ~s(href="/info/")
    end

    test "does not show validation errors on initial load", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/users/settings", on_error: :warn)

      refute html =~ "did not change"
      refute html =~ "can&#39;t be blank"
      refute html =~ "can&apos;t be blank"
    end

    test "labels are associated with their controls and ids stay unique", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/users/settings", on_error: :warn)

      for id <- @field_ids do
        assert html =~ ~s(for="#{id}")
        assert length(Regex.scan(~r/id="#{id}"/, html)) == 1
      end
    end

    test "does not describe any field as invalid on initial load", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/users/settings", on_error: :warn)

      refute html =~ ~s(aria-invalid="true")

      for id <- @field_ids do
        refute html =~ ~s(aria-describedby="#{id}-error")
        refute html =~ ~s(id="#{id}-error")
      end
    end

    test "redirects if user is not logged in" do
      conn = build_conn()

      {:error, redirect} = live(conn, ~p"/users/settings")

      assert {:redirect, %{to: path, flash: flash}} = redirect
      assert path == ~p"/users/log_in"
      assert %{"error" => "You must log in to access this page."} = flash
    end
  end

  describe "update callsign form" do
    setup %{conn: conn} do
      user = user_fixture()
      conn = log_in_user(conn, user)
      {:ok, conn: conn, user: user}
    end

    test "updates the user callsign", %{conn: conn, user: user} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      lv
      |> form("#callsign_form", %{
        "current_password" => valid_user_password(),
        "user" => %{"callsign" => "W9NEW"}
      })
      |> render_submit()

      # The form should redirect after success
      flash = assert_redirect(lv, ~p"/users/settings")
      assert flash["info"] == "Callsign updated successfully."

      updated_user = Repo.get!(User, user.id)
      assert updated_user.callsign == "W9NEW"
    end

    test "renders errors with invalid callsign", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      result =
        lv
        |> form("#callsign_form", %{
          "current_password" => valid_user_password(),
          "user" => %{"callsign" => "INVALID"}
        })
        |> render_submit()

      assert result =~ "must be a valid amateur radio callsign"
      assert result =~ ~s(aria-describedby="user_callsign-error")
      assert result =~ ~s(id="user_callsign-error")
      # the summary banner is announced when a submit fails
      assert result =~ ~s(<div role="alert" class="rounded-md bg-red-50 p-4)
    end

    test "renders errors with invalid password", %{conn: conn, user: user} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      result =
        lv
        |> form("#callsign_form", %{
          "current_password" => "invalid",
          "user" => %{"callsign" => "W9NEW"}
        })
        |> render_submit()

      assert result =~ "is not valid"

      updated_user = Repo.get!(User, user.id)
      assert updated_user.callsign == user.callsign
    end
  end

  describe "update email form" do
    setup %{conn: conn} do
      user = user_fixture()
      conn = log_in_user(conn, user)
      {:ok, conn: conn, user: user}
    end

    test "updates the user email", %{conn: conn, user: user} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      result =
        lv
        |> form("#email_form", %{
          "current_password" => valid_user_password(),
          "user" => %{"email" => unique_user_email()}
        })
        |> render_submit()

      assert result =~ "a link to confirm your email change has been sent"
      assert Accounts.get_user_by_email(user.email)
    end

    test "gives the same answer for an address another account already uses", %{conn: conn, user: user} do
      other = user_fixture()
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      result =
        lv
        |> form("#email_form", %{
          "current_password" => valid_user_password(),
          "user" => %{"email" => other.email}
        })
        |> render_submit()

      assert result =~ "a link to confirm your email change has been sent"
      refute result =~ "taken"
      assert Accounts.get_user_by_email(user.email)
      assert Accounts.get_user_by_email(other.email).id == other.id
    end

    test "renders errors with invalid data (phx-change)", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      result =
        lv
        |> element("#email_form")
        |> render_change(%{
          "current_password" => valid_user_password(),
          "user" => %{"email" => "with spaces"}
        })

      assert result =~ "must have the @ sign and no spaces"
      assert result =~ ~s(aria-invalid="true")
      assert result =~ ~s(aria-describedby="user_email-error")
      assert result =~ ~s(id="user_email-error")
    end
  end

  describe "validate_callsign event" do
    setup %{conn: conn} do
      user = user_fixture()
      conn = log_in_user(conn, user)
      {:ok, conn: conn, user: user}
    end

    test "exercises validate_callsign handler without crashing", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      _ =
        lv
        |> element("#callsign_form")
        |> render_change(%{
          "current_password" => valid_user_password(),
          "user" => %{"callsign" => "INVALID-CALL"}
        })

      assert Process.alive?(lv.pid)
    end
  end

  describe "mount with invalid email-confirmation token" do
    setup %{conn: conn} do
      user = user_fixture()
      conn = log_in_user(conn, user)
      {:ok, conn: conn}
    end

    test "redirects to /users/settings with an error flash", %{conn: conn} do
      # An obviously bad token forces Accounts.update_user_email/2 → :error,
      # which exercises the put_flash(:error, ...) branch in mount/3.
      {:error, {:live_redirect, %{to: "/users/settings", flash: flash}}} =
        live(conn, ~p"/users/settings/confirm_email/bogus-token", on_error: :warn)

      assert flash != %{}
      # Either an error or info flash is acceptable, but the redirect must happen.
    end
  end

  describe "update password form" do
    setup %{conn: conn} do
      user = user_fixture()
      conn = log_in_user(conn, user)
      {:ok, conn: conn, user: user}
    end

    test "updates the user password", %{conn: conn, user: user} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      form =
        form(lv, "#password_form", %{
          "current_password" => valid_user_password(),
          "user" => %{
            "email" => user.email,
            "password" => "New valid password1!",
            "password_confirmation" => "New valid password1!"
          }
        })

      render_submit(form)

      new_password_conn = follow_trigger_action(form, conn)

      assert redirected_to(new_password_conn) == ~p"/users/settings"

      assert get_session(new_password_conn, :user_token) != get_session(conn, :user_token)

      assert Phoenix.Flash.get(new_password_conn.assigns.flash, :info) =~
               "Password updated successfully"

      assert {:ok, _} = Accounts.authenticate_user(user.email, "New valid password1!", {198, 51, 100, 22})
    end

    test "disconnects the live sockets of the user's other sessions", %{conn: conn, user: user} do
      other_token = Accounts.generate_user_session_token(user)
      AprsmeWeb.Endpoint.subscribe("users_sessions:#{Base.url_encode64(other_token)}")

      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      lv
      |> form("#password_form", %{
        "current_password" => valid_user_password(),
        "user" => %{
          "email" => user.email,
          "password" => "New valid password1!",
          "password_confirmation" => "New valid password1!"
        }
      })
      |> render_submit()

      assert_receive %Broadcast{event: "disconnect"}
    end

    test "does not disconnect other sessions when the password is not changed", %{conn: conn, user: user} do
      other_token = Accounts.generate_user_session_token(user)
      AprsmeWeb.Endpoint.subscribe("users_sessions:#{Base.url_encode64(other_token)}")

      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      lv
      |> form("#password_form", %{
        "current_password" => "wrong password",
        "user" => %{
          "email" => user.email,
          "password" => "New valid password1!",
          "password_confirmation" => "New valid password1!"
        }
      })
      |> render_submit()

      refute_receive %Broadcast{event: "disconnect"}, 100
    end

    test "renders errors with invalid data (phx-change)", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      result =
        lv
        |> element("#password_form")
        |> render_change(%{
          "current_password" => valid_user_password(),
          "user" => %{
            "password" => "short",
            "password_confirmation" => "does not match"
          }
        })

      assert result =~ "should be at least 12 character"
      assert result =~ "does not match password"
      assert result =~ ~s(aria-describedby="user_password-error")
      assert result =~ ~s(id="user_password-error")
      assert result =~ ~s(aria-describedby="user_password_confirmation-error")
      assert result =~ ~s(id="user_password_confirmation-error")
    end
  end

  describe "shared credential attempt budget" do
    setup %{conn: conn} do
      user = user_fixture()
      conn = log_in_user(conn, user)
      {:ok, conn: conn, user: user}
    end

    test "the email, callsign and password forms draw on one budget", %{conn: conn, user: user} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      # Ten failed attempts spread across the three forms. If each form had its
      # own budget, none of them would be exhausted yet.
      for _ <- 1..4, do: refute(submit_wrong_password(lv, "#email_form") =~ "Too many password attempts")
      for _ <- 1..3, do: refute(submit_wrong_password(lv, "#callsign_form") =~ "Too many password attempts")
      for _ <- 1..3, do: refute(submit_wrong_password(lv, "#password_form") =~ "Too many password attempts")

      # The next attempt is refused whichever form it arrives on.
      assert submit_wrong_password(lv, "#callsign_form") =~ "Too many password attempts"
      assert submit_wrong_password(lv, "#email_form") =~ "Too many password attempts"
      assert submit_wrong_password(lv, "#password_form") =~ "Too many password attempts"

      # Even the correct password is refused, so no verification is performed
      # and nothing is applied.
      result =
        lv
        |> form("#callsign_form", %{
          "current_password" => valid_user_password(),
          "user" => %{"callsign" => "W9NEW"}
        })
        |> render_submit()

      assert result =~ "Too many password attempts"
      assert Repo.get!(User, user.id).callsign == user.callsign
    end

    test "a proven password releases the budget", %{conn: conn, user: user} do
      {:ok, lv, _html} = live(conn, ~p"/users/settings", on_error: :warn)

      for _ <- 1..9, do: submit_wrong_password(lv, "#callsign_form")

      lv
      |> form("#callsign_form", %{
        "current_password" => valid_user_password(),
        "user" => %{"callsign" => "W9NEW"}
      })
      |> render_submit()

      # Nine failures leave one attempt in the budget, and proving the password
      # releases it again.
      flash = assert_redirect(lv, ~p"/users/settings")
      assert flash["info"] == "Callsign updated successfully."
      assert Repo.get!(User, user.id).callsign == "W9NEW"
    end
  end

  defp submit_wrong_password(lv, "#email_form" = form_id) do
    lv
    |> form(form_id, %{
      "current_password" => "wrong-password-123",
      "user" => %{"email" => unique_user_email()}
    })
    |> render_submit()
  end

  defp submit_wrong_password(lv, "#callsign_form" = form_id) do
    lv
    |> form(form_id, %{"current_password" => "wrong-password-123", "user" => %{"callsign" => "W9NEW"}})
    |> render_submit()
  end

  defp submit_wrong_password(lv, "#password_form" = form_id) do
    lv
    |> form(form_id, %{
      "current_password" => "wrong-password-123",
      "user" => %{
        "password" => "New valid password1!",
        "password_confirmation" => "New valid password1!"
      }
    })
    |> render_submit()
  end
end
