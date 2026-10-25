defmodule AprsmeWeb.UserResetPasswordLiveTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures
  import Phoenix.LiveViewTest

  alias Aprsme.Accounts

  setup do
    user = user_fixture()

    token =
      extract_user_token(fn url ->
        Accounts.deliver_user_reset_password_instructions(user, url)
      end)

    %{token: token, user: user}
  end

  describe "Reset password page" do
    test "renders reset password with valid token", %{conn: conn, token: token} do
      {:ok, _lv, html} = live(conn, ~p"/users/reset_password/#{token}", on_error: :warn)
      assert html =~ "Reset Password"

      for id <- ["user_password", "user_password_confirmation"] do
        assert html =~ ~s(for="#{id}")
        assert length(Regex.scan(~r/id="#{id}"/, html)) == 1
      end

      refute html =~ ~s(aria-invalid="true")
    end

    test "does not render reset password with invalid token", %{conn: conn} do
      {:error, {:redirect, to}} = live(conn, ~p"/users/reset_password/invalid", on_error: :warn)

      assert to == %{
               flash: %{"error" => "Reset password link is invalid or it has expired."},
               to: "/"
             }
    end

    test "validate event re-renders the form", %{conn: conn, token: token} do
      {:ok, lv, _html} = live(conn, ~p"/users/reset_password/#{token}", on_error: :warn)

      result =
        lv
        |> element("#reset_password_form")
        |> render_change(user: %{"password" => "secret12", "password_confirmation" => "secret123456"})

      # The validate event runs without raising and the form is re-rendered.
      assert result =~ "Reset Password"
    end
  end

  describe "Reset Password" do
    test "resets password once", %{conn: conn, token: token, user: user} do
      {:ok, lv, _html} = live(conn, ~p"/users/reset_password/#{token}", on_error: :warn)

      {:ok, conn} =
        lv
        |> form("#reset_password_form",
          user: %{
            "password" => "New valid password1!",
            "password_confirmation" => "New valid password1!"
          }
        )
        |> render_submit()
        |> follow_redirect(conn, ~p"/users/log_in")

      refute get_session(conn, :user_token)
      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "Password reset successfully"
      assert {:ok, _} = Accounts.authenticate_user(user.email, "New valid password1!", {198, 51, 100, 21})
    end

    test "disconnects live sockets opened with the old credentials", %{conn: conn, token: token, user: user} do
      session_token = Accounts.generate_user_session_token(user)
      AprsmeWeb.Endpoint.subscribe("users_sessions:#{Base.url_encode64(session_token)}")

      {:ok, lv, _html} = live(conn, ~p"/users/reset_password/#{token}", on_error: :warn)

      lv
      |> form("#reset_password_form",
        user: %{
          "password" => "New valid password1!",
          "password_confirmation" => "New valid password1!"
        }
      )
      |> render_submit()

      assert_receive %Phoenix.Socket.Broadcast{event: "disconnect"}
      refute Accounts.get_user_by_session_token(session_token)
    end

    test "does not reset password on invalid data", %{conn: conn, token: token} do
      {:ok, lv, _html} = live(conn, ~p"/users/reset_password/#{token}", on_error: :warn)

      result =
        lv
        |> form("#reset_password_form",
          user: %{
            "password" => "too short",
            "password_confirmation" => "does not match"
          }
        )
        |> render_submit()

      # The summary banner is announced, and each failing field now points at
      # its own error message.
      assert result =~ "Reset Password"
      assert result =~ "Oops, something went wrong!"
      assert result =~ ~s(<div role="alert" class="rounded-md bg-red-50 p-4)
      assert result =~ ~s(aria-invalid="true")
      assert result =~ ~s(aria-describedby="user_password-error")
      assert result =~ ~s(id="user_password-error")
      assert result =~ ~s(aria-describedby="user_password_confirmation-error")
      assert result =~ ~s(id="user_password_confirmation-error")
    end
  end
end
