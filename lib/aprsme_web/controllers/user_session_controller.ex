defmodule AprsmeWeb.UserSessionController do
  @moduledoc false
  use AprsmeWeb, :controller

  alias Aprsme.Accounts
  alias AprsmeWeb.UserAuth

  def create(conn, %{"_action" => "password_updated"} = params) do
    conn
    |> put_session(:user_return_to, ~p"/users/settings")
    |> create(params, "Password updated successfully!")
  end

  def create(conn, params) do
    create(conn, params, "Welcome back!")
  end

  defp create(conn, %{"user" => user_params}, info) do
    %{"email" => email, "password" => password} = user_params

    case Accounts.authenticate_user(email, password) do
      {:ok, user} ->
        conn
        |> put_flash(:info, info)
        |> UserAuth.log_in_user(user, user_params)

      {:error, :unconfirmed} ->
        conn
        |> put_flash(
          :error,
          "You must confirm your email before logging in. Check your inbox or request a new confirmation link."
        )
        |> redirect(to: ~p"/users/confirm")

      {:error, :locked} ->
        conn
        |> put_flash(:error, "Too many failed login attempts. Your account is temporarily locked. Try again later.")
        |> put_flash(:email, String.slice(email, 0, 160))
        |> redirect(to: ~p"/users/log_in")

      {:error, :invalid_credentials} ->
        conn
        |> put_flash(:error, "Invalid email or password")
        |> put_flash(:email, String.slice(email, 0, 160))
        |> redirect(to: ~p"/users/log_in")
    end
  end

  def delete(conn, _params) do
    conn
    |> put_flash(:info, "Logged out successfully.")
    |> UserAuth.log_out_user()
  end
end
