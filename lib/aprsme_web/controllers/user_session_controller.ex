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

  defp create(conn, %{"user" => %{"email" => email, "password" => password} = user_params}, info)
       when is_binary(email) and is_binary(password) do
    # conn.remote_ip is the resolved client address — AprsmeWeb.Plugs.RemoteIp
    # runs in the endpoint, ahead of the router.
    case Accounts.authenticate_user(email, password, conn.remote_ip) do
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

      # Wrong password, unknown address and throttled source all land here with
      # one response, so the reply reveals neither account existence nor
      # throttle state.
      {:error, :invalid_credentials} ->
        conn
        |> put_flash(:error, "Invalid email or password")
        |> put_flash(:email, String.slice(email, 0, 160))
        |> redirect(to: ~p"/users/log_in")
    end
  end

  defp create(conn, _params, _info) do
    # Non-string email/password (e.g. nested params) never reaches Accounts.
    send_resp(conn, :bad_request, "Invalid login parameters")
  end

  def delete(conn, _params) do
    conn
    |> put_flash(:info, "Logged out successfully.")
    |> UserAuth.log_out_user()
  end
end
