defmodule AprsmeWeb.UserSessionControllerTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures
  import Aprsme.RateWindow

  setup do
    %{user: user_fixture()}
  end

  describe "POST /users/log_in" do
    test "logs the user in", %{conn: conn, user: user} do
      conn =
        post(conn, ~p"/users/log_in", %{
          "user" => %{"email" => user.email, "password" => valid_user_password()}
        })

      assert get_session(conn, :user_token)
      assert redirected_to(conn) == ~p"/"
    end

    test "logs the user in with remember me", %{conn: conn, user: user} do
      conn =
        post(conn, ~p"/users/log_in", %{
          "user" => %{
            "email" => user.email,
            "password" => valid_user_password(),
            "remember_me" => "true"
          }
        })

      assert conn.resp_cookies["_aprs_web_user_remember_me"]
      assert redirected_to(conn) == ~p"/"
    end

    test "logs the user in with return to", %{conn: conn, user: user} do
      conn =
        conn
        |> init_test_session(user_return_to: "/foo/bar")
        |> post(~p"/users/log_in", %{
          "user" => %{
            "email" => user.email,
            "password" => valid_user_password()
          }
        })

      assert redirected_to(conn) == "/foo/bar"
      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "Welcome back!"
    end

    test "login following password update", %{conn: conn, user: user} do
      conn =
        conn
        |> init_test_session(%{})
        |> post(~p"/users/log_in", %{
          "_action" => "password_updated",
          "user" => %{
            "email" => user.email,
            "password" => valid_user_password()
          }
        })

      assert redirected_to(conn) == ~p"/users/settings"
      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "Password updated successfully!"
    end

    test "redirects to login page with invalid credentials", %{conn: conn, user: user} do
      conn =
        post(conn, ~p"/users/log_in", %{
          "user" => %{"email" => user.email, "password" => "invalid_password"}
        })

      assert Phoenix.Flash.get(conn.assigns.flash, :error) == "Invalid email or password"
      assert redirected_to(conn) == ~p"/users/log_in"
    end

    test "does not log in an unconfirmed user", %{conn: conn} do
      user = unconfirmed_user_fixture()

      conn =
        post(conn, ~p"/users/log_in", %{
          "user" => %{"email" => user.email, "password" => valid_user_password()}
        })

      refute get_session(conn, :user_token)
      assert redirected_to(conn) == ~p"/users/confirm"
      assert Phoenix.Flash.get(conn.assigns.flash, :error) =~ "confirm your email"
    end

    test "a throttled source gets the same response as a wrong password", %{conn: conn, user: user} do
      # Ten failures exhaust this source's budget for this account.
      for _ <- 1..10 do
        post(conn, ~p"/users/log_in", %{
          "user" => %{"email" => user.email, "password" => "wrong_password"}
        })
      end

      throttled =
        post(conn, ~p"/users/log_in", %{
          "user" => %{"email" => user.email, "password" => valid_user_password()}
        })

      refute get_session(throttled, :user_token)
      assert redirected_to(throttled) == ~p"/users/log_in"

      # Identical to a plain wrong password: no "locked" wording, nothing that
      # separates throttle state from bad credentials.
      assert Phoenix.Flash.get(throttled.assigns.flash, :error) == "Invalid email or password"
    end

    test "registered and unknown addresses are indistinguishable", %{conn: conn, user: user} do
      registered =
        post(conn, ~p"/users/log_in", %{
          "user" => %{"email" => user.email, "password" => "wrong_password"}
        })

      unknown =
        post(conn, ~p"/users/log_in", %{
          "user" => %{"email" => "nobody@example.com", "password" => "wrong_password"}
        })

      assert redirected_to(registered) == redirected_to(unknown)

      assert Phoenix.Flash.get(registered.assigns.flash, :error) ==
               Phoenix.Flash.get(unknown.assigns.flash, :error)
    end

    test "repeated failures never deny the owner from another address", %{conn: conn, user: user} do
      # An attacker burns the whole budget for their own address.
      for _ <- 1..12 do
        post(conn, ~p"/users/log_in", %{
          "user" => %{"email" => user.email, "password" => "wrong_password"}
        })
      end

      owner =
        build_conn()
        |> Map.put(:remote_ip, {203, 0, 113, 44})
        |> post(~p"/users/log_in", %{
          "user" => %{"email" => user.email, "password" => valid_user_password()}
        })

      assert get_session(owner, :user_token)
      assert redirected_to(owner) == ~p"/"
    end

    test "rejects non-string credentials with 400 instead of crashing", %{conn: conn} do
      # urlencoded `user[email][]=x` decodes to a list; the credential branch
      # must not pattern-match it into Accounts.authenticate_user/3.
      conn =
        post(conn, ~p"/users/log_in", %{
          "user" => %{"email" => ["a@example.com"], "password" => "whatever"}
        })

      assert conn.status == 400
    end
  end

  describe "DELETE /users/log_out" do
    test "logs the user out", %{conn: conn, user: user} do
      conn = conn |> log_in_user(user) |> delete(~p"/users/log_out")
      assert redirected_to(conn) == ~p"/"
      refute get_session(conn, :user_token)
      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "Logged out successfully"
    end

    test "succeeds even if the user is not logged in", %{conn: conn} do
      conn = delete(conn, ~p"/users/log_out")
      assert redirected_to(conn) == ~p"/"
      refute get_session(conn, :user_token)
      assert Phoenix.Flash.get(conn.assigns.flash, :info) =~ "Logged out successfully"
    end
  end

  describe "end-to-end rate limit on auth route" do
    setup :avoid_rate_window_rollover

    test "POST /users/log_in returns 429 after exceeding auth rate limit", %{conn: conn, user: user} do
      # The :auth pipeline limits to 20 requests per minute with prefix "auth_rate_limit"
      results =
        Enum.map(1..25, fn _i ->
          post(conn, ~p"/users/log_in", %{"user" => %{"email" => user.email, "password" => "wrong_password"}})
        end)

      # At least one of the later requests should return 429
      assert Enum.any?(results, &(&1.status == 429))
    end
  end
end
