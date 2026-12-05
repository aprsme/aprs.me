defmodule AprsmeWeb.UserAuthTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures

  alias Aprsme.Accounts
  alias AprsmeWeb.UserAuth
  alias Phoenix.LiveView

  @remember_me_cookie "_aprs_web_user_remember_me"

  setup %{conn: conn} do
    conn =
      conn
      |> Map.replace!(:secret_key_base, AprsmeWeb.Endpoint.config(:secret_key_base))
      |> init_test_session(%{})
      |> Phoenix.ConnTest.fetch_flash()

    %{user: user_fixture(), conn: conn}
  end

  describe "log_in_user/3" do
    test "stores the user token in the session", %{conn: conn, user: user} do
      conn = UserAuth.log_in_user(conn, user)
      assert token = get_session(conn, :user_token)
      assert get_session(conn, :live_socket_id) == "users_sessions:#{Base.url_encode64(token)}"
      assert redirected_to(conn) == ~p"/"
      assert Accounts.get_user_by_session_token(token)
    end

    test "clears everything previously stored in the session", %{conn: conn, user: user} do
      conn = conn |> put_session(:to_be_removed, "value") |> UserAuth.log_in_user(user)
      refute get_session(conn, :to_be_removed)
    end

    test "redirects to the configured return_to", %{conn: conn, user: user} do
      conn = conn |> put_session(:user_return_to, "/hello") |> UserAuth.log_in_user(user)
      assert redirected_to(conn) == "/hello"
    end

    test "writes the remember_me cookie when requested", %{conn: conn, user: user} do
      conn = UserAuth.log_in_user(conn, user, %{"remember_me" => "true"})
      # Session holds the raw token; the cookie holds a signed version of it.
      assert %{value: signed_token, max_age: max_age} = conn.resp_cookies[@remember_me_cookie]
      assert signed_token != get_session(conn, :user_token)
      assert max_age == 60 * 60 * 24 * 60
      assert conn.resp_cookies[@remember_me_cookie].secure
      assert conn.resp_cookies[@remember_me_cookie].http_only
    end
  end

  describe "log_out_user/1" do
    test "erases session and cookies", %{conn: conn, user: user} do
      user_token = Accounts.generate_user_session_token(user)

      conn =
        conn
        |> put_session(:user_token, user_token)
        |> put_req_cookie(@remember_me_cookie, user_token)
        |> fetch_cookies()
        |> UserAuth.log_out_user()

      refute get_session(conn, :user_token)
      refute conn.cookies[@remember_me_cookie]
      assert %{max_age: 0} = conn.resp_cookies[@remember_me_cookie]
      assert redirected_to(conn) == ~p"/"
      refute Accounts.get_user_by_session_token(user_token)
    end

    test "broadcasts to the given live_socket_id", %{conn: conn} do
      live_socket_id = "users_sessions:abcdef-token"
      AprsmeWeb.Endpoint.subscribe(live_socket_id)

      conn
      |> put_session(:live_socket_id, live_socket_id)
      |> UserAuth.log_out_user()

      assert_receive %Phoenix.Socket.Broadcast{event: "disconnect", topic: ^live_socket_id}
    end

    test "works even if the user is already logged out", %{conn: conn} do
      conn = conn |> fetch_cookies() |> UserAuth.log_out_user()
      refute get_session(conn, :user_token)
      assert %{max_age: 0} = conn.resp_cookies[@remember_me_cookie]
      assert redirected_to(conn) == ~p"/"
    end
  end

  describe "fetch_current_user/2" do
    test "authenticates a user from the session", %{conn: conn, user: user} do
      user_token = Accounts.generate_user_session_token(user)
      conn = conn |> put_session(:user_token, user_token) |> UserAuth.fetch_current_user([])
      assert conn.assigns.current_user.id == user.id
    end

    test "authenticates a user from the remember_me cookie", %{conn: conn, user: user} do
      logged_in_conn =
        conn |> fetch_cookies() |> UserAuth.log_in_user(user, %{"remember_me" => "true"})

      signed_token = logged_in_conn.resp_cookies[@remember_me_cookie].value

      conn =
        conn
        |> put_req_cookie(@remember_me_cookie, signed_token)
        |> UserAuth.fetch_current_user([])

      assert conn.assigns.current_user.id == user.id
      assert get_session(conn, :user_token)
    end

    test "does not authenticate without a valid token", %{conn: conn} do
      _ = UserAuth.fetch_current_user(conn, [])
      conn = UserAuth.fetch_current_user(conn, [])
      refute get_session(conn, :user_token)
      refute conn.assigns.current_user
    end
  end

  describe "on_mount :mount_current_user" do
    test "assigns current_user based on a valid user_token", %{conn: conn, user: user} do
      user_token = Accounts.generate_user_session_token(user)
      session = conn |> put_session(:user_token, user_token) |> get_session()

      {:cont, updated_socket} =
        UserAuth.on_mount(:mount_current_user, %{}, session, %LiveView.Socket{})

      assert updated_socket.assigns.current_user.id == user.id
    end

    test "assigns nil to current_user assign if no valid user_token is given" do
      session = %{"user_token" => "invalid-token"}

      {:cont, updated_socket} =
        UserAuth.on_mount(:mount_current_user, %{}, session, %LiveView.Socket{})

      assert is_nil(updated_socket.assigns.current_user)
    end

    test "assigns nil to current_user assign if no user_token is in the session" do
      session = %{}

      {:cont, updated_socket} =
        UserAuth.on_mount(:mount_current_user, %{}, session, %LiveView.Socket{})

      assert is_nil(updated_socket.assigns.current_user)
    end
  end

  describe "on_mount :ensure_authenticated" do
    test "authenticates a user based on a user_token", %{conn: conn, user: user} do
      user_token = Accounts.generate_user_session_token(user)
      session = conn |> put_session(:user_token, user_token) |> get_session()

      {:cont, updated_socket} =
        UserAuth.on_mount(:ensure_authenticated, %{}, session, %LiveView.Socket{})

      assert updated_socket.assigns.current_user.id == user.id
    end

    test "redirects to login page if no user_token is found", %{conn: conn} do
      session = get_session(conn)

      socket = %LiveView.Socket{
        endpoint: AprsmeWeb.Endpoint,
        assigns: %{__changed__: %{}, flash: %{}}
      }

      {:halt, updated_socket} =
        UserAuth.on_mount(:ensure_authenticated, %{}, session, socket)

      assert updated_socket.assigns.current_user == nil
    end

    test "redirects unconfirmed users to the confirmation page", %{conn: conn} do
      user = unconfirmed_user_fixture()
      user_token = Accounts.generate_user_session_token(user)
      session = conn |> put_session(:user_token, user_token) |> get_session()

      socket = %LiveView.Socket{
        endpoint: AprsmeWeb.Endpoint,
        assigns: %{__changed__: %{}, flash: %{}}
      }

      {:halt, updated_socket} =
        UserAuth.on_mount(:ensure_authenticated, %{}, session, socket)

      assert updated_socket.assigns.current_user.id == user.id
    end
  end

  describe "on_mount :ensure_authenticated redirects" do
    defp redirect_socket do
      %LiveView.Socket{endpoint: AprsmeWeb.Endpoint, assigns: %{__changed__: %{}, flash: %{}}}
    end

    test "sends an anonymous visitor to the login page with an error flash", %{conn: conn} do
      {:halt, socket} = UserAuth.on_mount(:ensure_authenticated, %{}, get_session(conn), redirect_socket())

      assert socket.redirected == {:redirect, %{to: "/users/log_in", status: 302}}
      assert socket.assigns.flash == %{"error" => "You must log in to access this page."}
    end

    test "sends an unconfirmed user to the confirmation page with an error flash", %{conn: conn} do
      token = Accounts.generate_user_session_token(unconfirmed_user_fixture())
      session = conn |> put_session(:user_token, token) |> get_session()

      {:halt, socket} = UserAuth.on_mount(:ensure_authenticated, %{}, session, redirect_socket())

      assert socket.redirected == {:redirect, %{to: "/users/confirm", status: 302}}
      assert socket.assigns.flash == %{"error" => "You must confirm your email before continuing."}
    end
  end

  describe "on_mount :ensure_admin" do
    test "continues for an administrator and assigns the user", %{conn: conn, user: user} do
      {:ok, admin} = Accounts.set_user_role(user, :admin)
      token = Accounts.generate_user_session_token(admin)
      session = conn |> put_session(:user_token, token) |> get_session()

      {:cont, socket} = UserAuth.on_mount(:ensure_admin, %{}, session, redirect_socket())

      assert socket.assigns.current_user.id == admin.id
      assert socket.redirected == nil
    end

    test "halts a regular user and redirects home with an error flash", %{conn: conn, user: user} do
      token = Accounts.generate_user_session_token(user)
      session = conn |> put_session(:user_token, token) |> get_session()

      {:halt, socket} = UserAuth.on_mount(:ensure_admin, %{}, session, redirect_socket())

      assert socket.assigns.current_user.id == user.id
      assert socket.redirected == {:redirect, %{to: "/", status: 302}}
      assert socket.assigns.flash == %{"error" => "Administrator access is required."}
    end

    test "halts an anonymous visitor and redirects home", %{conn: conn} do
      {:halt, socket} = UserAuth.on_mount(:ensure_admin, %{}, get_session(conn), redirect_socket())

      assert socket.assigns.current_user == nil
      assert socket.redirected == {:redirect, %{to: "/", status: 302}}
    end
  end

  describe "on_mount :redirect_if_user_is_authenticated" do
    test "redirects if there is an authenticated user", %{conn: conn, user: user} do
      user_token = Accounts.generate_user_session_token(user)
      session = conn |> put_session(:user_token, user_token) |> get_session()

      assert {:halt, _updated_socket} =
               UserAuth.on_mount(
                 :redirect_if_user_is_authenticated,
                 %{},
                 session,
                 %LiveView.Socket{}
               )
    end

    test "does NOT redirect if there is no authenticated user" do
      session = %{}

      assert {:cont, _updated_socket} =
               UserAuth.on_mount(
                 :redirect_if_user_is_authenticated,
                 %{},
                 session,
                 %LiveView.Socket{}
               )
    end
  end

  describe "redirect_if_user_is_authenticated/2" do
    test "redirects authenticated users and halts", %{conn: conn, user: user} do
      conn = conn |> assign(:current_user, user) |> UserAuth.redirect_if_user_is_authenticated([])
      assert conn.halted
      assert redirected_to(conn) == ~p"/"
    end

    test "does not redirect when no user is logged in", %{conn: conn} do
      conn = UserAuth.redirect_if_user_is_authenticated(conn, [])
      refute conn.halted
      refute conn.status
    end
  end

  describe "require_authenticated_user/2" do
    test "redirects anonymous users to the login page with flash and return_to", %{conn: conn} do
      conn =
        conn
        |> Map.replace!(:request_path, "/foo?bar")
        |> Map.replace!(:method, "GET")
        |> UserAuth.require_authenticated_user([])

      assert conn.halted
      assert redirected_to(conn) == ~p"/users/log_in"
      assert Phoenix.Flash.get(conn.assigns.flash, :error) == "You must log in to access this page."
    end

    test "does not store return_to for non-GET requests", %{conn: conn} do
      conn =
        conn
        |> Map.replace!(:request_path, "/foo?bar")
        |> Map.replace!(:method, "POST")
        |> UserAuth.require_authenticated_user([])

      assert conn.halted
      assert redirected_to(conn) == ~p"/users/log_in"
      refute get_session(conn, :user_return_to)
    end

    test "does not redirect authenticated users", %{conn: conn, user: user} do
      conn = conn |> assign(:current_user, user) |> UserAuth.require_authenticated_user([])
      refute conn.halted
      refute conn.status
    end

    test "redirects unconfirmed users to the confirmation page", %{conn: conn} do
      user = unconfirmed_user_fixture()
      conn = conn |> assign(:current_user, user) |> UserAuth.require_authenticated_user([])

      assert conn.halted
      assert redirected_to(conn) == ~p"/users/confirm"
      assert Phoenix.Flash.get(conn.assigns.flash, :error) =~ "confirm your email"
    end
  end

  describe "require_admin_user/2" do
    test "allows administrators", %{conn: conn, user: user} do
      admin = %{user | role: :admin}
      conn = conn |> assign(:current_user, admin) |> UserAuth.require_admin_user([])
      refute conn.halted
    end

    test "forbids regular users", %{conn: conn, user: user} do
      conn = conn |> assign(:current_user, user) |> UserAuth.require_admin_user([])
      assert conn.halted
      assert conn.status == 403
    end
  end
end
