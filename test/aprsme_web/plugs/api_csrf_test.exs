defmodule AprsmeWeb.Plugs.ApiCSRFTest do
  use AprsmeWeb.ConnCase, async: true

  alias AprsmeWeb.Plugs.ApiCSRF

  test "rejects mutating requests with only the XMLHttpRequest header", %{conn: conn} do
    conn =
      conn
      |> Map.put(:method, "POST")
      |> init_test_session(%{})
      |> put_req_header("content-type", "application/json")
      |> put_req_header("x-requested-with", "XMLHttpRequest")
      |> ApiCSRF.call([])

    assert conn.halted
    assert conn.status == 403
  end

  test "rejects JSON requests with arbitrary bearer token", %{conn: conn} do
    conn =
      conn
      |> Map.put(:method, "POST")
      |> init_test_session(%{})
      |> put_req_header("content-type", "application/json")
      |> put_req_header("authorization", "Bearer definitely-not-valid")
      |> ApiCSRF.call([])

    assert conn.halted
    assert conn.status == 403
    assert Jason.decode!(conn.resp_body)["error"] == "CSRF protection failed"
  end

  test "allows GET requests without CSRF headers", %{conn: conn} do
    conn =
      conn
      |> init_test_session(%{})
      |> put_req_header("content-type", "text/plain")
      |> ApiCSRF.call([])

    refute conn.halted
  end

  test "rejects non-JSON POST requests without CSRF headers", %{conn: conn} do
    conn =
      conn
      |> Map.put(:method, "POST")
      |> init_test_session(%{})
      |> put_req_header("content-type", "text/plain")
      |> ApiCSRF.call([])

    assert conn.halted
    assert conn.status == 403
  end

  test "rejects JSON with utf-8 content type and only the XHR header", %{conn: conn} do
    conn =
      conn
      |> Map.put(:method, "POST")
      |> init_test_session(%{})
      |> put_req_header("content-type", "application/json; charset=utf-8")
      |> put_req_header("x-requested-with", "XMLHttpRequest")
      |> ApiCSRF.call([])

    assert conn.halted
    assert conn.status == 403
  end

  test "rejects JSON request with empty csrf-token header", %{conn: conn} do
    conn =
      conn
      |> Map.put(:method, "POST")
      |> init_test_session(%{})
      |> put_req_header("content-type", "application/json")
      |> put_req_header("x-csrf-token", "")
      |> ApiCSRF.call([])

    assert conn.halted
    assert conn.status == 403
  end

  test "rejects JSON request with token but no session token", %{conn: conn} do
    conn =
      conn
      |> Map.put(:method, "POST")
      |> init_test_session(%{})
      |> put_req_header("content-type", "application/json")
      |> put_req_header("x-csrf-token", "any-token")
      |> ApiCSRF.call([])

    assert conn.halted
  end

  test "rejects JSON request with mismatched csrf token", %{conn: conn} do
    conn =
      conn
      |> Map.put(:method, "POST")
      |> init_test_session(%{"_csrf_token" => "a-session-token"})
      |> put_req_header("content-type", "application/json")
      |> put_req_header("x-csrf-token", "wrong-token")
      |> ApiCSRF.call([])

    assert conn.halted
  end

  test "init/1 returns opts unchanged" do
    assert ApiCSRF.init([]) == []
    assert ApiCSRF.init(foo: :bar) == [foo: :bar]
  end

  test "allows JSON request with valid CSRF token", %{conn: conn} do
    # valid_state_and_csrf_token?/2 pairs the 24-byte session state with the
    # 56-byte masked client token — get_csrf_token/0 returns the latter, so
    # storing it in the session can never match. dump_state/0 is the real
    # session half of the pair.
    token = Plug.CSRFProtection.get_csrf_token()
    state = Plug.CSRFProtection.dump_state()

    conn =
      conn
      |> Map.put(:method, "POST")
      |> init_test_session(%{"_csrf_token" => state})
      |> put_req_header("content-type", "application/json")
      |> put_req_header("x-csrf-token", token)
      |> ApiCSRF.call([])

    refute conn.halted
  end

  test "rescue branch handles errors during token validation", %{conn: conn} do
    # Inject a non-binary session token to trigger the rescue clause.
    conn =
      conn
      |> Map.put(:method, "POST")
      |> init_test_session(%{"_csrf_token" => :not_a_binary})
      |> put_req_header("content-type", "application/json")
      |> put_req_header("x-csrf-token", "any")
      |> ApiCSRF.call([])

    assert conn.halted
    assert conn.status == 403
  end
end
