defmodule AprsmeWeb.Plugs.SetLocaleTest do
  use AprsmeWeb.ConnCase, async: true

  alias AprsmeWeb.Plugs.SetLocale

  test "sets Spanish locale when Accept-Language header contains es", %{conn: conn} do
    conn
    |> Plug.Session.call(Plug.Session.init(store: :cookie, key: "_aprs_key", signing_salt: "test"))
    |> fetch_session()
    |> put_req_header("accept-language", "es-ES,es;q=0.9,en;q=0.8")
    |> SetLocale.call([])

    assert Gettext.get_locale(AprsmeWeb.Gettext) == "es"
  end

  test "sets English locale when Accept-Language header contains en", %{conn: conn} do
    conn
    |> Plug.Session.call(Plug.Session.init(store: :cookie, key: "_aprs_key", signing_salt: "test"))
    |> fetch_session()
    |> put_req_header("accept-language", "en-US,en;q=0.9,es;q=0.8")
    |> SetLocale.call([])

    assert Gettext.get_locale(AprsmeWeb.Gettext) == "en"
  end

  test "sets French locale when Accept-Language header contains fr", %{conn: conn} do
    conn
    |> Plug.Session.call(Plug.Session.init(store: :cookie, key: "_aprs_key", signing_salt: "test"))
    |> fetch_session()
    |> put_req_header("accept-language", "fr-FR,fr;q=0.9,en;q=0.8")
    |> SetLocale.call([])

    assert Gettext.get_locale(AprsmeWeb.Gettext) == "fr"
  end

  test "falls back to English when Accept-Language header contains unsupported locale", %{conn: conn} do
    conn
    |> Plug.Session.call(Plug.Session.init(store: :cookie, key: "_aprs_key", signing_salt: "test"))
    |> fetch_session()
    |> put_req_header("accept-language", "ja-JP,ja;q=0.9,en;q=0.8")
    |> SetLocale.call([])

    assert Gettext.get_locale(AprsmeWeb.Gettext) == "en"
  end

  test "falls back to English when no Accept-Language header is present", %{conn: conn} do
    conn
    |> Plug.Session.call(Plug.Session.init(store: :cookie, key: "_aprs_key", signing_salt: "test"))
    |> fetch_session()
    |> SetLocale.call([])

    assert Gettext.get_locale(AprsmeWeb.Gettext) == "en"
  end

  test "prefers first supported locale in Accept-Language header", %{conn: conn} do
    conn
    |> Plug.Session.call(Plug.Session.init(store: :cookie, key: "_aprs_key", signing_salt: "test"))
    |> fetch_session()
    |> put_req_header("accept-language", "fr-FR,es-ES,en-US;q=0.9")
    |> SetLocale.call([])

    assert Gettext.get_locale(AprsmeWeb.Gettext) == "fr"
  end

  test "does not rewrite the session when the locale is unchanged", %{conn: conn} do
    session = Plug.Session.init(store: :cookie, key: "_aprs_key", signing_salt: "test")
    secret = String.duplicate("a", 64)

    conn =
      conn
      |> request_with_seeded_locale(session, secret, "es")
      |> put_req_header("accept-language", "es-ES,es;q=0.9,en;q=0.8")
      |> SetLocale.call([])
      |> send_resp(200, "")

    # The session already held the resolved locale, so no cookie rewrite is
    # needed on an otherwise cacheable response.
    refute List.keymember?(conn.resp_headers, "set-cookie", 0)
    assert get_session(conn, :locale) == "es"
  end

  test "rewrites the session when the locale changes", %{conn: conn} do
    session = Plug.Session.init(store: :cookie, key: "_aprs_key", signing_salt: "test")

    conn =
      conn
      |> Map.put(:secret_key_base, String.duplicate("a", 64))
      |> Plug.Session.call(session)
      |> fetch_session()
      |> put_session(:locale, "en")
      |> put_req_header("accept-language", "es-ES,es;q=0.9,en;q=0.8")
      |> SetLocale.call([])
      |> send_resp(200, "")

    assert List.keymember?(conn.resp_headers, "set-cookie", 0)
    assert get_session(conn, :locale) == "es"
  end

  test "cookie-free responses declare themselves private and language-keyed", %{conn: conn} do
    session = Plug.Session.init(store: :cookie, key: "_aprs_key", signing_salt: "test")
    secret = String.duplicate("a", 64)

    conn =
      conn
      |> request_with_seeded_locale(session, secret, "en")
      |> put_req_header("accept-language", "en-US,en;q=0.9")
      |> SetLocale.call([])
      |> send_resp(200, "")

    # The session write is skipped, so the response leaves without a
    # Set-Cookie — which makes it storable by a shared cache. It must then
    # declare itself visitor-private: the body varies by Accept-Language and
    # embeds per-visitor LiveView session data (data-phx-session).
    refute List.keymember?(conn.resp_headers, "set-cookie", 0)
    assert get_resp_header(conn, "cache-control") == ["private"]
    assert get_resp_header(conn, "vary") == ["Accept-Language"]
  end

  # Round-trips a real signed session cookie through a first response and
  # replays it as a request cookie, so the second conn's session arrives
  # clean — only SetLocale itself could dirty it.
  defp request_with_seeded_locale(conn, session, secret, locale) do
    seeded =
      conn
      |> Map.put(:secret_key_base, secret)
      |> Plug.Session.call(session)
      |> fetch_session()
      |> put_session(:locale, locale)
      |> send_resp(200, "")

    [{"set-cookie", cookie} | _] = seeded.resp_headers
    cookie_value = cookie |> String.split(";") |> List.first()

    conn
    |> Map.put(:secret_key_base, secret)
    |> put_req_header("cookie", cookie_value)
    |> Plug.Session.call(session)
    |> fetch_session()
  end
end
