defmodule AprsmeWeb.Plugs.NoStoreTest do
  use AprsmeWeb.ConnCase, async: true

  alias AprsmeWeb.Plugs.NoStore

  test "sets no-store cache headers" do
    conn = NoStore.call(build_conn(), [])

    assert get_resp_header(conn, "cache-control") == [
             "no-store, no-cache, must-revalidate, max-age=0"
           ]

    assert get_resp_header(conn, "pragma") == ["no-cache"]
    assert get_resp_header(conn, "expires") == ["0"]
  end
end
