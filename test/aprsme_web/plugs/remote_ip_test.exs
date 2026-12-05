defmodule AprsmeWeb.Plugs.RemoteIpTest do
  use AprsmeWeb.ConnCase, async: true

  alias AprsmeWeb.Plugs.RemoteIp

  describe "trust gating" do
    test "trusted peer (within CIDR) gets forwarded IP from X-Forwarded-For", %{conn: conn} do
      opts = RemoteIp.init(trusted_proxies: ["10.0.0.0/8"])

      conn =
        %{conn | remote_ip: {10, 0, 0, 1}}
        |> put_req_header("x-forwarded-for", "203.0.113.50")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {203, 0, 113, 50}
    end

    test "untrusted peer (outside CIDR) gets TCP peer IP, ignoring X-Forwarded-For", %{conn: conn} do
      opts = RemoteIp.init(trusted_proxies: ["10.0.0.0/8"])

      conn =
        %{conn | remote_ip: {1, 2, 3, 4}}
        |> put_req_header("x-forwarded-for", "203.0.113.50")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {1, 2, 3, 4}
    end

    test "untrusted peer ignores CF-Connecting-IP header", %{conn: conn} do
      opts = RemoteIp.init(trusted_proxies: ["10.0.0.0/8"])

      conn =
        %{conn | remote_ip: {1, 2, 3, 4}}
        |> put_req_header("cf-connecting-ip", "203.0.113.50")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {1, 2, 3, 4}
    end

    test "CF-Connecting-IP respected when peer is trusted", %{conn: conn} do
      opts = RemoteIp.init(trusted_proxies: ["10.0.0.0/8"])

      conn =
        %{conn | remote_ip: {10, 0, 0, 1}}
        |> put_req_header("cf-connecting-ip", "203.0.113.50")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {203, 0, 113, 50}
    end

    test "forged leftmost X-Forwarded-For entry is ignored (right-to-left resolution)", %{conn: conn} do
      opts = RemoteIp.init(trusted_proxies: ["10.0.0.0/8"])

      conn =
        %{conn | remote_ip: {10, 0, 0, 1}}
        |> put_req_header("x-forwarded-for", "203.0.113.50, 198.51.100.25")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {198, 51, 100, 25}
    end

    test "trusted IPv6 peer gets IPv6 from header", %{conn: conn} do
      opts = RemoteIp.init(trusted_proxies: ["2001:db8::/32"])

      conn =
        %{conn | remote_ip: {8193, 3512, 0, 0, 0, 0, 0, 1}}
        |> put_req_header("cf-connecting-ip", "2001:db8::2")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {8193, 3512, 0, 0, 0, 0, 0, 2}
    end

    test "untrusted IPv6 peer keeps its own IP", %{conn: conn} do
      untrusted_ip = {0, 0, 0, 0, 0, 0, 0, 1}
      opts = RemoteIp.init(trusted_proxies: ["2001:db8::/32"])

      conn =
        %{conn | remote_ip: untrusted_ip}
        |> put_req_header("x-forwarded-for", "2001:db8::2")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == untrusted_ip
    end

    test "malformed header value does not crash on untrusted peer", %{conn: conn} do
      opts = RemoteIp.init(trusted_proxies: ["10.0.0.0/8"])

      conn =
        %{conn | remote_ip: {1, 2, 3, 4}}
        |> put_req_header("cf-connecting-ip", "not-an-ip")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {1, 2, 3, 4}
    end

    test "malformed header value does not crash on trusted peer", %{conn: conn} do
      opts = RemoteIp.init(trusted_proxies: ["10.0.0.0/8"])

      conn =
        %{conn | remote_ip: {10, 0, 0, 1}}
        |> put_req_header("cf-connecting-ip", "not-an-ip")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {10, 0, 0, 1}
    end

    test "no trusted proxies configured means no peer is trusted", %{conn: conn} do
      opts = RemoteIp.init(trusted_proxies: [])

      conn =
        %{conn | remote_ip: {10, 0, 0, 1}}
        |> put_req_header("x-forwarded-for", "203.0.113.50")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {10, 0, 0, 1}
    end
  end

  describe "call/2 with default trusted proxies (local host)" do
    # build_conn() defaults remote_ip to {127, 0, 0, 1} which is trusted
    # by the default test config (127.0.0.0/8, ::1/128).

    test "sets remote_ip from CF-Connecting-IP header", %{conn: conn} do
      opts = RemoteIp.init([])

      conn =
        conn
        |> put_req_header("cf-connecting-ip", "203.0.113.50")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {203, 0, 113, 50}
    end

    test "sets remote_ip from X-Forwarded-For when CF header missing", %{conn: conn} do
      opts = RemoteIp.init([])

      conn =
        conn
        |> put_req_header("x-forwarded-for", "198.51.100.25")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {198, 51, 100, 25}
    end

    test "prefers X-Forwarded-For over CF-Connecting-IP", %{conn: conn} do
      opts = RemoteIp.init([])

      conn =
        conn
        |> put_req_header("cf-connecting-ip", "203.0.113.50")
        |> put_req_header("x-forwarded-for", "198.51.100.25")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {198, 51, 100, 25}
    end

    test "handles IPv6 addresses", %{conn: conn} do
      opts = RemoteIp.init([])

      conn =
        conn
        |> put_req_header("cf-connecting-ip", "2001:db8::1")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {8193, 3512, 0, 0, 0, 0, 0, 1}
    end

    test "leaves remote_ip unchanged when no proxy headers present", %{conn: conn} do
      original_ip = conn.remote_ip
      opts = RemoteIp.init([])

      conn = RemoteIp.call(conn, opts)

      assert conn.remote_ip == original_ip
    end

    test "leaves remote_ip unchanged when header contains invalid IP", %{conn: conn} do
      original_ip = conn.remote_ip
      opts = RemoteIp.init([])

      conn =
        conn
        |> put_req_header("cf-connecting-ip", "not-an-ip")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == original_ip
    end

    test "trims whitespace from IP addresses", %{conn: conn} do
      opts = RemoteIp.init([])

      conn =
        conn
        |> put_req_header("cf-connecting-ip", " 203.0.113.50 ")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {203, 0, 113, 50}
    end

    test "resolves client from X-Forwarded-For chain right-to-left, skipping trusted proxies", %{conn: conn} do
      opts = RemoteIp.init([])

      conn =
        conn
        |> put_req_header("x-forwarded-for", "203.0.113.50, 127.0.0.1")
        |> RemoteIp.call(opts)

      assert conn.remote_ip == {203, 0, 113, 50}
    end
  end

  describe "call/2 logger metadata" do
    setup do
      Logger.reset_metadata()
      :ok
    end

    test "tags the process with the resolved client address and user agent", %{conn: conn} do
      conn =
        conn
        |> put_req_header("cf-connecting-ip", "203.0.113.50")
        |> put_req_header("user-agent", "TestAgent/1.0")
        |> RemoteIp.call(RemoteIp.init([]))

      assert conn.remote_ip == {203, 0, 113, 50}
      assert Logger.metadata()[:remote_ip] == "203.0.113.50"
      assert Logger.metadata()[:user_agent] == "TestAgent/1.0"
    end

    test "uses '-' when the request has no user agent", %{conn: conn} do
      RemoteIp.call(conn, RemoteIp.init([]))

      assert Logger.metadata()[:user_agent] == "-"
    end

    test "formats an IPv6 client address", %{conn: conn} do
      conn
      |> put_req_header("cf-connecting-ip", "2001:db8::1")
      |> RemoteIp.call(RemoteIp.init([]))

      assert Logger.metadata()[:remote_ip] == "2001:db8::1"
    end
  end

  describe "CDN hops" do
    # ingress = 10.0.0.0/8 (ours); CDN = 103.21.244.0/22 (shared with every CDN customer)
    @opts [trusted_proxies: ["10.0.0.0/8"], cdn_proxies: ["103.21.244.0/22"]]

    defp via_ingress(conn), do: %{conn | remote_ip: {10, 0, 0, 1}}

    test "a request relayed from inside the CDN ranges uses CF-Connecting-IP, not a forged XFF entry", %{conn: conn} do
      # Worker-style: the request originates from a CDN address, so the CDN
      # (not the client) appended 103.21.244.7 and the client chose "forged".
      conn =
        conn
        |> via_ingress()
        |> put_req_header("x-forwarded-for", "203.0.113.9, 103.21.244.7")
        |> put_req_header("cf-connecting-ip", "198.51.100.4")
        |> RemoteIp.call(RemoteIp.init(@opts))

      assert conn.remote_ip == {198, 51, 100, 4}
    end

    test "the ingress hop is skipped before the CDN hop is recognised", %{conn: conn} do
      conn =
        conn
        |> via_ingress()
        |> put_req_header("x-forwarded-for", "203.0.113.9, 103.21.244.7, 10.0.0.2")
        |> put_req_header("cf-connecting-ip", "198.51.100.4")
        |> RemoteIp.call(RemoteIp.init(@opts))

      assert conn.remote_ip == {198, 51, 100, 4}
    end

    test "without a usable CF-Connecting-IP the CDN hop is skipped, never used as the client", %{conn: conn} do
      opts = RemoteIp.init(@opts)

      missing =
        conn |> via_ingress() |> put_req_header("x-forwarded-for", "203.0.113.9, 103.21.244.7") |> RemoteIp.call(opts)

      invalid =
        conn
        |> via_ingress()
        |> put_req_header("x-forwarded-for", "203.0.113.9, 103.21.244.7")
        |> put_req_header("cf-connecting-ip", "not-an-ip")
        |> RemoteIp.call(opts)

      # `missing` is also what a WebSocket upgrade looks like: only x-* headers
      # reach it. The walk continues to the address next to the edge — never the shared
      # edge address, which would pool every CDN user into one rate-limit key.
      assert missing.remote_ip == {203, 0, 113, 9}
      assert invalid.remote_ip == {203, 0, 113, 9}
    end

    test "a client behind the CDN with an honest XFF chain still resolves to that client", %{conn: conn} do
      conn =
        conn
        |> via_ingress()
        |> put_req_header("x-forwarded-for", "203.0.113.50")
        |> RemoteIp.call(RemoteIp.init(@opts))

      assert conn.remote_ip == {203, 0, 113, 50}
    end

    test "a CDN-address peer is trusted to forward headers", %{conn: conn} do
      conn =
        %{conn | remote_ip: {103, 21, 244, 7}}
        |> put_req_header("x-forwarded-for", "203.0.113.50")
        |> RemoteIp.call(RemoteIp.init(@opts))

      assert conn.remote_ip == {203, 0, 113, 50}
    end
  end

  describe "trusted_peer?/1" do
    # Reads config :aprsme, AprsmeWeb.Plugs.RemoteIp, trusted_proxies: ["127.0.0.0/8", "::1/128"]
    # from config/test.exs.
    test "returns true for an IPv4 peer within the configured trusted CIDRs" do
      assert RemoteIp.trusted_peer?({127, 0, 0, 1})
    end

    test "returns true for the IPv6 loopback peer within the configured trusted CIDRs" do
      assert RemoteIp.trusted_peer?({0, 0, 0, 0, 0, 0, 0, 1})
    end

    test "returns false for a peer outside the configured trusted CIDRs" do
      refute RemoteIp.trusted_peer?({8, 8, 8, 8})
    end
  end
end
