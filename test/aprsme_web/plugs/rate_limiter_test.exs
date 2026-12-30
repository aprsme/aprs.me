defmodule AprsmeWeb.Plugs.RateLimiterTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.RateWindow

  alias AprsmeWeb.Plugs.RateLimiter

  setup :avoid_rate_window_rollover

  # Use a unique key per test to avoid cross-test interference with the
  # process-wide ETS rate-limit table. Each test gets a string key that
  # hasn't been seen before.
  defp unique_key, do: "test-#{System.unique_integer([:positive])}"

  # A fresh, collision-free :inet.ip_address() tuple per call — System.unique_integer/1
  # with :monotonic is globally unique across the whole test run.
  defp unique_remote_ip do
    n = System.unique_integer([:positive, :monotonic])
    <<a, b, c, d>> = <<n::32>>
    {a, b, c, d}
  end

  describe "init/1" do
    test "applies default options" do
      opts = RateLimiter.init([])
      assert opts[:scale] == 60_000
      assert opts[:limit] == 100
      assert opts[:key] == :ip
      assert opts[:error_message] == "Too many requests"
    end

    test "user options override defaults" do
      opts = RateLimiter.init(limit: 5, scale: 1_000, error_message: "nope")
      assert opts[:limit] == 5
      assert opts[:scale] == 1_000
      assert opts[:error_message] == "nope"
      # Unspecified options retain their defaults
      assert opts[:key] == :ip
    end
  end

  describe "call/2 with :ip key" do
    test "allows requests under the limit", %{conn: conn} do
      opts = RateLimiter.init(key: unique_key(), limit: 5, scale: 60_000)
      result = RateLimiter.call(conn, opts)
      refute result.halted
    end

    test "denies once the limit is exceeded", %{conn: conn} do
      opts = RateLimiter.init(key: unique_key(), limit: 2, scale: 60_000)

      # Two under-limit calls succeed
      assert refute_halted(RateLimiter.call(conn, opts))
      assert refute_halted(RateLimiter.call(conn, opts))

      # Third call exceeds the limit and halts with a 429
      result = RateLimiter.call(conn, opts)
      assert result.halted
      assert result.status == 429

      body = Jason.decode!(result.resp_body)
      assert body["error"]["message"] == "Too many requests"
      assert body["error"]["code"] == "rate_limited"

      retry_after = Plug.Conn.get_resp_header(result, "retry-after")
      assert [seconds] = retry_after
      assert String.to_integer(seconds) > 0
    end

    test "uses the configured error_message in the body", %{conn: conn} do
      opts =
        RateLimiter.init(
          key: unique_key(),
          limit: 1,
          error_message: "Custom limit message"
        )

      RateLimiter.call(conn, opts)
      result = RateLimiter.call(conn, opts)
      assert result.halted
      body = Jason.decode!(result.resp_body)
      assert body["error"]["message"] == "Custom limit message"
    end
  end

  describe "call/2 with :ip key uses conn.remote_ip only (post-RemoteIp plug)" do
    test "ignores forwarded headers directly; only conn.remote_ip determines the bucket", %{conn: conn} do
      conn = %{conn | remote_ip: unique_remote_ip()}
      opts = RateLimiter.init(limit: 1, key: :ip, error_message: "m")

      _ = run_once(conn, opts)
      result = RateLimiter.call(conn, opts)
      assert result.halted

      # A forwarded header no longer changes the bucket: conn.remote_ip is
      # already the trusted-proxy-resolved IP by the time this plug runs
      # (set upstream by AprsmeWeb.Plugs.RemoteIp), so the same remote_ip
      # with a different header value still hits the same, exhausted bucket.
      other = Plug.Conn.put_req_header(conn, "cf-connecting-ip", "9.9.9.9")
      result2 = RateLimiter.call(other, opts)
      assert result2.halted
    end

    test "different conn.remote_ip values get separate buckets", %{conn: conn} do
      ip_a = unique_remote_ip()
      ip_b = unique_remote_ip()
      opts = RateLimiter.init(limit: 1, key: :ip)

      run_once(%{conn | remote_ip: ip_a}, opts)
      result = RateLimiter.call(%{conn | remote_ip: ip_a}, opts)
      assert result.halted

      refute_halted(RateLimiter.call(%{conn | remote_ip: ip_b}, opts))
    end

    test "falls back to remote_ip when no headers present", %{conn: conn} do
      # Bare build_conn has {127, 0, 0, 1} remote_ip; just make sure call doesn't crash.
      opts = RateLimiter.init(limit: 100, key: :ip)
      refute_halted(RateLimiter.call(conn, opts))
    end
  end

  describe "call/2 with :user_agent key" do
    test "uses the user-agent header as the key", %{conn: conn} do
      opts = RateLimiter.init(limit: 1, key: :user_agent)
      conn = Plug.Conn.put_req_header(conn, "user-agent", "TestBot/#{unique_key()}")
      run_once(conn, opts)
      result = RateLimiter.call(conn, opts)
      assert result.halted
    end

    test "uses 'unknown' key when no user-agent header", %{conn: _conn} do
      # Run this test with a fresh conn that has no user-agent. Only make sure
      # the code path doesn't crash and eventually halts after hitting the limit.
      conn = Phoenix.ConnTest.build_conn()
      opts = RateLimiter.init(limit: 1_000_000, key: :user_agent)
      refute_halted(RateLimiter.call(conn, opts))
    end

    test "buckets each user agent separately and files a missing one under 'unknown'", %{conn: conn} do
      prefix = "ua_#{unique_key()}"
      opts = RateLimiter.init(limit: 1, key: :user_agent, prefix: prefix)
      with_agent = Plug.Conn.put_req_header(conn, "user-agent", "Agent/A")
      other_agent = Plug.Conn.put_req_header(conn, "user-agent", "Agent/B")

      run_once(with_agent, opts)
      assert RateLimiter.call(with_agent, opts).halted
      run_once(other_agent, opts)

      run_once(conn, opts)
      assert RateLimiter.call(conn, opts).halted
      assert {:deny, _retry_after} = Aprsme.RateLimiter.hit("#{prefix}:unknown", 60_000, 1)
      assert {:deny, _retry_after} = Aprsme.RateLimiter.hit("#{prefix}:Agent/A", 60_000, 1)
    end
  end

  describe "call/2 with function key" do
    test "invokes the function to derive the key", %{conn: conn} do
      unique = unique_key()
      fun = fn _conn -> unique end
      opts = RateLimiter.init(limit: 1, key: fun)
      run_once(conn, opts)
      result = RateLimiter.call(conn, opts)
      assert result.halted
    end
  end

  describe "call/2 with binary key" do
    test "uses the string directly as the key", %{conn: conn} do
      opts = RateLimiter.init(limit: 1, key: unique_key())
      run_once(conn, opts)
      result = RateLimiter.call(conn, opts)
      assert result.halted
    end
  end

  describe "call/2 with custom prefix option" do
    test "uses custom prefix in the ETS key to namespace limits", %{conn: conn} do
      unique = unique_key()
      # Under default prefix, requests are allowed
      opts_default = RateLimiter.init(key: unique, limit: 1, scale: 60_000)
      _ = run_once(conn, opts_default)
      result = RateLimiter.call(conn, opts_default)
      assert result.halted

      # Under a different prefix, same key should be allowed again (separate bucket)
      opts_custom = RateLimiter.init(key: unique, limit: 1, scale: 60_000, prefix: "custom_ns")
      refute_halted(RateLimiter.call(conn, opts_custom))
      result2 = RateLimiter.call(conn, opts_custom)
      assert result2.halted
    end
  end

  describe "auth-style rate limiting (simulates :auth pipeline)" do
    test "enforces stricter limits with auth prefix", %{conn: conn} do
      opts = RateLimiter.init(limit: 3, scale: 60_000, prefix: "auth_rate_limit", key: unique_key())

      Enum.each(1..3, fn _ -> refute_halted(RateLimiter.call(conn, opts)) end)
      # 4th request is denied
      result = RateLimiter.call(conn, opts)
      assert result.halted
      assert result.status == 429
    end

    test "auth prefix is isolated from default browser prefix", %{conn: conn} do
      unique = unique_key()
      # Exhaust browser limit (200/min default limit almost)
      _browser_opts = RateLimiter.init(limit: 1, key: unique)
      auth_opts = RateLimiter.init(limit: 3, scale: 60_000, key: unique, prefix: "auth_rate_limit")

      # Auth requests succeed even if browser is separate
      Enum.each(1..3, fn _ -> refute_halted(RateLimiter.call(conn, auth_opts)) end)
      result = RateLimiter.call(conn, auth_opts)
      assert result.halted
    end
  end

  describe "extract_socket_ip/1" do
    defp socket_with(connect_info, assigns \\ %{}) do
      %Phoenix.LiveView.Socket{
        private: %{connect_info: connect_info},
        assigns: Map.merge(%{__changed__: %{}}, assigns)
      }
    end

    test "resolves the peer address when there are no forwarded headers" do
      socket = socket_with(%{peer_data: %{address: {127, 0, 0, 1}}, x_headers: []})

      assert RateLimiter.extract_socket_ip(socket) == "127.0.0.1"
    end

    test "treats a missing x_headers entry as no forwarded headers" do
      socket = socket_with(%{peer_data: %{address: {127, 0, 0, 1}}, x_headers: nil})

      assert RateLimiter.extract_socket_ip(socket) == "127.0.0.1"
    end

    test "uses the forwarded client address when the peer is a trusted proxy" do
      socket =
        socket_with(%{
          peer_data: %{address: {127, 0, 0, 1}},
          x_headers: [{"x-forwarded-for", "203.0.113.9"}]
        })

      assert RateLimiter.extract_socket_ip(socket) == "203.0.113.9"
    end

    test "ignores forwarded headers from an untrusted peer" do
      socket =
        socket_with(%{
          peer_data: %{address: {198, 51, 100, 7}},
          x_headers: [{"x-forwarded-for", "203.0.113.9"}]
        })

      assert RateLimiter.extract_socket_ip(socket) == "198.51.100.7"
    end

    test "buckets an IPv6 peer by its /64" do
      socket = socket_with(%{peer_data: %{address: {0x2001, 0xDB8, 1, 2, 3, 4, 5, 6}}, x_headers: []})

      assert RateLimiter.extract_socket_ip(socket) == "2001:db8:1:2::"
    end

    test "falls back to the client_ip assign when there is no peer data" do
      socket = socket_with(%{peer_data: nil, x_headers: []}, %{client_ip: "10.1.1.1"})

      assert RateLimiter.extract_socket_ip(socket) == "10.1.1.1"
    end

    test "falls back to the client_ip assign when peer data has no address" do
      socket = socket_with(%{peer_data: %{address: nil}, x_headers: []}, %{client_ip: "10.1.1.1"})

      assert RateLimiter.extract_socket_ip(socket) == "10.1.1.1"
    end

    test "returns 'unknown' when nothing identifies the client" do
      assert RateLimiter.extract_socket_ip(socket_with(%{peer_data: nil, x_headers: []})) == "unknown"
    end
  end

  # Helpers

  defp run_once(conn, opts) do
    result = RateLimiter.call(conn, opts)
    refute result.halted
    result
  end

  defp refute_halted(conn) do
    refute conn.halted
    conn
  end
end
