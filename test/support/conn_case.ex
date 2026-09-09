defmodule AprsmeWeb.ConnCase do
  @moduledoc """
  Test case for connection tests.

  Relies on `Phoenix.ConnTest` and imports helpers for building common
  data structures and querying the data layer.

  When the test case interacts with the database, the SQL sandbox is enabled
  so changes are reverted at the end of every test. PostgreSQL users can
  run database tests asynchronously by setting `use AprsmeWeb.ConnCase, async: true`.
  """

  use ExUnit.CaseTemplate

  using do
    quote do
      # The default import for connections
      use AprsmeWeb, :verified_routes

      import Aprsme.MockHelpers
      import AprsmeWeb.ConnCase
      # AprsmeWeb.ConnCase.build_conn/0 replaces the Phoenix one so every conn
      # in the suite carries a source address unique to its test.
      import Phoenix.ConnTest, except: [build_conn: 0]
      import Phoenix.LiveViewTest
      import Plug.Conn

      alias Aprsme.Repo

      # The default endpoint for testing
      @endpoint AprsmeWeb.Endpoint

      # Import conveniences for testing with connections

      # The default import for Repo

      # Helper for LiveView tests that may have duplicate IDs
      def live_with_warn(conn, path) do
        live(conn, path, on_error: :warn)
      end
    end
  end

  setup tags do
    Aprsme.DataCase.setup_sandbox(tags)
    {:ok, conn: build_conn()}
  end

  @doc """
  Builds a conn whose source address is unique to the calling test.

  Rate-limit buckets are keyed on the resolved client IP, so a shared
  `127.0.0.1` puts every test that touches a throttled endpoint in one global
  bucket. That is why these tests used to wipe the whole `Aprsme.RateLimiter`
  ETS table in `setup` — a process-global mutation that corrupts any
  concurrent test asserting on throttling, and therefore forced the files to
  run synchronously. A per-test source address isolates the buckets with no
  shared state to reset.

  The same address is planted as the connection's peer data. Without it
  `AprsmeWeb.Plugs.RateLimiter.extract_socket_ip/1` resolves a LiveView's
  client IP through `Plug.Conn.get_peer_data/1`, which the test adapter answers
  with a hardcoded `127.0.0.1` — so *every* concurrent LiveView test would
  share one bucket no matter what `remote_ip` says. Production sockets carry
  real peer data (the endpoint declares `:peer_data` in `connect_info`), so
  this makes the test socket match production rather than papering over
  anything.

  The address stays inside `127.0.0.0/8` so it remains a trusted proxy peer
  under the test `AprsmeWeb.Plugs.RemoteIp` config, preserving forwarded-header
  behaviour for tests that exercise it.
  """
  def build_conn do
    ip = unique_loopback_ip()

    Plug.Test.put_peer_data(%{Phoenix.ConnTest.build_conn() | remote_ip: ip}, %{address: ip, port: 0, ssl_cert: nil})
  end

  defp unique_loopback_ip do
    <<_::8, b, c, d>> = <<System.unique_integer([:positive, :monotonic])::32>>
    {127, b, c, d}
  end

  @doc """
  A helper that sets up the test case.

      use AprsmeWeb.ConnCase, async: true

  """
  def setup_sandbox(_tags) do
    Aprsme.MockHelpers.stub_packets_mock()
    :ok
  end

  @doc """
  A helper that logs in a user.

      setup %{conn: conn} do
        conn = log_in_user(conn, user)
        {:ok, conn: conn}
      end

  """
  def log_in_user(conn, user) do
    token = Aprsme.Accounts.generate_user_session_token(user)

    conn
    |> Phoenix.ConnTest.init_test_session(%{})
    |> Plug.Conn.put_session(:user_token, token)
    |> Plug.Conn.put_session(:live_socket_id, "users_sessions:#{Base.url_encode64(token)}")
  end
end
