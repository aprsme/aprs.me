defmodule AprsmeWeb.StatusLive.IndexHelpersTest do
  # async: false — drives the page by planting the fixed "aprs_status" key in the
  # process-global :query_cache ETS table, so two concurrent tests would overwrite
  # each other's crafted status. The LiveView reads that key unconditionally, so
  # there is no per-test key to isolate on.
  use AprsmeWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  @moduletag :capture_log

  # `format_uptime/1`, `format_number/1`, `format_time_ago/1` and
  # `get_health_description/2` are private render helpers of
  # AprsmeWeb.StatusLive.Index, so they are exercised through the /status page.
  # The LiveView seeds its assigns from the "aprs_status" entry in :query_cache,
  # which lets each test drive one branch by planting a crafted status map.

  defp render_status(conn, overrides) do
    _ =
      case :ets.info(:query_cache) do
        :undefined -> :ets.new(:query_cache, [:named_table, :public, :set])
        _ -> :ok
      end

    status = Map.merge(base_status(), Map.new(overrides))
    _ = Aprsme.Cache.put(:query_cache, "aprs_status", status)

    {:ok, _lv, html} = live(conn, ~p"/status", on_error: :warn)

    _ = Aprsme.Cache.put(:query_cache, "aprs_status", nil)
    html
  end

  defp base_status do
    %{
      connected: true,
      server: "helpers.aprs.test",
      port: 14_580,
      # Non-nil so the "Connected Since" cell never renders "Not connected"
      # itself — in this file that string must only come from format_uptime/1.
      connected_at: DateTime.utc_now(),
      uptime_seconds: 60,
      login_id: "N0CALL",
      filter: "r/33/-96/100",
      packet_stats: %{total_packets: 987, packets_per_second: 0, packets_per_minute: 0, last_packet_at: nil},
      stored_packet_count: 987,
      oldest_packet_timestamp: nil
    }
  end

  defp last_packet_html(conn, shift) do
    at = DateTime.shift(DateTime.utc_now(), shift)

    render_status(conn,
      packet_stats: %{total_packets: 987, packets_per_second: 0, packets_per_minute: 0, last_packet_at: at}
    )
  end

  describe "AprsmeWeb.StatusLive.Index uptime formatting" do
    test "renders 'Not connected' for a zero uptime", %{conn: conn} do
      assert render_status(conn, connected: false, uptime_seconds: 0) =~ "Not connected"
    end

    test "renders seconds only for durations under a minute", %{conn: conn} do
      assert render_status(conn, uptime_seconds: 45) =~ "45s"
    end

    test "renders minutes and seconds for durations under an hour", %{conn: conn} do
      assert render_status(conn, uptime_seconds: 125) =~ "2m 5s"
    end

    test "renders hours, minutes and seconds for durations under a day", %{conn: conn} do
      assert render_status(conn, uptime_seconds: 3 * 3600 + 45 * 60 + 30) =~ "3h 45m 30s"
    end

    test "renders days, hours, minutes and seconds for longer durations", %{conn: conn} do
      total = 2 * 86_400 + 3 * 3600 + 4 * 60 + 5
      assert render_status(conn, uptime_seconds: total) =~ "2d 3h 4m 5s"
    end
  end

  describe "AprsmeWeb.StatusLive.Index packet-count formatting" do
    test "groups thousands with commas", %{conn: conn} do
      html =
        render_status(conn,
          packet_stats: %{total_packets: 9_876_543, packets_per_second: 0, packets_per_minute: 0, last_packet_at: nil},
          stored_packet_count: 1_000
        )

      assert html =~ "9,876,543"
      assert html =~ "1,000"
    end

    test "leaves counts below a thousand unseparated", %{conn: conn} do
      html = render_status(conn, stored_packet_count: 512)
      assert html =~ "512"
      refute html =~ "5,12"
    end

    test "renders a status whose stored count is not an integer", %{conn: conn} do
      # The non-integer clause is the fallback for a partially populated status
      # map; the page must still render rather than crash.
      html = render_status(conn, stored_packet_count: nil)
      assert html =~ "Stored Packets:"
      assert html =~ "APRS.me System Status"
    end
  end

  describe "AprsmeWeb.StatusLive.Index last-packet time formatting" do
    test "renders seconds for a very recent packet", %{conn: conn} do
      assert last_packet_html(conn, second: -10) =~ "seconds ago"
    end

    test "renders minutes", %{conn: conn} do
      assert last_packet_html(conn, minute: -2) =~ "2 minutes ago"
    end

    test "renders hours", %{conn: conn} do
      assert last_packet_html(conn, hour: -3) =~ "3 hours ago"
    end

    test "renders days", %{conn: conn} do
      assert last_packet_html(conn, day: -3) =~ "3 days ago"
    end
  end

  describe "AprsmeWeb.StatusLive.Index connection-health description" do
    test "describes a disconnected feed", %{conn: conn} do
      assert render_status(conn, connected: false, uptime_seconds: 0) =~
               "Disconnected - Connection issues detected"
    end

    test "describes a freshly reconnected feed", %{conn: conn} do
      assert render_status(conn, uptime_seconds: 60) =~ "Recently connected - Monitoring stability"
    end

    test "describes a feed stable for under an hour", %{conn: conn} do
      assert render_status(conn, uptime_seconds: 1_000) =~ "Good - Connection stable for less than 1 hour"
    end

    test "describes a feed stable for under a day", %{conn: conn} do
      assert render_status(conn, uptime_seconds: 10_000) =~ "Very good - Connection stable for less than 1 day"
    end

    test "describes a long-term stable feed", %{conn: conn} do
      assert render_status(conn, uptime_seconds: 100_000) =~ "Excellent - Long-term stable connection"
    end
  end
end
