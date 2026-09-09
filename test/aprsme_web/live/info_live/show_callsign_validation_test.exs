defmodule AprsmeWeb.InfoLive.ShowCallsignValidationTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures
  import Phoenix.LiveViewTest

  @moduletag :capture_log

  describe "mount rejects invalid callsigns" do
    test "rejects regex metacharacters without issuing any database query", %{conn: conn} do
      assert_no_repo_queries(fn ->
        {:ok, _lv, html} = live(conn, "/info/.*", on_error: :warn)
        assert html =~ "No data available"
      end)
    end

    test "rejects a percent-encoded metacharacter without querying", %{conn: conn} do
      assert_no_repo_queries(fn ->
        {:ok, _lv, html} = live(conn, "/info/%25", on_error: :warn)
        assert html =~ "No data available"
      end)
    end

    test "rejects an empty (whitespace-only) segment without querying", %{conn: conn} do
      assert_no_repo_queries(fn ->
        {:ok, _lv, html} = live(conn, "/info/%20", on_error: :warn)
        assert html =~ "No data available"
      end)
    end

    test "rejects an oversized callsign without querying", %{conn: conn} do
      oversized = String.duplicate("A", 21)

      assert_no_repo_queries(fn ->
        {:ok, _lv, html} = live(conn, "/info/#{oversized}", on_error: :warn)
        assert html =~ "No data available"
      end)
    end
  end

  describe "valid callsigns still render" do
    test "renders the station page for a valid callsign", %{conn: conn} do
      now = DateTime.utc_now()

      _packet =
        packet_fixture(%{
          sender: "W5ISP-9",
          received_at: now,
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.5"),
          has_position: true,
          path: "W5ISP-9*,WIDE1-1,qAO,T2TEXAS"
        })

      {:ok, _lv, html} = live(conn, "/info/W5ISP-9", on_error: :warn)
      assert html =~ "W5ISP-9"
    end
  end

  describe "path lookup is literal, not regex" do
    test "matches the literal CALLSIGN* marker", %{} do
      assert %{rows: [[1]]} =
               Repo.query!("SELECT position($1 || '*' in $2)", ["W5ISP9", "W5ISP9*,qAR"])
    end

    test "a metacharacter payload cannot broaden the match", %{} do
      # `W5ISP.` as a regex (`~ 'W5ISP.\*'`) would match `W5ISP9*` because `.`
      # matches `9`; a literal `position()` lookup must not.
      assert %{rows: [[0]]} =
               Repo.query!("SELECT position($1 || '*' in $2)", ["W5ISP.", "W5ISP9*,qAR"])
    end
  end

  defp assert_no_repo_queries(fun) do
    test_pid = self()
    ref = make_ref()
    handler_id = "no-repo-queries-#{System.unique_integer([:positive])}"

    handler = fn event, _measurements, _metadata, _config ->
      # Only count queries emitted by this test process. Queries from other
      # concurrently-running test modules execute in their own processes and
      # must not fail this assertion.
      if self() == test_pid do
        send(test_pid, {ref, event})
      end
    end

    :ok = :telemetry.attach(handler_id, [:aprsme, :repo, :query], handler, nil)

    try do
      fun.()
    after
      :telemetry.detach(handler_id)
    end

    refute_received {^ref, [:aprsme, :repo, :query]}
  end
end
