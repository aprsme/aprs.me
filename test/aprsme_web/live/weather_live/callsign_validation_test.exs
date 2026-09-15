defmodule AprsmeWeb.WeatherLive.CallsignValidationTest do
  use AprsmeWeb.ConnCase, async: true

  import Phoenix.LiveViewTest

  @moduletag :capture_log

  describe "mount rejects invalid callsigns" do
    test "rejects regex metacharacters without issuing any database query", %{conn: conn} do
      assert_no_repo_queries(fn ->
        {:ok, _lv, html} = live(conn, "/weather/.*", on_error: :warn)
        assert html =~ "No recent weather data available"
      end)
    end

    test "rejects a percent-encoded metacharacter without querying", %{conn: conn} do
      assert_no_repo_queries(fn ->
        {:ok, _lv, html} = live(conn, "/weather/%25", on_error: :warn)
        assert html =~ "No recent weather data available"
      end)
    end

    test "rejects an oversized callsign without querying", %{conn: conn} do
      oversized = String.duplicate("A", 21)

      assert_no_repo_queries(fn ->
        {:ok, _lv, html} = live(conn, "/weather/#{oversized}", on_error: :warn)
        assert html =~ "No recent weather data available"
      end)
    end
  end

  describe "valid callsigns still render" do
    test "renders the empty state for a valid unknown callsign", %{conn: conn} do
      {:ok, _lv, html} = live(conn, "/weather/Z9ZZZ-9", on_error: :warn)
      assert html =~ "No recent weather data available"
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
