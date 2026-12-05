defmodule Aprsme.ConnectionEventsTest do
  use Aprsme.DataCase, async: true

  alias Aprsme.ConnectionEvent
  alias Aprsme.ConnectionEvents
  alias Aprsme.Repo

  defp insert_event!(event, inserted_at, reason) do
    Repo.insert!(%ConnectionEvent{event: event, reason: reason, inserted_at: inserted_at})
  end

  describe "record/2" do
    test "appends a transition row" do
      assert :ok = ConnectionEvents.record(:disconnected, "tcp_closed")

      row = Repo.one!(from e in ConnectionEvent, limit: 1)
      assert row.event == :disconnected
      assert row.reason == "tcp_closed"
      assert row.inserted_at
    end
  end

  describe "last_outage/0" do
    test "returns nil with an empty log" do
      assert ConnectionEvents.last_outage() == nil
    end

    test "pairs the newest disconnect with the following connect" do
      now = DateTime.utc_now()

      insert_event!(:disconnected, DateTime.shift(now, minute: -10), "tcp_closed")
      insert_event!(:connected, DateTime.shift(now, minute: -8), "reconnect")

      outage = ConnectionEvents.last_outage()

      assert outage.reason == "tcp_closed"
      refute outage.ongoing
      assert outage.duration_seconds == 120
      assert DateTime.diff(outage.ended_at, outage.disconnected_at) == 120
    end

    test "marks an unpaired disconnect as ongoing" do
      now = DateTime.utc_now()

      insert_event!(:connected, DateTime.shift(now, hour: -2), "initial connect")
      insert_event!(:disconnected, DateTime.shift(now, minute: -5), "tcp_error")

      outage = ConnectionEvents.last_outage()

      assert outage.ongoing
      assert outage.ended_at == nil
      assert outage.duration_seconds == nil
    end

    test "ignores disconnects that precede a later outage" do
      now = DateTime.utc_now()

      insert_event!(:disconnected, DateTime.shift(now, hour: -3), "tcp_closed")
      insert_event!(:connected, DateTime.shift(now, hour: -2), "reconnect")
      insert_event!(:disconnected, DateTime.shift(now, minute: -30), "oversized frame")
      insert_event!(:connected, DateTime.shift(now, minute: -29), "reconnect")

      outage = ConnectionEvents.last_outage()

      assert outage.reason == "oversized frame"
      assert outage.duration_seconds == 60
    end
  end

  describe "uptime_fraction/1" do
    test "returns nil with an empty log" do
      assert ConnectionEvents.uptime_fraction(24) == nil
    end

    test "counts downtime inside the window" do
      now = DateTime.utc_now()

      # Connected all day, then down for two hours inside a 24h window.
      insert_event!(:connected, DateTime.shift(now, hour: -30), "initial connect")
      insert_event!(:disconnected, DateTime.shift(now, hour: -2), "tcp_closed")
      insert_event!(:connected, DateTime.utc_now(), "reconnect")

      fraction = ConnectionEvents.uptime_fraction(24)

      assert_in_delta fraction, 22 / 24, 0.01
    end

    test "stops counting uptime after a disconnect that was never followed by a reconnect" do
      now = DateTime.utc_now()

      insert_event!(:connected, DateTime.shift(now, hour: -30), "initial connect")
      insert_event!(:disconnected, DateTime.shift(now, hour: -2), "tcp_closed")

      assert_in_delta ConnectionEvents.uptime_fraction(24), 22 / 24, 0.01
    end

    test "counts the whole window as up when the last event before it was a connect" do
      insert_event!(:connected, DateTime.shift(DateTime.utc_now(), hour: -30), "initial connect")

      assert_in_delta ConnectionEvents.uptime_fraction(24), 1.0, 0.01
    end

    test "counts the whole window as down when the last event before it was a disconnect" do
      insert_event!(:disconnected, DateTime.shift(DateTime.utc_now(), hour: -30), "tcp_closed")

      assert ConnectionEvents.uptime_fraction(24) == 0.0
    end

    test "infers a down baseline when the log starts with a connect" do
      now = DateTime.utc_now()

      # The feed came up an hour ago; before that there is no record, so the
      # window starts disconnected.
      insert_event!(:connected, DateTime.shift(now, hour: -1), "reconnect")

      fraction = ConnectionEvents.uptime_fraction(24)

      assert_in_delta fraction, 1 / 24, 0.01
    end
  end
end
