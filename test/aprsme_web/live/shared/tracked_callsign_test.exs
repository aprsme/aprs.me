defmodule AprsmeWeb.Live.Shared.TrackedCallsignTest do
  use Aprsme.DataCase, async: true

  alias Aprsme.PacketsFixtures
  alias AprsmeWeb.Live.Shared.TrackedCallsign

  describe "fetch/1" do
    test "does not use a killed packet as the latest or centered tracked packet" do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      PacketsFixtures.packet_fixture(%{
        sender: "OBJOWNER-1",
        lat: 33.0,
        lon: -96.0,
        received_at: DateTime.shift(now, minute: -2)
      })

      PacketsFixtures.packet_fixture(%{
        sender: "OBJOWNER-1",
        lat: 33.1,
        lon: -96.1,
        is_killed: true,
        received_at: now
      })

      tracked = TrackedCallsign.fetch("OBJOWNER-1")

      assert tracked.latest_packet == nil
      assert tracked.positioned_packet == nil
      assert TrackedCallsign.positioned_for_centering(tracked) == nil
    end
  end

  describe "preferred_latest/2" do
    test "does not replace the current packet with a killed object or item" do
      current = %{sender: "W5ABC-1", lat: 33.0, lon: -96.0}
      incoming = %{sender: "W5ABC-1", lat: 33.1, lon: -96.1, is_killed: true}

      assert TrackedCallsign.preferred_latest(current, incoming) == current
    end

    test "replaces a killed current packet with a live incoming packet" do
      current = %{sender: "W5ABC-1", lat: 33.0, lon: -96.0, is_killed: true}
      incoming = %{sender: "W5ABC-1", lat: 33.1, lon: -96.1}

      assert TrackedCallsign.preferred_latest(current, incoming) == incoming
    end
  end

  describe "positioned_for_centering/1" do
    test "does not center on a killed positioned packet" do
      killed = %{lat: 33.0, lon: -96.0, is_killed: true}
      positioned = %{lat: 34.0, lon: -97.0}

      tracked = %TrackedCallsign{latest_packet: killed, positioned_packet: positioned}

      assert TrackedCallsign.positioned_for_centering(tracked) == nil
    end

    test "centers on a live positioned latest packet" do
      latest = %{lat: 33.0, lon: -96.0}

      tracked = %TrackedCallsign{latest_packet: latest, positioned_packet: nil}

      assert TrackedCallsign.positioned_for_centering(tracked) == latest
    end

    test "returns nil when the callsign has no packets" do
      assert TrackedCallsign.positioned_for_centering(%TrackedCallsign{callsign: "K5ABC"}) == nil
    end

    test "falls back to the positioned packet when the latest has no position" do
      positioned = %{lat: 33.0, lon: -96.0}

      tracked = %TrackedCallsign{
        callsign: "K5ABC",
        latest_packet: %{comment: "status"},
        positioned_packet: positioned
      }

      assert TrackedCallsign.positioned_for_centering(tracked) == positioned
    end
  end
end
