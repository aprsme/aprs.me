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

  describe "fetch/1 with live packets" do
    test "keeps a live packet as the latest and positioned packet" do
      packet =
        PacketsFixtures.packet_fixture(%{
          sender: "LIVE-1",
          lat: 33.0,
          lon: -96.0,
          received_at: DateTime.truncate(DateTime.utc_now(), :second)
        })

      tracked = TrackedCallsign.fetch("LIVE-1")

      assert tracked.latest_packet.id == packet.id
      assert tracked.positioned_packet.id == packet.id
      assert TrackedCallsign.positioned_packet("LIVE-1").id == packet.id
    end
  end

  describe "matches?/2" do
    test "matches an atom-keyed packet from the tracked sender" do
      assert TrackedCallsign.matches?(TrackedCallsign.new("W5ABC-1"), %{sender: "W5ABC-1"})
    end

    test "matches a string-keyed packet from the tracked sender" do
      assert TrackedCallsign.matches?(TrackedCallsign.new("W5ABC-1"), %{"sender" => "W5ABC-1"})
    end

    test "does not match a different SSID of the same station" do
      refute TrackedCallsign.matches?(TrackedCallsign.new("W5ABC-1"), %{sender: "W5ABC-2"})
    end

    test "does not match a packet without a sender" do
      refute TrackedCallsign.matches?(TrackedCallsign.new("W5ABC-1"), %{lat: 33.0})
    end
  end

  describe "preferred_latest/2 ordering" do
    @older ~U[2026-01-01 10:00:00Z]
    @newer ~U[2026-01-01 11:00:00Z]

    test "an unpositioned incoming packet that is newer replaces an unpositioned current one" do
      current = %{sender: "W5ABC-1", received_at: @older}
      incoming = %{sender: "W5ABC-1", received_at: @newer}

      assert TrackedCallsign.preferred_latest(current, incoming) == incoming
    end

    test "an unpositioned incoming packet that is older keeps the current one" do
      current = %{sender: "W5ABC-1", received_at: @newer}
      incoming = %{sender: "W5ABC-1", received_at: @older}

      assert TrackedCallsign.preferred_latest(current, incoming) == current
    end

    test "naive timestamps are compared the same way" do
      current = %{sender: "W5ABC-1", received_at: ~N[2026-01-01 10:00:00]}
      incoming = %{sender: "W5ABC-1", received_at: ~N[2026-01-01 11:00:00]}

      assert TrackedCallsign.preferred_latest(current, incoming) == incoming
      assert TrackedCallsign.preferred_latest(incoming, current) == incoming
    end

    test "a positioned incoming packet wins over an older positioned current one" do
      current = %{sender: "W5ABC-1", lat: 33.0, lon: -96.0, received_at: @newer}
      incoming = %{sender: "W5ABC-1", lat: 33.1, lon: -96.1, received_at: @older}

      assert TrackedCallsign.preferred_latest(current, incoming) == incoming
    end

    test "a positioned current packet is kept over an unpositioned incoming one" do
      current = %{sender: "W5ABC-1", lat: 33.0, lon: -96.0, received_at: @older}
      incoming = %{sender: "W5ABC-1", received_at: @newer}

      assert TrackedCallsign.preferred_latest(current, incoming) == current
    end

    test "with no current packet the incoming one is used" do
      incoming = %{sender: "W5ABC-1"}

      assert TrackedCallsign.preferred_latest(nil, incoming) == incoming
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
