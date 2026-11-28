defmodule AprsmeWeb.Live.Shared.TrackedCallsignTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.Live.Shared.TrackedCallsign

  describe "positioned_for_centering/1" do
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
