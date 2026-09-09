defmodule Aprsme.MockHelpersTest do
  use ExUnit.Case, async: true

  import Aprsme.MockHelpers

  # No Mox.set_mox_private/0 setup: private is Mox's default, and calling it
  # switches the VM-wide mode, which would yank the mode out from under any
  # concurrently running test.

  describe "stub_packets_mock/0" do
    test "stubs get_recent_packets/1 to return []" do
      stub_packets_mock()
      assert [] = Aprsme.PacketsMock.get_recent_packets(%{})
    end

    test "stubs get_nearby_stations/4 to return []" do
      stub_packets_mock()
      assert [] = Aprsme.PacketsMock.get_nearby_stations(39.0, -104.0, nil, %{})
    end
  end
end
