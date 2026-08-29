defmodule AprsmeWeb.Live.SharedPacketHandlerTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.Live.SharedPacketHandler

  describe "enrich_with_device_info/1" do
    test "adds nil device_* keys when no device identifier" do
      result = SharedPacketHandler.enrich_with_device_info(%{sender: "K5ABC"})
      assert result.device_model == nil
      assert result.device_vendor == nil
      assert result.device_contact == nil
      assert result.device_class == nil
    end

    test "still adds nil device_* when device_identifier is empty string" do
      result = SharedPacketHandler.enrich_with_device_info(%{device_identifier: ""})
      assert result.device_model == nil
    end
  end

  describe "enrich_packets_with_device_info/1" do
    test "enriches each packet in the list" do
      packets = [
        %{sender: "A", device_identifier: nil},
        %{sender: "B", device_identifier: ""},
        %{sender: "C", device_identifier: "APXYZ"}
      ]

      enriched = SharedPacketHandler.enrich_packets_with_device_info(packets)
      assert length(enriched) == 3
      assert Enum.all?(enriched, &Map.has_key?(&1, :device_model))
    end

    test "handles empty list" do
      assert SharedPacketHandler.enrich_packets_with_device_info([]) == []
    end
  end
end
