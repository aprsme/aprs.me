defmodule AprsmeWeb.Live.Shared.PacketViewTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.Live.Shared.PacketView

  describe "of/1 data_extended" do
    test "passes a non-empty data_extended map through" do
      view = PacketView.of(%{sender: "K5ABC-9", data_extended: %{speed: 12, comment: "mobile"}})

      assert view.data_extended == %{speed: 12, comment: "mobile"}
    end

    test "defaults to an empty map when the packet has none" do
      assert PacketView.of(%{sender: "K5ABC-9"}).data_extended == %{}
    end

    test "defaults to an empty map when data_extended is nil" do
      assert PacketView.of(%{sender: "K5ABC-9", data_extended: nil}).data_extended == %{}
    end
  end

  describe "to_map/1 data_extended" do
    test "includes a non-empty data_extended and drops an empty one" do
      with_extended = %{sender: "K5ABC-9", data_extended: %{speed: 12}} |> PacketView.of() |> PacketView.to_map()
      without_extended = %{sender: "K5ABC-9"} |> PacketView.of() |> PacketView.to_map()

      assert with_extended.data_extended == %{speed: 12}
      refute Map.has_key?(without_extended, :data_extended)
    end
  end

  describe "to_map/1 callsign" do
    test "prefers original_sender" do
      map = to_map(%{original_sender: "K5ABC-9", sender: "146.94-TX", base_callsign: "K5ABC", ssid: "9"})

      assert map.callsign == "K5ABC-9"
    end

    test "falls back to sender" do
      assert to_map(%{sender: "K5ABC-9", base_callsign: "OTHER"}).callsign == "K5ABC-9"
    end

    test "falls back to the base callsign and SSID" do
      assert to_map(%{base_callsign: "K5ABC", ssid: "9"}).callsign == "K5ABC-9"
    end
  end

  describe "to_map/1 coordinates" do
    test "converts numeric and string coordinates to floats" do
      assert %{lat: 33.5, lng: -96.25} = to_map(%{lat: "33.5", lon: "-96.25"})
      assert %{lat: 33.0, lng: -96.0} = to_map(%{lat: 33, lon: -96})
      assert %{lat: 33.5, lng: -96.25} = to_map(%{lat: 33.5, lon: -96.25})
    end

    test "converts Decimal coordinates to floats" do
      assert %{lat: 33.5, lng: -96.25} = to_map(%{lat: Decimal.new("33.5"), lon: Decimal.new("-96.25")})
    end

    test "drops coordinates that cannot be parsed or are missing" do
      map = to_map(%{sender: "K5ABC-9", lat: "north", lon: :west})

      refute Map.has_key?(map, :lat)
      refute Map.has_key?(map, :lng)
      refute Map.has_key?(to_map(%{sender: "K5ABC-9"}), :lat)
    end
  end

  describe "to_map/1 optional fields" do
    test "drops empty and unknown values and keeps populated ones" do
      map = to_map(%{sender: "K5ABC-9", comment: "", path: "", path_note: "x"})

      refute Map.has_key?(map, :comment)
      refute Map.has_key?(map, :path)
      refute Map.has_key?(map, :data_type)
      assert map.sender == "K5ABC-9"
    end

    test "keeps the raw comment, path and data type when present" do
      map = to_map(%{sender: "K5ABC-9", comment: "hello", path: "WIDE1-1", data_type: "position"})

      assert map.comment == "hello"
      assert map.path == "WIDE1-1"
      assert map.data_type == "position"
    end
  end

  defp to_map(packet), do: packet |> PacketView.of() |> PacketView.to_map()
end
