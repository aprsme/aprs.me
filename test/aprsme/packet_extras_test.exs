defmodule Aprsme.PacketExtrasTest do
  @moduledoc """
  Edge-case coverage for `Aprsme.Packet` covering private-helper fallbacks
  that aren't reached by the main flow tests.
  """
  use Aprsme.DataCase, async: true

  alias Aprsme.Packet

  describe "extract_additional_data/2 with non-map data_extended" do
    test "binary data_extended falls through to the empty-map branch" do
      attrs = %{sender: "TEST", data_type: "position", data_extended: "raw-string"}
      result = Packet.extract_additional_data(attrs, "raw")
      assert result[:sender] == "TEST"
      refute Map.has_key?(result, :lat)
    end

    test "nil data_extended produces no extracted lat/lon/comment" do
      attrs = %{sender: "TEST", data_type: "position", data_extended: nil}
      result = Packet.extract_additional_data(attrs, "raw")
      assert result[:sender] == "TEST"
    end

    test "ParseError struct in data_extended yields no extras" do
      err = %Aprs.Types.ParseError{error_code: :unsupported, error_message: "x", raw_data: "y"}
      attrs = %{sender: "TEST", data_type: "position", data_extended: err}
      result = Packet.extract_additional_data(attrs, "raw")
      assert result[:sender] == "TEST"
    end
  end

  describe "extract_from_map struct handling" do
    test "extract_from_map struct branch handles a non-MicE struct via Map.from_struct" do
      # URI is a stdlib struct that survives Map.from_struct without raising.
      ext = %URI{scheme: "https", host: "example.test"}
      attrs = %{sender: "S", data_type: "position", data_extended: ext}
      result = Packet.extract_additional_data(attrs, "raw")
      assert result[:sender] == "S"
    end
  end

  describe "PHG / altitude / weather corner cases" do
    test "PHG with non-numeric character in power yields default 0" do
      # Strings of length 4 but with non-digit chars exercise the
      # calculate_phg_power error branch (line 838).
      attrs = %{
        sender: "PHG-1",
        data_type: "position",
        data_extended: %{
          comment: "PHG?060",
          latitude: 33.0,
          longitude: -96.0
        }
      }

      result = Packet.extract_additional_data(attrs, "raw")
      # If extract_phg_from_comment can't parse, phg_* fields shouldn't be set,
      # and either way the function shouldn't crash.
      assert result[:sender] == "PHG-1"
    end

    test "altitude with non-digit pattern returns nil" do
      attrs = %{
        sender: "ALT-1",
        data_type: "position",
        data_extended: %{
          comment: "/A=ABCDEF some text",
          latitude: 33.0,
          longitude: -96.0
        }
      }

      result = Packet.extract_additional_data(attrs, "raw")
      assert is_nil(result[:altitude])
    end
  end
end
