defmodule Aprsme.DeviceParserTest do
  use ExUnit.Case, async: true

  alias Aprsme.DeviceParser

  describe "extract_device_identifier/1" do
    test "returns the device_identifier atom-key value first" do
      assert DeviceParser.extract_device_identifier(%{device_identifier: "APRS123"}) == "APRS123"
    end

    test "returns the device_identifier string-key value" do
      assert DeviceParser.extract_device_identifier(%{"device_identifier" => "APRS123"}) ==
               "APRS123"
    end

    test "falls back to destination when device_identifier missing" do
      assert DeviceParser.extract_device_identifier(%{destination: "APN382"}) == "APN382"
      assert DeviceParser.extract_device_identifier(%{"destination" => "APN382"}) == "APN382"
    end

    test "prefers device_identifier over destination" do
      packet = %{device_identifier: "DIRECT", destination: "APN382"}
      assert DeviceParser.extract_device_identifier(packet) == "DIRECT"
    end

    test "falls back to symbol table/code from atom-keyed data_extended" do
      packet = %{data_extended: %{symbol_table_id: "/", symbol_code: ">"}}
      assert DeviceParser.extract_device_identifier(packet) == "/>"
    end

    test "falls back to symbol table/code from string-keyed data_extended" do
      packet = %{"data_extended" => %{"symbol_table_id" => "\\", "symbol_code" => "k"}}
      assert DeviceParser.extract_device_identifier(packet) == "\\k"
    end

    test "prefers destination over data_extended symbol (destination clause matches first)" do
      # Pattern-match order in find_device_identifier/1 checks destination before data_extended.
      packet = %{
        data_extended: %{symbol_table_id: "/", symbol_code: ">"},
        destination: "APN382"
      }

      assert DeviceParser.extract_device_identifier(packet) == "APN382"
    end

    test "falls back to data_extended symbol when no destination is set" do
      packet = %{data_extended: %{symbol_table_id: "/", symbol_code: ">"}}
      assert DeviceParser.extract_device_identifier(packet) == "/>"
    end

    test "returns nil for empty device_identifier strings" do
      assert DeviceParser.extract_device_identifier(%{device_identifier: ""}) == nil
    end

    test "returns nil for empty destination strings" do
      assert DeviceParser.extract_device_identifier(%{destination: ""}) == nil
    end

    test "returns nil for empty map" do
      assert DeviceParser.extract_device_identifier(%{}) == nil
    end

    test "returns nil for non-map input" do
      assert DeviceParser.extract_device_identifier(nil) == nil
      assert DeviceParser.extract_device_identifier("hello") == nil
      assert DeviceParser.extract_device_identifier(42) == nil
      assert DeviceParser.extract_device_identifier([]) == nil
    end

    test "returns nil when device_identifier is a non-binary truthy value" do
      assert DeviceParser.extract_device_identifier(%{device_identifier: :atom}) == nil
      assert DeviceParser.extract_device_identifier(%{device_identifier: 123}) == nil
    end
  end

  describe "extract_device_identifier/1 with unusable string-keyed or symbol values" do
    test "returns nil for a non-binary string-keyed device_identifier" do
      assert DeviceParser.extract_device_identifier(%{"device_identifier" => 123}) == nil
    end

    test "returns nil for an empty string-keyed device_identifier" do
      assert DeviceParser.extract_device_identifier(%{"device_identifier" => ""}) == nil
    end

    test "returns nil when only the atom-keyed symbol table is a string" do
      assert DeviceParser.extract_device_identifier(%{data_extended: %{symbol_table_id: "/", symbol_code: nil}}) == nil
    end

    test "returns nil when only the atom-keyed symbol code is a string" do
      assert DeviceParser.extract_device_identifier(%{data_extended: %{symbol_table_id: nil, symbol_code: ">"}}) == nil
    end

    test "returns nil when only the string-keyed symbol table is a string" do
      packet = %{"data_extended" => %{"symbol_table_id" => "/", "symbol_code" => nil}}

      assert DeviceParser.extract_device_identifier(packet) == nil
    end

    test "returns nil when only the string-keyed symbol code is a string" do
      packet = %{"data_extended" => %{"symbol_table_id" => nil, "symbol_code" => ">"}}

      assert DeviceParser.extract_device_identifier(packet) == nil
    end
  end

  describe "extract_device_identifier/1 for Mic-E packets" do
    # A Mic-E destination holds the encoded latitude, never a TOCALL, so it
    # must never be used as the device identifier.
    test "identifies the radio from the comment prefix/suffix" do
      packet = %{
        data_type: :mic_e,
        destination: "S3RS2Y",
        data_extended: %{comment: "Happy Trails ...146.52_%"}
      }

      assert DeviceParser.extract_device_identifier(packet) == "APY400"
    end

    test "accepts the string data_type left by normalize_data_type/1" do
      packet = %{
        data_type: "mic_e_old",
        destination: "S3RS2Y",
        data_extended: %{comment: "]Kenwood="}
      }

      assert DeviceParser.extract_device_identifier(packet) == "APK102"
    end

    test "accepts the string data_type \"mic_e\"" do
      packet = %{
        data_type: "mic_e",
        destination: "S3RS2Y",
        data_extended: %{comment: "Happy Trails ...146.52_%"}
      }

      assert DeviceParser.extract_device_identifier(packet) == "APY400"
    end

    test ~s(accepts a string-keyed "data_type" of "mic_e") do
      packet = %{
        "data_type" => "mic_e",
        "destination" => "S3RS2Y",
        "data_extended" => %{"comment" => "Happy Trails ...146.52_%"}
      }

      assert DeviceParser.extract_device_identifier(packet) == "APY400"
    end

    test ~s(accepts a string-keyed "data_type" of "mic_e_old") do
      packet = %{
        "data_type" => "mic_e_old",
        "destination" => "S3RS2Y",
        "data_extended" => %{"comment" => "]Kenwood="}
      }

      assert DeviceParser.extract_device_identifier(packet) == "APK102"
    end

    test "returns nil rather than the encoded-latitude destination when unidentifiable" do
      packet = %{
        data_type: :mic_e,
        destination: "T5TYR2",
        data_extended: %{comment: "432.812MHz Andy"}
      }

      assert DeviceParser.extract_device_identifier(packet) == nil
    end

    test "still prefers an already-resolved device_identifier" do
      packet = %{device_identifier: "APK004", data_type: :mic_e, destination: "S3RS2Y"}
      assert DeviceParser.extract_device_identifier(packet) == "APK004"
    end

    test "identifies a Mic-E radio end to end from a raw packet" do
      raw = ~s(W5DGK-9>S3RS2Y,WIDE1-1,qAR,W5NGU-3:`|<yl k/`"6;}Happy Trails ...146.52_% )
      {:ok, parsed} = Aprs.parse(raw)

      assert DeviceParser.extract_device_identifier(parsed) == "APY400"
    end
  end
end
