defmodule Aprsme.EncodingUtilsTest do
  use ExUnit.Case, async: true

  alias Aprsme.EncodingUtils
  alias Aprsme.Packet

  doctest EncodingUtils

  describe "sanitize_string/1" do
    test "handles nil input" do
      assert EncodingUtils.sanitize_string(nil) == nil
    end

    test "handles non-binary input" do
      assert EncodingUtils.sanitize_string(123) == 123
      assert EncodingUtils.sanitize_string(:atom) == :atom
    end

    test "sanitizes invalid UTF-8 sequences" do
      # Binary with invalid UTF-8 bytes (0xD3 and 0xD1 from the error)
      invalid_binary = <<85, 78, 73, 211, 78, 32, 80, 65, 78, 65, 77, 69, 209, 65>>
      result = EncodingUtils.sanitize_string(invalid_binary)

      # Should be a valid UTF-8 string
      assert String.valid?(result)

      # Should contain some recognizable text
      assert String.contains?(result, "UNI")
      assert String.contains?(result, "PANAME")
    end

    test "handles mixed valid and invalid UTF-8" do
      # "Hello" + invalid byte + "World"
      mixed_binary = <<72, 101, 108, 108, 111, 211, 87, 111, 114, 108, 100>>
      result = EncodingUtils.sanitize_string(mixed_binary)

      assert String.valid?(result)
      assert String.starts_with?(result, "Hello")
      assert String.ends_with?(result, "World")
    end
  end

  describe "sanitize_packet/1" do
    test "sanitizes string values in data map" do
      invalid_bits = <<72, 101, 108, 108, 111, 211, 87, 111, 114, 108, 100>>

      packet = %Packet{
        id: "test-id",
        sender: "TEST-1",
        path: "TCPIP*",
        destination: "APX100",
        data_type: :position,
        base_callsign: "TEST",
        ssid: "1",
        data: %{"telemetry_bits" => invalid_bits, "radiorange" => "0050"}
      }

      sanitized = EncodingUtils.sanitize_packet(packet)

      assert String.valid?(sanitized.data["telemetry_bits"])
      assert String.contains?(sanitized.data["telemetry_bits"], "Hello")
      assert String.contains?(sanitized.data["telemetry_bits"], "World")
      # Non-string values in data map are preserved
      assert sanitized.data["radiorange"] == "0050"
    end

    test "leaves a packet without a data map alone" do
      packet = %Packet{id: "test-id", sender: "TEST-1", data: nil}

      assert EncodingUtils.sanitize_packet(packet).data == nil
    end

    test "passes a non-map data value through untouched" do
      packet = %Packet{id: "test-id", sender: "TEST-1", data: "not-a-map"}

      assert EncodingUtils.sanitize_packet(packet).data == "not-a-map"
    end
  end

  # `data_extended` is a parser attr, not a stored column: the consumer drops it
  # before insert, so only in-flight attrs maps ever carry it.
  # sanitize_data_extended/1 is private and reached through sanitize_packet/1.
  describe "sanitize_packet/1 data_extended sanitization" do
    test "passes nil data_extended through unchanged" do
      assert EncodingUtils.sanitize_packet(%{data_extended: nil}).data_extended == nil
    end

    test "sanitizes string-keyed comment in data_extended map" do
      result = EncodingUtils.sanitize_packet(%{data_extended: %{"comment" => <<0, 65, 66, 67>>}})
      assert result.data_extended == %{"comment" => "ABC"}
    end

    test "sanitizes atom-keyed comment in data_extended map" do
      invalid_comment = <<72, 101, 108, 108, 111, 211, 87, 111, 114, 108, 100>>

      result =
        EncodingUtils.sanitize_packet(%{data_extended: %{comment: invalid_comment, latitude: 12.34, longitude: -56.78}})

      assert String.valid?(result.data_extended.comment)
      assert result.data_extended.latitude == 12.34
      assert result.data_extended.longitude == -56.78
    end

    test "sanitizes the comment of a parsed Mic-E data_extended" do
      invalid_comment = <<72, 101, 108, 108, 111, 211, 87, 111, 114, 108, 100>>
      {:ok, packet} = Aprs.parse(~s(KD8XYZ-9>T2SXTS,WIDE1-1:`(_fn"Oj/]"4H}Testing Mic-E))
      data_extended = %{packet.data_extended | comment: invalid_comment}

      result = EncodingUtils.sanitize_packet(%{data_extended: data_extended})

      assert String.valid?(result.data_extended.comment)
      assert result.data_extended.latitude == packet.data_extended.latitude
    end

    test "passes a struct data_extended through unchanged" do
      date = ~D[2024-01-01]

      assert EncodingUtils.sanitize_packet(%{data_extended: date}).data_extended == date
    end

    test "passes a non-map data_extended through unchanged" do
      assert EncodingUtils.sanitize_packet(%{data_extended: "raw"}).data_extended == "raw"
      assert EncodingUtils.sanitize_packet(%{data_extended: [1, 2]}).data_extended == [1, 2]
    end

    test "sanitizes string values in a generic data_extended map without a comment" do
      result = EncodingUtils.sanitize_packet(%{data_extended: %{note: <<0, 65, 66>>, count: 3}})

      assert result.data_extended == %{note: "AB", count: 3}
    end

    test "passes non-string values through unchanged" do
      data = %{some_field: "value", number: 42}
      assert EncodingUtils.sanitize_packet(%{data_extended: data}).data_extended == data
    end
  end

  describe "to_float/1" do
    test "converts integer to float" do
      assert EncodingUtils.to_float(1) == 1.0
      assert EncodingUtils.to_float(0) == 0.0
      assert EncodingUtils.to_float(-42) == -42.0
    end

    test "returns float unchanged" do
      assert EncodingUtils.to_float(1.5) == 1.5
      assert EncodingUtils.to_float(-3.14) == -3.14
      assert EncodingUtils.to_float(0.0) == 0.0
    end

    test "returns nil for out-of-range integer" do
      assert is_nil(EncodingUtils.to_float(10_000_000_000_000_000))
      assert is_nil(EncodingUtils.to_float(-10_000_000_000_000_000))
    end

    test "accepts integers exactly at the inclusive bounds" do
      assert EncodingUtils.to_float(-9_000_000_000_000_000) == -9.0e15
      assert EncodingUtils.to_float(9_000_000_000_000_000) == 9.0e15
    end

    test "converts valid string to float" do
      assert EncodingUtils.to_float("2.3") == 2.3
      assert EncodingUtils.to_float("42") == 42.0
      assert EncodingUtils.to_float("-7.5") == -7.5
      assert EncodingUtils.to_float("0") == 0.0
    end

    test "handles string with trailing text" do
      assert EncodingUtils.to_float("12.5abc") == 12.5
    end

    test "returns nil for invalid string" do
      assert is_nil(EncodingUtils.to_float("bad"))
      assert is_nil(EncodingUtils.to_float(""))
    end

    test "converts Decimal to float" do
      assert EncodingUtils.to_float(Decimal.new("3.14")) == 3.14
    end

    test "returns nil for nil" do
      assert is_nil(EncodingUtils.to_float(nil))
    end

    test "returns nil for unsupported types" do
      assert is_nil(EncodingUtils.to_float(:atom))
      assert is_nil(EncodingUtils.to_float([1, 2]))
      assert is_nil(EncodingUtils.to_float(%{a: 1}))
    end
  end

  describe "normalize_data_type/1" do
    test "converts atom value with atom key" do
      assert EncodingUtils.normalize_data_type(%{data_type: :weather}) == %{data_type: "weather"}
    end

    test "converts atom value with string key" do
      assert EncodingUtils.normalize_data_type(%{"data_type" => :position}) == %{"data_type" => "position"}
    end

    test "leaves string value unchanged" do
      assert EncodingUtils.normalize_data_type(%{data_type: "bar"}) == %{data_type: "bar"}
      assert EncodingUtils.normalize_data_type(%{"data_type" => "baz"}) == %{"data_type" => "baz"}
    end

    test "returns map without data_type unchanged" do
      assert EncodingUtils.normalize_data_type(%{foo: 1}) == %{foo: 1}
    end

    test "returns non-map input unchanged" do
      assert EncodingUtils.normalize_data_type("string") == "string"
      assert EncodingUtils.normalize_data_type(nil) == nil
    end
  end

  describe "weather_fields/0" do
    test "returns all 10 weather fields" do
      fields = EncodingUtils.weather_fields()
      assert length(fields) == 10
    end

    test "includes expected fields" do
      fields = EncodingUtils.weather_fields()
      assert :temperature in fields
      assert :humidity in fields
      assert :wind_speed in fields
      assert :wind_direction in fields
      assert :wind_gust in fields
      assert :pressure in fields
      assert :rain_1h in fields
      assert :rain_24h in fields
      assert :rain_since_midnight in fields
      assert :snow in fields
    end

    test "all fields are atoms" do
      assert Enum.all?(EncodingUtils.weather_fields(), &is_atom/1)
    end
  end

  # sanitize_packet_strings/1 is private; it is reached through
  # sanitize_packet/1, which applies it to the packet's `:data` map.
  describe "sanitize_packet/1 deep string sanitization" do
    test "passes DateTime through unchanged" do
      dt = ~U[2024-01-01 00:00:00Z]
      result = EncodingUtils.sanitize_packet(%{data: %{"ts" => dt}})
      assert result.data["ts"] == dt
    end

    test "passes NaiveDateTime through unchanged" do
      ndt = ~N[2024-01-01 00:00:00]
      result = EncodingUtils.sanitize_packet(%{data: %{"ts" => ndt}})
      assert result.data["ts"] == ndt
    end

    test "sanitizes nested map values" do
      result = EncodingUtils.sanitize_packet(%{data: %{"outer" => %{"inner" => <<0, 65, 66>>}}})
      assert result.data["outer"]["inner"] == "AB"
    end

    test "sanitizes list elements" do
      result = EncodingUtils.sanitize_packet(%{data: %{"list" => ["abc", <<0, 65, 66, 67>>]}})
      assert result.data["list"] == ["abc", "ABC"]
    end

    test "converts struct to map and sanitizes" do
      result = EncodingUtils.sanitize_packet(%{data: %{"uri" => %URI{path: <<0, 72, 73>>}}})
      assert result.data["uri"][:path] == "HI"
    end

    test "passes non-binary values through" do
      result = EncodingUtils.sanitize_packet(%{data: %{"a" => nil, "b" => 42, "c" => true}})
      assert result.data == %{"a" => nil, "b" => 42, "c" => true}
    end
  end

  describe "sanitize_comment/1" do
    test "removes Mic-E telemetry from comment" do
      assert EncodingUtils.sanitize_comment("!w>`!Clb=6.4m/s t=-66.7C") == "Clb=6.4m/s t=-66.7C"
      assert EncodingUtils.sanitize_comment("!w_'!Clb=4.6m/s t=-3.8C") == "Clb=4.6m/s t=-3.8C"
    end

    test "sanitizes both Mic-E telemetry and control characters" do
      # Comment with both Mic-E prefix and invalid UTF-8
      invalid_binary = "!w>`!" <> <<72, 101, 211, 108, 111>>
      result = EncodingUtils.sanitize_comment(invalid_binary)

      assert String.valid?(result)
      refute String.starts_with?(result, "!")
      assert String.contains?(result, "He")
      assert String.contains?(result, "lo")
    end

    test "handles normal comments without Mic-E telemetry" do
      assert EncodingUtils.sanitize_comment("Normal comment") == "Normal comment"
      assert EncodingUtils.sanitize_comment("Hello World") == "Hello World"
    end

    test "handles nil input" do
      assert EncodingUtils.sanitize_comment(nil) == nil
    end

    test "handles non-binary input" do
      assert EncodingUtils.sanitize_comment(123) == 123
    end
  end
end
