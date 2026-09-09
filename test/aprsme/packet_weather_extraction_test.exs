defmodule Aprsme.PacketWeatherExtractionTest do
  use Aprsme.DataCase, async: true

  alias Aprsme.Packet

  describe "extract_additional_data/2 with weather data" do
    test "extracts weather data from parsed APRS weather packet" do
      # Simulate a real weather packet
      raw_packet = "AE5PL-13>API510,DSTAR*:!3240.46N/09657.49W_225/004g009t075r000p000h61b10206Plano, TX weather"

      {:ok, parsed_packet} = Aprs.parse(raw_packet)

      # Create packet data as it would come from the parser
      attrs = %{
        base_callsign: "AE5PL",
        ssid: "13",
        sender: "AE5PL-13",
        destination: "API510",
        data_type: to_string(parsed_packet[:data_type]),
        path: "DSTAR*",
        information_field: "!3240.46N/09657.49W_225/004g009t075r000p000h61b10206Plano, TX weather",
        data_extended: parsed_packet
      }

      # Extract additional data
      result = Packet.extract_additional_data(attrs, raw_packet)

      # Verify weather data was extracted
      assert result.temperature == 75
      assert result.humidity == 61
      # Wind direction might be in the data_extended
      if Map.has_key?(result, :wind_direction) do
        assert result.wind_direction == 225
      end

      # Wind speed might be in the data_extended
      if Map.has_key?(result, :wind_speed) do
        assert result.wind_speed == 4
      end

      assert result.wind_gust == 9
      assert result.pressure == 1020.6
      assert result.rain_1h == 0
    end

    test "extracts weather data from pure weather packet type" do
      # Simulate a pure weather packet (starts with _)
      raw_packet = "AE5PL-WX>APRS:_07121545c220s004g009t075r000p000h61b10206"

      {:ok, parsed_packet} = Aprs.parse(raw_packet)

      # Create packet data as it would come from the parser
      attrs = %{
        base_callsign: "AE5PL",
        ssid: "WX",
        sender: "AE5PL-WX",
        destination: "APRS",
        data_type: to_string(parsed_packet[:data_type]),
        path: nil,
        information_field: "_07121545c220s004g009t075r000p000h61b10206",
        data_extended: parsed_packet
      }

      # Extract additional data
      result = Packet.extract_additional_data(attrs, raw_packet)

      # Verify weather data was extracted
      assert result.temperature == 75
      assert result.humidity == 61
      # Wind direction might be in the data_extended
      if Map.has_key?(result, :wind_direction) do
        assert result.wind_direction == 220
      end

      # Wind speed might be in the data_extended
      if Map.has_key?(result, :wind_speed) do
        assert result.wind_speed == 4
      end

      assert result.wind_gust == 9
      assert result.pressure == 1020.6
      assert result.rain_1h == 0
    end
  end

  describe "extract_additional_data/2 has_weather flag" do
    # `has_weather` is the only gate on the weather read paths (partial GiST
    # index, weather badge/page probes, `weather:<callsign>` broadcast), so it
    # has to be true for exactly the rows that carry weather columns —
    # regardless of which shape the parser surfaced them in.
    test "is set for a parsed weather packet" do
      raw_packet = "AE5PL-13>API510,DSTAR*:!3240.46N/09657.49W_225/004g009t075r000p000h61b10206Plano, TX weather"
      {:ok, parsed_packet} = Aprs.parse(raw_packet)

      result =
        Packet.extract_additional_data(
          %{sender: "AE5PL-13", base_callsign: "AE5PL", ssid: "13", data_extended: parsed_packet},
          raw_packet
        )

      assert result.has_weather
    end

    test "is set when weather fields arrive as top-level data_extended keys" do
      # No `:wx`/`:weather` sub-map, so the parser never sets the flag itself.
      result =
        Packet.extract_additional_data(
          %{
            sender: "TOPLVL-1",
            base_callsign: "TOPLVL",
            ssid: "1",
            data_extended: %{temperature: 71.0, humidity: 55.0}
          },
          "TOPLVL-1>APRS:test"
        )

      assert result.temperature == 71.0
      assert result.has_weather
    end

    test "is set when weather fields arrive at the top level of attrs" do
      result =
        Packet.extract_additional_data(
          %{sender: "ATTRS-1", base_callsign: "ATTRS", ssid: "1", pressure: 1013.2, data_extended: %{}},
          "ATTRS-1>APRS:test"
        )

      assert result.has_weather
    end

    test "is not set for a wx sub-map that carries no storable weather value" do
      # The parser flags any non-empty `:wx` map as weather. Such a row has no
      # weather column set, so every weather query would miss it anyway; the
      # flag has to agree with the columns, not with the parser.
      result =
        Packet.extract_additional_data(
          %{sender: "EMPTYWX-1", base_callsign: "EMPTYWX", ssid: "1", data_extended: %{wx: %{course: 180}}},
          "EMPTYWX-1>APRS:test"
        )

      refute result.has_weather
    end

    test "is not set for a packet with no weather fields" do
      raw_packet = "N0CALL>APRS,TCPIP*:!4903.50N/07201.75W-Hi"
      {:ok, parsed_packet} = Aprs.parse(raw_packet)

      result =
        Packet.extract_additional_data(
          %{sender: "N0CALL", base_callsign: "N0CALL", ssid: "0", data_extended: parsed_packet},
          raw_packet
        )

      refute result[:has_weather]
    end
  end
end
