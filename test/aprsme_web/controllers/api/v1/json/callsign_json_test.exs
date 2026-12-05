defmodule AprsmeWeb.Api.V1.CallsignJSONTest do
  # async: false because the device catalogue lives in the shared :device_cache ETS table.
  use ExUnit.Case, async: false

  alias Aprsme.DeviceCache
  alias Aprsme.Packet
  alias AprsmeWeb.Api.V1.CallsignJSON

  defp base_packet(attrs \\ %{}) do
    defaults = %{
      id: 1,
      base_callsign: "K5ABC",
      ssid: "9",
      sender: "K5ABC-9",
      destination: "APN382",
      path: "WIDE1-1",
      data_type: "position",
      data: %{},
      raw_packet: "K5ABC-9>APN382,WIDE1-1:!3000.00N/09500.00W>test",
      received_at: ~U[2024-01-15 12:00:00Z],
      has_position: true,
      lat: 30.5,
      lon: -95.0,
      course: 180,
      speed: 55.0,
      altitude: 100.0,
      symbol_code: ">",
      symbol_table_id: "/",
      comment: "test",
      timestamp: "t",
      aprs_messaging: false,
      temperature: nil,
      humidity: nil,
      wind_speed: nil,
      wind_direction: nil,
      wind_gust: nil,
      pressure: nil,
      rain_1h: nil,
      rain_24h: nil,
      rain_since_midnight: nil,
      device_identifier: nil,
      addressee: nil,
      message_text: nil,
      message_number: nil
    }

    struct(Packet, Map.merge(defaults, attrs))
  end

  describe "render show.json" do
    test "wraps the packet in a :data key" do
      result = CallsignJSON.render("show.json", %{packet: base_packet()})
      assert result.data.id == 1
    end

    test "includes callsign formatted with ssid" do
      result = CallsignJSON.render("show.json", %{packet: base_packet()})
      assert result.data.callsign == "K5ABC-9"
    end

    test "omits ssid from callsign when nil" do
      result = CallsignJSON.render("show.json", %{packet: base_packet(%{ssid: nil})})
      assert result.data.callsign == "K5ABC"
    end

    test "omits ssid '0' from callsign" do
      result = CallsignJSON.render("show.json", %{packet: base_packet(%{ssid: "0"})})
      assert result.data.callsign == "K5ABC"
    end

    test "derives information_field from raw_packet after the first colon" do
      result = CallsignJSON.render("show.json", %{packet: base_packet()})

      assert result.data.information_field == "!3000.00N/09500.00W>test"
    end

    test "keeps Mic-E data bytes in raw_packet" do
      raw = "MICE-1>APRS:`abc" <> <<0x1C, 0x7F>> <> "def"
      result = CallsignJSON.render("show.json", %{packet: base_packet(%{raw_packet: raw})})

      assert result.data.raw_packet == raw
    end

    test "strips NUL from raw_packet" do
      result = CallsignJSON.render("show.json", %{packet: base_packet(%{raw_packet: "A>B:x" <> <<0>>})})

      assert result.data.raw_packet == "A>B:x"
    end

    test "returns nil information_field when raw_packet is nil" do
      result = CallsignJSON.render("show.json", %{packet: base_packet(%{raw_packet: nil})})

      assert result.data.information_field == nil
    end

    test "retains region and timestamps as compatibility fields" do
      packet = base_packet()
      result = CallsignJSON.render("show.json", %{packet: packet})

      assert result.data.region == nil
      assert result.data.inserted_at == packet.received_at
      assert result.data.updated_at == packet.received_at
    end

    test "includes position with altitude/course/speed when present" do
      result = CallsignJSON.render("show.json", %{packet: base_packet()})
      assert result.data.position.latitude == 30.5
      assert result.data.position.longitude == -95.0
      assert result.data.position.altitude == 100.0
      assert result.data.position.course == 180
      assert result.data.position.speed == 55.0
    end

    test "omits altitude/course/speed from position when nil" do
      packet = base_packet(%{altitude: nil, course: nil, speed: nil})
      result = CallsignJSON.render("show.json", %{packet: packet})
      refute Map.has_key?(result.data.position, :altitude)
      refute Map.has_key?(result.data.position, :course)
      refute Map.has_key?(result.data.position, :speed)
    end

    test "returns nil position when has_position is false" do
      result = CallsignJSON.render("show.json", %{packet: base_packet(%{has_position: false})})
      assert result.data.position == nil
    end

    test "returns nil position when lat and lon are nil" do
      result = CallsignJSON.render("show.json", %{packet: base_packet(%{lat: nil, lon: nil})})
      assert result.data.position == nil
    end

    test "converts Decimal coordinates to floats" do
      packet = base_packet(%{lat: Decimal.new("30.5"), lon: Decimal.new("-95.0")})
      result = CallsignJSON.render("show.json", %{packet: packet})
      assert result.data.position.latitude == 30.5
      assert result.data.position.longitude == -95.0
    end

    test "returns nil symbol when both symbol fields missing" do
      packet = base_packet(%{symbol_code: nil, symbol_table_id: nil})
      result = CallsignJSON.render("show.json", %{packet: packet})
      assert result.data.symbol == nil
    end

    test "includes symbol when present" do
      result = CallsignJSON.render("show.json", %{packet: base_packet()})
      assert result.data.symbol == %{code: ">", table_id: "/"}
    end

    test "returns nil weather when all weather fields empty" do
      result = CallsignJSON.render("show.json", %{packet: base_packet()})
      assert result.data.weather == nil
    end

    test "includes only non-nil weather fields" do
      packet = base_packet(%{temperature: 72.0, humidity: 50.0})
      result = CallsignJSON.render("show.json", %{packet: packet})
      assert result.data.weather == %{temperature: 72.0, humidity: 50.0}
    end

    test "returns nil message when all message fields empty" do
      result = CallsignJSON.render("show.json", %{packet: base_packet()})
      assert result.data.message == nil
    end

    test "includes only non-nil message fields" do
      packet =
        base_packet(%{
          addressee: "BLN",
          message_text: "hello",
          message_number: "001"
        })

      result = CallsignJSON.render("show.json", %{packet: packet})
      assert result.data.message == %{addressee: "BLN", text: "hello", number: "001"}
    end

    test "excludes empty-string values via maybe_add" do
      packet = base_packet(%{comment: ""})
      result = CallsignJSON.render("show.json", %{packet: packet})
      # maybe_add drops empty strings, but comment is a top-level field added
      # unconditionally — so it's retained as-is at the top level.
      assert result.data.comment == ""
    end
  end

  describe "render index.json" do
    test "wraps a list of packets" do
      packets = [base_packet(), base_packet(%{id: 2, sender: "K5ABC-10"})]
      result = CallsignJSON.render("index.json", %{packets: packets})
      assert length(result.data) == 2
      assert Enum.map(result.data, & &1.id) == [1, 2]
    end

    test "handles an empty list" do
      assert CallsignJSON.render("index.json", %{packets: []}) == %{data: []}
    end
  end

  describe "render not_found.json" do
    test "returns nil data and a descriptive message" do
      result = CallsignJSON.render("not_found.json", %{callsign: "K5ABC"})
      assert result.data == nil
      assert result.message == "No packets found for callsign K5ABC"
    end
  end

  describe "equipment rendering" do
    test "returns nil equipment when no equipment data" do
      result = CallsignJSON.render("show.json", %{packet: base_packet()})
      assert result.data.equipment == nil
    end

    test "includes only the device identifier when the catalogue has no match" do
      DeviceCache.put_devices([])
      on_exit(fn -> DeviceCache.put_devices([]) end)

      result = CallsignJSON.render("show.json", %{packet: base_packet(%{device_identifier: "APZZZ9"})})

      assert result.data.equipment == %{device_identifier: "APZZZ9"}
    end

    test "merges the catalogue entry's attributes into equipment" do
      DeviceCache.put_devices([
        %Aprsme.Devices{
          identifier: "APK005",
          model: "TH-D74",
          vendor: "Kenwood",
          contact: "support@kenwood.example",
          class: "handheld"
        }
      ])

      on_exit(fn -> DeviceCache.put_devices([]) end)

      result = CallsignJSON.render("show.json", %{packet: base_packet(%{device_identifier: "APK005"})})

      assert result.data.equipment == %{
               device_identifier: "APK005",
               device_model: "TH-D74",
               device_vendor: "Kenwood",
               device_contact: "support@kenwood.example",
               device_class: "handheld"
             }
    end

    test "omits catalogue attributes that are nil" do
      DeviceCache.put_devices([%Aprsme.Devices{identifier: "APK005", vendor: "Kenwood"}])
      on_exit(fn -> DeviceCache.put_devices([]) end)

      result = CallsignJSON.render("show.json", %{packet: base_packet(%{device_identifier: "APK005"})})

      assert result.data.equipment == %{device_identifier: "APK005", device_vendor: "Kenwood"}
    end

    test "an empty device identifier yields nil equipment" do
      result = CallsignJSON.render("show.json", %{packet: base_packet(%{device_identifier: ""})})

      assert result.data.equipment == nil
    end
  end
end
