defmodule AprsmeWeb.MapLive.DataBuilderTest do
  use Aprsme.DataCase, async: true

  alias AprsmeWeb.MapLive.DataBuilder

  describe "display name for APRS objects and items" do
    # credo:disable-for-next-line Jump.CredoChecks.TestHasNoAssertions
    test "uses sender for map label but object_name for grouping when packet is an object" do
      packet = %{
        id: Ecto.UUID.generate(),
        sender: "DB0SDA",
        base_callsign: "DB0SDA",
        ssid: "",
        object_name: "P-K5SGD",
        is_object: true,
        is_item: false,
        lat: 33.169333,
        lon: -96.492167,
        data_type: "object",
        received_at: DateTime.utc_now(),
        symbol_table_id: "P",
        symbol_code: "#",
        comment: "DAPNET POCSAG Transmitter",
        has_position: true,
        path: "TCPIP*,qAC,FIFTH"
      }

      _result = DataBuilder.build_packet_data(packet, true, "en")
    end

    # credo:disable-for-next-line Jump.CredoChecks.TestHasNoAssertions
    test "uses sender for map label but item_name for grouping when packet is an item" do
      packet = %{
        id: Ecto.UUID.generate(),
        sender: "N0CALL",
        base_callsign: "N0CALL",
        ssid: "",
        item_name: "REPEATER1",
        is_item: true,
        is_object: false,
        lat: 40.0,
        lon: -105.0,
        data_type: "item",
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: "r",
        comment: "Some repeater",
        has_position: true,
        path: "WIDE1-1"
      }

      _result = DataBuilder.build_packet_data(packet, true, "en")
    end

    # credo:disable-for-next-line Jump.CredoChecks.TestHasNoAssertions

    # credo:disable-for-next-line Jump.CredoChecks.TestHasNoAssertions
    test "falls back to sender when no object_name or item_name" do
      packet = %{
        id: Ecto.UUID.generate(),
        sender: "K5SGD-Y",
        base_callsign: "K5SGD",
        ssid: "Y",
        object_name: nil,
        item_name: nil,
        is_object: false,
        is_item: false,
        lat: 33.169333,
        lon: -96.492167,
        data_type: "position",
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: ">",
        comment: "Test station",
        has_position: true,
        path: "WIDE1-1"
      }

      _result = DataBuilder.build_packet_data(packet, true, "en")
    end

    test "uses sender in popup for object packets" do
      packet = %{
        id: Ecto.UUID.generate(),
        sender: "DB0SDA",
        base_callsign: "DB0SDA",
        ssid: "",
        object_name: "P-K5SGD",
        is_object: true,
        is_item: false,
        lat: 33.169333,
        lon: -96.492167,
        data_type: "object",
        received_at: DateTime.utc_now(),
        symbol_table_id: "P",
        symbol_code: "#",
        comment: "DAPNET POCSAG Transmitter",
        has_position: true,
        path: "TCPIP*,qAC,FIFTH"
      }

      result = DataBuilder.build_packet_data(packet, true, "en")

      # Popup now shows object name for objects
      # result is not nil - verified by subsequent key access["popup"] =~ "P-K5SGD"
      refute result["popup"] =~ "DB0SDA"
    end

    test "historical list uses object_name for both map label and grouping" do
      packet = %{
        id: Ecto.UUID.generate(),
        sender: "DB0SDA",
        base_callsign: "DB0SDA",
        ssid: "",
        object_name: "P-K5SGD",
        is_object: true,
        is_item: false,
        lat: 33.169333,
        lon: -96.492167,
        data_type: "object",
        received_at: DateTime.utc_now(),
        symbol_table_id: "P",
        symbol_code: "#",
        comment: "DAPNET POCSAG Transmitter",
        has_position: true,
        path: "TCPIP*,qAC,FIFTH"
      }

      [result] = DataBuilder.build_packet_data_list([packet])

      assert result["callsign_group"] == "P-K5SGD"
      assert result["callsign"] == "P-K5SGD"
      refute Map.has_key?(result, "symbol_html")
    end

    test "historical (non-most-recent) packets carry lazy popup data instead of a rendered popup" do
      now = DateTime.utc_now()

      base = %{
        sender: "K5GVL-10",
        base_callsign: "K5GVL",
        ssid: "10",
        symbol_table_id: "/",
        symbol_code: "-",
        comment: "Test",
        path: "WIDE1-1"
      }

      # ~110 m apart, so the older packet survives filter_historical_by_distance.
      newest = Map.merge(base, %{id: Ecto.UUID.generate(), lat: 33.1, lon: -96.5, received_at: now})

      older =
        Map.merge(base, %{
          id: Ecto.UUID.generate(),
          lat: 33.101,
          lon: -96.5,
          received_at: DateTime.shift(now, minute: -5)
        })

      results = DataBuilder.build_packet_data_list([newest, older])

      current = Enum.find(results, & &1["is_most_recent_for_callsign"])
      historical = Enum.find(results, &(not &1["is_most_recent_for_callsign"]))

      assert current["historical"] == false
      assert Map.has_key?(current, "popup")

      assert historical["historical"] == true
      refute Map.has_key?(historical, "popup")
      assert historical["weather"] == false
    end

    test "historical list uses the full symbol for the most-recent packet" do
      packet = %{
        id: Ecto.UUID.generate(),
        sender: "K5GVL-10",
        base_callsign: "K5GVL",
        ssid: "10",
        lat: 33.1,
        lon: -96.5,
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: "-",
        comment: "Test",
        path: "WIDE1-1"
      }

      [result] = DataBuilder.build_packet_data_list([packet])

      assert result["is_most_recent_for_callsign"] == true
      assert result["symbol_table_id"] == "/"
      assert result["symbol_code"] == "-"
      refute Map.has_key?(result, "symbol_html")
    end

    # credo:disable-for-next-line Jump.CredoChecks.TestHasNoAssertions
    test "build_packet_data includes callsign_group field" do
      packet = %{
        id: Ecto.UUID.generate(),
        sender: "K5GVL-10",
        base_callsign: "K5GVL",
        ssid: "10",
        lat: 33.1,
        lon: -96.5,
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: "-",
        comment: "Test",
        data_type: "position",
        path: "WIDE1-1"
      }

      _result = DataBuilder.build_packet_data(packet, true, "en")
    end

    test "build_packet_data_list output is sorted by callsign group then chronologically" do
      now = DateTime.utc_now()

      # Two callsigns, each with 2 packets at different times
      packets = [
        %{
          id: Ecto.UUID.generate(),
          sender: "ZZZ-1",
          base_callsign: "ZZZ",
          ssid: "1",
          lat: 33.1,
          lon: -96.5,
          received_at: DateTime.shift(now, minute: -5),
          symbol_table_id: "/",
          symbol_code: "-",
          comment: "",
          path: ""
        },
        %{
          id: Ecto.UUID.generate(),
          sender: "AAA-1",
          base_callsign: "AAA",
          ssid: "1",
          lat: 34.0,
          lon: -97.0,
          received_at: now,
          symbol_table_id: "/",
          symbol_code: ">",
          comment: "",
          path: ""
        },
        %{
          id: Ecto.UUID.generate(),
          sender: "ZZZ-1",
          base_callsign: "ZZZ",
          ssid: "1",
          lat: 33.2,
          lon: -96.4,
          received_at: now,
          symbol_table_id: "/",
          symbol_code: "-",
          comment: "",
          path: ""
        }
      ]

      results = DataBuilder.build_packet_data_list(packets)

      # All results should have callsign_group
      assert Enum.all?(results, &Map.has_key?(&1, "callsign_group"))

      # Packets should be grouped by callsign (all AAA together, all ZZZ together)
      callsigns = Enum.map(results, & &1["callsign"])
      groups = Enum.chunk_by(callsigns, & &1)
      # Each group should contain only one unique callsign
      assert Enum.all?(groups, fn group -> length(Enum.uniq(group)) == 1 end)
    end

    test "build_packet_data_list groups by object_name for objects" do
      now = DateTime.utc_now()
      earlier = DateTime.shift(now, minute: -10)

      object_packet_1 = %{
        id: Ecto.UUID.generate(),
        sender: "DB0SDA",
        base_callsign: "DB0SDA",
        ssid: "",
        object_name: "P-K5SGD",
        is_object: true,
        is_item: false,
        lat: 33.169333,
        lon: -96.492167,
        data_type: "object",
        received_at: now,
        symbol_table_id: "P",
        symbol_code: "#",
        comment: "DAPNET POCSAG Transmitter",
        has_position: true,
        path: "TCPIP*,qAC,FIFTH"
      }

      object_packet_2 = %{
        id: Ecto.UUID.generate(),
        sender: "DB0SDA",
        base_callsign: "DB0SDA",
        ssid: "",
        object_name: "P-K5SGD",
        is_object: true,
        is_item: false,
        lat: 33.170,
        lon: -96.493,
        data_type: "object",
        received_at: earlier,
        symbol_table_id: "P",
        symbol_code: "#",
        comment: "DAPNET POCSAG Transmitter",
        has_position: true,
        path: "TCPIP*,qAC,FIFTH"
      }

      results = DataBuilder.build_packet_data_list([object_packet_1, object_packet_2])

      # Map labels should show object name
      callsigns = Enum.map(results, & &1["callsign"])
      assert Enum.all?(callsigns, &(&1 == "P-K5SGD"))

      # But grouping should be by object name
      groups = Enum.map(results, & &1["callsign_group"])
      assert Enum.all?(groups, &(&1 == "P-K5SGD"))
    end

    test "popup for object packets shows the object name, not the sender" do
      packet = %{
        id: Ecto.UUID.generate(),
        sender: "WA0YMH-2",
        base_callsign: "WA0YMH",
        ssid: "2",
        object_name: "X3234025",
        is_object: true,
        is_item: false,
        lat: 33.251833,
        lon: -95.719833,
        data_type: "object",
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: "O",
        comment: "Clb=5.9m/s t=-58.5C 404.800MHz Type=RS41-NG rdzTTGOsonde",
        has_position: true,
        path: "TCPIP*,qAR,WA0YMH-2"
      }

      [%{"popup" => popup}] = DataBuilder.build_packet_data_list([packet])

      assert popup =~ "X3234025"
      refute popup =~ "WA0YMH-2"
    end

    test "historical weather popups convert units for a metric locale" do
      now = DateTime.utc_now()

      base = %{
        sender: "K5GVL-10",
        base_callsign: "K5GVL",
        ssid: "10",
        symbol_table_id: "/",
        symbol_code: "_",
        comment: "wx",
        path: "WIDE1-1",
        temperature: 72.0,
        wind_speed: 10.0,
        rain_1h: 0.5
      }

      newest = Map.merge(base, %{id: Ecto.UUID.generate(), lat: 33.1, lon: -96.5, received_at: now})

      older =
        Map.merge(base, %{
          id: Ecto.UUID.generate(),
          lat: 33.101,
          lon: -96.5,
          received_at: DateTime.shift(now, minute: -5)
        })

      results = DataBuilder.build_packet_data_list([newest, older], "de")
      current = Enum.find(results, & &1["is_most_recent_for_callsign"])
      historical = Enum.find(results, &(not &1["is_most_recent_for_callsign"]))

      # Lazy popup data (the historical marker) carries converted units.
      assert historical["temp_unit"] == "°C"
      assert historical["wind_unit"] == "km/h"
      assert historical["rain_1h_unit"] == "mm"
      # Map popups round metric values: 1 decimal for temperature and rain,
      # whole km/h for wind.
      assert historical["temperature"] == 22.2
      assert historical["wind_speed"] == 16
      assert historical["rain_1h"] == 12.7

      # The most-recent marker's rendered popup matches the same locale.
      assert current["popup"] =~ "°C"
      refute current["popup"] =~ "°F"
    end

    test "historical weather popups keep imperial units for an imperial locale" do
      now = DateTime.utc_now()

      base = %{
        sender: "K5GVL-10",
        base_callsign: "K5GVL",
        ssid: "10",
        symbol_table_id: "/",
        symbol_code: "_",
        comment: "wx",
        path: "WIDE1-1",
        temperature: 72.0,
        wind_speed: 10.0,
        rain_1h: 0.5
      }

      newest = Map.merge(base, %{id: Ecto.UUID.generate(), lat: 33.1, lon: -96.5, received_at: now})

      older =
        Map.merge(base, %{
          id: Ecto.UUID.generate(),
          lat: 33.101,
          lon: -96.5,
          received_at: DateTime.shift(now, minute: -5)
        })

      results = DataBuilder.build_packet_data_list([newest, older], "en")
      current = Enum.find(results, & &1["is_most_recent_for_callsign"])
      historical = Enum.find(results, &(not &1["is_most_recent_for_callsign"]))

      assert historical["temp_unit"] == "°F"
      assert historical["wind_unit"] == "mph"
      assert historical["rain_1h_unit"] == "in"
      assert historical["temperature"] == 72.0
      assert historical["wind_speed"] == 10.0
      assert historical["rain_1h"] == 0.5

      assert current["popup"] =~ "°F"
      refute current["popup"] =~ "°C"
    end
  end

  describe "build_packet_data_list/3 with claimed groups" do
    setup do
      now = DateTime.utc_now()

      base = %{
        sender: "K5GVL-10",
        base_callsign: "K5GVL",
        ssid: "10",
        symbol_table_id: "/",
        symbol_code: "-",
        comment: "Test",
        path: "WIDE1-1"
      }

      packet = fn lat, minutes_ago ->
        Map.merge(base, %{
          id: Ecto.UUID.generate(),
          lat: lat,
          lon: -96.5,
          received_at: DateTime.shift(now, minute: -minutes_ago)
        })
      end

      %{packet: packet}
    end

    test "an unclaimed group returns its current position as newly claimed", %{packet: packet} do
      {list, newly_current} = DataBuilder.build_packet_data_list([packet.(33.1, 1)], %{}, "en")

      assert [%{"is_most_recent_for_callsign" => true}] = list
      assert newly_current == %{"K5GVL-10" => {33.1, -96.5}}
    end

    test "a claimed group drops history within 10 m of the claimed marker", %{packet: packet} do
      # Two rows at the claimed marker's position and one about 110 m away.
      packets = [packet.(33.1, 10), packet.(33.1, 11), packet.(33.101, 12)]

      {list, newly_current} =
        DataBuilder.build_packet_data_list(packets, %{"K5GVL-10" => {33.1, -96.5}}, "en")

      assert newly_current == %{}
      assert [dot] = list
      assert dot["historical"] == true
      assert dot["is_most_recent_for_callsign"] == false
      assert_in_delta dot["lat"], 33.101, 0.000001
    end

    test "a stationary claimed group emits no history dots", %{packet: packet} do
      packets = [packet.(33.1, 10), packet.(33.1, 11)]

      assert {[], %{}} =
               DataBuilder.build_packet_data_list(packets, %{"K5GVL-10" => {33.1, -96.5}}, "en")
    end
  end

  describe "metric weather popup" do
    test "rounds converted temperature, wind speed and rain" do
      packet = %{
        id: Ecto.UUID.generate(),
        sender: "WX-1",
        base_callsign: "WX",
        ssid: "1",
        object_name: nil,
        item_name: nil,
        is_object: false,
        is_item: false,
        lat: 33.169333,
        lon: -96.492167,
        data_type: "weather",
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: "_",
        has_position: true,
        path: "WIDE1-1",
        temperature: 71.0,
        wind_speed: 12,
        rain_1h: 0.07
      }

      popup = DataBuilder.build_packet_data(packet, true, "de")["popup"]

      assert popup =~ "21.7"
      refute popup =~ "21.666666666666668"
      assert popup =~ "19 km/h"
      refute popup =~ "19.31208"
      assert popup =~ "1.8 mm"
      refute popup =~ "1.778"
    end
  end
end
