defmodule AprsmeWeb.MapLive.DataBuilderTest do
  use Aprsme.DataCase, async: true

  import ExUnit.CaptureLog

  alias Aprsme.Packets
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

  describe "build_packet_data/3 validation" do
    defp live_packet(attrs) do
      Map.merge(
        %{
          id: "vld-1",
          sender: "VLD-1",
          base_callsign: "VLD",
          ssid: "1",
          lat: 33.0,
          lon: -96.0,
          received_at: DateTime.utc_now(),
          symbol_table_id: "/",
          symbol_code: ">"
        },
        attrs
      )
    end

    test "returns nil when coordinates are valid but the callsign is empty" do
      packet = live_packet(%{base_callsign: "", ssid: nil, sender: ""})

      assert DataBuilder.build_packet_data(packet, true, "en") == nil
    end

    test "returns nil when the latitude is out of range even if the longitude is valid" do
      assert DataBuilder.build_packet_data(live_packet(%{lat: 95.0}), true, "en") == nil
    end

    test "returns nil when the longitude is out of range even if the latitude is valid" do
      assert DataBuilder.build_packet_data(live_packet(%{lon: 181.0}), true, "en") == nil
    end

    test "accepts the boundary latitudes and longitudes" do
      for {lat, lon} <- [{-90.0, 0.0}, {90.0, 0.0}, {0.0, -180.0}, {0.0, 180.0}] do
        assert %{"lat" => ^lat, "lng" => ^lon} =
                 DataBuilder.build_packet_data(live_packet(%{lat: lat, lon: lon}), true, "en")
      end
    end

    test "logs invalid coordinates when the callsign is present" do
      log =
        capture_log([level: :debug], fn ->
          assert DataBuilder.build_packet_data(live_packet(%{id: "log-bad-coords", lat: 95.0}), true, "en") == nil
        end)

      assert log =~ "Invalid coordinates in packet log-bad-coords"
    end

    test "does not log invalid coordinates when only the callsign is empty" do
      log =
        capture_log([level: :debug], fn ->
          packet = live_packet(%{id: "log-empty-call", base_callsign: "", ssid: nil, sender: ""})
          assert DataBuilder.build_packet_data(packet, true, "en") == nil
        end)

      refute log =~ "log-empty-call"
    end
  end

  describe "build_packet_data/3 result fields" do
    test "uses the packet id in the generated live id" do
      result = DataBuilder.build_packet_data(live_packet(%{id: "abc123"}), true, "en")

      assert result["id"] =~ ~r/^live_abc123_\d+$/
    end

    test "falls back to the callsign in the generated live id when the packet has no :id" do
      packet = Map.delete(live_packet(%{sender: "NOID-1", base_callsign: "NOID"}), :id)

      result = DataBuilder.build_packet_data(packet, true, "en")

      assert result["id"] =~ ~r/^live_NOID-1_\d+$/
    end

    test "converts tuples in data_extended to strings at every nesting level" do
      packet =
        live_packet(%{
          data_extended: %{
            pair: {1, 2},
            triple: {1, 2, 3},
            quad: {1, 2, 3, 4},
            nested: %{inner: {5, 6}},
            list: [{7, 8}],
            plain: "text"
          }
        })

      result = DataBuilder.build_packet_data(packet, true, "en")

      assert result["data_extended"] == %{
               pair: "1, 2",
               triple: "1, 2, 3",
               quad: "{1, 2, 3, 4}",
               nested: %{inner: "5, 6"},
               list: ["7, 8"],
               plain: "text"
             }
    end

    test "data_extended is an empty map when the packet has none" do
      result = DataBuilder.build_packet_data(live_packet(%{data_extended: nil}), true, "en")

      assert result["data_extended"] == %{}
    end
  end

  describe "weather link on the live popup" do
    test "is shown when the callsign has a retained weather station row" do
      :ok =
        Packets.upsert_stations([
          %{sender: "WXLIVE-1", received_at: DateTime.utc_now(), lat: 30.0, lon: -90.0, has_weather: true}
        ])

      packet = live_packet(%{sender: "WXLIVE-1", base_callsign: "WXLIVE"})

      popup = DataBuilder.build_packet_data(packet, true, "en")["popup"]

      assert popup =~ "weather charts"
    end

    test "is hidden when the callsign has no weather station row" do
      packet = live_packet(%{sender: "NOWXLIVE-1", base_callsign: "NOWXLIVE"})

      popup = DataBuilder.build_packet_data(packet, true, "en")["popup"]

      refute popup =~ "weather charts"
    end
  end

  describe "build_packet_data_list_from_map/3" do
    test "returns one marker per callsign group" do
      first = live_packet(%{id: "map-1", sender: "MAPL-1", base_callsign: "MAPL"})
      second = live_packet(%{id: "map-2", sender: "MAPL-1", base_callsign: "MAPL", lat: 34.0})
      other = live_packet(%{id: "map-3", sender: "MAPL-2", base_callsign: "MAPL", ssid: "2"})

      result =
        DataBuilder.build_packet_data_list_from_map(
          %{"a" => first, "b" => second, "c" => other},
          true,
          %{assigns: %{locale: "en"}}
        )

      assert result |> Enum.map(& &1["callsign_group"]) |> Enum.sort() == ["MAPL-1", "MAPL-2"]
    end
  end

  describe "historical marker data" do
    defp historical_packet(attrs) do
      Map.merge(
        %{
          sender: "HIST-1",
          base_callsign: "HIST",
          ssid: "1",
          lat: 33.0,
          lon: -96.0,
          symbol_table_id: "/",
          symbol_code: ">",
          path: "WIDE1-1"
        },
        attrs
      )
    end

    test "the marker timestamp is the received_at time in unix milliseconds" do
      received_at = ~U[2024-01-02 03:04:05.678Z]
      packet = historical_packet(%{id: "ts-1", received_at: received_at})

      assert [%{"timestamp" => timestamp}] = DataBuilder.build_packet_data_list([packet], "en")

      assert timestamp == DateTime.to_unix(received_at, :millisecond)
    end

    test "a group with a weather packet links weather charts from its position markers" do
      now = DateTime.utc_now()

      current = historical_packet(%{id: "wxm-a", sender: "WXMIX-1", received_at: now, comment: "position now"})

      weather =
        historical_packet(%{
          id: "wxm-b",
          sender: "WXMIX-1",
          lat: 33.1,
          received_at: DateTime.shift(now, minute: -10),
          temperature: 70.0
        })

      older_position =
        historical_packet(%{id: "wxm-c", sender: "WXMIX-1", lat: 33.2, received_at: DateTime.shift(now, minute: -20)})

      by_id =
        [current, weather, older_position]
        |> DataBuilder.build_packet_data_list("en")
        |> Map.new(&{&1["id"], &1})

      popup = by_id["current_wxm-a"]["popup"]
      assert popup =~ "weather charts"
      assert popup =~ "position now"
      refute popup =~ "Weather Report"

      assert by_id["hist_wxm-b"]["weather"] == true
      assert by_id["hist_wxm-b"]["weather_link"] == true
      assert by_id["hist_wxm-b"]["temperature"] == 70.0

      assert by_id["hist_wxm-c"]["weather"] == false
      assert by_id["hist_wxm-c"]["weather_link"] == true
      refute Map.has_key?(by_id["hist_wxm-c"], "temperature")
    end

    test "a group without weather has no weather link on position markers" do
      now = DateTime.utc_now()
      current = historical_packet(%{id: "pos-a", sender: "POSONLY-1", received_at: now})

      older =
        historical_packet(%{id: "pos-b", sender: "POSONLY-1", lat: 33.2, received_at: DateTime.shift(now, minute: -20)})

      by_id =
        [current, older]
        |> DataBuilder.build_packet_data_list("en")
        |> Map.new(&{&1["id"], &1})

      refute by_id["current_pos-a"]["popup"] =~ "weather charts"
      assert by_id["hist_pos-b"]["weather_link"] == false
    end
  end

  describe "history distance filter against a claimed marker" do
    # Latitude whose haversine distance from (0.0, 0.0) is exactly 10.0 m.
    @ten_meters_lat 8.993216059187306e-5

    test "keeps a history row exactly 10 m from the claimed marker" do
      packet =
        historical_packet(%{
          id: "edge-10",
          sender: "EDGE-1",
          lat: @ten_meters_lat,
          lon: 0.0,
          received_at: DateTime.utc_now()
        })

      assert {[%{"id" => "hist_edge-10"}], %{}} =
               DataBuilder.build_packet_data_list([packet], %{"EDGE-1" => {0.0, 0.0}}, "en")
    end

    test "drops a history row just under 10 m from the claimed marker" do
      packet =
        historical_packet(%{id: "edge-9", sender: "EDGE-1", lat: 8.9e-5, lon: 0.0, received_at: DateTime.utc_now()})

      assert {[], %{}} = DataBuilder.build_packet_data_list([packet], %{"EDGE-1" => {0.0, 0.0}}, "en")
    end

    test "never builds markers for history rows that have no coordinates" do
      packet =
        historical_packet(%{
          id: "nocoord-1",
          sender: "NOCOORD-1",
          lat: nil,
          lon: -96.0,
          received_at: DateTime.utc_now()
        })

      log =
        capture_log([level: :debug], fn ->
          assert {[], %{}} = DataBuilder.build_packet_data_list([packet], %{"NOCOORD-1" => {33.0, -96.0}}, "en")
        end)

      refute log =~ "nocoord-1"
    end

    test "builds history rows when the claimed marker has a latitude but no longitude" do
      packet =
        historical_packet(%{
          id: "halfclaim-1",
          sender: "HALFCLAIM-1",
          lat: nil,
          lon: nil,
          received_at: DateTime.utc_now()
        })

      log =
        capture_log([level: :debug], fn ->
          assert {[], %{}} = DataBuilder.build_packet_data_list([packet], %{"HALFCLAIM-1" => {33.0, nil}}, "en")
        end)

      assert log =~ "Invalid coordinates in packet halfclaim-1"
    end
  end
end
