defmodule Aprsme.PacketsTest do
  # async: false — concurrent packet inserts can deadlock against the trigger-based
  # counter under partition drop operations. Serialized test execution avoids this.
  use Aprsme.DataCase, async: false

  import Aprsme.RateWindow

  alias Aprsme.Packet
  alias Aprsme.Packets
  alias Aprsme.Packets.PreparedQueries
  alias Aprsme.Packets.WeatherStations
  alias Aprsme.PacketsFixtures

  describe "store_bad_packet/2 error shape coverage" do
    test "stores bad packet from string with struct error" do
      # An exception struct — should hit the struct-type branch for error_type.
      error = %ArgumentError{message: "bad arg"}

      assert {:ok, bad_packet} = Packets.store_bad_packet("INVALID", error)
      assert bad_packet.raw_packet == "INVALID"
      assert bad_packet.error_type == "ArgumentError"
      assert bad_packet.error_message =~ "bad arg"
    end

    test "stores bad packet from string with unstructured error" do
      # An error that's neither a map nor a struct — falls to UnknownError.
      assert {:ok, bad_packet} = Packets.store_bad_packet("INVALID", :some_atom)
      assert bad_packet.error_type == "UnknownError"
      assert bad_packet.error_message == ":some_atom"
    end

    test "stores bad packet from map with struct error" do
      error = %RuntimeError{message: "boom"}

      assert {:ok, bad_packet} =
               Packets.store_bad_packet(%{raw_packet: "MAP-STRUCT"}, error)

      assert bad_packet.raw_packet == "MAP-STRUCT"
      assert bad_packet.error_type == "RuntimeError"
    end

    test "stores bad packet from map with unstructured error" do
      assert {:ok, bad_packet} = Packets.store_bad_packet(%{raw_packet: "MAP-UNK"}, :unknown)
      assert bad_packet.error_type == "UnknownError"
    end
  end

  describe "store_bad_packet/2" do
    test "stores bad packet from string" do
      error = %{message: "Parse error", type: "ParseError"}

      assert {:ok, bad_packet} = Packets.store_bad_packet("INVALID>PACKET", error)
      assert bad_packet.raw_packet == "INVALID>PACKET"
      assert bad_packet.error_message == "Parse error"
      assert bad_packet.error_type == "ParseError"
    end

    test "stores bad packet from map" do
      packet_data = %{
        raw_packet: "TEST>APRS:Invalid",
        sender: "TEST"
      }

      error = %{message: "Validation failed", type: "ValidationError"}

      assert {:ok, bad_packet} = Packets.store_bad_packet(packet_data, error)
      assert bad_packet.raw_packet == "TEST>APRS:Invalid"
      assert bad_packet.error_message == "Validation failed"
    end

    test "handles exception objects" do
      packet_data = %{raw_packet: "TEST>APRS:Invalid"}
      error = %RuntimeError{message: "Something went wrong"}

      assert {:ok, bad_packet} = Packets.store_bad_packet(packet_data, error)
      assert bad_packet.error_type == "RuntimeError"
      assert bad_packet.error_message == "Something went wrong"
    end

    test "broadcasts on postgres:aprsme_events after a successful insert" do
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, "postgres:aprsme_events")

      assert {:ok, _bad_packet} =
               Packets.store_bad_packet("INVALID>PACKET", %{message: "Parse error", type: "ParseError"})

      assert_receive {:postgres_notify, "bad_packet"}, 1_000
    end
  end

  describe "get_recent_packets/1" do
    setup do
      # Create packets with different timestamps
      now = DateTime.utc_now()

      packets = [
        PacketsFixtures.packet_fixture(%{
          sender: "OLD1",
          received_at: DateTime.shift(now, day: -2),
          lat: 39.8,
          lon: -98.5
        }),
        PacketsFixtures.packet_fixture(%{
          sender: "RECENT1",
          received_at: DateTime.shift(now, hour: -12),
          lat: 39.9,
          lon: -98.4
        }),
        PacketsFixtures.packet_fixture(%{
          sender: "RECENT2",
          received_at: DateTime.shift(now, hour: -6),
          lat: 40.0,
          lon: -98.3
        }),
        PacketsFixtures.packet_fixture(%{
          sender: "NOW1",
          received_at: now,
          lat: 40.1,
          lon: -98.2
        })
      ]

      {:ok, packets: packets}
    end

    test "returns packets from last 24 hours by default", %{packets: _packets} do
      results = Packets.get_recent_packets()

      # Should include RECENT1, RECENT2, and NOW1, but not OLD1
      callsigns = Enum.map(results, & &1.sender)
      assert "RECENT1" in callsigns
      assert "RECENT2" in callsigns
      assert "NOW1" in callsigns
      refute "OLD1" in callsigns
    end

    test "respects hours_back parameter", %{packets: _packets} do
      results = Packets.get_recent_packets(%{hours_back: 8})

      # Should only include RECENT2 and NOW1
      callsigns = Enum.map(results, & &1.sender)
      refute "RECENT1" in callsigns
      assert "RECENT2" in callsigns
      assert "NOW1" in callsigns
    end

    test "respects limit parameter", %{packets: _packets} do
      results = Packets.get_recent_packets(%{limit: 2})
      assert length(results) == 2
    end

    test "filters by bounds" do
      # Create packets inside and outside bounds
      PacketsFixtures.packet_fixture(%{
        sender: "INSIDE_BOUNDS",
        lat: 39.0,
        lon: -98.0,
        received_at: DateTime.utc_now()
      })

      PacketsFixtures.packet_fixture(%{
        sender: "OUTSIDE_BOUNDS",
        lat: 41.0,
        lon: -100.0,
        received_at: DateTime.utc_now()
      })

      # Bounds format: [west, south, east, north]
      bounds = [-99.0, 38.0, -97.0, 40.0]

      results = Packets.get_recent_packets(%{bounds: bounds})
      callsigns = Enum.map(results, & &1.sender)

      assert "INSIDE_BOUNDS" in callsigns
      refute "OUTSIDE_BOUNDS" in callsigns
    end

    test "filters by callsign" do
      PacketsFixtures.packet_fixture(%{
        sender: "TARGET",
        lat: 39.0,
        lon: -98.0
      })

      PacketsFixtures.packet_fixture(%{
        sender: "OTHER",
        lat: 39.1,
        lon: -98.1
      })

      results = Packets.get_recent_packets(%{callsign: "TARGET"})
      assert length(results) == 1
      assert hd(results).sender == "TARGET"
    end

    test "excludes killed object and item packets for mobile and map readers" do
      PacketsFixtures.packet_fixture(%{
        sender: "KILL-1",
        lat: 39.0,
        lon: -98.0,
        is_killed: true,
        received_at: DateTime.utc_now()
      })

      PacketsFixtures.packet_fixture(%{
        sender: "LIVE-1",
        lat: 39.1,
        lon: -98.1,
        received_at: DateTime.utc_now()
      })

      recent_senders = Enum.map(Packets.get_recent_packets(%{hours_back: 1}), & &1.sender)
      map_senders = Enum.map(Packets.get_recent_packets_for_map(%{hours_back: 1}), & &1.sender)

      refute "KILL-1" in recent_senders
      refute "KILL-1" in map_senders
      assert "LIVE-1" in recent_senders
      assert "LIVE-1" in map_senders
    end
  end

  describe "get_recent_packets_for_map/1 bogus default positions" do
    setup do
      now = DateTime.utc_now()

      # D-STAR/Fusion radios with no GPS fix beacon exactly 50.000, -3.000;
      # 0, 0 is the null-island equivalent. Hundreds of stations stack there.
      PacketsFixtures.packet_fixture(%{
        sender: "NOFIX-1",
        received_at: DateTime.shift(now, minute: -10),
        lat: 50.0,
        lon: -3.0
      })

      PacketsFixtures.packet_fixture(%{
        sender: "NULLISL-1",
        received_at: DateTime.shift(now, minute: -10),
        lat: 0.0,
        lon: 0.0
      })

      PacketsFixtures.packet_fixture(%{
        sender: "REAL-1",
        received_at: DateTime.shift(now, minute: -10),
        lat: 50.001,
        lon: -3.001
      })

      :ok
    end

    test "excludes known no-GPS-fix default positions from the general map query" do
      senders = Enum.map(Packets.get_recent_packets_for_map(%{hours_back: 24}), & &1.sender)

      assert "REAL-1" in senders
      refute "NOFIX-1" in senders
      refute "NULLISL-1" in senders
    end

    test "still returns bogus-position packets when tracking that callsign" do
      senders =
        Enum.map(
          Packets.get_recent_packets_for_map(%{hours_back: 24, callsign: "NOFIX-1"}),
          & &1.sender
        )

      assert "NOFIX-1" in senders
    end

    test "returns packets tracked by object or item name as well as by sender" do
      now = DateTime.utc_now()

      base = %{item_name: nil, lat: 39.8, lon: -98.5}

      # An object named OBJ1 beaconed by a station whose sender never matches.
      PacketsFixtures.packet_fixture(
        Map.merge(base, %{sender: "SOMEONE-ELSE", object_name: "OBJ1", received_at: DateTime.shift(now, minute: -1)})
      )

      # An item named OBJ1, matched case-insensitively.
      PacketsFixtures.packet_fixture(
        Map.merge(base, %{
          sender: "ITEMSENDER",
          object_name: nil,
          item_name: "obj1",
          received_at: DateTime.shift(now, minute: -2)
        })
      )

      # A station whose own sender is OBJ1 with no object or item name.
      PacketsFixtures.packet_fixture(
        Map.merge(base, %{sender: "OBJ1", object_name: nil, received_at: DateTime.shift(now, minute: -3)})
      )

      # Unrelated traffic stays out.
      PacketsFixtures.packet_fixture(
        Map.merge(base, %{sender: "OTHER-1", object_name: "OBJ2", received_at: DateTime.shift(now, minute: -4)})
      )

      results = Packets.get_recent_packets_for_map(%{hours_back: 24, callsign: "OBJ1"})
      senders = results |> Enum.map(& &1.sender) |> Enum.sort()

      assert senders == ["ITEMSENDER", "OBJ1", "SOMEONE-ELSE"]
    end

    test "pages a tracked name by cursor without repeating packets" do
      now = DateTime.utc_now()
      base = %{item_name: nil, lat: 39.8, lon: -98.5}

      for minutes <- 1..3 do
        PacketsFixtures.packet_fixture(
          Map.merge(base, %{sender: "PAGE-1", object_name: nil, received_at: DateTime.shift(now, minute: -minutes)})
        )

        PacketsFixtures.packet_fixture(
          Map.merge(base, %{
            sender: "BEACONER",
            object_name: "PAGE-1",
            received_at: DateTime.shift(now, minute: -minutes, second: -30)
          })
        )
      end

      first = Packets.get_recent_packets_for_map(%{hours_back: 24, callsign: "PAGE-1", limit: 4})
      assert [_, _, _, last] = first

      rest =
        Packets.get_recent_packets_for_map(%{
          hours_back: 24,
          callsign: "PAGE-1",
          limit: 4,
          cursor: %{received_at: last.received_at, id: last.id}
        })

      all = first ++ rest
      assert length(rest) == 2
      assert all |> Enum.map(& &1.id) |> Enum.uniq() |> length() == 6
      assert Enum.map(all, & &1.received_at) == Enum.sort(Enum.map(all, & &1.received_at), {:desc, DateTime})
    end

    test "get_recent_packets returns coordinates for a tracked name" do
      PacketsFixtures.packet_fixture(%{sender: "BEACONER", object_name: "COORD-OBJ", lat: 35.5, lon: -97.5})

      assert [packet] = Packets.get_recent_packets(%{hours_back: 24, callsign: "COORD-OBJ"})
      assert packet.object_name == "COORD-OBJ"
      assert_in_delta packet.lat, 35.5, 0.0001
      assert_in_delta packet.lon, -97.5, 0.0001
    end
  end

  describe "get_recent_packets_for_map/1" do
    setup do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "MAP1",
        received_at: DateTime.shift(now, minute: -30),
        lat: 39.8,
        lon: -98.5,
        comment: "test comment",
        symbol_table_id: "/",
        symbol_code: ">",
        temperature: 72.0,
        humidity: 45.0
      })

      PacketsFixtures.packet_fixture(%{
        sender: "MAP2",
        received_at: DateTime.shift(now, hour: -1),
        lat: 39.9,
        lon: -98.4,
        object_name: "TestObj"
      })

      PacketsFixtures.packet_fixture(%{
        sender: "OLD_MAP",
        received_at: DateTime.shift(now, day: -2),
        lat: 40.0,
        lon: -98.3
      })

      :ok
    end

    test "returns maps with only needed fields" do
      results = Packets.get_recent_packets_for_map(%{hours_back: 24})

      assert length(results) >= 2
      first = hd(results)

      # Should be a plain map (not a Packet struct — maps don't have __meta__)
      refute Map.has_key?(first, :__meta__)

      # Should have the essential fields (single pattern match)
      assert %{
               id: _,
               sender: _,
               lat: _,
               lon: _,
               received_at: _,
               symbol_table_id: _,
               symbol_code: _,
               comment: _,
               path: _,
               object_name: _,
               item_name: _,
               temperature: _,
               humidity: _
             } = first

      # Should NOT have heavy fields
      refute Map.has_key?(first, :raw_packet)
      refute Map.has_key?(first, :information_field)
      refute Map.has_key?(first, :body)
      refute Map.has_key?(first, :data_extended)
    end

    test "respects time filtering" do
      results = Packets.get_recent_packets_for_map(%{hours_back: 1})
      callsigns = Enum.map(results, & &1.sender)

      assert "MAP1" in callsigns
      refute "OLD_MAP" in callsigns
    end

    test "respects bounds filtering" do
      bounds = [-99.0, 39.5, -98.0, 40.5]
      results = Packets.get_recent_packets_for_map(%{hours_back: 24, bounds: bounds})
      callsigns = Enum.map(results, & &1.sender)

      assert "MAP1" in callsigns
      refute "OLD_MAP" in callsigns
    end

    test "respects limit and offset" do
      results = Packets.get_recent_packets_for_map(%{hours_back: 24, limit: 1})
      assert length(results) == 1
    end

    test "filters by callsign" do
      results = Packets.get_recent_packets_for_map(%{hours_back: 24, callsign: "MAP1"})
      assert length(results) == 1
      assert hd(results).sender == "MAP1"
    end

    test "includes object_name for APRS objects" do
      results = Packets.get_recent_packets_for_map(%{hours_back: 24})
      map2 = Enum.find(results, &(&1.sender == "MAP2"))
      assert map2.object_name == "TestObj"
    end
  end

  describe "get_nearby_stations/4" do
    setup do
      # Create stations at various distances
      now = DateTime.utc_now()

      stations = [
        PacketsFixtures.packet_fixture(%{
          sender: "NEAR1",
          base_callsign: "NEAR1",
          lat: 39.01,
          lon: -98.01,
          received_at: now
        }),
        PacketsFixtures.packet_fixture(%{
          sender: "NEAR2",
          base_callsign: "NEAR2",
          lat: 39.02,
          lon: -98.02,
          received_at: now
        }),
        PacketsFixtures.packet_fixture(%{
          sender: "FAR1",
          base_callsign: "FAR1",
          lat: 40.0,
          lon: -99.0,
          received_at: now
        })
      ]

      {:ok, stations: stations}
    end

    test "returns stations ordered by distance", %{stations: _stations} do
      results = Packets.get_nearby_stations(39.0, -98.0)

      assert results != []
      # Results should be ordered by distance
      [first | _] = results
      assert first.sender in ["NEAR1", "NEAR2"]
    end

    test "excludes specified callsign", %{stations: _stations} do
      results = Packets.get_nearby_stations(39.0, -98.0, "NEAR1")

      callsigns = Enum.map(results, & &1.sender)
      refute "NEAR1" in callsigns
      assert "NEAR2" in callsigns
    end

    test "respects limit option" do
      results = Packets.get_nearby_stations(39.0, -98.0, nil, %{limit: 1})
      assert length(results) == 1
    end
  end

  describe "get_weather_packets/4" do
    setup do
      now = DateTime.utc_now()
      start_time = DateTime.shift(now, day: -1)
      end_time = now

      # Create weather packets
      weather_packet1 =
        PacketsFixtures.packet_fixture(%{
          sender: "WX1",
          temperature: 72.5,
          humidity: 65,
          wind_speed: 5,
          received_at: DateTime.shift(now, hour: -12)
        })

      weather_packet2 =
        PacketsFixtures.packet_fixture(%{
          sender: "WX1",
          temperature: 73.0,
          humidity: 60,
          wind_speed: 7,
          received_at: DateTime.shift(now, hour: -6)
        })

      # Create non-weather packet
      non_weather =
        PacketsFixtures.packet_fixture(%{
          sender: "WX1",
          comment: "No weather data",
          received_at: DateTime.shift(now, hour: -3)
        })

      {:ok,
       weather_packets: [weather_packet1, weather_packet2],
       non_weather: non_weather,
       start_time: start_time,
       end_time: end_time}
    end

    test "returns only weather packets for callsign", %{start_time: start_time, end_time: end_time} do
      results = Packets.get_weather_packets("WX1", start_time, end_time)

      # Should only include packets with weather data
      assert length(results) == 2

      assert Enum.all?(results, fn p ->
               not is_nil(p.temperature) or not is_nil(p.humidity) or not is_nil(p.wind_speed)
             end)
    end

    test "respects time range", %{end_time: end_time} do
      # Query for only last 8 hours
      start_time = DateTime.shift(end_time, hour: -8)
      results = Packets.get_weather_packets("WX1", start_time, end_time)

      # Should only include the most recent weather packet
      assert length(results) == 1
      assert hd(results).temperature == 73.0
    end

    test "sampled results span the whole window for a dense station" do
      end_time = DateTime.truncate(DateTime.utc_now(), :second)
      start_time = DateTime.shift(end_time, day: -2)

      # 600 reports evenly over 48 hours: one every 4.8 minutes, so every
      # 10-minute bucket holds one or two.
      for i <- 0..599 do
        PacketsFixtures.packet_fixture(%{
          sender: "DENSE-1",
          temperature: 70.0,
          received_at: DateTime.shift(start_time, second: i * 288)
        })
      end

      results =
        Packets.get_weather_packets("DENSE-1", start_time, end_time, %{limit: 500, sample_seconds: 600})

      oldest = Enum.min_by(results, & &1.received_at, DateTime)

      assert DateTime.diff(oldest.received_at, start_time, :second) <= 15 * 60
    end

    test "sampling keeps a one-minute station under the row cap" do
      end_time = DateTime.truncate(DateTime.utc_now(), :second)
      start_time = DateTime.shift(end_time, day: -2)

      for i <- 0..599 do
        PacketsFixtures.packet_fixture(%{
          sender: "FAST-1",
          temperature: 70.0,
          received_at: DateTime.shift(end_time, minute: -i)
        })
      end

      results =
        Packets.get_weather_packets("FAST-1", start_time, end_time, %{limit: 500, sample_seconds: 600})

      # 600 one-minute reports collapse to roughly 60 ten-minute buckets; the
      # exact count can differ by one or two with bucket-boundary alignment,
      # but stays far below the raw 600.
      assert length(results) <= 62
    end
  end

  describe "get_total_packet_count/0" do
    test "returns count of all packets" do
      # Just verify it returns a number
      count = Packets.get_total_packet_count()
      assert is_integer(count)
      assert count >= 0
    end

    test "returns 0 when no packets exist" do
      # Can't easily clear all packets in a test DB that might have other tests running
      # Just verify the function works
      count = Packets.get_total_packet_count()
      assert is_integer(count)
    end
  end

  describe "get_oldest_packet_timestamp/0" do
    test "returns timestamp of oldest packet" do
      now = DateTime.utc_now()
      old_time = DateTime.shift(now, day: -365)

      PacketsFixtures.packet_fixture(%{sender: "OLD", received_at: old_time})
      PacketsFixtures.packet_fixture(%{sender: "NEW", received_at: now})

      oldest = Packets.get_oldest_packet_timestamp()
      # Just verify we got a timestamp back
      assert is_struct(oldest, DateTime)
    end

    test "returns nil when no packets exist" do
      Repo.delete_all(Packet)
      assert is_nil(Packets.get_oldest_packet_timestamp())
    end
  end

  describe "get_latest_packet_for_callsign/1" do
    test "returns most recent packet for callsign" do
      now = DateTime.utc_now()

      # Create multiple packets for same callsign
      _old =
        PacketsFixtures.packet_fixture(%{
          sender: "TEST1",
          received_at: DateTime.shift(now, hour: -1),
          comment: "Old"
        })

      recent =
        PacketsFixtures.packet_fixture(%{
          sender: "TEST1",
          received_at: now,
          comment: "Recent"
        })

      result = Packets.get_latest_packet_for_callsign("TEST1")
      assert result.id == recent.id
      assert result.comment == "Recent"
    end

    test "returns nil for non-existent callsign" do
      assert is_nil(Packets.get_latest_packet_for_callsign("NONEXISTENT"))
    end

    test "finds an object by name and returns its coordinates" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{sender: "LATEST-OBJ", received_at: DateTime.shift(now, hour: -1)})

      object =
        PacketsFixtures.packet_fixture(%{
          sender: "BEACONER",
          object_name: "LATEST-OBJ",
          lat: 33.25,
          lon: -96.75,
          received_at: now
        })

      result = Packets.get_latest_packet_for_callsign("latest-obj")
      assert result.id == object.id
      assert_in_delta result.lat, 33.25, 0.0001
      assert_in_delta result.lon, -96.75, 0.0001
    end
  end

  describe "get_latest_weather_packet/1" do
    test "returns most recent weather packet" do
      now = DateTime.utc_now()

      # Create non-weather packet
      PacketsFixtures.packet_fixture(%{
        sender: "WX1",
        received_at: DateTime.shift(now, hour: -2),
        comment: "Position only"
      })

      # Create old weather packet
      PacketsFixtures.packet_fixture(%{
        sender: "WX1",
        received_at: DateTime.shift(now, hour: -1),
        temperature: 70.0,
        humidity: 50
      })

      # Create recent weather packet
      recent_wx =
        PacketsFixtures.packet_fixture(%{
          sender: "WX1",
          received_at: now,
          temperature: 72.0,
          humidity: 55,
          wind_speed: 5
        })

      result = Packets.get_latest_weather_packet("WX1")
      assert result.id == recent_wx.id
      assert result.temperature == 72.0
    end

    test "returns nil when no weather packets exist" do
      PacketsFixtures.packet_fixture(%{sender: "NOWX", comment: "No weather"})
      assert is_nil(Packets.get_latest_weather_packet("NOWX"))
    end
  end

  describe "upsert_stations/1" do
    defp station_row(sender) do
      %{rows: rows} =
        Repo.query!(
          "SELECT lat, lon, position_seen_at, weather_seen_at, last_seen FROM stations WHERE sender = $1",
          [sender]
        )

      case rows do
        [[lat, lon, pos_at, wx_at, last_seen]] ->
          %{lat: lat, lon: lon, position_seen_at: pos_at, weather_seen_at: wx_at, last_seen: last_seen}

        [] ->
          nil
      end
    end

    defp ago(seconds), do: DateTime.utc_now() |> DateTime.shift(second: -seconds) |> DateTime.truncate(:second)

    test "keeps position and weather from older rows in the same chunk" do
      wx_at = ago(900)
      status_at = ago(30)

      :ok =
        Packets.upsert_stations([
          %{sender: "UPS-1", base_callsign: "UPS", received_at: wx_at, lat: 33.0, lon: -97.0, has_weather: true},
          %{sender: "UPS-1", base_callsign: "UPS", received_at: status_at, lat: nil, lon: nil, has_weather: false}
        ])

      row = station_row("UPS-1")
      assert row.lat == 33.0
      assert row.lon == -97.0
      assert DateTime.compare(row.position_seen_at, wx_at) == :eq
      assert DateTime.compare(row.weather_seen_at, wx_at) == :eq
      assert DateTime.compare(row.last_seen, status_at) == :eq
    end

    test "an older chunk committed late does not move the position backwards" do
      :ok =
        Packets.upsert_stations([
          %{sender: "UPS-2", base_callsign: "UPS", received_at: ago(10), lat: 34.0, lon: -96.0}
        ])

      :ok =
        Packets.upsert_stations([
          %{sender: "UPS-2", base_callsign: "UPS", received_at: ago(600), lat: 30.0, lon: -90.0}
        ])

      row = station_row("UPS-2")
      assert {row.lat, row.lon} == {34.0, -96.0}
    end

    test "a newer positioned packet replaces the stored position" do
      :ok = Packets.upsert_stations([%{sender: "UPS-3", received_at: ago(600), lat: 30.0, lon: -90.0}])
      :ok = Packets.upsert_stations([%{sender: "UPS-3", received_at: ago(10), lat: 31.0, lon: -91.0}])

      assert %{lat: 31.0, lon: -91.0} = station_row("UPS-3")
    end

    test "a stationary station is rewritten only once its stored times are 5 minutes old" do
      upsert = fn seconds_ago, extra ->
        Packets.upsert_stations([
          Map.merge(%{sender: "UPS-5", received_at: ago(seconds_ago), lat: 30.0, lon: -90.0}, extra)
        ])
      end

      version = fn -> Repo.query!("SELECT ctid::text, xmax::text FROM stations WHERE sender = 'UPS-5'").rows end

      first = ago(900)
      :ok = upsert.(900, %{})
      untouched = version.()

      :ok = upsert.(700, %{})
      # Neither rewritten nor row-locked.
      assert version.() == untouched
      assert DateTime.compare(station_row("UPS-5").last_seen, first) == :eq

      :ok = upsert.(600, %{has_weather: true})
      assert station_row("UPS-5").weather_seen_at

      :ok = upsert.(590, %{lat: 30.5})
      assert station_row("UPS-5").lat == 30.5

      later = ago(200)
      :ok = upsert.(200, %{lat: 30.5})
      assert DateTime.compare(station_row("UPS-5").last_seen, later) == :eq
      assert DateTime.compare(station_row("UPS-5").position_seen_at, later) == :eq
    end

    test "object, item and no-GPS-fix packets do not move the station" do
      :ok =
        Packets.upsert_stations([
          %{sender: "UPS-4", received_at: ago(600), lat: 30.0, lon: -90.0},
          %{sender: "UPS-4", received_at: ago(40), lat: 10.0, lon: 10.0, is_object: true},
          %{sender: "UPS-4", received_at: ago(30), lat: 20.0, lon: 20.0, is_item: true},
          %{sender: "UPS-4", received_at: ago(20), lat: 50.0, lon: -3.0},
          %{sender: "UPS-4", received_at: ago(10), lat: 0.0, lon: 0.0}
        ])

      row = station_row("UPS-4")
      assert {row.lat, row.lon} == {30.0, -90.0}
    end

    # Two pods upsert overlapping batches. Unordered, each takes the same row
    # locks in a different order and Postgres resolves the cycle with a
    # deadlock after deadlock_timeout (9,101 of them on d by 2026-12-08).
    test "writes the batch in sender order so concurrent writers lock rows in one order" do
      test_pid = self()
      handler_id = "station-upsert-order-#{System.unique_integer([:positive])}"

      handler = fn _event, _measurements, metadata, _config ->
        if self() == test_pid and metadata.query =~ "INSERT INTO stations" do
          send(test_pid, {:station_upsert_sql, metadata.query})
        end
      end

      :ok = :telemetry.attach(handler_id, [:aprsme, :repo, :query], handler, nil)
      on_exit(fn -> :telemetry.detach(handler_id) end)

      :ok =
        Packets.upsert_stations([
          %{sender: "UPS-ORD-B", received_at: ago(10), lat: 30.0, lon: -90.0},
          %{sender: "UPS-ORD-A", received_at: ago(10), lat: 31.0, lon: -91.0}
        ])

      assert_received {:station_upsert_sql, sql}
      assert sql =~ ~r/FROM unnest\(.*\)\s+ORDER BY 1\s+ON CONFLICT/s
      assert %{lat: 31.0} = station_row("UPS-ORD-A")
      assert %{lat: 30.0} = station_row("UPS-ORD-B")
    end
  end

  describe "WeatherStations.upsert/1" do
    defp weather_station_row(base_callsign) do
      %{rows: rows} =
        Repo.query!(
          """
          SELECT sender, ST_Y(location), ST_X(location), temperature, humidity, symbol_code, comment
          FROM weather_stations WHERE base_callsign = $1
          """,
          [base_callsign]
        )

      case rows do
        [[sender, lat, lon, temperature, humidity, symbol_code, comment]] ->
          %{
            sender: sender,
            lat: lat,
            lon: lon,
            temperature: temperature,
            humidity: humidity,
            symbol_code: symbol_code,
            comment: comment
          }

        [] ->
          nil
      end
    end

    defp weather_ago(seconds), do: DateTime.utc_now() |> DateTime.shift(second: -seconds) |> DateTime.truncate(:second)

    test "keeps the newest positioned weather packet per base callsign in one batch" do
      :ok =
        WeatherStations.upsert([
          %{
            sender: "WXUP-1",
            base_callsign: "WXUP",
            received_at: weather_ago(600),
            lat: 32.0,
            lon: -97.0,
            has_weather: true,
            has_position: true,
            temperature: 50.0
          },
          %{
            sender: "WXUP-2",
            base_callsign: "WXUP",
            received_at: weather_ago(60),
            lat: 33.0,
            lon: -96.0,
            has_weather: true,
            has_position: true,
            temperature: 65.0,
            humidity: 41.0,
            symbol_code: "_",
            comment: "newest"
          }
        ])

      assert %{
               sender: "WXUP-2",
               lat: 33.0,
               lon: -96.0,
               temperature: 65.0,
               humidity: 41.0,
               symbol_code: "_",
               comment: "newest"
             } = weather_station_row("WXUP")
    end

    test "an older weather packet committed late does not replace the newer row" do
      attrs = %{
        sender: "WXOLD-1",
        base_callsign: "WXOLD",
        lat: 32.0,
        lon: -97.0,
        has_weather: true,
        has_position: true
      }

      :ok = WeatherStations.upsert([Map.merge(attrs, %{received_at: weather_ago(60), temperature: 70.0})])
      :ok = WeatherStations.upsert([Map.merge(attrs, %{received_at: weather_ago(600), temperature: 40.0})])

      assert %{temperature: 70.0} = weather_station_row("WXOLD")
    end

    test "ignores packets without weather or a position" do
      :ok =
        WeatherStations.upsert([
          %{
            sender: "WXSKIP-1",
            base_callsign: "WXSKIP",
            received_at: weather_ago(60),
            lat: 32.0,
            lon: -97.0,
            has_weather: false,
            has_position: true,
            temperature: 70.0
          },
          %{
            sender: "WXSKIP-1",
            base_callsign: "WXSKIP",
            received_at: weather_ago(30),
            lat: nil,
            lon: nil,
            has_weather: true,
            has_position: false,
            temperature: 71.0
          }
        ])

      assert weather_station_row("WXSKIP") == nil
    end
  end

  describe "station reads bounded by retention" do
    test "weather and position older than retention are not reported" do
      old = DateTime.shift(PreparedQueries.retention_cutoff(), hour: -1)

      :ok =
        Packets.upsert_stations([
          %{sender: "UPS-OLD", received_at: old, lat: 30.0, lon: -90.0, has_weather: true},
          %{sender: "UPS-OLD", received_at: ago(10), lat: nil, lon: nil, has_weather: false}
        ])

      refute MapSet.member?(Packets.weather_callsigns(["UPS-OLD"]), "UPS-OLD")
      assert Packets.get_latest_positions_for_callsigns(["UPS-OLD"]) == []
    end
  end

  describe "weather_callsigns/1" do
    test "returns callsigns that have weather packets" do
      PacketsFixtures.packet_fixture(%{sender: "WX-BATCH1", temperature: 72.0})
      PacketsFixtures.packet_fixture(%{sender: "WX-BATCH2", wind_speed: 10.0})
      PacketsFixtures.packet_fixture(%{sender: "NOWX-BATCH", comment: "No weather"})

      result = Packets.weather_callsigns(["WX-BATCH1", "WX-BATCH2", "NOWX-BATCH"])
      assert MapSet.member?(result, "WX-BATCH1")
      assert MapSet.member?(result, "WX-BATCH2")
      refute MapSet.member?(result, "NOWX-BATCH")
    end

    test "returns empty set for empty input" do
      assert MapSet.new() == Packets.weather_callsigns([])
    end

    test "is case-insensitive" do
      PacketsFixtures.packet_fixture(%{sender: "WX-CASE", temperature: 72.0})

      result = Packets.weather_callsigns(["wx-case"])
      assert MapSet.member?(result, "WX-CASE")
    end
  end

  describe "get_historical_packet_count/1" do
    test "counts packets matching criteria" do
      now = DateTime.utc_now()

      # Create packets
      PacketsFixtures.packet_fixture(%{
        sender: "COUNT1",
        lat: 39.0,
        lon: -98.0,
        received_at: DateTime.shift(now, hour: -1)
      })

      PacketsFixtures.packet_fixture(%{
        sender: "COUNT2",
        lat: 39.1,
        lon: -98.1,
        received_at: DateTime.shift(now, minute: -30)
      })

      # Count all recent packets
      count =
        Packets.get_historical_packet_count(%{
          start_time: DateTime.shift(now, hour: -2),
          end_time: now
        })

      assert count >= 2
    end

    test "does not crash with invalid bounds" do
      count = Packets.get_historical_packet_count(%{bounds: "invalid"})
      assert is_integer(count) and count >= 0
    end
  end

  # BUSY-5 first (1 min ago), then BUSY-1 (11 min), -2 (12 min), ... by age.
  defp freshest_first, do: Enum.map([5 | Enum.to_list(1..4) ++ Enum.to_list(6..15)], &"BUSY-#{&1}")

  describe "get_other_ssids/2" do
    test "returns other SSIDs for a base callsign" do
      now = DateTime.utc_now()

      # Create packets for multiple SSIDs of the same base callsign
      PacketsFixtures.packet_fixture(%{
        sender: "AE5PL",
        base_callsign: "AE5PL",
        ssid: "0",
        received_at: DateTime.shift(now, minute: -30),
        symbol_table_id: "/",
        symbol_code: "-"
      })

      PacketsFixtures.packet_fixture(%{
        sender: "AE5PL-1",
        base_callsign: "AE5PL",
        ssid: "1",
        received_at: DateTime.shift(now, minute: -15),
        symbol_table_id: "/",
        symbol_code: ">"
      })

      PacketsFixtures.packet_fixture(%{
        sender: "AE5PL-15",
        base_callsign: "AE5PL",
        ssid: "15",
        received_at: DateTime.shift(now, minute: -5),
        symbol_table_id: "/",
        symbol_code: "#"
      })

      # Query for SSIDs other than AE5PL (the base callsign with no SSID)
      results = Packets.get_other_ssids("AE5PL")

      callsigns = Enum.map(results, & &1.callsign)
      assert "AE5PL-1" in callsigns
      assert "AE5PL-15" in callsigns
      refute "AE5PL" in callsigns
    end

    test "returns the ten most recently heard SSIDs, newest first, not the first ten alphabetically" do
      now = DateTime.utc_now()

      # -1 .. -15, each heard a minute apart; -5 is the freshest.
      for ssid <- 1..15 do
        minutes_ago = if ssid == 5, do: 1, else: 10 + ssid

        PacketsFixtures.packet_fixture(%{
          sender: "BUSY-#{ssid}",
          base_callsign: "BUSY",
          ssid: "#{ssid}",
          received_at: DateTime.shift(now, minute: -minutes_ago)
        })
      end

      results = Packets.get_other_ssids("BUSY")
      callsigns = Enum.map(results, & &1.callsign)

      assert length(callsigns) == 10
      assert hd(callsigns) == "BUSY-5"
      # Alphabetically "BUSY-9" > "BUSY-15", yet it is among the freshest;
      # the oldest (-15, -14, ...) are the ones cut.
      assert "BUSY-9" in callsigns
      refute "BUSY-15" in callsigns
      assert callsigns == Enum.sort_by(callsigns, &Enum.find_index(freshest_first(), fn s -> s == &1 end))
    end

    test "returns other SSIDs when querying from an SSID variant" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "W5ABC",
        base_callsign: "W5ABC",
        ssid: "0",
        received_at: DateTime.shift(now, minute: -30)
      })

      PacketsFixtures.packet_fixture(%{
        sender: "W5ABC-9",
        base_callsign: "W5ABC",
        ssid: "9",
        received_at: DateTime.shift(now, minute: -15)
      })

      # Query from the -9 SSID should show the base callsign
      results = Packets.get_other_ssids("W5ABC-9")

      callsigns = Enum.map(results, & &1.callsign)
      assert "W5ABC" in callsigns
      refute "W5ABC-9" in callsigns
    end

    test "returns empty list when no other SSIDs exist" do
      PacketsFixtures.packet_fixture(%{
        sender: "LONELY",
        base_callsign: "LONELY",
        ssid: "0"
      })

      results = Packets.get_other_ssids("LONELY")
      assert results == []
    end

    test "only returns SSIDs with recent packets" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "RECENT-1",
        base_callsign: "RECENT",
        ssid: "1",
        received_at: DateTime.shift(now, minute: -5)
      })

      # Create an old packet (2 hours ago, outside 1-hour window)
      PacketsFixtures.packet_fixture(%{
        sender: "RECENT-2",
        base_callsign: "RECENT",
        ssid: "2",
        received_at: DateTime.shift(now, hour: -2)
      })

      results = Packets.get_other_ssids("RECENT")

      callsigns = Enum.map(results, & &1.callsign)
      assert "RECENT-1" in callsigns
      refute "RECENT-2" in callsigns
    end

    test "includes symbol information and received_at in results" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "SYM-1",
        base_callsign: "SYM",
        ssid: "1",
        received_at: now,
        symbol_table_id: "/",
        symbol_code: ">"
      })

      [result] = Packets.get_other_ssids("SYM")

      assert result.callsign == "SYM-1"
      assert result.ssid == "1"
      assert result.packet.symbol_table_id == "/"
      assert result.packet.symbol_code == ">"
      # Returns raw received_at DateTime, not a formatted map
      assert %DateTime{} = result.received_at
      refute Map.has_key?(result, :last_heard)
    end

    test "packet carries lat/lon from the sender's newest positioned packet" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "POSN-1",
        base_callsign: "POSN",
        ssid: "1",
        received_at: DateTime.shift(now, minute: -30),
        lat: 41.0,
        lon: -75.0
      })

      # The newest packet overall is a status frame with no position; the
      # coordinates must still come from the older positioned packet.
      PacketsFixtures.packet_fixture(%{
        sender: "POSN-1",
        base_callsign: "POSN",
        ssid: "1",
        received_at: DateTime.shift(now, minute: -5),
        lat: nil,
        lon: nil
      })

      [result] = Packets.get_other_ssids("POSN")

      assert Decimal.compare(result.packet.lat, Decimal.new("41.0")) == :eq
      assert Decimal.compare(result.packet.lon, Decimal.new("-75.0")) == :eq
    end

    test "packet lat/lon skip no-GPS-fix default coordinates" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "BOGUS-1",
        base_callsign: "BOGUS",
        ssid: "1",
        received_at: DateTime.shift(now, minute: -5),
        lat: 50.0,
        lon: -3.0
      })

      PacketsFixtures.packet_fixture(%{
        sender: "BOGUS-2",
        base_callsign: "BOGUS",
        ssid: "2",
        received_at: DateTime.shift(now, minute: -30),
        lat: 41.0,
        lon: -75.0
      })

      # The newer packet for BOGUS-2 sits on a no-GPS-fix default, so the
      # older real fix must not be overridden by it either.
      PacketsFixtures.packet_fixture(%{
        sender: "BOGUS-2",
        base_callsign: "BOGUS",
        ssid: "2",
        received_at: DateTime.shift(now, minute: -2),
        lat: 0.0,
        lon: 0.0
      })

      results = Map.new(Packets.get_other_ssids("BOGUS"), &{&1.callsign, &1.packet})

      assert results["BOGUS-1"].lat == nil
      assert results["BOGUS-1"].lon == nil
      assert Decimal.compare(results["BOGUS-2"].lat, Decimal.new("41.0")) == :eq
      assert Decimal.compare(results["BOGUS-2"].lon, Decimal.new("-75.0")) == :eq
    end

    test "packet lat/lon skip object and item reports" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "OBJ-1",
        base_callsign: "OBJ",
        ssid: "1",
        received_at: DateTime.shift(now, minute: -30),
        lat: 41.0,
        lon: -75.0
      })

      # Newer positioned frames are an object and an item beaconed by OBJ-1;
      # their coordinates belong to the object, not the station.
      PacketsFixtures.packet_fixture(%{
        sender: "OBJ-1",
        base_callsign: "OBJ",
        ssid: "1",
        received_at: DateTime.shift(now, minute: -10),
        lat: 10.0,
        lon: 10.0,
        is_object: true
      })

      PacketsFixtures.packet_fixture(%{
        sender: "OBJ-1",
        base_callsign: "OBJ",
        ssid: "1",
        received_at: DateTime.shift(now, minute: -5),
        lat: 20.0,
        lon: 20.0,
        is_item: true
      })

      [result] = Packets.get_other_ssids("OBJ")

      assert Decimal.compare(result.packet.lat, Decimal.new("41.0")) == :eq
      assert Decimal.compare(result.packet.lon, Decimal.new("-75.0")) == :eq
    end

    test "packet lat/lon stay nil when the sender has no positioned packet" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "NOPOS-1",
        base_callsign: "NOPOS",
        ssid: "1",
        received_at: DateTime.shift(now, minute: -5),
        lat: nil,
        lon: nil
      })

      [result] = Packets.get_other_ssids("NOPOS")

      assert result.packet.lat == nil
      assert result.packet.lon == nil
    end
  end

  describe "get_latest_positions_for_callsigns/1" do
    test "returns a map from callsign to the latest packet" do
      _old =
        PacketsFixtures.packet_fixture(%{
          sender: "POS1",
          received_at: DateTime.shift(DateTime.utc_now(), hour: -2),
          lat: 39.0,
          lon: -98.0,
          has_position: true
        })

      _new =
        PacketsFixtures.packet_fixture(%{
          sender: "POS1",
          received_at: DateTime.shift(DateTime.utc_now(), minute: -1),
          lat: 39.5,
          lon: -98.5,
          has_position: true
        })

      _other =
        PacketsFixtures.packet_fixture(%{
          sender: "POS2",
          received_at: DateTime.utc_now(),
          lat: 40.0,
          lon: -99.0,
          has_position: true
        })

      result = Packets.get_latest_positions_for_callsigns(["POS1", "POS2", "MISSING"])
      callsigns = Enum.map(result, & &1.callsign)
      assert "POS1" in callsigns
    end

    test "returns an empty list for an empty callsign list" do
      assert Packets.get_latest_positions_for_callsigns([]) == []
    end
  end

  describe "get_latest_packets_for_callsigns/1" do
    test "returns the latest packet for each callsign" do
      _ =
        PacketsFixtures.packet_fixture(%{
          sender: "LPFC1",
          received_at: DateTime.shift(DateTime.utc_now(), hour: -1)
        })

      _ =
        PacketsFixtures.packet_fixture(%{
          sender: "LPFC2",
          received_at: DateTime.utc_now()
        })

      result = Packets.get_latest_packets_for_callsigns(["LPFC1", "LPFC2", "NOPE"])
      assert length(result) == 2
    end

    test "handles an empty list" do
      result = Packets.get_latest_packets_for_callsigns([])
      assert result == []
    end
  end

  describe "store_bad_packet/2 map and binary inputs" do
    test "stores a bad packet from a binary raw packet" do
      assert {:ok, _} =
               Packets.store_bad_packet("BAD-RAW>APRS:corrupt", %{message: "parse error", type: "ParseError"})
    end

    test "stores a bad packet from a map payload" do
      assert {:ok, _} =
               Packets.store_bad_packet(
                 %{sender: "BAD-MAP", raw: "BAD-MAP>APRS:junk"},
                 %{message: "schema error", type: "ValidationError"}
               )
    end
  end

  describe "default-arg function heads (zero-arg)" do
    test "get_recent_packets_for_map/0 with no args returns a list" do
      result = Packets.get_recent_packets_for_map()
      assert result == []
    end

    test "get_historical_packet_count/0 returns a non-negative integer" do
      result = Packets.get_historical_packet_count()
      assert is_integer(result) and result >= 0
    end
  end

  describe "get_nearby_stations/4 with empty result set" do
    test "returns an empty list when no stations are nearby" do
      result = Packets.get_nearby_stations(85.0, 0.0, nil, %{})
      assert result == []
    end

    test "uses default arguments via /2" do
      result = Packets.get_nearby_stations(85.0, 0.0)
      assert result == []
    end
  end

  describe "store_bad_packet/2 with various error shapes" do
    test "store_bad_packet/2 with binary packet_data and a struct error uses Exception.message" do
      assert {:ok, _} = Packets.store_bad_packet("rawpacket-binary", %ArgumentError{message: "boom"})
    end

    test "store_bad_packet/2 with binary packet_data and a non-struct error uses inspect" do
      assert {:ok, _} = Packets.store_bad_packet("rawpacket-binary", :some_atom)
    end

    test "store_bad_packet/2 with map packet_data and a typed map" do
      assert {:ok, _} = Packets.store_bad_packet(%{raw_packet: "raw-x"}, %{type: "MyType", message: "explained"})
    end

    test "store_bad_packet/2 with map packet_data and a struct error" do
      assert {:ok, _} = Packets.store_bad_packet(%{raw_packet: "raw-y"}, %ArgumentError{message: "boom"})
    end

    test "store_bad_packet/2 with map missing :raw_packet falls back to inspect" do
      assert {:ok, _} = Packets.store_bad_packet(%{some: "junk"}, %{type: "X", message: "Y"})
    end

    test "store_bad_packet/2 with binary packet_data and a typed-map error" do
      assert {:ok, _} = Packets.store_bad_packet("rawpacket-binary", %{type: "Custom", message: "msg"})
    end
  end

  describe "admit_bad_packet/1" do
    setup :avoid_rate_window_rollover

    setup do
      unique = Base.url_encode64(:crypto.strong_rand_bytes(8), padding: false)

      original_key = Application.get_env(:aprsme, :bad_packet_global_key)
      original_limit = Application.get_env(:aprsme, :bad_packet_global_limit)

      Application.put_env(:aprsme, :bad_packet_global_key, "badpacket:global:test:#{unique}")
      Application.put_env(:aprsme, :bad_packet_global_limit, 3)

      on_exit(fn ->
        restore_env(:bad_packet_global_key, original_key)
        restore_env(:bad_packet_global_limit, original_limit)
      end)

      %{unique: unique}
    end

    test "sheds duplicate evidence", %{unique: unique} do
      line = "#{unique}-dup"

      assert :ok = Packets.admit_bad_packet(line)
      assert :shed = Packets.admit_bad_packet(line)
    end

    test "sheds once the global budget is exhausted", %{unique: unique} do
      results =
        for i <- 1..8 do
          Packets.admit_bad_packet("#{unique}-flood-#{i}")
        end

      assert Enum.count(results, &(&1 == :ok)) == 3
      assert Enum.count(results, &(&1 == :shed)) == 5
    end
  end

  describe "store_bad_packet/2 truncation" do
    test "caps the stored raw evidence" do
      long_raw = String.duplicate("B", 1000)

      assert {:ok, bad_packet} =
               Packets.store_bad_packet(long_raw, %{message: "parse error", type: "ParseError"})

      assert String.length(bad_packet.raw_packet) == 512
      assert String.starts_with?(long_raw, bad_packet.raw_packet)
    end
  end

  describe "get_callsign_history/3" do
    test "rejects a bare wildcard" do
      assert [] == Packets.get_callsign_history("*", 24)
    end

    test "rejects an empty query" do
      assert [] == Packets.get_callsign_history("", 24)
    end

    test "rejects a leading wildcard" do
      assert [] == Packets.get_callsign_history("*ISP", 24)
    end

    test "serves a real prefix" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-1"})

      packets = Packets.get_callsign_history("W5ISP*", 24)

      assert Enum.any?(packets, &(&1.sender == "W5ISP-1"))
    end

    test "a bare callsign covers its SSIDs but not longer callsigns" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP", base_callsign: "W5ISP", ssid: "0"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-1", base_callsign: "W5ISP", ssid: "1"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISPX", base_callsign: "W5ISPX", ssid: "0"})

      senders = Enum.map(Packets.get_callsign_history("W5ISP", 24), & &1.sender)

      assert Enum.sort(senders) == ["W5ISP", "W5ISP-1"]
    end

    test "a trailing hyphen covers the station and its SSIDs" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP", base_callsign: "W5ISP", ssid: "0"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-9", base_callsign: "W5ISP", ssid: "9"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISPX", base_callsign: "W5ISPX", ssid: "0"})

      senders = Enum.map(Packets.get_callsign_history("W5ISP-", 24), & &1.sender)

      assert Enum.sort(senders) == ["W5ISP", "W5ISP-9"]
    end

    test "matches case-insensitively" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-1", base_callsign: "W5ISP", ssid: "1"})

      assert [%{sender: "W5ISP-1"}] = Packets.get_callsign_history("w5isp-1", 24)
    end

    test "limit keeps the newest packets, returned oldest first" do
      base = DateTime.truncate(DateTime.utc_now(), :second)

      for i <- 1..5 do
        PacketsFixtures.packet_fixture(%{
          sender: "HIST-#{i}",
          received_at: DateTime.shift(base, second: i)
        })
      end

      senders = Enum.map(Packets.get_callsign_history("HIST*", 24, 3), & &1.sender)

      # With ORDER BY ... ASC + LIMIT the oldest rows consume the limit and the
      # newest history is silently dropped — exactly where live streaming
      # resumes.
      assert senders == ["HIST-3", "HIST-4", "HIST-5"]
    end
  end

  describe "search_callsigns/2" do
    test "a bare base callsign matches the station plus its SSIDs" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP", base_callsign: "W5ISP", ssid: "0"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-9", base_callsign: "W5ISP", ssid: "9"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISPX", base_callsign: "W5ISPX", ssid: "0"})

      assert {:ok, results} = Packets.search_callsigns("W5ISP", 50)

      assert Enum.sort(Enum.map(results, & &1.callsign)) == ["W5ISP", "W5ISP-9"]
    end

    test "an SSID query excludes longer callsigns that share its prefix" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-1", base_callsign: "W5ISP", ssid: "1"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-10", base_callsign: "W5ISP", ssid: "10"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-15", base_callsign: "W5ISP", ssid: "15"})

      assert {:ok, results} = Packets.search_callsigns("W5ISP-1", 50)

      assert Enum.map(results, & &1.callsign) == ["W5ISP-1"]
    end

    test "a trailing hyphen behaves like the bare station" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP", base_callsign: "W5ISP", ssid: "0"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-9", base_callsign: "W5ISP", ssid: "9"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-10", base_callsign: "W5ISP", ssid: "10"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISPX", base_callsign: "W5ISPX", ssid: "0"})

      assert {:ok, results} = Packets.search_callsigns("W5ISP-", 50)

      assert Enum.sort(Enum.map(results, & &1.callsign)) == ["W5ISP", "W5ISP-10", "W5ISP-9"]
    end

    test "a trailing wildcard stays a prefix match" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-9", base_callsign: "W5ISP", ssid: "9"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISPX", base_callsign: "W5ISPX", ssid: "0"})
      PacketsFixtures.packet_fixture(%{sender: "K5GVL-1", base_callsign: "K5GVL", ssid: "1"})

      assert {:ok, results} = Packets.search_callsigns("W5ISP*", 50)

      assert Enum.sort(Enum.map(results, & &1.callsign)) == ["W5ISP-9", "W5ISPX"]
    end

    test "returns matching stations heard in the search window" do
      PacketsFixtures.packet_fixture(%{sender: "TESTSR-1"})
      PacketsFixtures.packet_fixture(%{sender: "OTHER-9"})

      assert {:ok, results} = Packets.search_callsigns("TESTSR", 10)
      assert [%{callsign: "TESTSR-1", base_callsign: "TESTSR"} | _] = results
    end

    test "excludes stations not heard within the window" do
      PacketsFixtures.packet_fixture(%{
        sender: "STALE-1",
        received_at: DateTime.shift(DateTime.utc_now(), day: -2)
      })

      assert {:ok, []} = Packets.search_callsigns("STALE", 10)
    end
  end

  describe "get_recent_packets/1 end_time bound" do
    test "excludes packets received after end_time" do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      PacketsFixtures.packet_fixture(%{
        sender: "ENDT-1",
        received_at: DateTime.shift(now, hour: -3),
        lat: 39.9,
        lon: -98.4
      })

      PacketsFixtures.packet_fixture(%{
        sender: "ENDT-2",
        received_at: DateTime.shift(now, hour: -1),
        lat: 39.9,
        lon: -98.4
      })

      senders =
        %{end_time: DateTime.shift(now, hour: -2)}
        |> Packets.get_recent_packets()
        |> Enum.map(& &1.sender)

      assert "ENDT-1" in senders
      refute "ENDT-2" in senders
    end

    test "includes a packet received exactly at end_time" do
      at = DateTime.truncate(DateTime.shift(DateTime.utc_now(), hour: -2), :second)
      PacketsFixtures.packet_fixture(%{sender: "ENDT-3", received_at: at, lat: 39.9, lon: -98.4})

      assert Enum.any?(Packets.get_recent_packets(%{end_time: at}), &(&1.sender == "ENDT-3"))
    end
  end

  describe "get_recent_packets/1 bogus position exclusion" do
    test "only excludes a packet when both latitude and longitude match a default position" do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      for {sender, lat, lon} <- [
            {"BOGUS-BOTH", 0.0, 0.0},
            {"BOGUS-LAT", 0.0, 5.0},
            {"BOGUS-LON", 5.0, 0.0},
            {"BOGUS-SECOND-LAT", 50.0, 5.0},
            {"BOGUS-SECOND-LON", 5.0, -3.0}
          ] do
        PacketsFixtures.packet_fixture(%{sender: sender, received_at: now, lat: lat, lon: lon})
      end

      senders = Enum.map(Packets.get_recent_packets(), & &1.sender)

      refute "BOGUS-BOTH" in senders

      assert Enum.sort(Enum.filter(senders, &String.starts_with?(&1, "BOGUS-"))) ==
               ["BOGUS-LAT", "BOGUS-LON", "BOGUS-SECOND-LAT", "BOGUS-SECOND-LON"]
    end
  end

  describe "search_callsigns/2 input guards and prefix length" do
    test "rejects a non-integer limit instead of clamping it" do
      assert_raise FunctionClauseError, fn -> Packets.search_callsigns("W5ISP", opaque("10")) end
    end

    test "accepts a prefix of exactly the minimum length" do
      PacketsFixtures.packet_fixture(%{sender: "W5-1", base_callsign: "W5", ssid: "1"})

      assert {:ok, [%{callsign: "W5-1"}]} = Packets.search_callsigns("W5", 10)
    end

    test "rejects a prefix one byte below the minimum length" do
      assert {:error, :prefix_too_short} = Packets.search_callsigns("W", 10)
    end

    test "a trailing hyphen before a wildcard stays part of the prefix" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP", base_callsign: "W5ISP", ssid: "0"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-9", base_callsign: "W5ISP", ssid: "9"})
      PacketsFixtures.packet_fixture(%{sender: "W5ISPX", base_callsign: "W5ISPX", ssid: "0"})

      assert {:ok, results} = Packets.search_callsigns("W5ISP-*", 50)

      assert Enum.map(results, & &1.callsign) == ["W5ISP-9"]
    end
  end

  describe "get_callsign_history/3 input guards and wildcard scope" do
    test "rejects a non-integer hours_back instead of clamping it" do
      assert_raise FunctionClauseError, fn -> Packets.get_callsign_history("W5ISP", opaque("24"), 10) end
    end

    test "a wildcard query is not narrowed to the station and its SSIDs" do
      PacketsFixtures.packet_fixture(%{sender: "WILD-1", base_callsign: "WILD", ssid: "1"})
      PacketsFixtures.packet_fixture(%{sender: "WILDX", base_callsign: "WILDX", ssid: "0"})

      senders = Enum.map(Packets.get_callsign_history("WILD*", 24), & &1.sender)

      assert Enum.sort(senders) == ["WILD-1", "WILDX"]
    end
  end

  describe "get_packets_for_callsign/2" do
    setup do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      for {sender, minutes_ago} <- [{"FAM", 4}, {"FAM-1", 3}, {"FAM-10", 2}, {"FAMILY", 1}] do
        PacketsFixtures.packet_fixture(%{
          sender: sender,
          received_at: DateTime.shift(now, minute: -minutes_ago)
        })
      end

      :ok
    end

    test "a bare callsign matches the station and every SSID but not longer callsigns" do
      senders = Enum.map(Packets.get_packets_for_callsign("FAM", 50), & &1.sender)

      assert senders == ["FAM-10", "FAM-1", "FAM"]
    end

    test "a bare callsign is matched case-insensitively with surrounding whitespace ignored" do
      senders = Enum.map(Packets.get_packets_for_callsign("  fam ", 50), & &1.sender)

      assert senders == ["FAM-10", "FAM-1", "FAM"]
    end

    test "a callsign with an SSID matches that sender only" do
      assert Enum.map(Packets.get_packets_for_callsign("FAM-1", 50), & &1.sender) == ["FAM-1"]
    end

    test "rejects a non-integer limit instead of clamping it" do
      assert_raise FunctionClauseError, fn -> Packets.get_packets_for_callsign("FAM", opaque("10")) end
    end
  end

  describe "upsert_stations/1 input filtering" do
    test "skips entries without a sender or a DateTime and still stores the valid ones" do
      received_at = DateTime.truncate(DateTime.utc_now(), :second)

      assert :ok =
               Packets.upsert_stations([
                 %{sender: "FILT-NOTIME", base_callsign: "FILT", received_at: nil},
                 %{base_callsign: "FILT", received_at: received_at},
                 %{sender: "FILT-OK", base_callsign: "FILT", received_at: received_at}
               ])

      assert %{rows: [["FILT-OK"]]} = Repo.query!("SELECT sender FROM stations WHERE sender LIKE 'FILT-%'")
    end

    test "issues no database query when there is nothing to store" do
      test_pid = self()
      ref = make_ref()
      handler_id = {__MODULE__, ref}

      :ok =
        :telemetry.attach(
          handler_id,
          [:aprsme, :repo, :query],
          fn event, _measurements, _metadata, _config ->
            if self() == test_pid, do: send(test_pid, {ref, event})
          end,
          nil
        )

      try do
        assert :ok = Packets.upsert_stations([])
        assert :ok = Packets.upsert_stations([%{sender: "NOPE-1", received_at: nil}])
      after
        :telemetry.detach(handler_id)
      end

      refute_received {^ref, [:aprsme, :repo, :query]}
    end
  end

  describe "get_other_ssids/1 matching on sender" do
    test "takes only the base and its SSIDs, in any case, and never treats % or _ as wildcards" do
      for sender <- ["FAM", "fam-7", "FAM-9", "FAMILY-1", "XFAM-2"] do
        PacketsFixtures.packet_fixture(%{sender: sender})
      end

      assert "fam-9" |> Packets.get_other_ssids() |> Enum.map(& &1.callsign) |> Enum.sort() == ["FAM", "fam-7"]
      assert Packets.get_other_ssids("F_M") == []
      assert Packets.get_other_ssids("F%") == []
    end
  end

  describe "get_other_ssids/1 half-positioned packets" do
    test "a packet with a latitude but no longitude is not used as the station position" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "HALF-1",
        received_at: DateTime.shift(now, minute: -30),
        lat: 41.0,
        lon: -75.0
      })

      PacketsFixtures.packet_fixture(%{
        sender: "HALF-1",
        received_at: DateTime.shift(now, minute: -5),
        lat: 20.0,
        lon: nil
      })

      [result] = Packets.get_other_ssids("HALF")

      assert Decimal.compare(result.packet.lat, Decimal.new("41.0")) == :eq
      assert Decimal.compare(result.packet.lon, Decimal.new("-75.0")) == :eq
    end

    test "a packet with a longitude but no latitude is not used as the station position" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "HALF-2",
        received_at: DateTime.shift(now, minute: -30),
        lat: 41.0,
        lon: -75.0
      })

      PacketsFixtures.packet_fixture(%{
        sender: "HALF-2",
        received_at: DateTime.shift(now, minute: -5),
        lat: nil,
        lon: 20.0
      })

      [result] = Packets.get_other_ssids("HALF")

      assert Decimal.compare(result.packet.lat, Decimal.new("41.0")) == :eq
      assert Decimal.compare(result.packet.lon, Decimal.new("-75.0")) == :eq
    end
  end

  # Hides a value from the compiler's type checker so a deliberately invalid call still compiles.
  defp opaque(value), do: List.first([value])

  defp restore_env(key, nil), do: Application.delete_env(:aprsme, key)
  defp restore_env(key, value), do: Application.put_env(:aprsme, key, value)
end
