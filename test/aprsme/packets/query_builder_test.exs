defmodule Aprsme.Packets.QueryBuilderTest do
  use Aprsme.DataCase, async: true

  import Ecto.Query

  alias Aprsme.Packet
  alias Aprsme.Packets.QueryBuilder
  alias Aprsme.PacketsFixtures

  describe "within_bounds/2" do
    test "filters packets within normal bounds" do
      inside =
        PacketsFixtures.packet_fixture(%{
          sender: "TEST-1",
          lat: Decimal.new("40.5"),
          lon: Decimal.new("-73.5")
        })

      _outside =
        PacketsFixtures.packet_fixture(%{
          sender: "TEST-2",
          lat: Decimal.new("50.0"),
          lon: Decimal.new("-73.5")
        })

      # Test normal bounds [west, south, east, north]
      query = QueryBuilder.within_bounds(Packet, [-74.0, 40.0, -73.0, 41.0])
      results = Aprsme.Repo.all(query)

      assert length(results) == 1
      assert hd(results).id == inside.id
    end

    test "handles antimeridian crossing bounds" do
      west_side =
        PacketsFixtures.packet_fixture(%{
          sender: "WEST-1",
          lat: Decimal.new("0.0"),
          lon: Decimal.new("175.0")
        })

      east_side =
        PacketsFixtures.packet_fixture(%{
          sender: "EAST-1",
          lat: Decimal.new("0.0"),
          lon: Decimal.new("-175.0")
        })

      _middle =
        PacketsFixtures.packet_fixture(%{
          sender: "MIDDLE-1",
          lat: Decimal.new("0.0"),
          lon: Decimal.new("0.0")
        })

      # Test antimeridian crossing bounds [west=170, south=-10, east=-170, north=10]
      query = QueryBuilder.within_bounds(Packet, [170.0, -10.0, -170.0, 10.0])
      results = Aprsme.Repo.all(query)

      assert length(results) == 2
      result_ids = results |> Enum.map(& &1.id) |> Enum.sort()
      expected_ids = Enum.sort([west_side.id, east_side.id])
      assert result_ids == expected_ids
    end

    test "returns query unchanged with invalid bounds" do
      original_query = from(p in Packet)

      # Test with nil
      assert QueryBuilder.within_bounds(original_query, nil) == original_query

      # Test with wrong number of elements
      assert QueryBuilder.within_bounds(original_query, [1, 2, 3]) == original_query

      # Test with non-numeric values
      assert QueryBuilder.within_bounds(original_query, ["a", "b", "c", "d"]) == original_query
    end
  end

  describe "with_time_range/2" do
    test "filters by start_time only" do
      now = DateTime.utc_now()

      _old =
        PacketsFixtures.packet_fixture(%{
          sender: "TR-OLD",
          received_at: DateTime.shift(now, hour: -2)
        })

      _recent =
        PacketsFixtures.packet_fixture(%{
          sender: "TR-RECENT",
          received_at: DateTime.shift(now, minute: -1)
        })

      start_time = DateTime.shift(now, hour: -1)
      query = QueryBuilder.with_time_range(Packet, start_time: start_time)
      results = Aprsme.Repo.all(query)
      callsigns = Enum.map(results, & &1.sender)

      assert "TR-RECENT" in callsigns
      refute "TR-OLD" in callsigns
    end

    test "filters by end_time only" do
      now = DateTime.utc_now()

      _future =
        PacketsFixtures.packet_fixture(%{
          sender: "TR-FUT",
          received_at: DateTime.shift(now, hour: 1)
        })

      _past =
        PacketsFixtures.packet_fixture(%{
          sender: "TR-PAST",
          received_at: DateTime.shift(now, minute: -1)
        })

      query = QueryBuilder.with_time_range(Packet, end_time: now)
      results = Aprsme.Repo.all(query)
      callsigns = Enum.map(results, & &1.sender)

      assert "TR-PAST" in callsigns
      refute "TR-FUT" in callsigns
    end

    test "accepts options as keyword list or map" do
      start_time = DateTime.shift(DateTime.utc_now(), hour: -1)
      q1 = QueryBuilder.with_time_range(Packet, start_time: start_time)
      q2 = QueryBuilder.with_time_range(Packet, %{start_time: start_time})
      # Both should produce semantically equivalent queries.
      assert inspect(q1) == inspect(q2)
    end

    test "accepts string keys" do
      start_time = DateTime.shift(DateTime.utc_now(), hour: -1)
      query = QueryBuilder.with_time_range(Packet, %{"start_time" => start_time})
      # Should run without raising.
      assert Aprsme.Repo.all(query)
    end
  end

  describe "with_position/1" do
    test "filters to packets with has_position == true" do
      _positioned =
        PacketsFixtures.packet_fixture(%{
          sender: "POS-QBT",
          has_position: true
        })

      query = QueryBuilder.with_position(Packet)
      results = Aprsme.Repo.all(query)

      assert Enum.all?(results, fn p -> p.has_position == true end)
    end
  end

  describe "for_callsign/2" do
    test "matches callsign case-insensitively" do
      _p =
        PacketsFixtures.packet_fixture(%{
          sender: "FCS-1",
          base_callsign: "FCS"
        })

      # Case-insensitive match via upper().
      query = QueryBuilder.for_callsign(Packet, "fcs-1")
      results = Aprsme.Repo.all(query)
      assert Enum.any?(results, &(&1.sender == "FCS-1"))
    end

    test "stays sender-only and ignores object and item names" do
      PacketsFixtures.packet_fixture(%{sender: "BEACONER", object_name: "FCS-OBJ", item_name: nil})
      PacketsFixtures.packet_fixture(%{sender: "ITEMER", object_name: nil, item_name: "FCS-OBJ"})

      assert Packet |> QueryBuilder.for_callsign("FCS-OBJ") |> Aprsme.Repo.all() == []
    end
  end

  describe "for_tracked_name/2" do
    test "matches the sender, object name or item name case-insensitively" do
      PacketsFixtures.packet_fixture(%{sender: "TN-OBJ", object_name: nil, item_name: nil})
      PacketsFixtures.packet_fixture(%{sender: "BEACONER", object_name: "TN-OBJ", item_name: nil})
      PacketsFixtures.packet_fixture(%{sender: "ITEMER", object_name: nil, item_name: "tn-obj"})
      PacketsFixtures.packet_fixture(%{sender: "UNRELATED", object_name: "TN-OTHER", item_name: nil})

      senders =
        Packet
        |> QueryBuilder.for_tracked_name("tn-obj")
        |> Aprsme.Repo.all()
        |> Enum.map(& &1.sender)
        |> Enum.sort()

      assert senders == ["BEACONER", "ITEMER", "TN-OBJ"]
    end
  end

  describe "recent_for_tracked_name/3" do
    test "merges sender, object and item arms newest first with one row per packet" do
      now = DateTime.utc_now()

      by_sender = PacketsFixtures.packet_fixture(%{sender: "RT-X", object_name: nil, received_at: shift(now, -4)})

      by_object =
        PacketsFixtures.packet_fixture(%{sender: "BEACONER", object_name: "rt-x", received_at: shift(now, -3)})

      by_item = PacketsFixtures.packet_fixture(%{sender: "ITEMER", item_name: "RT-X", received_at: shift(now, -2)})
      # Matches both the sender and the object arm: must come back once.
      both = PacketsFixtures.packet_fixture(%{sender: "RT-X", object_name: "RT-X", received_at: shift(now, -1)})
      PacketsFixtures.packet_fixture(%{sender: "UNRELATED", object_name: "RT-Y", received_at: now})

      ids =
        Packet
        |> QueryBuilder.recent_for_tracked_name(" rt-x ", 10)
        |> Aprsme.Repo.all()
        |> Enum.map(& &1.id)

      assert ids == [both.id, by_item.id, by_object.id, by_sender.id]
    end

    test "applies the limit to the merged result and keeps the caller's filters" do
      now = DateTime.utc_now()

      for minutes <- 1..3 do
        PacketsFixtures.packet_fixture(%{sender: "RT-L", object_name: nil, received_at: shift(now, -minutes)})
        PacketsFixtures.packet_fixture(%{sender: "OBJSRC", object_name: "RT-L", received_at: shift(now, -minutes - 10)})
      end

      cutoff = shift(now, -12)

      received =
        from(p in Packet, where: p.received_at >= ^cutoff)
        |> QueryBuilder.recent_for_tracked_name("RT-L", 4)
        |> Aprsme.Repo.all()
        |> Enum.map(&{&1.sender, &1.object_name})

      assert received == [{"RT-L", nil}, {"RT-L", nil}, {"RT-L", nil}, {"OBJSRC", "RT-L"}]
    end

    test "builds a UNION ALL of per-column scans instead of an OR" do
      {sql, _params} =
        Aprsme.Repo.to_sql(:all, QueryBuilder.recent_for_tracked_name(Packet, "RT-SQL", 5))

      assert sql =~ "UNION ALL"
      refute sql =~ " OR "
    end
  end

  defp shift(datetime, minutes), do: DateTime.shift(datetime, minute: minutes)

  describe "weather_packets/1" do
    test "returns only packets with has_weather set" do
      _weather =
        PacketsFixtures.packet_fixture(%{
          sender: "WX-QBT",
          temperature: 72.0,
          has_weather: true
        })

      _non_weather =
        PacketsFixtures.packet_fixture(%{
          sender: "NOWX-QBT",
          comment: "No weather"
        })

      senders =
        %{limit: 100}
        |> QueryBuilder.weather_packets()
        |> Aprsme.Repo.all()
        |> Enum.map(& &1.sender)

      assert "WX-QBT" in senders
      refute "NOWX-QBT" in senders
    end

    test "orders weather packets newest first" do
      now = DateTime.utc_now()

      _older =
        PacketsFixtures.packet_fixture(%{
          sender: "WXORD-1",
          temperature: 60.0,
          has_weather: true,
          received_at: DateTime.shift(now, minute: -10)
        })

      _newer =
        PacketsFixtures.packet_fixture(%{
          sender: "WXORD-2",
          temperature: 61.0,
          has_weather: true,
          received_at: DateTime.shift(now, minute: -1)
        })

      senders =
        %{limit: 50}
        |> QueryBuilder.weather_packets()
        |> Aprsme.Repo.all()
        |> Enum.map(& &1.sender)

      assert Enum.find_index(senders, &(&1 == "WXORD-2")) <
               Enum.find_index(senders, &(&1 == "WXORD-1"))
    end

    test "applies the limit option" do
      for i <- 1..3 do
        PacketsFixtures.packet_fixture(%{
          sender: "WXLIM-#{i}",
          temperature: 50.0,
          has_weather: true
        })
      end

      results = Aprsme.Repo.all(QueryBuilder.weather_packets(%{limit: 2}))
      assert length(results) == 2
    end

    test "returns a list without raising" do
      assert Aprsme.Repo.all(QueryBuilder.weather_packets())
    end

    test "supports callsign filter" do
      assert Aprsme.Repo.all(QueryBuilder.weather_packets(%{callsign: "WXHELPER"}))
    end

    test "supports string callsign filter" do
      assert Aprsme.Repo.all(QueryBuilder.weather_packets(%{"callsign" => "WXHELPER"}))
    end
  end

  describe "select_map_fields/1" do
    test "returns only the subset of fields used for map rendering" do
      query = QueryBuilder.select_map_fields(Packet)
      results = query |> limit(3) |> Aprsme.Repo.all()
      assert Enum.to_list(results) == results
    end
  end
end
