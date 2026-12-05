defmodule Aprsme.PacketIngestTest do
  use ExUnit.Case, async: true

  alias Aprsme.PacketIngest
  alias Aprsme.PacketPipeline.BatchBuffer

  # A struct that implements Access.fetch/2, like the parser's position structs.
  defmodule FetchablePosition do
    @moduledoc false
    defstruct latitude: nil, longitude: nil, position: nil

    def fetch(struct, key), do: Map.fetch(struct, key)
  end

  describe "prepare/1" do
    test "returns {insert_attrs, broadcast_info} for a minimal valid packet" do
      packet = %{
        sender: "INGEST-1",
        base_callsign: "INGEST",
        ssid: "1",
        destination: "APRS",
        data_type: "position",
        lat: 35.0,
        lon: -75.0,
        raw_packet: "INGEST-1>APRS:!3500.00N/07500.00W-test"
      }

      assert {insert_attrs, bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.sender == "INGEST-1"
      assert insert_attrs.lat == 35.0
      assert insert_attrs.lon == -75.0
      assert insert_attrs.has_position
      assert insert_attrs.id =~ ~r/^[0-9a-f-]{36}$/
      assert bcast.payload.sender == "INGEST-1"
      assert bcast.payload.latitude == 35.0
      assert bcast.payload.longitude == -75.0
      assert bcast.routing_callsign == "INGEST-1"
    end

    test "counts unprocessable input as invalid instead of raising" do
      assert PacketIngest.classify([%{}]) == {[], 1}
    end

    test "counts a packet whose prepare raises as invalid" do
      # derive_packet_id/1 only matches a binary raw_packet, so the rescue in
      # prepare/1 fires for an otherwise valid sender; the rescued nil must
      # still land in invalid_count rather than being silently rejected.
      assert PacketIngest.classify([%{sender: "W5ISP-1", raw_packet: 123}]) == {[], 1}
    end

    test "derives object_name and is_object for object packets" do
      packet = %{
        sender: "OBJ-1",
        data_type: "object",
        lat: 35.0,
        lon: -75.0,
        information_field: ";MYOBJECT *192200z3500.00N/07500.00W#Test",
        raw_packet: "OBJ-1>APRS:;MYOBJECT *192200z3500.00N/07500.00W#Test"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.is_object
      assert insert_attrs.object_name == "MYOBJECT"
      refute Map.get(insert_attrs, :is_killed)
    end

    test "flags killed objects from the `_` marker in information_field" do
      packet = %{
        sender: "OBJ-1",
        data_type: "object",
        lat: 35.0,
        lon: -75.0,
        information_field: ";MYOBJECT _192200z3500.00N/07500.00W#Test",
        raw_packet: "OBJ-1>APRS:;MYOBJECT _192200z3500.00N/07500.00W#Test"
      }

      assert {insert_attrs, bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.is_object
      assert insert_attrs.is_killed == true
      assert bcast.payload[:is_killed] == true
    end

    test "flags killed objects reported by parser live_killed field" do
      packet = %{
        sender: "OBJ-2",
        data_type: "object",
        lat: 35.0,
        lon: -75.0,
        live_killed: "_",
        information_field: ";MYOBJECT2_192200z3500.00N/07500.00W#Test",
        raw_packet: "OBJ-2>APRS:;MYOBJECT2_192200z3500.00N/07500.00W#Test"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.is_killed == true
    end

    test "falls back to the kill marker when parser output only seeds alive" do
      packet = %{
        sender: "OBJ-3",
        data_type: "object",
        lat: 35.0,
        lon: -75.0,
        alive: 1,
        live_killed: nil,
        information_field: ";MYOBJECT3_192200z3500.00N/07500.00W#Test",
        raw_packet: "OBJ-3>APRS:;MYOBJECT3_192200z3500.00N/07500.00W#Test"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.is_killed == true
    end

    test "drops parser liveness fields from both insert attrs and broadcast payload" do
      packet = %{
        sender: "OBJ-4",
        data_type: "object",
        lat: 35.0,
        lon: -75.0,
        alive: 0,
        live_killed: "_",
        information_field: ";MYOBJECT4_192200z3500.00N/07500.00W#Test",
        raw_packet: "OBJ-4>APRS:;MYOBJECT4_192200z3500.00N/07500.00W#Test"
      }

      assert {insert_attrs, bcast} = PacketIngest.prepare(packet)
      refute Map.has_key?(insert_attrs, :alive)
      refute Map.has_key?(insert_attrs, :live_killed)
      refute Map.has_key?(bcast.payload, :alive)
      refute Map.has_key?(bcast.payload, :live_killed)
    end

    test "broadcast original_sender mirrors the stored sender verbatim, routing stays normalized" do
      packet = %{
        sender: "db0sda",
        base_callsign: "db0sda",
        data_type: "object",
        lat: 35.0,
        lon: -75.0,
        information_field: ";MYOBJECT *192200z3500.00N/07500.00W#Test",
        raw_packet: "db0sda>APRS:;MYOBJECT *192200z3500.00N/07500.00W#Test"
      }

      assert {insert_attrs, bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.sender == "db0sda"
      assert bcast.payload.original_sender == insert_attrs.sender
      assert bcast.payload.sender == "MYOBJECT"
      assert bcast.routing_callsign == "DB0SDA"
    end

    test "keeps Mic-E data bytes in raw_packet" do
      # Mic-E packs speed and course into bytes 0x1C-0x1F and 0x7F; the wire
      # value must survive sanitizing so a reparse decodes the same values.
      raw = "MICE-1>APRS:`abc" <> <<0x1C, 0x7F>> <> "def"

      packet = %{
        sender: "MICE-1",
        data_type: "mic_e",
        lat: 35.0,
        lon: -75.0,
        raw_packet: raw
      }

      assert {insert_attrs, bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.raw_packet == raw
      assert bcast.payload[:raw_packet] == raw
    end

    test "stores a no-fix beacon as no position" do
      packet = %{
        sender: "N0CALL",
        data_type: "position",
        lat: 0.0,
        lon: -0.0,
        raw_packet: "N0CALL>APRS,TCPIP*:!0000.00N/00000.00W-"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.has_position == false
      assert insert_attrs.lat == nil
      assert insert_attrs.lon == nil
      refute Map.get(insert_attrs, :location)
    end

    test "a single zero coordinate still counts as a position" do
      for {lat, lon} <- [{0.0, -75.0}, {33.1, 0.0}] do
        packet = %{
          sender: "N0CALL",
          data_type: "position",
          lat: lat,
          lon: lon,
          raw_packet: "N0CALL>APRS:!pos"
        }

        assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
        assert insert_attrs.has_position == true
        assert insert_attrs.location
      end
    end

    test "drops information_field from both insert attrs and broadcast payload" do
      packet = %{
        sender: "DROP-1",
        data_type: "position",
        lat: 35.0,
        lon: -75.0,
        information_field: "!3500.00N/07500.00W>Test",
        raw_packet: "DROP-1>APRS:!3500.00N/07500.00W>Test"
      }

      assert {insert_attrs, bcast} = PacketIngest.prepare(packet)
      refute Map.has_key?(insert_attrs, :information_field)
      refute Map.has_key?(bcast.payload, :information_field)
    end

    test "keeps the parser's received_at and stamps the current time when it is missing" do
      at = ~U[2024-03-04 05:06:07Z]
      base = %{sender: "TIME-1", data_type: "position", lat: 35.0, lon: -75.0, raw_packet: "TIME-1>APRS:t"}

      assert {with_time, _} = PacketIngest.prepare(Map.put(base, :received_at, at))
      assert with_time.received_at == at

      assert {without_time, _} = PacketIngest.prepare(base)
      assert %DateTime{} = without_time.received_at
      assert DateTime.diff(DateTime.utc_now(), without_time.received_at, :second) in 0..5
    end

    test "truncates over-long fields to their column limits" do
      packet = %{
        sender: "TRUNC-1",
        data_type: "position",
        lat: 35.0,
        lon: -75.0,
        path: String.duplicate("A", 600),
        raw_packet: "TRUNC-1>APRS:t"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert String.length(insert_attrs.path) == 500
    end

    test "stores an atom data_type as a string" do
      packet = %{sender: "ATOM-1", data_type: :position, lat: 35.0, lon: -75.0, raw_packet: "ATOM-1>APRS:t"}

      assert {insert_attrs, bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.data_type == "position"
      assert bcast.payload.data_type == "position"
    end

    test "a plain position packet is neither an object nor an item" do
      packet = %{sender: "PLAIN-1", data_type: "position", lat: 35.0, lon: -75.0, raw_packet: "PLAIN-1>APRS:t"}

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      refute Map.get(insert_attrs, :is_object)
      refute Map.get(insert_attrs, :is_item)
    end

    test "an atom-keyed data_type of object marks the packet as an object without an information_field" do
      packet = %{sender: "OBJ-A", data_type: "object", lat: 35.0, lon: -75.0, raw_packet: "OBJ-A>APRS:o"}

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.is_object == true
    end

    test "a string-keyed data_type of object marks the packet as an object" do
      packet = %{
        "data_type" => "object",
        sender: "OBJ-S",
        lat: 35.0,
        lon: -75.0,
        raw_packet: "OBJ-S>APRS:o"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.is_object == true
    end

    test "an information_field starting with ; marks the packet as an object even when data_type disagrees" do
      packet = %{
        sender: "OBJ-I",
        data_type: "position",
        lat: 35.0,
        lon: -75.0,
        information_field: ";MYOBJECT *192200z3500.00N/07500.00W#Test",
        raw_packet: "OBJ-I>APRS:;MYOBJECT *192200z3500.00N/07500.00W#Test"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.is_object == true
      assert insert_attrs.object_name == "MYOBJECT"
    end

    test "an item packet stores its itemname as item_name" do
      packet = %{
        sender: "ITEM-1",
        data_type: "item",
        itemname: "MYITEM",
        lat: 35.0,
        lon: -75.0,
        raw_packet: "ITEM-1>APRS:)MYITEM!3500.00N/07500.00W-"
      }

      assert {insert_attrs, bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.is_item == true
      assert insert_attrs.item_name == "MYITEM"
      assert bcast.payload.sender == "MYITEM"
    end

    test "a string-keyed itemname is stored as item_name" do
      packet = %{
        "itemname" => "STRITEM",
        sender: "ITEM-2",
        data_type: "item",
        lat: 35.0,
        lon: -75.0,
        raw_packet: "ITEM-2>APRS:)STRITEM!3500.00N/07500.00W-"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.item_name == "STRITEM"
    end

    test "has_weather in the broadcast info follows the stored weather fields" do
      base = %{sender: "WX-1", data_type: "position", lat: 35.0, lon: -75.0, raw_packet: "WX-1>APRS:w"}

      assert {_, with_weather} = PacketIngest.prepare(Map.put(base, :temperature, 72.0))
      assert with_weather.has_weather == true

      assert {_, without_weather} = PacketIngest.prepare(base)
      assert without_weather.has_weather == false
    end

    test "routing_callsign is nil when the packet carries no sender or base callsign" do
      assert {_, bcast} = PacketIngest.prepare(%{data_type: "position", raw_packet: "x"})
      assert bcast.routing_callsign == nil

      assert {_, empty} = PacketIngest.prepare(%{sender: "", data_type: "position", raw_packet: "x"})
      assert empty.routing_callsign == nil
    end

    test "a half-empty data_extended position does not override the packet's own coordinates" do
      packet = %{
        sender: "HALF-1",
        data_type: "position",
        lat: 35.0,
        lon: -75.0,
        data_extended: %{latitude: 10.0, longitude: nil},
        raw_packet: "HALF-1>APRS:h"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.lat == 35.0
      assert insert_attrs.lon == -75.0
    end

    test "reads coordinates from a nested data_extended position when the top level has none" do
      packet = %{
        sender: "NEST-1",
        data_type: "position",
        lat: nil,
        lon: nil,
        data_extended: %{position: %{latitude: 36.5, longitude: -96.25}},
        raw_packet: "NEST-1>APRS:n"
      }

      assert {insert_attrs, bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.lat == 36.5
      assert insert_attrs.lon == -96.25
      assert insert_attrs.has_position == true
      assert bcast.payload.latitude == 36.5
      assert bcast.payload.longitude == -96.25
    end

    test "a nested data_extended position wins over a half-filled top level" do
      packet = %{
        sender: "NEST-2",
        data_type: "position",
        lat: 35.0,
        lon: nil,
        data_extended: %{position: %{latitude: 36.5, longitude: -96.25}},
        raw_packet: "NEST-2>APRS:n"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.lat == 36.5
      assert insert_attrs.lon == -96.25
    end

    test "reads a nested position through a struct that implements Access" do
      packet = %{
        sender: "STRUCT-1",
        data_type: "position",
        lat: nil,
        lon: nil,
        data_extended: %FetchablePosition{position: %{latitude: 37.5, longitude: -97.5}},
        raw_packet: "STRUCT-1>APRS:s"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.lat == 37.5
      assert insert_attrs.lon == -97.5
    end

    test "a struct data_extended without Access means no position, not an invalid packet" do
      packet = %{
        sender: "STRUCT-2",
        data_type: "position",
        lat: nil,
        lon: nil,
        data_extended: %URI{},
        raw_packet: "STRUCT-2>APRS:s"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.has_position == false
      assert insert_attrs.lat == nil
    end

    test "a top-level data_extended latitude is combined with a nested position longitude" do
      packet = %{
        sender: "MIX-1",
        data_type: "position",
        lat: nil,
        lon: nil,
        data_extended: %{latitude: 36.5, position: %{longitude: -96.25}},
        raw_packet: "MIX-1>APRS:m"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.lat == 36.5
      assert insert_attrs.lon == -96.25
    end

    test "a top-level data_extended longitude is combined with a nested position latitude" do
      packet = %{
        sender: "MIX-2",
        data_type: "position",
        lat: nil,
        lon: nil,
        data_extended: %{longitude: -96.25, position: %{latitude: 36.5}},
        raw_packet: "MIX-2>APRS:m"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.lat == 36.5
      assert insert_attrs.lon == -96.25
    end

    test "a data_extended with only a nested position latitude yields no position" do
      packet = %{
        sender: "NEST-3",
        data_type: "position",
        lat: nil,
        lon: nil,
        data_extended: %{position: %{latitude: 36.5}},
        raw_packet: "NEST-3>APRS:n"
      }

      assert {insert_attrs, _bcast} = PacketIngest.prepare(packet)
      assert insert_attrs.has_position == false
    end
  end

  describe "classify/1" do
    defp event(sender, raw) do
      %{sender: sender, raw_packet: raw, received_at: DateTime.truncate(DateTime.utc_now(), :second)}
    end

    test "returns rows keyed by composite primary key and counts invalid packets" do
      packets = [
        event("CLS-1", "CLS-1>APRS:one"),
        %{sender: nil, raw_packet: "bad"},
        event("CLS-2", "CLS-2>APRS:two")
      ]

      {rows, invalid} = PacketIngest.classify(packets)

      assert invalid == 1
      assert length(rows) == 2
      assert Enum.all?(rows, fn {key, _attrs, _bcast} -> is_tuple(key) and tuple_size(key) == 2 end)
    end

    test "deduplicates packets sharing a composite primary key" do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      packet = %{
        sender: "CLS-DUP",
        data_type: "position",
        lat: 35.0,
        lon: -75.0,
        raw_packet: "CLS-DUP>APRS:dup",
        received_at: now
      }

      {rows, invalid} = PacketIngest.classify([packet, packet])
      assert length(rows) == 1
      assert invalid == 0
    end
  end

  describe "normalize_numeric_types/1" do
    test "coerces integer weather values to floats" do
      attrs = %{temperature: 72, humidity: 50, wind_direction: 180.4, course: 90.6}

      result = PacketIngest.normalize_numeric_types(attrs)

      assert result.temperature == 72.0
      assert is_float(result.temperature)
      assert is_float(result.humidity)
      assert result.wind_direction == 180
      assert result.course == 91
    end
  end

  describe "has_weather?/1" do
    test "true when a weather field carries a value" do
      assert PacketIngest.has_weather?(%{temperature: 72})
      assert PacketIngest.has_weather?(%{"pressure" => 1013})
      refute PacketIngest.has_weather?(%{temperature: nil})
      refute PacketIngest.has_weather?(%{temperature: ""})
      refute PacketIngest.has_weather?(%{})
    end
  end

  describe "put_location/1" do
    test "builds a Geo.Point and sets has_position for valid coordinates" do
      attrs = %{lat: Decimal.new("40.7"), lon: Decimal.new("-74.0")}

      result = PacketIngest.put_location(attrs)

      assert result.has_position
      assert %Geo.Point{coordinates: {-74.0, 40.7}} = result.location
    end

    test "leaves attrs untouched when only one coordinate is usable" do
      only_lat = %{lat: 40.7, lon: "not a number"}
      only_lon = %{lat: "not a number", lon: -74.0}

      assert PacketIngest.put_location(only_lat) == only_lat
      assert PacketIngest.put_location(only_lon) == only_lon
    end

    test "leaves attrs untouched without coordinates" do
      assert PacketIngest.put_location(%{lat: nil}) == %{lat: nil}
    end
  end

  describe "packet_key/1" do
    test "normalizes received_at to unix seconds" do
      at = ~U[2024-01-01 00:00:00.123456Z]
      assert PacketIngest.packet_key(%{id: "abc", received_at: at}) == {"abc", 1_704_067_200}
    end
  end

  describe "BatchBuffer.push/2" do
    defp buffer(batch_size, max_batch_size) do
      BatchBuffer.new(batch_size: batch_size, batch_timeout: 1000, max_batch_size: max_batch_size)
    end

    test "holds events while under batch_size" do
      b = buffer(10, 100)
      assert {:hold, b2} = BatchBuffer.push(b, [%{a: 1}, %{a: 2}])
      assert b2.batch_length == 2
      assert length(b2.batch) == 2
    end

    test "flushes in arrival order when batch_size is reached" do
      b = buffer(2, 100)
      assert {:process, packets, b2} = BatchBuffer.push(b, [%{a: 1}, %{a: 2}])
      assert packets == [%{a: 1}, %{a: 2}]
      assert b2.batch == []
      assert b2.batch_length == 0
    end

    test "processes oldest max_batch_size and carries the remainder" do
      b = buffer(100, 3)

      events = for i <- 1..5, do: %{i: i}
      assert {:process_carry, packets, b2} = BatchBuffer.push(b, events)

      assert packets == for(i <- 1..3, do: %{i: i})
      assert b2.batch_length == 2
      # Carryover keeps arrival order internally (reversed at rest)
      assert Enum.reverse(b2.batch) == [%{i: 4}, %{i: 5}]
    end

    test "accumulates across pushes before flushing" do
      b = buffer(3, 100)
      {:hold, b2} = BatchBuffer.push(b, [%{a: 1}])
      assert {:process, packets, _b3} = BatchBuffer.push(b2, [%{a: 2}, %{a: 3}])
      assert packets == [%{a: 1}, %{a: 2}, %{a: 3}]
    end
  end

  describe "BatchBuffer.drain/1" do
    test "returns pending packets in arrival order and empties the buffer" do
      b = BatchBuffer.new(batch_size: 100, batch_timeout: 1000, max_batch_size: 100)
      {:hold, b2} = BatchBuffer.push(b, [%{a: 1}, %{a: 2}])

      {packets, b3} = BatchBuffer.drain(b2)
      assert packets == [%{a: 1}, %{a: 2}]
      assert b3.batch == []
      assert b3.batch_length == 0
    end
  end
end
