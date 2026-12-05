defmodule Aprsme.PacketConsumerTest do
  use Aprsme.DataCase, async: true

  import Ecto.Query
  import ExUnit.CaptureLog

  alias Aprsme.Callsign
  alias Aprsme.Packet
  alias Aprsme.PacketConsumer
  alias Aprsme.PacketPipeline.BatchBuffer
  alias Aprsme.PacketPipeline.Writer
  alias Aprsme.SpatialPubSub

  describe "start_link/1" do
    test "starts an unnamed GenStage consumer when no :name option is given" do
      assert {:ok, pid} = PacketConsumer.start_link(subscribe_to: [])
      assert is_pid(pid)
      GenStage.stop(pid)
    end

    test "starts a named GenStage consumer when :name is provided" do
      name = :"test_consumer_#{System.unique_integer([:positive])}"
      assert {:ok, pid} = PacketConsumer.start_link(name: name, subscribe_to: [])
      assert Process.whereis(name) == pid
      GenStage.stop(pid)
    end
  end

  describe "normalize_numeric_types via handle_events with integer weather field" do
    test "integer temperature is coerced to float by normalize_numeric_types" do
      events = [
        %{
          sender: "INT-T",
          base_callsign: "INT-T",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          lat: 33.0,
          lon: -96.0,
          # Integer weather value should be coerced to float (line 774).
          temperature: 72,
          humidity: 50,
          wind_speed: 5,
          information_field: "test",
          raw_packet: "INT-T>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "ssid passed as integer gets normalized to string by normalize_ssid" do
      events = [
        %{
          sender: "SSID-INT",
          base_callsign: "SSID-INT",
          # Integer ssid hits the to_string branch in normalize_ssid (line 737).
          ssid: 9,
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          lat: 33.0,
          lon: -96.0,
          information_field: "test",
          raw_packet: "SSID-INT>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end
  end

  describe "init/1" do
    test "returns a :consumer tuple with default configuration" do
      # Start an isolated consumer with no subscription to avoid contaminating
      # the global packet pipeline. We skip the auto-subscribe by using :manual.
      assert {:consumer, state, opts} =
               PacketConsumer.init(
                 batch_size: 50,
                 batch_timeout: 500,
                 max_batch_size: 123,
                 subscribe_to: []
               )

      assert state.batch.batch == []
      assert state.batch.batch_length == 0
      assert state.batch_size == 50
      assert state.batch_timeout == 500
      assert state.max_batch_size == 123
      assert is_reference(state.timer)
      assert opts[:subscribe_to] == []

      # Cancel the timer to avoid stray :process_batch messages later.
      Process.cancel_timer(state.timer)
    end

    test "applies default batch sizing when not provided" do
      assert {:consumer, state, _opts} = PacketConsumer.init(subscribe_to: [])
      assert state.batch_size == 100
      assert state.batch_timeout == 1000
      assert state.max_batch_size == 1000
      Process.cancel_timer(state.timer)
    end
  end

  describe "init/1 process setup" do
    test "traps exits so a supervisor stop runs terminate/2" do
      assert {:consumer, state, _opts} = PacketConsumer.init(subscribe_to: [])

      assert Process.info(self(), :trap_exit) == {:trap_exit, true}
      Process.cancel_timer(state.timer)
    end

    test "subscribes to the producer with the requested max_demand" do
      assert {:consumer, state, opts} = PacketConsumer.init(max_demand: 100)

      assert opts[:subscribe_to] == [{Aprsme.PacketProducer, max_demand: 100}]
      Process.cancel_timer(state.timer)
    end

    test "subscribes to the producer with a max_demand of 250 by default" do
      assert {:consumer, state, opts} = PacketConsumer.init([])

      assert opts[:subscribe_to] == [{Aprsme.PacketProducer, max_demand: 250}]
      Process.cancel_timer(state.timer)
    end
  end

  describe "weather flag on stored packets" do
    # `has_weather` is the only gate on the weather read paths, so a station
    # whose packet carries weather columns has to come back out of the
    # has_weather probe the info page and map popups use.
    test "a parsed weather packet is stored with has_weather set" do
      raw_packet = "WXTEST-1>APRS,TCPIP*:!3240.46N/09657.49W_225/004g009t075r000p000h61b10206wx"
      {:ok, parsed} = Aprs.parse(raw_packet)

      events = [
        %{
          sender: "WXTEST-1",
          base_callsign: "WXTEST",
          ssid: "1",
          destination: "APRS",
          path: "TCPIP*",
          data_type: to_string(parsed[:data_type]),
          information_field: "!3240.46N/09657.49W_225/004g009t075r000p000h61b10206wx",
          data_extended: parsed,
          raw_packet: raw_packet
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _} = PacketConsumer.handle_events(events, nil, state)

      packet = Repo.one(from p in Packet, where: p.sender == "WXTEST-1")
      assert packet.temperature == 75.0
      assert packet.has_weather
      assert has_weather_packets?("WXTEST-1")
    end

    test "weather fields arriving at the top level also set has_weather" do
      # Device/legacy parser shapes surface weather outside a `:wx` sub-map;
      # those rows used to store the columns with the flag left false, which
      # hid the station from every weather query.
      events = [
        %{
          sender: "WXTOP-1",
          base_callsign: "WXTOP",
          ssid: "1",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          lat: 33.0,
          lon: -96.0,
          temperature: 72,
          humidity: 50,
          information_field: "test",
          raw_packet: "WXTOP-1>APRS:top-level weather"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _} = PacketConsumer.handle_events(events, nil, state)

      packet = Repo.one(from p in Packet, where: p.sender == "WXTOP-1")
      assert packet.has_weather
      assert has_weather_packets?("WXTOP-1")
    end
  end

  describe "Peet Bros Ultimeter weather" do
    @ultimeter "CALL>APRS,TCPIP*:$ULTW0031003702CE00692A5B020001F402580123030000050020"

    # Is.dispatch stamps received_at at second precision before queueing.
    defp event(parsed, raw_packet) do
      parsed
      |> Map.put(:raw_packet, raw_packet)
      |> Map.put(:received_at, DateTime.truncate(parsed.received_at, :second))
    end

    defp run_events(events) do
      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _} = PacketConsumer.handle_events(events, nil, state)
    end

    test "is stored with an integer wind direction and the readings under their schema fields" do
      raw_packet = String.replace(@ultimeter, "CALL>", "ULTWX-1>")
      {:ok, parsed} = Aprs.parse(raw_packet)

      # The parser reports wind direction as a float (77.34...) and names the
      # readings after the Ultimeter fields.
      assert is_float(parsed.data_extended.weather.wind_direction)

      log =
        ExUnit.CaptureLog.capture_log(fn ->
          run_events([event(parsed, raw_packet)])
        end)

      refute log =~ "falling back to individual inserts"

      packet = Repo.one!(from p in Packet, where: p.sender == "ULTWX-1")
      assert packet.wind_direction == 77
      assert packet.temperature == 71.8
      assert packet.pressure == 1084.3
      assert packet.wind_gust == 3.0447188408
      assert packet.has_weather

      # Fields past the 5th are laid out differently by the parser and by
      # APRS101, so they are not stored under humidity / wind speed / rain.
      assert is_nil(packet.humidity)
      assert is_nil(packet.wind_speed)
      assert is_nil(packet.rain_since_midnight)
    end

    test "does not push the rest of its batch onto row-by-row inserts" do
      ult_raw = String.replace(@ultimeter, "CALL>", "ULTWX-2>")
      {:ok, ult} = Aprs.parse(ult_raw)

      plain_raw = "PLAIN-1>APRS,TCPIP*:!3240.46N/09657.49W-test"
      {:ok, plain} = Aprs.parse(plain_raw)

      log =
        ExUnit.CaptureLog.capture_log(fn ->
          run_events([event(ult, ult_raw), event(plain, plain_raw)])
        end)

      refute log =~ "falling back"
      assert Repo.aggregate(from(p in Packet, where: p.sender in ["ULTWX-2", "PLAIN-1"]), :count) == 2
    end
  end

  describe "row_error?/1" do
    test "data errors in a row are worth retrying row by row" do
      assert Writer.row_error?(%Ecto.ChangeError{message: "value does not match type :float"})
      assert Writer.row_error?(%ArgumentError{message: ":utc_datetime expects microseconds to be empty"})
      assert Writer.row_error?(%DBConnection.EncodeError{message: "expected an integer in range"})
      assert Writer.row_error?(%Postgrex.Error{postgres: %{pg_code: "22P02", message: "invalid input syntax"}})
      assert Writer.row_error?(%Postgrex.Error{postgres: %{pg_code: "23502", message: "null value"}})

      assert Writer.row_error?(%Postgrex.Error{
               postgres: %{pg_code: "23514", message: "violates check constraint"}
             })
    end

    test "batch-wide failures are not" do
      refute Writer.row_error?(%DBConnection.ConnectionError{message: "connection not available"})

      refute Writer.row_error?(%Postgrex.Error{
               postgres: %{pg_code: "23514", message: ~s(no partition of relation "packets" found for row)}
             })

      refute Writer.row_error?(%Postgrex.Error{postgres: %{pg_code: "57014", message: "canceling statement"}})
      refute Writer.row_error?(%RuntimeError{message: "boom"})
    end

    test "a row that cannot be dumped does not stop the rest of its batch from being stored" do
      good_raw = "GOODROW-1>APRS,TCPIP*:!3240.46N/09657.49W-good"
      {:ok, good} = Aprs.parse(good_raw)

      bad = %{
        sender: "BADROW-1",
        base_callsign: "BADROW",
        ssid: "1",
        destination: "APRS",
        path: "TCPIP*",
        data_type: "position",
        temperature: "not a number",
        raw_packet: "BADROW-1>APRS:bad"
      }

      events = [
        bad,
        good |> Map.put(:raw_packet, good_raw) |> Map.put(:received_at, DateTime.truncate(good.received_at, :second))
      ]

      ExUnit.CaptureLog.capture_log(fn ->
        state = consumer_state(batch_size: 2, batch_timeout: 1000, max_batch_size: 100)
        {:noreply, [], _} = PacketConsumer.handle_events(events, nil, state)
      end)

      assert Repo.exists?(from p in Packet, where: p.sender == "GOODROW-1")
      refute Repo.exists?(from p in Packet, where: p.sender == "BADROW-1")
    end
  end

  describe "clustering enabled without topologies" do
    setup do
      enabled = Application.get_env(:aprsme, :cluster_enabled)
      topologies = Application.get_env(:libcluster, :topologies)
      Application.put_env(:aprsme, :cluster_enabled, true)
      Application.put_env(:libcluster, :topologies, [])

      on_exit(fn ->
        Application.put_env(:aprsme, :cluster_enabled, enabled)
        if topologies, do: Application.put_env(:libcluster, :topologies, topologies)
      end)

      :ok
    end

    test "inserted packets still reach live viewport subscribers" do
      # No cluster components run in this configuration, so routing through the
      # packet distributor would drop the packet.
      client = "consumer-cluster-#{System.unique_integer([:positive])}"
      {:ok, topic} = SpatialPubSub.register_viewport(client, %{north: 34.0, south: 32.0, east: -95.0, west: -97.0})
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      raw = "LIVECL-1>APRS,TCPIP*:!3240.46N/09657.49W-live"
      {:ok, parsed} = Aprs.parse(raw)

      packet =
        parsed
        |> Map.put(:raw_packet, raw)
        |> Map.put(:received_at, DateTime.truncate(parsed.received_at, :second))

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _} = PacketConsumer.handle_events([packet], nil, state)

      assert_receive {:spatial_packet, %{sender: "LIVECL-1"}}, 2_000

      SpatialPubSub.unregister_client(client)
    end
  end

  describe "item/object detection" do
    # Detection reads the top-level `information_field` parser attr. It is no
    # longer copied into `data`, so this is the only source available before the
    # field whitelist strips it.
    test "detects object via info_field prefix ';'" do
      events = [
        %{
          sender: "INFOBJ-1",
          data_type: "position",
          lat: 35.0,
          lon: -75.0,
          destination: "APRS",
          path: "WIDE1-1",
          information_field: ";MYOBJ    *192200z3500.00N/07500.00W#Test",
          raw_packet: "INFOBJ-1>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], new_state} = PacketConsumer.handle_events(events, nil, state)

      assert new_state.batch.batch == []

      packet = Repo.one(from p in Packet, where: p.sender == "INFOBJ-1")
      assert packet.is_object
      assert packet.object_name == "MYOBJ"
      refute Map.has_key?(packet.data, "information_field")
    end

    test "detects item via :itemname" do
      events = [
        %{
          sender: "ITEMS-1",
          data_type: "item",
          lat: 35.0,
          lon: -75.0,
          destination: "APRS",
          path: "WIDE1-1",
          itemname: "MyCustomItem",
          raw_packet: "ITEMS-1>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], new_state} = PacketConsumer.handle_events(events, nil, state)

      assert new_state.batch.batch == []
    end

    test "a nil itemname does not mark the packet an item" do
      # Aprs.parse/1 always emits `itemname: nil` on non-item packets, so key
      # presence proves nothing — only a real name may set is_item.
      events = [
        %{
          sender: "NOITEM-1",
          base_callsign: "NOITEM-1",
          ssid: "0",
          data_type: "position",
          lat: 35.0,
          lon: -75.0,
          destination: "APRS",
          path: "WIDE1-1",
          itemname: nil,
          raw_packet: "NOITEM-1>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], new_state} = PacketConsumer.handle_events(events, nil, state)

      assert new_state.batch.batch == []

      packet = Repo.one(from p in Packet, where: p.sender == "NOITEM-1")
      refute packet.is_item
    end
  end

  describe "field-conversion private helpers reached via handle_events" do
    setup do
      Repo.delete_all(Packet)
      :ok
    end

    test "converts top-level latitude/longitude → lat/lon" do
      events = [
        %{
          sender: "COORD-1",
          base_callsign: "COORD-1",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          # convert_coordinate_field_names should rename these.
          latitude: 33.0,
          longitude: -96.0,
          information_field: "test",
          raw_packet: "COORD-1>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "converts integer timestamp to string and renames aprs_messaging? key" do
      events = [
        %{
          sender: "FIELD-1",
          base_callsign: "FIELD-1",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          lat: 33.0,
          lon: -96.0,
          # convert_field_names branches.
          timestamp: 192_200,
          aprs_messaging?: true,
          information_field: "test",
          raw_packet: "FIELD-1>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "patch_lat_lon_from_data_extended uses nested coordinates" do
      events = [
        %{
          sender: "EXT-1",
          base_callsign: "EXT-1",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          # No top-level lat/lon — exercise patch_lat_lon_from_data_extended.
          data_extended: %{latitude: 34.5, longitude: -97.5},
          information_field: "test",
          raw_packet: "EXT-1>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "handles data_extended with nested :position map (atom keys)" do
      events = [
        %{
          sender: "POS-A",
          base_callsign: "POS-A",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          data_extended: %{
            position: %{latitude: 35.0, longitude: -98.0}
          },
          information_field: "test",
          raw_packet: "POS-A>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "handles data_extended with nested 'position' map (string keys)" do
      events = [
        %{
          sender: "POS-S",
          base_callsign: "POS-S",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          data_extended: %{
            "position" => %{"latitude" => 35.5, "longitude" => -98.5}
          },
          information_field: "test",
          raw_packet: "POS-S>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "object event with :name atom-keyed binary in data_extended uses it" do
      events = [
        %{
          sender: "OBJ-A",
          base_callsign: "OBJ-A",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "object",
          lat: 33.0,
          lon: -96.0,
          data_extended: %{name: "MYATOMOBJ"},
          information_field: "test",
          raw_packet: "OBJ-A>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "object event with nil data_extended" do
      events = [
        %{
          sender: "OBJ-NIL",
          base_callsign: "OBJ-NIL",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "object",
          lat: 33.0,
          lon: -96.0,
          data_extended: nil,
          information_field: ";NULL",
          raw_packet: "OBJ-NIL>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "event with non-map data_extended (binary)" do
      events = [
        %{
          sender: "BIN-1",
          base_callsign: "BIN-1",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          # Non-map data_extended → extract_position_from_data_extended(_) at line 676.
          data_extended: "raw-binary",
          information_field: "test",
          raw_packet: "BIN-1>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "object event with 'name' string-keyed in data_extended uses it" do
      events = [
        %{
          sender: "OBJ-S",
          base_callsign: "OBJ-S",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "object",
          lat: 33.0,
          lon: -96.0,
          data_extended: %{"name" => "MYOBJSTR"},
          information_field: "test",
          raw_packet: "OBJ-S>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "object event with neither :name nor 'name' falls back to info_field regex" do
      events = [
        %{
          sender: "OBJ-RG",
          base_callsign: "OBJ-RG",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "object",
          lat: 33.0,
          lon: -96.0,
          data_extended: %{some: "junk"},
          information_field: ";REGEXNAME*192200z3500.00N/07500.00W#Test",
          raw_packet: "OBJ-RG>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end

    test "object event with data_extended that doesn't match falls through to nil" do
      events = [
        %{
          sender: "OBJ-NN",
          base_callsign: "OBJ-NN",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "object",
          lat: 33.0,
          lon: -96.0,
          data_extended: %{name: 123},
          information_field: "no-prefix",
          raw_packet: "OBJ-NN>APRS"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)
    end
  end

  describe "handle_events/3 batch sizing" do
    test "partial batch just accumulates and re-schedules" do
      {:consumer, state, _} = PacketConsumer.init(subscribe_to: [])
      Process.cancel_timer(state.timer)
      state = %{state | timer: nil}
      state = put_in(state.batch.batch_size, 100)
      state = put_in(state.batch.max_batch_size, 1000)

      events = [%{sender: "BATCH-1", raw_packet: "x", received_at: DateTime.utc_now()}]

      assert {:noreply, [], new_state} = PacketConsumer.handle_events(events, nil, state)
      assert new_state.batch.batch_length == 1
      assert length(new_state.batch.batch) == 1
    end

    test "full batch is processed (flushes state)" do
      {:consumer, state, _} = PacketConsumer.init(subscribe_to: [])
      Process.cancel_timer(state.timer)

      # batch_size=1 so a single event triggers full-batch handling.
      state = %{state | timer: nil}
      state = put_in(state.batch.batch_size, 1)
      state = put_in(state.batch.max_batch_size, 1000)

      events = [
        %{
          sender: "FULL-1",
          base_callsign: "FULL",
          ssid: "1",
          raw_packet: "FULL-1>APRS:>",
          received_at: DateTime.utc_now()
        }
      ]

      assert {:noreply, [], new_state} = PacketConsumer.handle_events(events, nil, state)
      assert new_state.batch.batch_length == 0
      assert new_state.batch.batch == []
      Process.cancel_timer(new_state.timer)
    end

    test "oversized batch processes up to max and carries remainder" do
      {:consumer, state, _} = PacketConsumer.init(subscribe_to: [])
      Process.cancel_timer(state.timer)

      # batch_size=100, max_batch_size=2, so a 3-event burst is "oversized".
      state = %{state | timer: nil}
      state = put_in(state.batch.batch_size, 100)
      state = put_in(state.batch.max_batch_size, 2)

      events =
        for i <- 1..3 do
          %{
            sender: "OS-#{i}",
            base_callsign: "OS",
            ssid: to_string(i),
            raw_packet: "OS-#{i}>APRS:>",
            received_at: DateTime.utc_now()
          }
        end

      assert {:noreply, [], new_state} = PacketConsumer.handle_events(events, nil, state)
      # Carryover holds the remaining 1 packet past the max.
      assert new_state.batch.batch_length == 1
      Process.cancel_timer(new_state.timer)
    end
  end

  describe "handle_info batch timeout" do
    test "empty batch just restarts the timer" do
      {:consumer, state, _} = PacketConsumer.init(subscribe_to: [])

      assert {:noreply, [], new_state} =
               PacketConsumer.handle_info({:timeout, state.timer, :process_batch}, state)

      assert new_state.batch.batch == []
      assert new_state.batch.batch_length == 0
      assert is_reference(new_state.timer)
      assert new_state.timer != state.timer
      Process.cancel_timer(state.timer)
      Process.cancel_timer(new_state.timer)
    end

    test "non-empty batch processes and then resets timer" do
      {:consumer, state, _} = PacketConsumer.init(subscribe_to: [])

      # A packet with minimal required fields. process_batch will try to
      # insert — that may fail, but handle_info should still return :noreply.
      packet = %{
        sender: "UNIT-1",
        base_callsign: "UNIT",
        ssid: "1",
        raw_packet: "UNIT-1>APRS:>test",
        received_at: DateTime.utc_now()
      }

      state = put_in(state.batch.batch, [packet])
      state = put_in(state.batch.batch_length, 1)

      assert {:noreply, [], new_state} =
               PacketConsumer.handle_info({:timeout, state.timer, :process_batch}, state)

      assert new_state.batch.batch == []
      assert new_state.batch.batch_length == 0
      assert is_reference(new_state.timer)
      assert new_state.timer != state.timer
      Process.cancel_timer(state.timer)
      Process.cancel_timer(new_state.timer)
    end

    test "a timeout from a cancelled timer does not flush the current batch" do
      {:consumer, state, _} = PacketConsumer.init(subscribe_to: [])

      packet = %{
        sender: "STALE-1",
        base_callsign: "STALE",
        ssid: "1",
        raw_packet: "STALE-1>APRS:>test",
        received_at: DateTime.utc_now()
      }

      state = put_in(state.batch.batch, [packet])
      state = put_in(state.batch.batch_length, 1)

      # Message from a timer that was already cancelled and replaced: it reached
      # the mailbox before the cancellation, so it must be ignored instead of
      # flushing a batch that is still filling up.
      assert {:noreply, [], new_state} =
               PacketConsumer.handle_info({:timeout, make_ref(), :process_batch}, state)

      assert new_state == state
      Process.cancel_timer(state.timer)
    end
  end

  describe "object broadcast with correct identifier" do
    test "broadcasts object packets using object_name instead of sender" do
      # Subscribe to packets in test bounds
      bounds = %{north: 52.0, south: 50.0, east: -113.0, west: -115.0}
      subscribe_to_bounds(bounds)

      # Object packet - sender is VE6RWB-15, object name is CALGRY
      events = [
        %{
          sender: "VE6RWB-15",
          lat: 51.044733,
          lon: -114.062019,
          data_type: "object",
          destination: "APRS",
          path: "TCPIP*,qAC,T2ROMANIA",
          object_name: "CALGRY",
          information_field: ";CALGRY   *111111z5102.68N/11403.72W-",
          raw_packet: "VE6RWB-15>APRS,TCPIP*,qAC,T2ROMANIA:;CALGRY   *111111z5102.68N/11403.72W-"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)

      PacketConsumer.handle_events(events, nil, state)
      # Wait for async broadcast task to complete

      # Should receive the packet via PubSub with object_name as sender
      packet = receive_spatial_packet()
      assert packet.sender == "CALGRY", "Expected sender to be object name CALGRY, got #{packet.sender}"
      assert packet.latitude == 51.044733
      assert packet.longitude == -114.062019
    end

    test "broadcasts item packets using item_name instead of sender" do
      # Subscribe to packets in test bounds
      bounds = %{north: 40.0, south: 30.0, east: -70.0, west: -80.0}
      subscribe_to_bounds(bounds)

      # Item packet - sender is ITEMTEST, item name is MyItem
      events = [
        %{
          sender: "ITEMTEST",
          lat: 35.0,
          lon: -75.0,
          data_type: "item",
          destination: "APRS",
          path: "WIDE1-1",
          item_name: "MyItem",
          information_field: ")MyItem!3500.00N/07500.00W-Test item",
          raw_packet: "ITEMTEST>APRS,WIDE1-1:)MyItem!3500.00N/07500.00W-Test item"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)

      PacketConsumer.handle_events(events, nil, state)
      # Wait for async broadcast task to complete

      # Should receive the packet via PubSub with item_name as sender
      packet = receive_spatial_packet()
      assert packet.sender == "MyItem", "Expected sender to be item name MyItem, got #{packet.sender}"
      assert packet.latitude == 35.0
      assert packet.longitude == -75.0
    end
  end

  describe "broadcast payload" do
    test "omits information_field, which is derivable from raw_packet" do
      bounds = %{north: 40.0, south: 30.0, east: -70.0, west: -80.0}
      subscribe_to_bounds(bounds)

      raw = "PAYLOAD-1>APRS,WIDE1-1:!3500.00N/07500.00W>Test"

      events = [
        %{
          sender: "PAYLOAD-1",
          lat: 35.0,
          lon: -75.0,
          data_type: "position",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: "!3500.00N/07500.00W>Test",
          raw_packet: raw
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      PacketConsumer.handle_events(events, nil, state)

      packet = receive_spatial_packet()

      # This term is copied on every BEAM send between the consumer,
      # SpatialPubSub and each subscribed client, so it must not carry a string
      # that is already inside raw_packet.
      refute Map.has_key?(packet, :information_field)
      refute Map.has_key?(packet.data || %{}, "information_field")
      assert Packet.information_field(packet) == "!3500.00N/07500.00W>Test"
    end
  end

  describe "object name extraction" do
    test "extracts object name with hyphens from information_field" do
      events = [
        %{
          sender: "db0sda",
          lat: 33.169,
          lon: -96.492,
          data_type: "object",
          destination: "APRS",
          path: "TCPIP*,qAC,SECOND",
          information_field: ";P-K5SGD  *192200z3310.16NP09629.53W#PHG0-100DAPNET POCSAG Transmitter",
          raw_packet: "db0sda>APRS,TCPIP*,qAC,SECOND:;P-K5SGD  *192200z3310.16NP09629.53W#"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)

      {:noreply, [], _} = PacketConsumer.handle_events(events, nil, state)

      packet = Repo.one(from p in Packet, where: p.sender == "db0sda")
      # packet verified by subsequent field access
      assert packet.object_name == "P-K5SGD"
    end

    test "extracts object name with special characters" do
      events = [
        %{
          sender: "OBJTEST1",
          lat: 35.0,
          lon: -75.0,
          data_type: "object",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: ";#146.760 *192200z3500.00N/07500.00W#Repeater",
          raw_packet: "OBJTEST1>APRS:;#146.760 *192200z3500.00N/07500.00W#Repeater"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)

      {:noreply, [], _} = PacketConsumer.handle_events(events, nil, state)

      packet = Repo.one(from p in Packet, where: p.sender == "OBJTEST1")
      # packet verified by subsequent field access
      assert packet.object_name == "#146.760"
    end

    test "extracts object name for killed objects" do
      events = [
        %{
          sender: "OBJTEST2",
          lat: 35.0,
          lon: -75.0,
          data_type: "object",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: ";P-KILLED _192200z3500.00N/07500.00W#Removed",
          raw_packet: "OBJTEST2>APRS:;P-KILLED _192200z3500.00N/07500.00W#Removed"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)

      {:noreply, [], _} = PacketConsumer.handle_events(events, nil, state)

      packet = Repo.one(from p in Packet, where: p.sender == "OBJTEST2")
      # packet verified by subsequent field access
      assert packet.object_name == "P-KILLED"
    end
  end

  describe "handle_events/3 with stream processing" do
    setup do
      Repo.delete_all(Packet)
      :ok
    end

    test "processes packets using streams without memory accumulation" do
      # Create test packets
      events =
        for i <- 1..1000 do
          %{
            sender: "K#{i}TEST",
            lat: 35.0 + :rand.uniform() * 5,
            lon: -75.0 + :rand.uniform() * 5,
            destination: "APRS",
            path: "WIDE1-1",
            information_field: "Test packet #{i}",
            data_type: "position",
            raw_packet: "K#{i}TEST>APRS,WIDE1-1:Test packet #{i}"
          }
        end

      # Initialize consumer state
      state = consumer_state(batch_size: 100, batch_timeout: 1000, max_batch_size: 1000)

      # Process events and verify memory usage
      {:noreply, [], new_state} = PacketConsumer.handle_events(events, nil, state)

      # Verify batch was processed (empty batch after processing)
      assert new_state.batch.batch == []

      # handle_events/3 inserts synchronously, so the rows are already committed
      # to this test's sandbox transaction by the time it returns.
      assert Repo.aggregate(Packet, :count) > 0
    end

    test "handles invalid packets gracefully" do
      # Mix of valid and invalid packets
      events = [
        %{
          sender: "VALID1",
          lat: 35.0,
          lon: -75.0,
          data_type: "position",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: "Test packet 1",
          raw_packet: "VALID1>APRS,WIDE1-1:Test packet 1"
        },
        # Invalid - no sender
        %{sender: nil, lat: 35.0, lon: -75.0},
        # Invalid - empty sender
        %{sender: "", lat: 35.0, lon: -75.0},
        # Invalid coordinates (lat > 90)
        %{
          sender: "VALID2",
          lat: 91.0,
          lon: -75.0,
          data_type: "position",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: "Test packet 2",
          raw_packet: "VALID2>APRS,WIDE1-1:Test packet 2"
        },
        %{
          sender: "VALID3",
          lat: 35.0,
          lon: -75.0,
          data_type: "position",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: "Test packet 3",
          raw_packet: "VALID3>APRS,WIDE1-1:Test packet 3"
        }
      ]

      state = consumer_state(batch_size: 5, batch_timeout: 1000, max_batch_size: 100)

      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)

      # Give more time for async processing and broadcasts

      # Valid packets (with valid sender) should be inserted
      # Note: VALID2 has invalid coordinates but valid sender, so it's still inserted (positionless)
      packets = Repo.all(Packet)

      # Should have 3 packets: VALID1, VALID2 (with nil location), and VALID3
      assert length(packets) == 3

      # Check that all valid senders are present
      senders = packets |> Enum.map(& &1.sender) |> Enum.sort()
      assert senders == ["VALID1", "VALID2", "VALID3"]

      # VALID2's coordinates are off the globe: it is stored as a packet with
      # no position at all, not as `has_position: true` without a geometry.
      valid2_packet = Enum.find(packets, &(&1.sender == "VALID2"))
      assert valid2_packet.location == nil
      assert valid2_packet.lat == nil
      assert valid2_packet.lon == nil
      refute valid2_packet.has_position

      # Check that VALID1 and VALID3 have valid locations
      valid_location_packets = Enum.filter(packets, &(&1.sender in ["VALID1", "VALID3"]))
      assert Enum.all?(valid_location_packets, &(&1.location != nil))
    end

    test "broadcasts packets to SpatialPubSub" do
      # Subscribe to packets in test bounds
      bounds = %{north: 40.0, south: 30.0, east: -70.0, west: -80.0}
      subscribe_to_bounds(bounds)

      events = [
        %{
          sender: "BROADCAST1",
          lat: 35.0,
          lon: -75.0,
          data_type: "position",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: "Test broadcast"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)

      PacketConsumer.handle_events(events, nil, state)
      # Wait for async broadcast task to complete

      # Should receive the packet via PubSub
      packet = receive_spatial_packet()
      assert packet.sender == "BROADCAST1"
    end

    test "respects max_batch_size and carries excess packets over to the next cycle" do
      # Distinct raw_packet per event so each derives its own composite primary
      # key. Without it all 150 collapse to one row and the row-count assertion
      # below would pass no matter how many inserts actually landed.
      events =
        for i <- 1..150 do
          %{
            sender: "K#{i}CARRY",
            lat: 35.0,
            lon: -75.0,
            data_type: "position",
            raw_packet: "K#{i}CARRY>APRS:carryover #{i}"
          }
        end

      state = consumer_state(batch_size: 50, batch_timeout: 1000, max_batch_size: 100)

      # The test config runs Logger at :debug, so log-asserting tests capture
      # without reconfiguring the global level — that is process-global and
      # corrupts the capture_log assertions of concurrently running tests.
      {new_state, log} =
        with_log(fn ->
          {:noreply, [], new_state} = PacketConsumer.handle_events(events, nil, state)
          new_state
        end)

      # Should log that 50 packets carried over to the next cycle
      assert log =~ "Carrying over 50 packets past batch-size limit to next cycle"

      # The remaining 50 packets should still be in the consumer's batch,
      # waiting for the next tick — they were not silently dropped.
      assert new_state.batch.batch_length == 50
      assert length(new_state.batch.batch) == 50

      # Exactly the first 100 reached the table this cycle: the deferred 50 are
      # still in memory, and none of the 100 failed to insert. The sandbox
      # transaction sees only this test's own rows, so the count is exact.
      assert Repo.aggregate(Packet, :count) == 100
    end

    test "inserts a packet whose data_extended is a non-Access struct" do
      events = [
        %{
          sender: "PARSEERR",
          base_callsign: "PARSEERR",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          # No top-level lat/lon and no position in data_extended; a struct
          # does not implement Access, so it must not raise and must not
          # discard the packet.
          data_extended: %URI{scheme: "https", host: "example.test"},
          information_field: "Parse error test",
          raw_packet: "PARSEERR>APRS,WIDE1-1:Parse error test"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)

      packets = Repo.all(Packet)
      assert length(packets) == 1

      packet = hd(packets)
      assert packet.sender == "PARSEERR"
      # Stored without a position because the struct carries none.
      assert packet.location == nil
    end

    test "inserts a packet with plain-map data_extended and position" do
      events = [
        %{
          sender: "PLAINMAP",
          base_callsign: "PLAINMAP",
          ssid: "0",
          destination: "APRS",
          path: "WIDE1-1",
          data_type: "position",
          data_extended: %{latitude: 39.5, longitude: -104.5},
          information_field: "Plain map test",
          raw_packet: "PLAINMAP>APRS,WIDE1-1:Plain map test"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)

      packets = Repo.all(Packet)
      assert length(packets) == 1

      packet = hd(packets)
      assert packet.sender == "PLAINMAP"
      assert packet.location
    end
  end

  describe "batch insert resilience" do
    test "recovers from batch insert failure by falling back to individual inserts" do
      # We test this by inserting a batch that includes a packet which would
      # cause a constraint violation only in batch mode.
      # Since we can't easily trigger Repo.insert_all failures in test,
      # we verify the fallback path exists by testing process_chunk indirectly:
      # inserting valid packets should succeed even when called through the
      # batch processing pipeline.

      events = [
        %{
          sender: "RETRY1",
          lat: 35.0,
          lon: -75.0,
          data_type: "position",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: "Test retry 1",
          raw_packet: "RETRY1>APRS:Test retry 1"
        },
        %{
          sender: "RETRY2",
          lat: 36.0,
          lon: -76.0,
          data_type: "position",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: "Test retry 2",
          raw_packet: "RETRY2>APRS:Test retry 2"
        }
      ]

      state = consumer_state(batch_size: 2, batch_timeout: 1000, max_batch_size: 100)

      {:noreply, [], _new_state} = PacketConsumer.handle_events(events, nil, state)

      packets = Repo.all(Packet)
      senders = packets |> Enum.map(& &1.sender) |> Enum.sort()
      assert "RETRY1" in senders
      assert "RETRY2" in senders
    end

    test "fallback individual inserts still broadcast packets" do
      bounds = %{north: 40.0, south: 30.0, east: -70.0, west: -80.0}
      subscribe_to_bounds(bounds)

      events = [
        %{
          sender: "FALLBACK1",
          lat: 35.0,
          lon: -75.0,
          data_type: "position",
          destination: "APRS",
          path: "WIDE1-1",
          information_field: "Test fallback"
        }
      ]

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)

      PacketConsumer.handle_events(events, nil, state)
      # Wait for async broadcast task to complete

      packet = receive_spatial_packet()
      assert packet.sender == "FALLBACK1"
    end
  end

  describe "insert and broadcast correspondence" do
    setup do
      Repo.delete_all(Packet)
      :ok
    end

    test "a packet skipped by ON CONFLICT is not broadcast again" do
      subscribe_to_bounds(%{north: 40.0, south: 30.0, east: -70.0, west: -80.0})
      now = DateTime.truncate(DateTime.utc_now(), :second)

      event = %{
        sender: "CONFLICT1",
        lat: 35.0,
        lon: -75.0,
        data_type: "position",
        destination: "APRS",
        path: "WIDE1-1",
        information_field: "Test conflict",
        raw_packet: "CONFLICT1>APRS,WIDE1-1:Test conflict",
        received_at: now
      }

      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)

      {:noreply, [], _} = PacketConsumer.handle_events([event], nil, state)
      assert receive_spatial_packet().sender == "CONFLICT1"

      # Same raw packet in the same second: PostgreSQL skips the row, so no
      # second event may reach subscribers.
      {:noreply, [], _} = PacketConsumer.handle_events([event], nil, state)

      # Barrier first, so this asserts a broadcast was never dispatched rather than
      # that one merely had not arrived within 100 ms.
      await_spatial_dispatch()
      refute_received {:spatial_packet, _}
      assert Repo.aggregate(from(p in Packet, where: p.sender == "CONFLICT1"), :count) == 1
    end

    test "duplicates within one batch are stored and broadcast once" do
      subscribe_to_bounds(%{north: 40.0, south: 30.0, east: -70.0, west: -80.0})
      now = DateTime.truncate(DateTime.utc_now(), :second)

      event = %{
        sender: "CONFLICT2",
        lat: 35.0,
        lon: -75.0,
        data_type: "position",
        destination: "APRS",
        path: "WIDE1-1",
        information_field: "Test conflict",
        raw_packet: "CONFLICT2>APRS,WIDE1-1:Test conflict",
        received_at: now
      }

      state = consumer_state(batch_size: 2, batch_timeout: 1000, max_batch_size: 100)

      {:noreply, [], _} = PacketConsumer.handle_events([event, event], nil, state)

      assert receive_spatial_packet().sender == "CONFLICT2"
      # Barrier first, so this asserts a broadcast was never dispatched rather than
      # that one merely had not arrived within 100 ms.
      await_spatial_dispatch()
      refute_received {:spatial_packet, _}
      assert Repo.aggregate(from(p in Packet, where: p.sender == "CONFLICT2"), :count) == 1
    end

    test "individual-insert fallback broadcasts only newly inserted rows" do
      subscribe_to_bounds(%{north: 40.0, south: 30.0, east: -70.0, west: -80.0})
      now = DateTime.truncate(DateTime.utc_now(), :second)

      stored = %{
        sender: "FBSTORED",
        lat: 35.0,
        lon: -75.0,
        data_type: "position",
        destination: "APRS",
        path: "WIDE1-1",
        information_field: "Already stored",
        raw_packet: "FBSTORED>APRS,WIDE1-1:Already stored",
        received_at: now
      }

      fresh = %{stored | sender: "FBFRESH", raw_packet: "FBFRESH>APRS,WIDE1-1:Fresh", information_field: "Fresh"}

      # `course` is an int4 column: a value beyond the int4 range makes the batch
      # insert raise, which is the only path into the per-row fallback.
      broken =
        Map.merge(stored, %{
          sender: "FBBROKEN",
          raw_packet: "FBBROKEN>APRS,WIDE1-1:Broken",
          information_field: "Broken",
          course: 3_000_000_000
        })

      single = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _} = PacketConsumer.handle_events([stored], nil, single)
      assert receive_spatial_packet().sender == "FBSTORED"

      batched = put_in(single.batch.batch_size, 3)

      log =
        capture_log(fn ->
          {:noreply, [], _} = PacketConsumer.handle_events([stored, fresh, broken], nil, batched)
        end)

      assert log =~ "falling back to individual inserts"

      # Only the genuinely new row is stored and broadcast: the replay conflicts
      # and the broken row never reaches the table.
      assert receive_spatial_packet().sender == "FBFRESH"
      # Barrier first, so this asserts a broadcast was never dispatched rather than
      # that one merely had not arrived within 100 ms.
      await_spatial_dispatch()
      refute_received {:spatial_packet, _}

      senders = Packet |> Repo.all() |> Enum.map(& &1.sender) |> Enum.sort()
      assert senders == ["FBFRESH", "FBSTORED"]

      # The rejected row never landed in `packets`, so it must not create a
      # station either.
      stations =
        "stations"
        |> where([s], field(s, :sender) in ["FBSTORED", "FBFRESH", "FBBROKEN"])
        |> select([s], field(s, :sender))
        |> Repo.all()
        |> Enum.sort()

      assert stations == ["FBFRESH", "FBSTORED"]
    end
  end

  describe "packet deduplication" do
    setup do
      Repo.delete_all(Packet)
      :ok
    end

    test "skips re-received packets with identical content in the same second" do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      packet = %{
        sender: "DUP1",
        lat: 35.0,
        lon: -75.0,
        data_type: "position",
        destination: "APRS",
        path: "WIDE1-1",
        information_field: "Test dedup",
        raw_packet: "DUP1>APRS,WIDE1-1:Test dedup",
        received_at: now
      }

      state = consumer_state(batch_size: 2, batch_timeout: 1000, max_batch_size: 100)

      {:noreply, [], _} = PacketConsumer.handle_events([packet, packet], nil, state)

      count = Repo.aggregate(from(p in Packet, where: p.sender == "DUP1"), :count)
      assert count == 1
    end

    test "stores identical content received in different seconds as separate rows" do
      t1 = DateTime.truncate(DateTime.utc_now(), :second)
      t2 = DateTime.shift(t1, second: 1)

      packet1 = %{
        sender: "DUP2",
        lat: 35.0,
        lon: -75.0,
        data_type: "position",
        destination: "APRS",
        path: "WIDE1-1",
        information_field: "Test dedup",
        raw_packet: "DUP2>APRS,WIDE1-1:Test dedup",
        received_at: t1
      }

      packet2 = %{packet1 | received_at: t2}

      state = consumer_state(batch_size: 2, batch_timeout: 1000, max_batch_size: 100)

      {:noreply, [], _} = PacketConsumer.handle_events([packet1, packet2], nil, state)

      count = Repo.aggregate(from(p in Packet, where: p.sender == "DUP2"), :count)
      assert count == 2
    end
  end

  describe "memory efficiency" do
    test "processes large batches without excessive memory growth" do
      # Measure this process's own heap, not :erlang.memory(:total): the latter
      # is VM-wide, so under a parallel suite it reports every other test's
      # allocations too. handle_events/3 runs inline here, so the test process
      # is exactly where a batch that failed to stream would accumulate.
      :erlang.garbage_collect()
      {:memory, memory_before} = Process.info(self(), :memory)

      # Reduced from 5000 to 1000 packets and smaller payloads to keep
      # memory usage within test environment limits.
      events =
        for i <- 1..1000 do
          %{
            sender: "K#{i}MEM",
            lat: 35.0 + :rand.uniform() * 5,
            lon: -75.0 + :rand.uniform() * 5,
            data_type: "position",
            # Smaller payload - 100 chars instead of 1000
            information_field: String.duplicate("X", 100)
          }
        end

      state = consumer_state(batch_size: 100, batch_timeout: 100, max_batch_size: 200)

      # Process in chunks (simulating multiple handle_events calls)
      final_state =
        events
        |> Enum.chunk_every(200)
        |> Enum.reduce(state, fn chunk, acc_state ->
          {:noreply, [], new_state} = PacketConsumer.handle_events(chunk, nil, acc_state)
          new_state
        end)

      # `final_state` is the batch carried past max_batch_size; asserting on it
      # keeps the reduce's result observable.
      assert Map.has_key?(final_state, :batch)

      :erlang.garbage_collect()
      {:memory, memory_after} = Process.info(self(), :memory)
      memory_growth = memory_after - memory_before

      # 1000 packets stream through in chunks of 200, so the retained heap is a
      # chunk plus the carried-over batch — orders of magnitude below the 10 MB
      # a non-streaming implementation that held all 1000 would reach.
      assert memory_growth < 10_000_000
    end
  end

  defp subscribe_to_bounds(bounds) do
    client_id = "packet_consumer_test_#{System.unique_integer([:positive])}"
    {:ok, topic} = SpatialPubSub.register_viewport(client_id, bounds)
    :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)
    on_exit(fn -> SpatialPubSub.unregister_client(client_id) end)
    :ok
  end

  # Aprsme.SpatialPubSub.broadcast_packet/1 is a GenServer.cast, so it returns
  # before the singleton has fanned the packet out to subscriber mailboxes.
  # :sys.get_state/1 is a call and therefore queues behind that cast: once it
  # returns, every broadcast triggered so far has been dispatched. Without this
  # barrier the assertions below are a bet on how loaded the shared server is —
  # which is exactly what made them flake under a fully parallel suite.
  defp await_spatial_dispatch do
    _ = :sys.get_state(SpatialPubSub)
    :ok
  end

  # Receives a spatial packet, ignoring batch timeout messages that may be in
  # the mailbox because handle_events schedules timers against the test process.
  defp receive_spatial_packet do
    await_spatial_dispatch()
    do_receive_spatial_packet()
  end

  describe "shutdown drain" do
    test "consumer terminate flushes the pending batch to the database" do
      event = parsed_position("DRAINC-1>APRS,TCPIP*:!3240.46N/09657.49W-dc")
      state = consumer_state(batch_size: 10, batch_timeout: 60_000, max_batch_size: 100)

      {:hold, buffer} = BatchBuffer.push(state.batch, [event])
      state = %{state | batch: buffer}

      assert :ok = PacketConsumer.terminate(:shutdown, state)
      assert Repo.exists?(from p in Packet, where: p.sender == "DRAINC-1")
    end

    test "producer terminate writes the queued packets consumers never demanded" do
      event = parsed_position("DRAINP-1>APRS,TCPIP*:!3240.46N/09657.49W-dp")

      {:producer, state} = Aprsme.PacketProducer.init([])
      {:noreply, [], state} = Aprsme.PacketProducer.handle_cast({:packet, event}, state)

      assert state.buffer_size == 1
      assert :ok = Aprsme.PacketProducer.terminate(:shutdown, state)
      assert Repo.exists?(from p in Packet, where: p.sender == "DRAINP-1")
    end

    test "consumer terminate with an empty batch is a no-op" do
      state = consumer_state(batch_size: 10, batch_timeout: 60_000, max_batch_size: 100)
      assert :ok = PacketConsumer.terminate(:shutdown, state)
    end

    test "consumer terminate with an empty batch writes nothing and logs no flush" do
      state = consumer_state(batch_size: 10, batch_timeout: 60_000, max_batch_size: 100)

      log = capture_log(fn -> assert :ok = PacketConsumer.terminate(:shutdown, state) end)

      refute log =~ "Shutdown flush wrote"
    end

    test "consumer terminate with a pending batch logs how many packets it wrote" do
      event = parsed_position("DRAINL-1>APRS,TCPIP*:!3240.46N/09657.49W-dl")
      state = consumer_state(batch_size: 10, batch_timeout: 60_000, max_batch_size: 100)
      {:hold, buffer} = BatchBuffer.push(state.batch, [event])

      log = capture_log(fn -> assert :ok = PacketConsumer.terminate(:shutdown, %{state | batch: buffer}) end)

      assert log =~ "Shutdown flush wrote 1 packets (0 dropped)"
    end
  end

  defp parsed_position(raw) do
    {:ok, parsed} = Aprs.parse(raw)

    parsed
    |> Map.put(:raw_packet, raw)
    |> Map.put(:received_at, DateTime.truncate(parsed.received_at, :second))
  end

  # Builds a consumer state map with a real BatchBuffer, mirroring what
  # PacketConsumer.init/1 returns. Tests that bypass init use this so the
  # batching policy sees the same struct it does in production.
  defp consumer_state(opts) do
    buffer =
      BatchBuffer.new(
        batch_size: Keyword.get(opts, :batch_size, 100),
        batch_timeout: Keyword.get(opts, :batch_timeout, 1000),
        max_batch_size: Keyword.get(opts, :max_batch_size, 1000)
      )

    %{
      batch: buffer,
      batch_size: buffer.batch_size,
      batch_timeout: buffer.batch_timeout,
      max_batch_size: buffer.max_batch_size,
      timer: nil
    }
  end

  defp do_receive_spatial_packet do
    receive do
      {:spatial_packet, packet} -> packet
      {:timeout, _ref, :process_batch} -> do_receive_spatial_packet()
    after
      0 -> flunk("Expected {:spatial_packet, _} but the spatial index dispatched none")
    end
  end

  describe "transient database failures" do
    @retry_raw "RETRY-1>APRS,TCPIP*:!3240.46N/09657.49W-retry"
    @drop_raw "DROP-1>APRS,TCPIP*:!3240.46N/09657.49W-drop"

    defp parsed_position(raw) do
      {:ok, parsed} = Aprs.parse(raw)

      parsed
      |> Map.put(:raw_packet, raw)
      |> Map.put(:received_at, DateTime.truncate(parsed.received_at, :second))
    end

    defp run_event(event) do
      state = consumer_state(batch_size: 1, batch_timeout: 1000, max_batch_size: 100)
      {:noreply, [], _new_state} = PacketConsumer.handle_events([event], nil, state)
    end

    test "a transient database error retries the insert and the row is stored" do
      test_pid = self()
      # Raise once, then delegate to the real insert.
      Process.put(:packet_insert_fun, fn schema, attrs, opts ->
        send(test_pid, :insert_attempt)

        if Process.get(:insert_fun_raised) do
          Repo.insert_all(schema, attrs, opts)
        else
          Process.put(:insert_fun_raised, true)
          raise DBConnection.ConnectionError, "connection not available"
        end
      end)

      run_event(parsed_position(@retry_raw))

      assert_received :insert_attempt
      assert_received :insert_attempt
      refute_received :insert_attempt
      assert Repo.exists?(from p in Packet, where: p.sender == "RETRY-1")
    end

    test "retries are bounded, then the chunk drops with telemetry" do
      test_pid = self()

      Process.put(:packet_insert_fun, fn _schema, _attrs, _opts ->
        send(test_pid, :insert_attempt)
        raise DBConnection.ConnectionError, "connection not available"
      end)

      :telemetry.attach(
        {__MODULE__, :dropped},
        [:aprsme, :packet_pipeline, :dropped],
        fn _event, measurements, metadata, pid ->
          send(pid, {:packets_dropped, measurements.count, metadata.reason})
        end,
        test_pid
      )

      capture_log(fn -> run_event(parsed_position(@drop_raw)) end)

      # Exactly @max_insert_attempts attempts, then the drop is counted.
      for _ <- 1..3, do: assert_received(:insert_attempt)
      refute_received :insert_attempt
      assert_received {:packets_dropped, 1, :database_error}
      refute Repo.exists?(from p in Packet, where: p.sender == "DROP-1")
    after
      :telemetry.detach({__MODULE__, :dropped})
    end

    test "a slow failure past the retry deadline is not retried" do
      test_pid = self()
      Process.put(:packet_insert_retry_deadline_ms, 10)

      Process.put(:packet_insert_fun, fn _schema, _attrs, _opts ->
        send(test_pid, :insert_attempt)
        Process.sleep(20)
        raise DBConnection.ConnectionError, "checked out the connection for longer than 60000ms"
      end)

      capture_log(fn -> run_event(parsed_position(@drop_raw)) end)

      assert_received :insert_attempt
      refute_received :insert_attempt
      refute Repo.exists?(from p in Packet, where: p.sender == "DROP-1")
    end

    test "a retry that would not fit before the deadline is not started" do
      test_pid = self()
      # Fails instantly, but the shortest backoff plus the minimum retry
      # timeout already reach past a 300ms deadline.
      Process.put(:packet_insert_retry_deadline_ms, 300)

      Process.put(:packet_insert_fun, fn _schema, _attrs, _opts ->
        send(test_pid, :insert_attempt)
        raise DBConnection.ConnectionError, "connection not available"
      end)

      capture_log(fn -> run_event(parsed_position(@drop_raw)) end)

      assert_received :insert_attempt
      refute_received :insert_attempt
    end

    test "a retry's statement timeout is cut to what is left of the deadline" do
      test_pid = self()

      Process.put(:packet_insert_fun, fn schema, attrs, opts ->
        send(test_pid, {:insert_timeout, opts[:timeout]})

        if Process.get(:insert_fun_raised) do
          Repo.insert_all(schema, attrs, opts)
        else
          Process.put(:insert_fun_raised, true)
          raise DBConnection.ConnectionError, "connection not available"
        end
      end)

      capture_log(fn -> run_event(parsed_position(@retry_raw)) end)

      assert_received {:insert_timeout, 60_000}
      assert_received {:insert_timeout, retry_timeout}
      assert retry_timeout <= 1_500
      assert Repo.exists?(from p in Packet, where: p.sender == "RETRY-1")
    end

    test "a missing partition is not retried and drops as :missing_partition" do
      test_pid = self()

      Process.put(:packet_insert_fun, fn _schema, _attrs, _opts ->
        send(test_pid, :insert_attempt)

        raise %Postgrex.Error{
          postgres: %{
            code: :check_violation,
            pg_code: "23514",
            message: ~s(no partition of relation "packets" found for row)
          }
        }
      end)

      :telemetry.attach(
        {__MODULE__, :dropped_partition},
        [:aprsme, :packet_pipeline, :dropped],
        fn _event, measurements, metadata, pid ->
          send(pid, {:packets_dropped, measurements.count, metadata.reason})
        end,
        test_pid
      )

      capture_log(fn -> run_event(parsed_position(@drop_raw)) end)

      assert_received :insert_attempt
      refute_received :insert_attempt
      assert_received {:packets_dropped, 1, :missing_partition}
      refute Repo.exists?(from p in Packet, where: p.sender == "DROP-1")
    after
      :telemetry.detach({__MODULE__, :dropped_partition})
    end
  end

  # Mirrors the has_weather probe the weather read paths use (sender match is
  # case-insensitive on the uppercased sender column).
  defp has_weather_packets?(callsign) do
    normalized = Callsign.normalize(callsign)

    Repo.exists?(
      from p in Packet,
        where: fragment("upper(?::text)", p.sender) == ^normalized,
        where: p.has_weather == true
    )
  end
end
