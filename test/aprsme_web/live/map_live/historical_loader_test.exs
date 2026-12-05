defmodule AprsmeWeb.MapLive.HistoricalLoaderTest do
  # The loader always queries through `Aprsme.Packets.get_recent_packets_for_map/1`,
  # so every test that reaches a query seeds real rows via `PacketsFixtures`
  # inside the SQL sandbox. Tests that never reach the query (nil bounds, stale
  # generation, packet-budget exits) need no rows.
  use ExUnit.Case, async: false

  import Mox

  alias Aprsme.Packet
  alias Aprsme.PacketsFixtures
  alias Aprsme.Repo
  alias AprsmeWeb.MapLive.HistoricalLoader
  alias AprsmeWeb.MapLive.Index
  alias Ecto.Adapters.SQL.Sandbox
  alias Phoenix.LiveView.Socket

  setup :verify_on_exit!
  setup :set_mox_from_context

  setup do
    # Shared sandbox mode so the loader's queries and fixture inserts see the
    # same connection/transaction as the test process.
    Sandbox.checkout(Repo)
    Sandbox.mode(Repo, {:shared, self()})
    :ok
  end

  @map_bounds %{north: 34.0, south: 32.0, east: -95.0, west: -97.0}
  # (33.5, -96.5) sits comfortably inside @map_bounds.
  @packet_coords %{lat: Decimal.new("33.5"), lon: Decimal.new("-96.5")}

  defp build_socket(assigns) do
    defaults = %{
      map_bounds: nil,
      map_zoom: 10,
      visible_packets: %{},
      historical_packets: %{},
      loading_generation: 0,
      pending_batch_tasks: [],
      tracked_callsign: "",
      # Production mounts always set this; the 9-10 final-batch trail re-send
      # reads it. Defaulting to now filters stored packets out of the trail.
      packet_age_threshold: DateTime.utc_now(),
      historical_hours: "1",
      historical_loading: false,
      loading_batch: 0,
      total_batches: 1,
      historical_cursor: nil,
      __changed__: %{}
    }

    %Socket{assigns: Map.merge(defaults, assigns)}
  end

  defp pushed_event?(socket, event_name) do
    push_events = get_in(socket.private, [:live_temp, :push_events]) || []
    Enum.any?(push_events, fn [name, _data] -> name == event_name end)
  end

  # Seeds one positioned packet inside @map_bounds within the default 1-hour
  # window. Returns the inserted Packet struct.
  defp seed_packet(attrs) do
    defaults =
      Map.merge(
        %{received_at: DateTime.utc_now(), has_position: true, symbol_table_id: "/", symbol_code: ">"},
        @packet_coords
      )

    PacketsFixtures.packet_fixture(Map.merge(defaults, attrs))
  end

  defp load_socket(extra) do
    build_socket(
      Map.merge(
        %{
          map_bounds: @map_bounds,
          map_zoom: 10,
          historical_loading: true,
          loading_generation: 1
        },
        extra
      )
    )
  end

  # Captures LiveView.push_event calls into socket.private.live_temp so tests
  # can assert on pushed payloads without a real channel.
  defp with_push_capture(socket), do: %{socket | private: %{live_temp: %{}}}

  defp pushed_events(socket) do
    get_in(socket.private, [:live_temp, :push_events]) || []
  end

  # Number of packets in the most recent add_historical_packets_batch push.
  defp pushed_batch_size(socket) do
    socket
    |> pushed_events()
    |> Enum.find_value(0, fn
      ["add_historical_packets_batch", %{packets: packets}] when is_list(packets) -> length(packets)
      _ -> nil
    end)
  end

  describe "real Packets module path with seeded packets covers maybe_include_latest_packet" do
    test "non-empty tracked callsign with seeded packet exercises latest-packet inclusion" do
      seed_packet(%{
        sender: "TEST-CS",
        base_callsign: "TEST",
        ssid: "CS"
      })

      socket =
        load_socket(%{
          map_zoom: 10,
          tracked_callsign: "TEST-CS"
        })

      result = HistoricalLoader.load_historical_batch(socket, 0, 1)
      %{assigns: assigns} = result
      assert assigns.loading_batch == 1
    end

    test "non-empty tracked callsign with non-zero batch_offset hits the fallthrough" do
      socket =
        load_socket(%{
          tracked_callsign: "TRACK-N"
        })

      # batch_offset != 0 means maybe_include_latest_packet hits the catch-all
      # (returns recent_packets unchanged) — no packet rows needed.
      result = HistoricalLoader.load_historical_batch(socket, 1, 1)
      %{assigns: assigns} = result
      refute assigns.historical_loading
    end
  end

  describe "real Packets module path (no mock)" do
    test "load_historical_batch with real Packets module returns gracefully" do
      # Real Packets.get_recent_packets_for_map runs against the DB; in a clean
      # sandbox it returns []. We exercise the un-mocked branch without crashing.
      socket = load_socket(%{tracked_callsign: ""})

      result = HistoricalLoader.load_historical_batch(socket, 0, 1)
      %{assigns: assigns} = result
      refute assigns.historical_loading
    end

    test "load_historical_batch with a tracked callsign exercises maybe_include_latest_packet" do
      socket = load_socket(%{tracked_callsign: "TRACK-1"})

      result = HistoricalLoader.load_historical_batch(socket, 0, 1)
      %{assigns: assigns} = result
      refute assigns.historical_loading
    end

    test "load_historical_batch with stale generation is a no-op" do
      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 10,
          historical_loading: true,
          loading_generation: 5,
          tracked_callsign: ""
        })

      # Pass an older generation — should bail out without doing work.
      result = HistoricalLoader.load_historical_batch(socket, 0, 1)
      assert result == socket
    end
  end

  describe "cancel_pending_loads/1" do
    test "cancels pending timers and clears the list" do
      timer1 = Process.send_after(self(), :noop, 60_000)
      timer2 = Process.send_after(self(), :noop, 60_000)

      socket = build_socket(%{pending_batch_tasks: [timer1, timer2]})

      result = HistoricalLoader.cancel_pending_loads(socket)

      %{assigns: assigns} = result
      assert assigns.pending_batch_tasks == []
      # Timers should no longer be active (returns false after cancel).
      assert Process.cancel_timer(timer1) == false
      assert Process.cancel_timer(timer2) == false
    end

    test "is a no-op when no timers are pending" do
      socket = build_socket(%{pending_batch_tasks: []})
      result = HistoricalLoader.cancel_pending_loads(socket)
      %{assigns: assigns} = result
      assert assigns.pending_batch_tasks == []
    end
  end

  describe "load_historical_batch/3" do
    test "returns the socket unchanged when map_bounds is nil" do
      socket = build_socket(%{map_bounds: nil})
      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      assert result == socket
    end

    test "skips when the generation argument doesn't match loading_generation" do
      socket = build_socket(%{loading_generation: 5})
      # Stale generation — should return socket unchanged without any DB query.
      result = HistoricalLoader.load_historical_batch(socket, 0, 1)
      assert result == socket
    end
  end

  describe "start_progressive_historical_loading/1" do
    test "bumps loading_generation and schedules a failsafe" do
      socket =
        build_socket(%{
          map_bounds: nil,
          map_zoom: 5,
          loading_generation: 0
        })

      # With nil bounds, load_historical_batch returns the socket as-is, but
      # start_progressive_historical_loading should still have mutated
      # loading_batch / historical_loading / generation before calling into
      # do_load_historical_batch.
      result = HistoricalLoader.start_progressive_historical_loading(socket)
      %{assigns: assigns} = result
      assert assigns.loading_generation == 1
      assert assigns.historical_loading
      assert assigns.historical_cursor == nil
      # With map_zoom 5, progressive (non-single-batch) path is used —
      # total_batches should be a positive integer determined by the zoom.
      assert assigns.total_batches >= 2
    end

    test "computes batch count from the zoom packet limit at high zoom" do
      socket =
        build_socket(%{
          map_bounds: nil,
          map_zoom: 15,
          loading_generation: 0
        })

      result = HistoricalLoader.start_progressive_historical_loading(socket)
      %{assigns: assigns} = result
      # Zoom 15 allows 5,000 packets at 500/batch → 10 batches.
      assert assigns.total_batches == 10
      assert assigns.historical_loading
    end

    test "cancels pending timers on restart" do
      timer = Process.send_after(self(), :noop, 60_000)

      socket =
        build_socket(%{
          map_bounds: nil,
          map_zoom: 10,
          pending_batch_tasks: [timer],
          loading_generation: 3,
          historical_loading: true
        })

      result = HistoricalLoader.start_progressive_historical_loading(socket)
      %{assigns: assigns} = result
      assert assigns.loading_generation == 4
      assert assigns.pending_batch_tasks == []
      # Original timer should have been cancelled.
      assert Process.cancel_timer(timer) == false
    end
  end

  describe "load_historical_batch/3 with bounds and seeded packets" do
    test "handles an empty result set by marking loading complete" do
      # No rows in bounds — exercises the empty-batch branch.
      socket = load_socket(%{})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      # Loading should be marked complete and batch advanced.
      %{assigns: assigns} = result
      refute assigns.historical_loading
      assert assigns.loading_batch == 1
    end

    test "advances loading_batch when packets come back from the database" do
      # One seeded packet — exercises the process_loaded_packets branch.
      seed_packet(%{sender: "HIST-1"})

      socket = load_socket(%{})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      # Under-full batch drains the window → final batch → loading_batch = 1.
      %{assigns: assigns} = result
      assert assigns.loading_batch == 1
      refute assigns.historical_loading
    end
  end

  describe "start_progressive_historical_loading/1 with bounds" do
    test "calls into load_historical_batch with map_zoom < 10" do
      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 5,
          loading_generation: 0
        })

      result = HistoricalLoader.start_progressive_historical_loading(socket)

      %{assigns: assigns} = result
      assert assigns.loading_generation == 1
      # With an empty result set at low zoom, the first batch completes and
      # historical_loading flips back to false.
      refute assigns.historical_loading
    end
  end

  describe "advance cursor path via packets with id/received_at" do
    test "advances cursor when last packet has both id and received_at" do
      received_at = DateTime.truncate(DateTime.utc_now(), :second)
      packet = seed_packet(%{sender: "CUR1", received_at: received_at})

      socket = load_socket(%{})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      # Cursor should be set from last packet.
      %{assigns: assigns} = result
      assert assigns.historical_cursor == %{received_at: received_at, id: packet.id}
    end

    test "batch 2 pages past batch 1 instead of re-reading the same rows" do
      # Regression test for the stuck-cursor bug: when the cursor never
      # advanced, every batch re-queried page one and a viewport showed only
      # the newest batch worth of packets.
      # Zoom 4 uses 50-packet batches, so 60 rows spill into a second batch.
      for i <- 1..60 do
        seed_packet(%{
          sender: "CUR#{i}",
          received_at: DateTime.utc_now() |> DateTime.shift(second: -i) |> DateTime.truncate(:second)
        })
      end

      socket = load_socket(%{map_zoom: 4, total_batches: 5})

      batch0 = HistoricalLoader.load_historical_batch(socket, 0, nil)
      batch1 = HistoricalLoader.load_historical_batch(batch0, 1, nil)

      # Low zoom stores rows in historical_packets keyed by packet id, so a
      # growing key set proves batch 2 paged forward instead of re-reading
      # page one.
      assert map_size(batch0.assigns.historical_packets) == 50
      assert map_size(batch1.assigns.historical_packets) == 60
    end
  end

  describe "loading with invalid-coord packets filters them out" do
    test "out-of-range coordinates are dropped before packet data is built" do
      # packet_fixture's put_location nils lat/lon for out-of-range pairs, so
      # seed a row whose stored lat/lon are out of range while its PostGIS
      # location still falls inside the query bounds. The loader's
      # packet_has_valid_coordinates?/1 filter must drop it from the batch.
      {:ok, bad_packet} =
        Repo.insert(%Packet{
          sender: "BAD1",
          base_callsign: "BAD",
          ssid: "1",
          destination: "APRS",
          received_at: DateTime.truncate(DateTime.utc_now(), :second),
          lat: Decimal.new("200"),
          lon: Decimal.new("500"),
          location: %Geo.Point{coordinates: {-96.5, 33.5}, srid: 4326},
          has_position: true,
          raw_packet: "BAD1>APRS:=2000.00N/05000.00W>Bad coords",
          data_type: "position",
          path: "",
          symbol_table_id: "/",
          symbol_code: ">"
        })

      seed_packet(%{sender: "GOOD1"})

      socket =
        load_socket(%{
          map_zoom: 12,
          total_batches: 1
        })

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      %{assigns: assigns} = result

      # The invalid packet never reaches historical_packets (zoom 12 stores
      # nothing server-side, so assert via the pushed marker batch instead).
      refute pushed_event_with_packet?(result, bad_packet.id)
      assert assigns.loading_generation == 1
    end
  end

  describe "zoom >= 10 batch count" do
    test "derives total_batches from the zoom packet limit" do
      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 12,
          loading_generation: 0
        })

      result = HistoricalLoader.start_progressive_historical_loading(socket)

      # Zoom 12 allows 3,000 packets at 500/batch → 6 batches.
      %{assigns: assigns} = result
      assert assigns.total_batches == 6
      assert assigns.loading_generation == 1
    end
  end

  describe "tracking a callsign drives maybe_include_latest_packet and RF path loading" do
    test "first batch with a tracked callsign + packets triggers RF path scheduling" do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      seed_packet(%{
        sender: "RFME-1",
        received_at: now,
        path: "K5ABC-1,WIDE1-1"
      })

      socket =
        load_socket(%{
          map_zoom: 10,
          tracked_callsign: "RFME-1",
          # The 9-10 final-batch trail re-send reads this assign.
          packet_age_threshold: now
        })

      _ = HistoricalLoader.load_historical_batch(socket, 0, nil)
      # RF path scheduling sends :load_rf_path_station_packets after 100 ms.
      # assert_receive blocks until it arrives (or fails on the ExUnit
      # assert_receive_timeout) instead of sleeping past a guessed interval.
      assert_receive {:load_rf_path_station_packets, _stations}
    end
  end

  describe "low zoom with packets path" do
    test "low zoom accumulates historical_packets without pushing markers" do
      seed_packet(%{sender: "LZ1"})

      socket =
        load_socket(%{
          # zoom <= 8 uses heat map path.
          map_zoom: 5,
          total_batches: 3
        })

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      # Packet should be merged into historical_packets map.
      %{assigns: assigns} = result
      assert map_size(assigns.historical_packets) >= 1
    end
  end

  describe "trail-line band (zooms 9-10)" do
    test "zoom 10 stores historical packets while still pushing marker batches" do
      seed_packet(%{sender: "BAND-1"})

      socket =
        load_socket(%{
          map_zoom: 10,
          total_batches: 1
        })

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      %{assigns: assigns} = result

      # The widened trail-line gate draws from historical_packets, so the
      # 9-10 band must store batches server-side (unlike zoom >= 11).
      assert map_size(assigns.historical_packets) >= 1
      assert pushed_event?(result, "add_historical_packets_batch")
    end

    test "final batch at zoom 10 with tracked callsign re-sends the trail line" do
      now = DateTime.truncate(DateTime.utc_now(), :second)
      seed_packet(%{sender: "TRK-1", received_at: now})

      socket =
        load_socket(%{
          map_zoom: 10,
          tracked_callsign: "TRK-1",
          packet_age_threshold: now,
          total_batches: 1
        })

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      assert pushed_event?(result, "show_trail_line")
    end

    test "zoom 11 and above keeps historical packets client-only" do
      seed_packet(%{sender: "HI-1"})

      socket =
        load_socket(%{
          map_zoom: 12,
          total_batches: 1
        })

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      %{assigns: assigns} = result

      # Client trails take over at >= 11; nothing is stored server-side.
      assert assigns.historical_packets == %{}
      assert pushed_event?(result, "add_historical_packets_batch")
    end
  end

  describe "advance_historical_cursor when last packet lacks id/received_at" do
    test "every DB-returned packet carries id/received_at so the cursor always advances" do
      # select_map_fields always returns :id and :received_at, so the
      # id-less else-branch is unreachable through the real query path. What
      # remains observable: a populated batch advances the cursor.
      seed_packet(%{sender: "CUR-OK"})

      socket = load_socket(%{})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      %{assigns: assigns} = result
      assert %{received_at: %DateTime{}, id: id} = assigns.historical_cursor
      assert is_binary(id) and byte_size(id) > 0
    end
  end

  describe "get_packet_limit_for_zoom unknown zoom" do
    test "out-of-range zoom triggers @max_historical_packets default" do
      socket =
        load_socket(%{
          # Zoom 25 is outside the defined ranges 1..5, 6..8, 9..11, 12..14, 15..20.
          map_zoom: 25
        })

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      %{assigns: assigns} = result
      assert %{loading_generation: _} = assigns
    end
  end

  describe "very zoomed out (zoom < 5) get_loading_params_for_zoom fallback" do
    test "zoom 2 uses the catch-all params {50, 5}" do
      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 2,
          loading_generation: 0
        })

      result = HistoricalLoader.start_progressive_historical_loading(socket)
      %{assigns: assigns} = result
      # Catch-all clause produces 5 batches.
      assert assigns.total_batches == 5
    end
  end

  describe "apply_memory_limit pruning path" do
    test "store_historical prunes historical_packets down to @max_historical_packets" do
      now = DateTime.utc_now()
      # Pre-populate historical_packets with > 5000 entries (the cap).
      historical_packets =
        for i <- 1..5_001, into: %{} do
          {to_string(i),
           %{
             id: "old-#{i}",
             received_at: DateTime.shift(now, second: -i),
             lat: 33.0,
             lon: -96.0
           }}
        end

      socket = build_socket(%{historical_packets: historical_packets})

      # The loader's own batch path resets historical_packets per generation,
      # so exercise the shared pruning helper through store_historical/2 —
      # the same add_packets_to_historical + apply_memory_limit pipeline the
      # zoom <= 10 display clauses run per batch.
      result =
        HistoricalLoader.store_historical(socket, [
          %{id: "newcomer", received_at: now, lat: 33.5, lon: -96.5, sender: "NEW-1"}
        ])

      %{assigns: assigns} = result
      assert map_size(assigns.historical_packets) <= 5_000
      assert Map.has_key?(assigns.historical_packets, "newcomer")
    end
  end

  describe "low zoom non-final batch returns socket without heat map" do
    test "saturated low-zoom batch at offset 0 hits the non-final branch" do
      # zoom 5 → batch_size 75. Seed > 75 packets so has_more = true.
      PacketsFixtures.batch_packet_fixtures(80, %{lat: 33.0, lon: -96.0})

      socket =
        load_socket(%{
          map_zoom: 5,
          total_batches: 5
        })

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      %{assigns: assigns} = result
      # Saturated + total_batches >= 5 → non-final → handle_zoom_based_display
      # with is_final_batch=false returns the socket without a heat-map push.
      assert map_size(assigns.historical_packets) == 75
      refute pushed_event?(result, "show_heat_map")
      # The next batch is scheduled via a timer.
      assert assigns.pending_batch_tasks != []
    end
  end

  describe "schedules next batch when not final" do
    test "saturated batch with more rows triggers maybe_schedule_next_batch" do
      # Default batch_size for zoom 10 is 500 — seed a full batch so
      # has_more = true and is_final_batch = false.
      PacketsFixtures.batch_packet_fixtures(500, %{lat: 33.0, lon: -96.0})

      socket =
        load_socket(%{
          map_zoom: 10,
          # 4 batches expected, this is batch 0 — so not final
          total_batches: 4
        })

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)
      %{assigns: assigns} = result

      # maybe_schedule_next_batch should have queued a timer.
      assert is_list(assigns.pending_batch_tasks) and assigns.pending_batch_tasks != []
    end
  end

  describe "low-zoom final batch while a callsign is tracked" do
    defp tracked_low_zoom_socket(historical) do
      %{
        map_bounds: @map_bounds,
        map_zoom: 6,
        tracked_callsign: "TRK-1",
        packet_age_threshold: DateTime.shift(DateTime.utc_now(), hour: -1),
        historical_loading: true,
        loading_generation: 1,
        total_batches: 1,
        historical_packets: historical
      }
      |> build_socket()
      |> then(&%{&1 | private: %{live_temp: %{}}})
    end

    defp tracked_packet(id, lat) do
      %{id: id, sender: "TRK-1", lat: lat, lon: -96.5, has_position: true, received_at: DateTime.utc_now()}
    end

    test "shows the tracked trail line, not the heat map, when the empty-batch exit ends loading" do
      result =
        HistoricalLoader.load_historical_batch(
          tracked_low_zoom_socket(%{"1" => tracked_packet("1", 33.1), "2" => tracked_packet("2", 33.2)}),
          0,
          nil
        )

      refute result.assigns.historical_loading
      assert pushed_event?(result, "show_trail_line")
      refute pushed_event?(result, "show_heat_map")
    end

    test "shows the tracked trail line, not the heat map, when the final batch carries packets" do
      now = DateTime.truncate(DateTime.utc_now(), :second)
      seed_packet(%{sender: "TRK-1", received_at: now})

      result = HistoricalLoader.load_historical_batch(tracked_low_zoom_socket(%{}), 0, nil)

      assert pushed_event?(result, "show_trail_line")
      refute pushed_event?(result, "show_heat_map")
    end
  end

  describe "heat map push on loading-finished exits at low zoom" do
    test "pushes show_heat_map when the zoom packet cap ends loading at low zoom" do
      # At zoom 5: batch_size 75, packet cap 100. Batch offset 2 means
      # packets_so_far = 150 >= 100, so loading finishes via the cap branch.
      # The accumulated historical packets must still reach the client.
      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 5,
          historical_loading: true,
          loading_generation: 1,
          total_batches: 5,
          historical_packets: %{
            "hp-1" => %{
              id: "hp-1",
              sender: "CAP-1",
              lat: 33.5,
              lon: -96.5,
              has_position: true,
              received_at: DateTime.utc_now()
            }
          }
        })

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 2, nil)

      %{assigns: assigns} = result
      refute assigns.historical_loading

      assert Enum.any?(pushed_events(result), fn [name, _] -> name == "show_heat_map" end),
             "expected show_heat_map to be pushed when the packet cap ends a low-zoom load"
    end

    test "pushes show_heat_map when an empty batch ends loading at low zoom" do
      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 5,
          historical_loading: true,
          loading_generation: 1,
          total_batches: 5
        })

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      %{assigns: assigns} = result
      refute assigns.historical_loading

      assert Enum.any?(pushed_events(result), fn [name, _] -> name == "show_heat_map" end),
             "expected show_heat_map to be pushed when an empty batch ends a low-zoom load"
    end

    test "does not push show_heat_map when the cap ends loading at marker zoom" do
      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 10,
          historical_loading: true,
          loading_generation: 1,
          total_batches: 4
        })

      # zoom 10: limit 1500, batch_size 500 — offset 3 exceeds the cap.
      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 3, nil)

      refute result.assigns.historical_loading
      refute Enum.any?(pushed_events(result), fn [name, _] -> name == "show_heat_map" end)
    end
  end

  describe "max packets-for-zoom limit" do
    test "finishes loading when batch_offset * batch_size exceeds zoom limit" do
      # At zoom 10, limit=1500, batch_size=500. A batch_offset of 3 exceeds
      # the 1500-row zoom limit, so the load should finish without a query.
      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 10,
          historical_loading: true,
          total_batches: 4,
          loading_generation: 1
        })

      result = HistoricalLoader.load_historical_batch(socket, 3, nil)
      %{assigns: assigns} = result
      # finish_historical_loading flips historical_loading off.
      refute assigns.historical_loading
    end
  end

  describe "packet budget applied to the database query" do
    test "the zoom ceiling caps the final batch below the full batch size" do
      # Zoom 5 uses a 75-row batch and a 100-row zoom ceiling, so the second
      # batch may only fetch the remaining 25 rows. Seed 30 packets: the
      # query's LIMIT 25 is observable as the stored count.
      PacketsFixtures.batch_packet_fixtures(60, %{lat: 33.0, lon: -96.0})

      socket =
        load_socket(%{
          map_zoom: 5
        })

      result = HistoricalLoader.load_historical_batch(socket, 1, nil)
      %{assigns: assigns} = result
      assert map_size(assigns.historical_packets) == 25
    end

    test "a canonical viewport keeps the full batch size at high zoom" do
      # Zoom 15 allows 5,000 rows; the batch limit is 500. Seed 501 packets so
      # the SQL LIMIT is observable in the stored count.
      PacketsFixtures.batch_packet_fixtures(501, %{lat: 33.0, lon: -96.0})

      socket =
        load_socket(%{
          map_zoom: 15
        })

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)
      assert pushed_batch_size(result) == 500
    end

    test "an oversized viewport floors the budget below the zoom ceiling" do
      # The viewport is clamped to @min_historical_packets (100) when its area
      # exceeds the canonical maximum, so only 100 of the seeded rows return.
      PacketsFixtures.batch_packet_fixtures(150, %{lat: 33.0, lon: -96.0})

      socket =
        build_socket(%{
          map_bounds: %{north: 90.0, south: -90.0, east: 1.0e9, west: -1.0e9},
          map_zoom: 15,
          historical_loading: true,
          loading_generation: 1
        })

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)
      assert pushed_batch_size(result) == 100
    end
  end

  # The pushed marker payload carries packet ids as strings; used by the
  # invalid-coordinate test to prove the bad row never reached the client.
  defp pushed_event_with_packet?(socket, packet_id) do
    push_events = get_in(socket.private, [:live_temp, :push_events]) || []
    packet_id = to_string(packet_id)

    Enum.any?(push_events, fn
      ["add_historical_packets_batch", %{packets: packets}] when is_list(packets) ->
        # Marker ids are "hist_<uuid>" / "current_<uuid>" — match by suffix.
        Enum.any?(packets, &marker_id_suffix_match?(&1, packet_id))

      _ ->
        false
    end)
  end

  defp marker_id_suffix_match?(packet, packet_id) do
    # Pushed marker payloads are string-keyed; DB-seeded packets atom-keyed.
    packet_id_value =
      case Map.get(packet, "id") do
        nil -> Map.get(packet, :id)
        id -> id
      end

    is_binary(packet_id_value) && String.ends_with?(packet_id_value, packet_id)
  end

  defp packets_for_batch(socket, batch_offset) do
    push_events = get_in(socket.private, [:live_temp, :push_events]) || []

    Enum.find_value(push_events, [], fn
      ["add_historical_packets_batch", %{batch: ^batch_offset, packets: packets}] -> packets
      _ -> nil
    end)
  end

  defp current_marker?(packet, callsign) do
    packet["callsign_group"] == callsign && packet["is_most_recent_for_callsign"] == true
  end

  describe "multi-batch current marker claiming" do
    test "a callsign marked current in an earlier batch is history-only in later batches" do
      now = DateTime.utc_now()

      # Zoom 9 loads 100 rows per batch; 105 MULTI-1 packets forces a second
      # batch holding only older rows for the same sender. The five oldest rows
      # sit about 1 km away so they survive the 10 m history filter.
      for i <- 0..104 do
        lat = if i >= 100, do: Decimal.add(@packet_coords.lat, Decimal.new("0.01")), else: @packet_coords.lat

        PacketsFixtures.packet_fixture(%{
          sender: "MULTI-1",
          lat: lat,
          lon: @packet_coords.lon,
          received_at: DateTime.shift(now, second: -60 - i)
        })
      end

      # OTHER-1 is older than every MULTI-1 row, so it first appears in batch 2
      # and should still get its own current marker there.
      for i <- 0..2 do
        PacketsFixtures.packet_fixture(%{
          sender: "OTHER-1",
          lat: @packet_coords.lat,
          lon: @packet_coords.lon,
          received_at: DateTime.shift(now, second: -600 - i)
        })
      end

      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 9,
          total_batches: 4,
          historical_loading: true,
          loading_generation: 1
        })

      socket = HistoricalLoader.load_historical_batch(socket, 0, 1)

      batch0 = packets_for_batch(socket, 0)
      assert Enum.any?(batch0, &current_marker?(&1, "MULTI-1"))

      socket = HistoricalLoader.load_historical_batch(socket, 1, 1)

      batch1 = packets_for_batch(socket, 1)
      assert Enum.any?(batch1, &(&1["callsign_group"] == "MULTI-1"))
      refute Enum.any?(batch1, &current_marker?(&1, "MULTI-1"))
      assert Enum.any?(batch1, &current_marker?(&1, "OTHER-1"))
    end

    test "a stationary claimed callsign adds no history dots in later batches" do
      now = DateTime.utc_now()

      for i <- 0..104 do
        PacketsFixtures.packet_fixture(%{
          sender: "STILL-1",
          lat: @packet_coords.lat,
          lon: @packet_coords.lon,
          received_at: DateTime.shift(now, second: -60 - i)
        })
      end

      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 9,
          total_batches: 4,
          historical_loading: true,
          loading_generation: 1
        })

      socket = HistoricalLoader.load_historical_batch(socket, 0, 1)
      assert Enum.any?(packets_for_batch(socket, 0), &current_marker?(&1, "STILL-1"))

      socket = HistoricalLoader.load_historical_batch(socket, 1, 1)
      refute Enum.any?(packets_for_batch(socket, 1), &(&1["callsign_group"] == "STILL-1"))
    end
  end

  describe "history marker expiry" do
    test "cleanup sweep removes pushed history markers older than the trail window" do
      now = DateTime.utc_now()

      # A 6-hour history window loads a packet the 1-hour trail window then
      # expires on the next sweep.
      PacketsFixtures.packet_fixture(%{
        sender: "AGED-1",
        lat: @packet_coords.lat,
        lon: @packet_coords.lon,
        received_at: DateTime.shift(now, hour: -3)
      })

      PacketsFixtures.packet_fixture(%{
        sender: "FRESH-1",
        lat: @packet_coords.lat,
        lon: @packet_coords.lon,
        received_at: DateTime.shift(now, minute: -30)
      })

      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 12,
          total_batches: 4,
          historical_hours: "6",
          trail_duration: "1",
          historical_loading: true,
          loading_generation: 1
        })

      socket = HistoricalLoader.load_historical_batch(socket, 0, 1)

      batch0 = packets_for_batch(socket, 0)
      aged_id = Enum.find_value(batch0, &if(current_marker?(&1, "AGED-1"), do: &1["id"]))
      fresh_id = Enum.find_value(batch0, &if(current_marker?(&1, "FRESH-1"), do: &1["id"]))
      assert aged_id && fresh_id

      {:noreply, socket} = Index.handle_info(:cleanup_old_packets, socket)

      push_events = get_in(socket.private, [:live_temp, :push_events]) || []

      removed_ids =
        Enum.find_value(push_events, [], fn
          ["remove_markers_batch", %{ids: ids}] -> ids
          _ -> nil
        end)

      assert aged_id in removed_ids
      refute fresh_id in removed_ids
    end

    test "clearing history markers also forgets their tracked ids" do
      seed_packet(%{sender: "PAN-1"})

      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          map_zoom: 12,
          total_batches: 4,
          historical_loading: true,
          loading_generation: 1
        })

      socket = HistoricalLoader.load_historical_batch(socket, 0, 1)
      assert map_size(socket.assigns.historical_marker_times) > 0

      socket = HistoricalLoader.clear_historical_markers(socket)

      assert socket.assigns.historical_marker_times == %{}
      assert pushed_event?(socket, "clear_historical_packets")
    end

    test "a pan that clears the map does not keep the previous window's ids" do
      socket =
        build_socket(%{
          map_bounds: @map_bounds,
          historical_marker_times: %{"hist_old_1" => System.system_time(:millisecond)},
          initial_historical_completed: true,
          initial_bounds_loaded: true,
          needs_initial_historical_load: false,
          map_ready: true
        })

      {:noreply, socket} = Index.handle_info(:reload_historical_packets, socket)

      refute Map.has_key?(socket.assigns.historical_marker_times, "hist_old_1")
      assert pushed_event?(socket, "clear_historical_packets")
    end
  end

  # Inserts a row whose stored lat/lon are out of range while its PostGIS
  # location sits inside @map_bounds, so the query returns it.
  defp insert_out_of_range_packet(sender, lat, lon, received_at) do
    {base, ssid} = Aprsme.Callsign.extract_parts(sender)

    {:ok, packet} =
      Repo.insert(%Packet{
        sender: sender,
        base_callsign: base,
        ssid: ssid,
        destination: "APRS",
        received_at: DateTime.truncate(received_at, :second),
        lat: Decimal.new(to_string(lat)),
        lon: Decimal.new(to_string(lon)),
        location: %Geo.Point{coordinates: {-96.5, 33.5}, srid: 4326},
        has_position: true,
        raw_packet: "#{sender}>APRS:=2000.00N/05000.00W>Bad coords",
        data_type: "position",
        path: "",
        symbol_table_id: "/",
        symbol_code: ">"
      })

    packet
  end

  defp insert_out_of_range_packets(count) do
    now = DateTime.utc_now()
    for i <- 1..count, do: insert_out_of_range_packet("BAD#{i}", 200, 500, DateTime.shift(now, second: -i))
  end

  defp pushed_names(socket), do: socket |> pushed_events() |> Enum.map(&hd/1)

  defp stored_senders(socket) do
    socket.assigns.historical_packets |> Map.values() |> Enum.map(& &1.sender) |> Enum.sort()
  end

  describe "start_progressive_historical_loading/1 batch counts at zoom boundaries" do
    for {zoom, batches} <- [{9, 4}, {10, 3}, {11, 3}] do
      test "zoom #{zoom} plans #{batches} batches" do
        socket = build_socket(%{map_bounds: @map_bounds, map_zoom: unquote(zoom), loading_generation: 0})

        result = HistoricalLoader.start_progressive_historical_loading(socket)

        assert result.assigns.total_batches == unquote(batches)
      end
    end
  end

  describe "packet budget boundaries" do
    test "a viewport exactly as large as the whole globe keeps the zoom ceiling" do
      PacketsFixtures.batch_packet_fixtures(501, %{lat: 33.0, lon: -96.0})

      socket =
        build_socket(%{
          map_bounds: %{north: 90.0, south: -90.0, east: 180.0, west: -180.0},
          map_zoom: 15,
          historical_loading: true,
          loading_generation: 1
        })

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      assert pushed_batch_size(result) == 500
    end

    test "an offset that lands exactly on the zoom limit ends loading without a query" do
      # Zoom 10: limit 1500, batch size 500, so offset 3 is exactly 1500.
      socket = load_socket(%{map_zoom: 10, total_batches: 7})

      result = HistoricalLoader.load_historical_batch(socket, 3, nil)

      refute result.assigns.historical_loading
      assert result.assigns.loading_batch == 7
    end

    test "an under-full batch ends loading even when more batches were planned" do
      seed_packet(%{sender: "LONE-1"})
      socket = load_socket(%{map_zoom: 5, total_batches: 5})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      refute result.assigns.historical_loading
      assert result.assigns.pending_batch_tasks == []
    end

    test "a zoom 8 batch is stored for the heat map instead of pushed as markers" do
      seed_packet(%{sender: "EIGHT-1"})
      socket = load_socket(%{map_zoom: 8, total_batches: 3})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      assert stored_senders(result) == ["EIGHT-1"]
      refute "add_historical_packets_batch" in pushed_names(result)
    end
  end

  describe "first batch of a new load" do
    test "ignores claims left over from the previous load" do
      seed_packet(%{sender: "STALE-1"})
      socket = load_socket(%{map_zoom: 10, historical_current_callsigns: %{"STALE-1" => {33.5, -96.5}}})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      assert Enum.any?(packets_for_batch(result, 0), &current_marker?(&1, "STALE-1"))
    end
  end

  describe "tracked callsign queries" do
    test "load only the tracked station's packets" do
      seed_packet(%{sender: "TRK-A"})
      seed_packet(%{sender: "OTHER-B"})
      socket = load_socket(%{map_zoom: 5, tracked_callsign: "TRK-A"})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      assert stored_senders(result) == ["TRK-A"]
    end

    test "untracked queries load every station" do
      seed_packet(%{sender: "TRK-A"})
      seed_packet(%{sender: "OTHER-B"})
      socket = load_socket(%{map_zoom: 5, tracked_callsign: ""})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      assert stored_senders(result) == ["OTHER-B", "TRK-A"]
    end

    test "a latest packet older than the history window is added on the first batch" do
      seed_packet(%{sender: "OLD-1", received_at: DateTime.shift(DateTime.utc_now(), hour: -3)})
      socket = load_socket(%{map_zoom: 5, tracked_callsign: "OLD-1"})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      assert stored_senders(result) == ["OLD-1"]
    end

    test "a killed latest packet is not added" do
      seed_packet(%{sender: "KILL-1", is_killed: true, received_at: DateTime.shift(DateTime.utc_now(), hour: -3)})
      socket = load_socket(%{map_zoom: 5, tracked_callsign: "KILL-1"})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      assert result.assigns.historical_packets == %{}
    end

    test "a callsign with no packets at all loads nothing and reports no error" do
      socket = load_socket(%{map_zoom: 5, tracked_callsign: "NOBODY-1", total_batches: 5})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      assert result.assigns.historical_packets == %{}
      assert result.assigns.loading_batch == 1
      refute_received {:show_error, _message}
    end

    test "a latest packet already in the batch is not counted twice" do
      # Zoom 5 batches hold 75 rows. 74 rows plus a duplicated latest packet
      # would look like a full batch and keep loading.
      PacketsFixtures.batch_packet_fixtures(74, %{sender: "DUP-1", lat: 33.5, lon: -96.5})
      socket = load_socket(%{map_zoom: 5, tracked_callsign: "DUP-1", total_batches: 5})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      refute result.assigns.historical_loading
      assert result.assigns.pending_batch_tasks == []
    end
  end

  describe "batches whose every packet has invalid coordinates" do
    test "a full batch before the last planned batch schedules the next one" do
      insert_out_of_range_packets(25)
      socket = load_socket(%{map_zoom: 5, total_batches: 5})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 1, nil)

      assert result.assigns.historical_loading
      assert result.assigns.loading_batch == 2
      assert length(result.assigns.pending_batch_tasks) == 1
      assert result.assigns.historical_packets == %{}
      refute "show_heat_map" in pushed_names(result)
    end

    test "a full batch on the last planned batch ends loading and pushes the heat map" do
      insert_out_of_range_packets(25)
      socket = load_socket(%{map_zoom: 5, total_batches: 2})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 1, nil)

      refute result.assigns.historical_loading
      assert result.assigns.loading_batch == 2
      assert result.assigns.pending_batch_tasks == []
      assert "show_heat_map" in pushed_names(result)
    end

    test "an under-full batch ends loading even when more batches were planned" do
      insert_out_of_range_packets(3)
      socket = load_socket(%{map_zoom: 5, total_batches: 5})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      refute result.assigns.historical_loading
      assert result.assigns.loading_batch == 1
      assert result.assigns.historical_packets == %{}
      assert "show_heat_map" in pushed_names(result)
    end

    test "a missing batch plan defaults to four batches" do
      insert_out_of_range_packets(3)
      socket = load_socket(%{map_zoom: 5, total_batches: nil})

      result = HistoricalLoader.load_historical_batch(socket, 0, nil)

      refute result.assigns.historical_loading
    end
  end

  describe "coordinate range filter" do
    for {label, lat, lon} <- [
          {"latitude above 90", 95, -96.5},
          {"latitude below -90", -95, -96.5},
          {"longitude above 180", 33.5, 190},
          {"longitude below -180", 33.5, -190}
        ] do
      test "a newest packet with #{label} does not hide the older valid one" do
        now = DateTime.utc_now()
        insert_out_of_range_packet("RANGE-1", unquote(lat), unquote(lon), DateTime.shift(now, second: -10))
        seed_packet(%{sender: "RANGE-1", received_at: DateTime.shift(now, minute: -1)})
        socket = load_socket(%{map_zoom: 10})

        result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

        assert [marker] = Enum.filter(packets_for_batch(result, 0), &current_marker?(&1, "RANGE-1"))
        assert marker["lat"] == 33.5
      end
    end
  end

  describe "trail line re-send in the 9-10 band" do
    test "an untracked final batch pushes no trail line event" do
      seed_packet(%{sender: "BAND-1"})
      socket = load_socket(%{map_zoom: 10, total_batches: 4})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      refute "clear_trail_line" in pushed_names(result)
      refute "show_trail_line" in pushed_names(result)
    end

    test "a tracked batch that is not final pushes no trail line event" do
      # An oversized viewport floors the budget to 100 rows, so 100 rows fill
      # the first batch and more are expected.
      PacketsFixtures.batch_packet_fixtures(100, %{sender: "SAT-1", lat: 33.0, lon: -96.0})

      socket =
        build_socket(%{
          map_bounds: %{north: 90.0, south: -90.0, east: 1.0e9, west: -1.0e9},
          map_zoom: 10,
          tracked_callsign: "SAT-1",
          total_batches: 4,
          historical_loading: true,
          loading_generation: 1
        })

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      assert result.assigns.historical_loading
      refute "clear_trail_line" in pushed_names(result)
      refute "show_trail_line" in pushed_names(result)
    end
  end

  describe "trail line on loading-finished exits" do
    test "a tracked band zoom empty batch re-sends the trail line" do
      socket = load_socket(%{map_zoom: 10, tracked_callsign: "NOBODY-1"})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      assert "clear_trail_line" in pushed_names(result)
    end

    test "an untracked band zoom empty batch sends no trail line" do
      socket = load_socket(%{map_zoom: 10, tracked_callsign: ""})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      refute "clear_trail_line" in pushed_names(result)
    end

    test "a tracked client trail zoom empty batch sends no trail line" do
      socket = load_socket(%{map_zoom: 12, tracked_callsign: "NOBODY-1"})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 0, nil)

      refute "clear_trail_line" in pushed_names(result)
    end

    test "a tracked packet-cap exit at band zoom re-sends the trail line" do
      socket = load_socket(%{map_zoom: 10, tracked_callsign: "NOBODY-1", total_batches: 4})

      result = HistoricalLoader.load_historical_batch(with_push_capture(socket), 3, nil)

      assert "clear_trail_line" in pushed_names(result)
    end
  end

  describe "RF path station loading" do
    test "does not run for later batches of a tracked callsign" do
      seed_packet(%{sender: "RFLATE-1", path: "K5ABC-1,WIDE1-1"})
      socket = load_socket(%{map_zoom: 10, tracked_callsign: "RFLATE-1"})

      _ = HistoricalLoader.load_historical_batch(socket, 1, nil)

      refute_receive {:load_rf_path_station_packets, _stations}, 100
    end

    test "does not run without a tracked callsign" do
      seed_packet(%{sender: "RFNONE-1", path: "K5ABC-1,WIDE1-1"})
      socket = load_socket(%{map_zoom: 10, tracked_callsign: ""})

      _ = HistoricalLoader.load_historical_batch(socket, 0, nil)

      refute_receive {:load_rf_path_station_packets, _stations}, 100
    end
  end
end
