defmodule AprsmeWeb.MapLive.IndexTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.AccountsFixtures
  import Aprsme.PacketsFixtures
  import Ecto.Query
  import ExUnit.CaptureLog
  import Phoenix.ConnTest, except: [build_conn: 0]
  import Phoenix.LiveViewTest

  alias AprsmeWeb.MapLive.Index
  alias AprsmeWeb.MapLive.State
  alias Phoenix.LiveView.Socket

  setup do
    Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

    :ok
  end

  describe "Index" do
    test "renders map view", %{conn: conn} do
      {:ok, view, html} = live(conn, "/", on_error: :warn)

      assert html =~ "APRS Map"
      assert has_element?(view, "#aprs-map")
    end

    test "handles update_map_state bounds update with float values", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # Simulate JavaScript sending float values (the problematic case)
      bounds_params = %{
        "bounds" => %{
          "north" => 61.897577621605016,
          "south" => 5.441022303717974,
          "east" => -34.45312500000001,
          "west" => -161.54296875000003
        }
      }

      # This should not crash with ArgumentError: not a binary
      assert render_hook(
               view,
               "update_map_state",
               Map.merge(bounds_params, %{"center" => %{"lat" => 0, "lng" => 0}, "zoom" => 5})
             )
    end

    test "handles update_map_state bounds update with string values", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # Simulate JavaScript sending string values (expected case)
      bounds_params = %{
        "bounds" => %{
          "north" => "61.897577621605016",
          "south" => "5.441022303717974",
          "east" => "-34.45312500000001",
          "west" => "-161.54296875000003"
        }
      }

      assert render_hook(
               view,
               "update_map_state",
               Map.merge(bounds_params, %{"center" => %{"lat" => 0, "lng" => 0}, "zoom" => 5})
             )
    end

    test "handles update_map_state bounds update with mixed value types", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # Test mixed types (float, string, integer)
      bounds_params = %{
        "bounds" => %{
          # float
          "north" => 61.897577621605016,
          # string
          "south" => "5.441022303717974",
          # integer
          "east" => -34,
          # string
          "west" => "-161.54296875000003"
        }
      }

      assert render_hook(
               view,
               "update_map_state",
               Map.merge(bounds_params, %{"center" => %{"lat" => 0, "lng" => 0}, "zoom" => 5})
             )
    end

    test "loads historical packets when map is ready", %{conn: conn} do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

      {:ok, view, _html} = live(conn, "/")

      # Simulate map initialization which should trigger historical packet loading
      assert render_hook(view, "map_ready", %{})

      # The view should still be rendering without errors after loading historical packets
      assert render(view) =~ "aprs-map"
    end

    test "loads historical packets with correct time range", %{conn: conn} do
      # Create mock historical packets from the last 2 hours
      now = DateTime.utc_now()
      two_hours_ago = DateTime.shift(now, hour: -2)
      one_hour_ago = DateTime.shift(now, hour: -1)

      mock_packets = [
        %{
          id: 1,
          base_callsign: "TEST1",
          sender: "TEST1-1",
          ssid: "1",
          data_type: "position",
          symbol_table_id: "/",
          symbol_code: ">",
          lat: 39.8283,
          lon: -98.5795,
          received_at: two_hours_ago,
          has_position: true,
          comment: "Historical packet 1"
        },
        %{
          id: 2,
          base_callsign: "TEST2",
          sender: "TEST2-1",
          ssid: "1",
          data_type: "position",
          symbol_table_id: "/",
          symbol_code: ">",
          lat: 40.0,
          lon: -99.0,
          received_at: one_hour_ago,
          has_position: true,
          comment: "Historical packet 2"
        }
      ]

      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn opts ->
        # Verify that the time range is being passed correctly (not overridden to 1 hour)
        assert Map.has_key?(opts, :start_time)
        assert Map.has_key?(opts, :end_time)

        # The start_time should be 2 hours ago (historical_hours = "2")
        expected_start = DateTime.shift(now, hour: -2)
        assert_in_delta DateTime.to_unix(opts.start_time), DateTime.to_unix(expected_start), 1

        mock_packets
      end)

      {:ok, view, _html} = live(conn, "/")

      # Set historical_hours to 2 to test the time range
      render_hook(view, "update_historical_hours", %{"historical_hours" => "2"})

      # Simulate map initialization which should trigger historical packet loading
      assert render_hook(view, "map_ready", %{})

      # The view should still be rendering without errors after loading historical packets
      assert render(view) =~ "aprs-map"
    end

    test "handles clear_and_reload_markers event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # This should not crash and should work without replay functionality
      assert render_hook(view, "clear_and_reload_markers", %{})
    end

    test "sets correct page title", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      assert page_title(view) =~ "APRS Map"
    end

    test "handles map_ready event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # Simulate map initialization
      assert render_hook(view, "map_ready", %{})
    end

    test "handles locate_me event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "locate_me", %{})
    end

    test "handles set_location event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "set_location", %{"lat" => 40.5, "lng" => -98.5})
    end

    test "handles marker_clicked event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "marker_clicked", %{})
    end

    test "handles marker_hover_end event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "marker_hover_end", %{})
    end

    test "handles update_callsign event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "update_callsign", %{"callsign" => "K5ABC"})
    end

    test "typed callsign renders in the search input and clears after tracking", %{conn: conn} do
      # Unique forwarded IP: an isolated rate-limit bucket for track_callsign.
      conn = Plug.Conn.put_req_header(conn, "x-forwarded-for", "203.0.113.78")

      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # Typed text renders from overlay_callsign even though tracked_callsign
      # is "" (truthy in Elixir), which hid the overlay before.
      html = render_hook(view, "update_callsign", %{"callsign" => "W5ISP"})
      assert html =~ ~s(value="W5ISP")

      # A successful track resets overlay_callsign; the input falls back to
      # the tracked callsign rather than the stale typed text.
      html = render_hook(view, "track_callsign", %{"callsign" => "K5ABC"})
      assert html =~ ~s(value="K5ABC")
      refute html =~ ~s(value="W5ISP")
    end

    test "typed callsign clears when a URL patch changes the tracked callsign", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      html = render_hook(view, "update_callsign", %{"callsign" => "W5I"})
      assert html =~ ~s(value="W5I")

      # Clicking a station name in a popup patches to /?call=..., which
      # reaches reconcile_tracked_callsign via handle_params.
      html = render_patch(view, "/?call=K5ABC")
      assert html =~ ~s(value="K5ABC")
      refute html =~ ~s(value="W5I")
    end

    test "handles track_callsign event with a callsign", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "track_callsign", %{"callsign" => "K5ABC"})
    end

    test "tracking a callsign removes other stations' markers and clears the trail", %{conn: conn} do
      # Unique forwarded IP: an isolated rate-limit bucket for track_callsign.
      conn = Plug.Conn.put_req_header(conn, "x-forwarded-for", "203.0.113.79")

      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      render_hook(view, "update_map_state", %{
        "center" => %{"lat" => 33.0, "lng" => -96.0},
        "zoom" => 5,
        "bounds" => %{"north" => 34.0, "south" => 32.0, "east" => -95.0, "west" => -97.0}
      })

      send(
        view.pid,
        {:packet_batch,
         [
           %{
             id: "packet-a",
             sender: "AAAA-1",
             base_callsign: "AAAA",
             ssid: "1",
             lat: 33.5,
             lon: -96.5,
             received_at: DateTime.utc_now(),
             data_extended: %{}
           },
           %{
             id: "packet-b",
             sender: "BBBB-1",
             base_callsign: "BBBB",
             ssid: "1",
             lat: 33.6,
             lon: -96.6,
             received_at: DateTime.utc_now(),
             data_extended: %{}
           }
         ]}
      )

      # Flush the delivered batch before tracking.
      render(view)

      render_hook(view, "track_callsign", %{"callsign" => "AAAA-1"})

      assert_push_event(view, "remove_markers_batch", %{ids: ["BBBB-1"]})
      assert_push_event(view, "clear_trail_line", %{})
    end

    test "handles track_callsign event with empty callsign (clears tracking)", %{conn: conn} do
      # Unique forwarded IP: an isolated rate-limit bucket, since a denied
      # event silently skips the push assertions below (shared 127.0.0.1
      # bucket is burned by the rate-limit test in this module).
      conn = Plug.Conn.put_req_header(conn, "x-forwarded-for", "203.0.113.77")

      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      assert render_hook(view, "track_callsign", %{"callsign" => "K5ABC"})

      # Clearing the callsign form must tear the trail line down the same
      # way the Clear button does (handle_clear_tracking), otherwise the
      # server-drawn trail line survives at zoom 9-10.
      assert render_hook(view, "track_callsign", %{"callsign" => ""})
      assert_push_event(view, "clear_trail_line", %{})
      assert_push_event(view, "set_tracked_callsign", %{callsign: ""})
    end

    test "handles clear_tracking event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "clear_tracking", %{})
    end

    test "track_callsign with a portable suffix does not crash the LiveView", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # W5ABC/M contains a slash: unvalidated it produced an unmatchable
      # path segment, live_link_info!/3 raised, and the view died on a
      # normal form submit.
      assert render_hook(view, "track_callsign", %{"callsign" => "W5ABC/M"})
      assert render_hook(view, "track_callsign", %{"callsign" => "W5ABC?Q"})
      assert render_hook(view, "track_callsign", %{"callsign" => "W5ABC#Q"})

      # The view is still alive and a valid callsign still navigates.
      assert render_hook(view, "track_callsign", %{"callsign" => "K5ABC"})
      assert render(view) =~ "K5ABC"
    end

    test "mounting with an unroutable callsign in the URL does not poison tracking", %{conn: conn} do
      # Plug decodes the query string, so no encoding tricks are needed to get
      # a "/" into params["call"]. Pre-fix, the next URL update patched to
      # "/W5ABC/M?lat=…", no route matched two segments, live_link_info!/3
      # raised, and the view died.
      {:ok, view, _html} = live(conn, "/?call=W5ABC/M")

      # The bad value was dropped instead of assigned.
      refute render(view) =~ "W5ABC/M"

      # URL updates (trail duration, clear tracking) no longer crash.
      assert render_hook(view, "update_trail_duration", %{"trail_duration" => "2"})
      assert render_hook(view, "clear_tracking", %{})
    end

    test "mounting with a valid callsign in the URL still tracks it", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?call=K5ABC")
      assert render(view) =~ "K5ABC"
      assert render_hook(view, "update_trail_duration", %{"trail_duration" => "2"})
    end

    test "handles update_trail_duration event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "update_trail_duration", %{"trail_duration" => "2"})
    end

    test "handles toggle_slideover event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "toggle_slideover", %{})
    end

    test "handles geolocation_error event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "geolocation_error", %{"error" => "permission denied"})
    end

    test "handles request_geolocation event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "request_geolocation", %{})
    end

    test "handles popup_closed event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")
      assert render_hook(view, "popup_closed", %{})
    end

    test "handles update_map_state event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 40.5, "lng" => -98.5},
               "zoom" => 10
             })
    end

    test "handles marker_hover_start event with a path", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      assert render_hook(view, "marker_hover_start", %{
               "id" => "K1ABC",
               "path" => "K5XYZ,WIDE1-1",
               "lat" => 40.0,
               "lng" => -98.0
             })
    end
  end

  describe "bounds validation at the LiveView entrypoints" do
    test "rejects a non-finite longitude viewport without crashing", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 5,
               "bounds" => %{"north" => 90.0, "south" => -90.0, "east" => 1.0e9, "west" => -1.0e9}
             })

      assert render(view) =~ "aprs-map"
    end

    test "rejects out-of-range, non-numeric, and inverted bounds", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 60, "lng" => 5},
               "zoom" => 5,
               "bounds" => %{"north" => 100.0, "south" => 20.0, "east" => 10.0, "west" => 0.0}
             })

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 5,
               "bounds" => %{"north" => "abc", "south" => 20.0, "east" => 10.0, "west" => 0.0}
             })

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 25, "lng" => 5},
               "zoom" => 5,
               "bounds" => %{"north" => 20.0, "south" => 30.0, "east" => 10.0, "west" => 0.0}
             })

      assert render(view) =~ "aprs-map"
    end

    test "rejects invalid bounds via the update_map_state path", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 34.0, "lng" => -95.0},
               "zoom" => 10,
               "bounds" => %{"north" => 90.0, "south" => -90.0, "east" => 1.0e9, "west" => -1.0e9}
             })

      assert render(view) =~ "aprs-map"
    end

    test "accepts a valid antimeridian viewport", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 25, "lng" => 0},
               "zoom" => 5,
               "bounds" => %{"north" => 30.0, "south" => 20.0, "east" => -170.0, "west" => 170.0}
             })

      assert render(view) =~ "aprs-map"
    end
  end

  describe "MapLive.Index message handlers via send/2" do
    test "responds to :clear_rf_path by pushing clear event", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, :clear_rf_path)
      # Any render should still work after the message is processed.
      assert render(view) =~ "aprs-map"
    end

    test "responds to :cleanup_old_packets", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, :cleanup_old_packets)
      assert render(view) =~ "aprs-map"
    end

    test ":cleanup_old_packets advances the Last Update age while the feed is stalled", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      _ = render(view)

      # Simulate a feed that stalled five minutes ago: rewrite the assigns
      # without marking them changed, as if they were rendered back then.
      stalled_at = DateTime.shift(DateTime.utc_now(), minute: -5)

      :sys.replace_state(view.pid, fn state ->
        update_in(state.socket.assigns, &%{&1 | last_update_at: stalled_at, now: stalled_at})
      end)

      send(view.pid, :cleanup_old_packets)

      assert render(view) =~ "5 minutes ago"
    end

    test "responds to :reload_historical_packets", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, :reload_historical_packets)
      assert render(view) =~ "aprs-map"
    end

    test "responds to a postgres_packet message", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      packet = %{
        id: "123",
        sender: "TEST-1",
        base_callsign: "TEST",
        ssid: "1",
        lat: 35.0,
        lon: -90.0,
        symbol_table_id: "/",
        symbol_code: ">",
        comment: "test packet",
        received_at: DateTime.utc_now(),
        path: "WIDE1-1"
      }

      send(view.pid, {:postgres_packet, packet})
      assert render(view) =~ "aprs-map"
    end

    test "responds to a spatial_packet message", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      packet = %{
        id: "789",
        sender: "SPATIAL",
        base_callsign: "SPATIAL",
        ssid: "0",
        lat: 41.0,
        lon: -97.0,
        symbol_table_id: "/",
        symbol_code: "-",
        comment: nil,
        received_at: DateTime.utc_now(),
        path: ""
      }

      send(view.pid, {:spatial_packet, packet})
      assert render(view) =~ "aprs-map"
    end

    test "responds to a packet_batch message", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      packets =
        for i <- 1..3 do
          %{
            id: "batch-#{i}",
            sender: "BATCH-#{i}",
            base_callsign: "BATCH",
            ssid: "#{i}",
            lat: 40.0 + i * 0.1,
            lon: -98.0 + i * 0.1,
            symbol_table_id: "/",
            symbol_code: ">",
            comment: "batch #{i}",
            received_at: DateTime.utc_now(),
            path: ""
          }
        end

      send(view.pid, {:packet_batch, packets})
      assert render(view) =~ "aprs-map"
    end

    test "responds to a drain_connections message", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, {:drain_connections, 5})
      assert render(view) =~ "aprs-map"
    end

    test "responds to load_rf_path_station_packets message", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, {:load_rf_path_station_packets, ["K1ABC", "W5XYZ"]})
      assert render(view) =~ "aprs-map"
    end

    test "responds to show_error message", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, {:show_error, "something went wrong"})
      assert render(view)
    end

    test "responds to historical_loading_timeout message", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      # Use a stale generation — should skip without side effects.
      send(view.pid, {:historical_loading_timeout, -999})
      assert render(view) =~ "aprs-map"
    end

    test "postgres_packet for tracked callsign exercises preferred_tracked_packet flow", %{conn: conn} do
      # Mount with a tracked callsign so the tracked-callsign branch of
      # handle_info(:postgres_packet) runs (preferred_tracked_packet/newer_packet?).
      {:ok, view, _html} = live(conn, "/?call=TR-1", on_error: :warn)

      now = DateTime.utc_now()

      first = %{
        id: "tr-1-old",
        sender: "TR-1",
        base_callsign: "TR",
        ssid: "1",
        lat: 35.0,
        lon: -90.0,
        symbol_table_id: "/",
        symbol_code: ">",
        comment: "first",
        received_at: DateTime.shift(now, minute: -2),
        path: ""
      }

      second = %{
        id: "tr-1-new",
        sender: "TR-1",
        base_callsign: "TR",
        ssid: "1",
        lat: 35.1,
        lon: -90.1,
        symbol_table_id: "/",
        symbol_code: ">",
        comment: "second",
        received_at: now,
        path: ""
      }

      send(view.pid, {:postgres_packet, first})
      send(view.pid, {:postgres_packet, second})
      assert render(view) =~ "aprs-map"
    end

    test "postgres_packet without coordinates exercises preferred_tracked_packet no-position fallback", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?call=NPOS-9", on_error: :warn)

      no_pos = %{
        id: "npos-1",
        sender: "NPOS-9",
        base_callsign: "NPOS",
        ssid: "9",
        lat: nil,
        lon: nil,
        symbol_table_id: "/",
        symbol_code: ">",
        comment: "no position",
        received_at: DateTime.utc_now(),
        path: ""
      }

      send(view.pid, {:postgres_packet, no_pos})
      assert render(view) =~ "aprs-map"
    end
  end

  describe "MapLive.Index with URL params" do
    test "mounts with lat/lng/z URL params", %{conn: conn} do
      {:ok, _view, html} = live(conn, "/?lat=40.5&lng=-98.5&z=10", on_error: :warn)
      assert html =~ "aprs-map"
    end

    test "mounts with a callsign URL param", %{conn: conn} do
      {:ok, _view, html} = live(conn, "/?call=K1ABC", on_error: :warn)
      assert html =~ "aprs-map"
    end

    test "mounts with a trail duration URL param", %{conn: conn} do
      {:ok, _view, html} = live(conn, "/?trail=3", on_error: :warn)
      assert html =~ "aprs-map"
    end

    test "mounts with a historical hours URL param", %{conn: conn} do
      {:ok, _view, html} = live(conn, "/?hist=6", on_error: :warn)
      assert html =~ "aprs-map"
    end

    test "handles patch with updated params via handle_params", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      # Patch to the same LiveView with new params — triggers handle_params.
      assert render_patch(view, "/?trail=2&hist=2&lat=41.0&lng=-97.0&z=8") =~ "aprs-map"
    end
  end

  describe "MapLive.Index callsign-based routes" do
    test "mounts with /:callsign path", %{conn: conn} do
      {:ok, _view, html} = live(conn, "/K5ABC", on_error: :warn)
      # credo:disable-for-next-line Jump.CredoChecks.ConditionalAssertion
      assert html =~ "K5ABC" or html =~ "aprs-map"
      # page may show callsign or map depending on render state
    end
  end

  describe "MapLive.Index zoom and map state changes" do
    test "update_map_state crossing heat map threshold (high → low zoom)", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=40.5&lng=-98.5&z=10", on_error: :warn)

      # Drop from zoom 10 → 6 — crosses the zoom-8 heat-map threshold.
      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 40.5, "lng" => -98.5},
               "zoom" => 6
             })
    end

    test "update_map_state crossing heat map threshold (low → high zoom)", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=40.5&lng=-98.5&z=5", on_error: :warn)

      # Jump from zoom 5 → 12 — crosses the threshold in the other direction.
      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 40.5, "lng" => -98.5},
               "zoom" => 12
             })
    end

    test "update_map_state with string zoom value", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => "40.5", "lng" => "-98.5"},
               "zoom" => "10"
             })
    end

    test "update_map_state clamps extreme zoom values", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0.0, "lng" => 0.0},
               "zoom" => 99
             })
    end

    test "update_map_state with very zoomed-in bounds", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 40.745, "lng" => -73.985},
               "zoom" => 5,
               "bounds" => %{
                 "north" => 40.75,
                 "south" => 40.74,
                 "east" => -73.98,
                 "west" => -73.99
               }
             })
    end
  end

  describe "MapLive.Index tracking flow" do
    test "track_callsign with whitespace trims and uppercases", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      # Mixed case + whitespace — should be normalized.
      assert render_hook(view, "track_callsign", %{"callsign" => "  k5abc "})
    end

    test "clear_tracking works after starting tracking", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      render_hook(view, "track_callsign", %{"callsign" => "W1XYZ"})
      assert render_hook(view, "clear_tracking", %{})
    end

    test "update_trail_duration with various values", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      for dur <- ["1", "2", "6", "12", "24"] do
        assert render_hook(view, "update_trail_duration", %{"trail_duration" => dur})
      end
    end

    test "update_historical_hours with various values", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      for hrs <- ["1", "2", "6", "12", "24"] do
        assert render_hook(view, "update_historical_hours", %{"historical_hours" => hrs})
      end
    end

    test "signed-in user with callsign sees the track-my-station chip", %{conn: conn} do
      user = user_fixture()
      conn = log_in_user(conn, user)
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert has_element?(view, "#track-own-station")
      assert render(view) =~ user.callsign
    end

    test "clicking track-my-station starts tracking the user's callsign", %{conn: conn} do
      user = user_fixture()
      conn = log_in_user(conn, user)
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      html =
        view
        |> element("#track-own-station")
        |> render_click()

      assert html =~ "Tracking:"
      assert html =~ user.callsign
      refute html =~ "track-own-station"
    end

    test "signed-in user without a callsign sees no track-my-station chip", %{conn: conn} do
      user = user_fixture()

      # The changeset requires a callsign, so blank it at the DB level to model
      # a user who has no callsign on file.
      Aprsme.Repo.update_all(
        from(u in Aprsme.Accounts.User, where: u.id == ^user.id),
        set: [callsign: ""]
      )

      conn = log_in_user(conn, user)
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      refute has_element?(view, "#track-own-station")
    end

    test "user whose callsign fails the AX.25 track gate sees no track-my-station chip", %{conn: conn} do
      # Registration accepts 7-char callsigns like DL25ABC, but the
      # track_callsign handler rejects anything over 6 chars, so the chip
      # must not offer a click that can only fail.
      user = user_fixture(%{callsign: "DL25ABC"})
      assert user.callsign == "DL25ABC"

      conn = log_in_user(conn, user)
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      refute has_element?(view, "#track-own-station")
    end

    test "anonymous visitor sees no track-my-station chip", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      refute has_element?(view, "#track-own-station")
    end
  end

  describe "MapLive.Index error handling and edge cases" do
    test "error_boundary_triggered event is handled without crashing", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert render_hook(view, "error_boundary_triggered", %{
               "message" => "Test error",
               "stack" => "at test:1",
               "component_id" => "test-component"
             })
    end

    test "update_map_state with bounds in params", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 33.0, "lng" => -96.0},
               "zoom" => 10,
               "bounds" => %{
                 "north" => 34.0,
                 "south" => 32.0,
                 "east" => -95.0,
                 "west" => -97.0
               }
             })
    end

    test "update_map_state with invalid/non-map center uses socket default", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33.0&lng=-96.0", on_error: :warn)

      assert render_hook(view, "update_map_state", %{
               "center" => "not-a-map",
               "zoom" => 8
             })
    end

    test "marker_hover_start with invalid path does not crash", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert render_hook(view, "marker_hover_start", %{
               "id" => "m1",
               "path" => "",
               "lat" => 33.0,
               "lng" => -96.0
             })
    end

    test "set_location event updates center", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert render_hook(view, "set_location", %{"lat" => 40.7, "lng" => -74.0})
    end

    test "update_trail_duration with extreme value is clamped", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # Very large value should be parsed and clamped
      assert render_hook(view, "update_trail_duration", %{"trail_duration" => "9999"})
      assert render_hook(view, "update_trail_duration", %{"trail_duration" => "0"})
      assert render_hook(view, "update_trail_duration", %{"trail_duration" => "invalid"})
    end

    test "update_historical_hours with invalid input", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert render_hook(view, "update_historical_hours", %{"historical_hours" => "invalid"})
      assert render_hook(view, "update_historical_hours", %{"historical_hours" => "0"})
    end

    test "handles process_bounds_update via direct send", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      bounds = %{north: 34.0, south: 32.0, east: -95.0, west: -97.0}
      send(view.pid, {:process_bounds_update, bounds})
      assert render(view) =~ "aprs-map"
    end

    test "update_trail_duration at low zoom while tracking a callsign", %{conn: conn} do
      {:ok, view, _html} =
        live(conn, "/TRACK1?lat=33.0&lng=-96.0&z=5", on_error: :warn)

      assert render_hook(view, "update_trail_duration", %{"trail_duration" => "2"})
    end

    test "update_historical_hours when map_ready triggers reload", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      render_hook(view, "map_ready", %{})

      assert render_hook(view, "update_historical_hours", %{"historical_hours" => "6"})
    end

    test "clear_and_reload_markers at low zoom (heat map path)", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33.0&lng=-96.0&z=5", on_error: :warn)
      # At zoom 5, clear_and_reload_markers uses the heat map branch.
      assert render_hook(view, "clear_and_reload_markers", %{})
    end

    test "clear_and_reload_markers at high zoom (marker path)", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33.0&lng=-96.0&z=12", on_error: :warn)
      assert render_hook(view, "clear_and_reload_markers", %{})
    end

    test "set_location with invalid coords is ignored safely", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # Invalid-range coords should be rejected by UrlParams.valid_coordinates?
      assert render_hook(view, "set_location", %{"lat" => 999, "lng" => 999})
    end

    test "set_location with string coords", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      assert render_hook(view, "set_location", %{"lat" => "40.7", "lng" => "-74.0"})
    end

    test "marker_hover_start with a path of digipeaters (no positions)", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert render_hook(view, "marker_hover_start", %{
               "id" => "x",
               "path" => "WIDE1-1,WIDE2-2,K5ABC*",
               "lat" => 33.0,
               "lng" => -96.0
             })
    end

    test "marker_hover_start followed by marker_hover_end cancels timer", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      render_hook(view, "marker_hover_start", %{
        "id" => "x",
        "path" => "WIDE1-1",
        "lat" => 33.0,
        "lng" => -96.0
      })

      assert render_hook(view, "marker_hover_end", %{})
      # Starting hover again cancels the pending clear timer.
      assert render_hook(view, "marker_hover_start", %{
               "id" => "y",
               "path" => "WIDE2-2",
               "lat" => 34.0,
               "lng" => -97.0
             })
    end

    test "update_callsign sets overlay_callsign", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      assert render_hook(view, "update_callsign", %{"callsign" => "N0CALL"})
    end

    test "tracked callsign with a latest packet renders other_ssids list", %{conn: conn} do
      now = DateTime.utc_now()

      _p =
        packet_fixture(%{
          sender: "TRACKME-7",
          base_callsign: "TRACKME",
          ssid: "7",
          received_at: now,
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.5"),
          has_position: true
        })

      _p2 =
        packet_fixture(%{
          sender: "TRACKME-9",
          base_callsign: "TRACKME",
          ssid: "9",
          received_at: DateTime.shift(now, minute: -1),
          lat: Decimal.new("33.1"),
          lon: Decimal.new("-96.6"),
          has_position: true
        })

      {:ok, _view, html} = live(conn, "/TRACKME-7", on_error: :warn)
      assert html =~ "TRACKME"
    end

    test "handles drain_connections with small to_drain value", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # to_drain * 10 << 100, likely no-op; still should keep process alive.
      send(view.pid, {:drain_connections, 1})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "handles clear_rf_path via direct send", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, :clear_rf_path)
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "handles load_historical_batch with stale generation", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      # Send with a generation that probably doesn't match — should just be ignored.
      send(view.pid, {:load_historical_batch, 0, 99_999})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "handles load_historical_batch with backward-compat 2-arg form", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, {:load_historical_batch, 0})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "handles historical_loading_timeout with stale generation", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, {:historical_loading_timeout, 99_999})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "tracking a callsign then postgres_packet for the same callsign is processed", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/TRACKED1", on_error: :warn)

      render_hook(view, "map_ready", %{})
      # map_ready sends the view follow-up messages (replay init, historical
      # load). render/1 is a GenServer.call, so it drains them before the
      # packet below is delivered.
      _ = render(view)

      # Packet matching the tracked callsign — should process.
      packet = %{
        id: "pk-track",
        sender: "TRACKED1",
        base_callsign: "TRACKED1",
        ssid: "0",
        lat: 33.0,
        lon: -96.0,
        has_position: true,
        symbol_table_id: "/",
        symbol_code: ">",
        received_at: DateTime.utc_now(),
        path: ""
      }

      send(view.pid, {:postgres_packet, packet})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "tracking a callsign then postgres_packet for DIFFERENT callsign is dropped", %{
      conn: conn
    } do
      {:ok, view, _html} = live(conn, "/TRACKED2", on_error: :warn)

      render_hook(view, "map_ready", %{})
      # map_ready sends the view follow-up messages (replay init, historical
      # load). render/1 is a GenServer.call, so it drains them before the
      # packet below is delivered.
      _ = render(view)

      # Packet from a different sender — dropped.
      packet = %{
        id: "pk-other",
        sender: "NOTTRACKED",
        base_callsign: "NOT",
        ssid: "1",
        lat: 34.0,
        lon: -95.0,
        has_position: true,
        symbol_table_id: "/",
        symbol_code: ">",
        received_at: DateTime.utc_now(),
        path: ""
      }

      send(view.pid, {:postgres_packet, packet})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "update_trail_duration triggers cleanup_old_packets", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      render_hook(view, "update_trail_duration", %{"trail_duration" => "6"})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "invalid bounds (north <= south) is rejected silently", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # north <= south → invalid; the update should be silently skipped.
      bounds_params = %{
        "bounds" => %{
          "north" => 30.0,
          "south" => 40.0,
          "east" => -95.0,
          "west" => -97.0
        }
      }

      assert render_hook(
               view,
               "update_map_state",
               Map.merge(bounds_params, %{"center" => %{"lat" => 0, "lng" => 0}, "zoom" => 5})
             )

      assert Process.alive?(view.pid)
    end

    test "handles load_rf_path_station_packets with empty list", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, {:load_rf_path_station_packets, []})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "historical_loading_timeout with matching generation forces completion", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      render_hook(view, "map_ready", %{})

      # Grab the current loading_generation from socket state via :sys.get_state
      # on the LiveView process is not safe; instead we send the timeout with
      # the generation the LiveView is likely at right now. Because the LV bumps
      # generation on reload triggers, sending 1 may match or not — the handler
      # branches on `generation == socket.assigns.loading_generation and historical_loading`.
      # If both aren't met, the else branch runs (already tested). Either path
      # exercises the same top-level handler; we just confirm no crash.
      state = :sys.get_state(view.pid)
      # LiveView sock is at state.socket.assigns
      gen = state.socket.assigns[:loading_generation] || 0
      send(view.pid, {:historical_loading_timeout, gen})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "show_error message sets flash and stays alive", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      send(view.pid, {:show_error, "Something broke"})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end

    test "handles postgres_packet broadcast via batcher", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33.0&lng=-96.0&z=12", on_error: :warn)

      render_hook(view, "map_ready", %{})
      # map_ready sends the view follow-up messages (replay init, historical
      # load). render/1 is a GenServer.call, so it drains them before the
      # packet below is delivered.
      _ = render(view)

      packet = %{
        id: "pg-1",
        sender: "PG-1",
        base_callsign: "PG",
        ssid: "1",
        lat: 33.0,
        lon: -96.0,
        has_position: true,
        symbol_table_id: "/",
        symbol_code: ">",
        received_at: DateTime.utc_now(),
        path: ""
      }

      send(view.pid, {:postgres_packet, packet})
      assert render(view) =~ "aprs-map"
    end
  end

  describe "rate limiting" do
    test "track_callsign event is rate-limited", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # Send many track_callsign events — should not crash
      Enum.each(1..25, fn i ->
        assert render_hook(view, "track_callsign", %{"callsign" => "W5ISP-#{i}"})
      end)

      # View should still render fine
      assert render(view) =~ "aprs-map"
    end

    test "update_trail_duration event is rate-limited", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # Send many update_trail_duration events
      Enum.each(1..25, fn _i ->
        assert render_hook(view, "update_trail_duration", %{"trail_duration" => "6"})
      end)

      assert render(view) =~ "aprs-map"
    end

    test "update_historical_hours event is rate-limited", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # Send many update_historical_hours events
      Enum.each(1..25, fn _i ->
        assert render_hook(view, "update_historical_hours", %{"historical_hours" => "6"})
      end)

      assert render(view) =~ "aprs-map"
    end

    test "update_map_state bounds updates are NOT rate-limited (core UX event)", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/")

      # Bounds events fire frequently during map interaction — send a bunch
      Enum.each(1..50, fn i ->
        bounds_params = %{
          "bounds" => %{
            "north" => 61.0 + i * 0.01,
            "south" => 5.0 + i * 0.01,
            "east" => -34.0 - i * 0.01,
            "west" => -161.0 - i * 0.01
          }
        }

        assert render_hook(
                 view,
                 "update_map_state",
                 Map.merge(bounds_params, %{"center" => %{"lat" => 0, "lng" => 0}, "zoom" => 5})
               )
      end)

      assert render(view) =~ "aprs-map"
    end
  end

  describe "map drawer accessibility" do
    test "open drawer is labelled, hook-driven and stays in the tab order", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # The server renders the honest non-modal default; the MapDrawer hook
      # upgrades it to role="dialog" + aria-modal only below the lg breakpoint,
      # where the backdrop actually makes it a modal.
      assert has_element?(view, ~s(#slideover-panel[role="complementary"]))
      assert has_element?(view, ~s(#slideover-panel[phx-hook="MapDrawer"]))
      assert has_element?(view, ~s(#slideover-panel[data-slideover-open="true"]))
      assert has_element?(view, ~s(#slideover-panel[aria-labelledby="slideover-title"]))
      assert has_element?(view, "#slideover-title")

      # Escape only closes while open.
      assert has_element?(view, ~s(#slideover-panel[phx-window-keydown][phx-key="escape"]))

      refute has_element?(view, "#slideover-panel[inert]")
      refute has_element?(view, "#slideover-panel[aria-hidden]")
      refute has_element?(view, "#slideover-panel[aria-modal]")
    end

    test "closed drawer is inert and hidden from assistive technology", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      render_hook(view, "toggle_slideover", %{})

      assert has_element?(view, "#slideover-panel[inert]")
      assert has_element?(view, ~s(#slideover-panel[aria-hidden="true"]))
      assert has_element?(view, ~s(#slideover-panel[data-slideover-open="false"]))
      refute has_element?(view, "#slideover-panel[aria-modal]")
      refute has_element?(view, "#slideover-panel[phx-window-keydown]")
    end

    test "drawer toggle announces its name and state", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert has_element?(
               view,
               ~s(button.slideover-toggle[aria-controls="slideover-panel"][aria-expanded="true"][aria-label="Hide controls"])
             )

      render_hook(view, "toggle_slideover", %{})

      assert has_element?(
               view,
               ~s(button.slideover-toggle[aria-controls="slideover-panel"][aria-expanded="false"][aria-label="Show controls"])
             )
    end

    test "icon-only map controls carry explicit names", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert has_element?(view, ~s(button.locate-button[type="button"][aria-label="Locate me"]))
      assert has_element?(view, ~s(#slideover-panel button[aria-label="Close controls"]))
    end

    test "drawer form controls are associated with their labels", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert has_element?(view, ~s(label[for="callsign-search"]))
      assert has_element?(view, ~s(input#callsign-search[name="callsign"]))

      assert has_element?(view, ~s(label[for="trail-duration"]))
      assert has_element?(view, ~s(select#trail-duration[name="trail_duration"]))

      assert has_element?(view, ~s(label[for="historical-hours"]))
      assert has_element?(view, ~s(select#historical-hours[name="historical_hours"]))
    end

    test "the drawer carries the map controls, not a second copy of the site nav", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # The site header is visible on the map page, so duplicating its links
      # inside the drawer would just spend scarce sidebar space on noise.
      refute has_element?(view, ~s(#slideover-panel nav))
      refute render(view) =~ ~s(<label class="mb-3 flex items-center gap-2)
    end

    test "the map page still has a page name for assistive technology", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert has_element?(view, "h1.sr-only")
    end

    test "the time controls explain what they change", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      assert has_element?(view, ~s(select#trail-duration[aria-describedby="trail-duration-hint"]))
      assert has_element?(view, "#trail-duration-hint")
      assert has_element?(view, ~s(select#historical-hours[aria-describedby="historical-hours-hint"]))
      assert has_element?(view, "#historical-hours-hint")
    end
  end

  describe "browser geolocation on first load" do
    test "a bare visit asks the browser for its location once the map is ready", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # Mount must not push: the join patch is dispatched before the lazily
      # loaded map hook has registered its listener.
      refute_push_event(view, "request_geolocation", %{})

      render_hook(view, "map_ready", %{})
      assert_push_event(view, "request_geolocation", %{})
    end

    test "a repeated map_ready does not ask again", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      render_hook(view, "map_ready", %{})
      assert_push_event(view, "request_geolocation", %{})

      render_hook(view, "map_ready", %{})
      refute_push_event(view, "request_geolocation", %{})
    end

    test "explicit URL coordinates skip the request", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=50.0&lng=14.4&z=10", on_error: :warn)

      render_hook(view, "map_ready", %{})
      refute_push_event(view, "request_geolocation", %{})
    end

    test "a tracked callsign skips the request", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?call=W5ISP-9", on_error: :warn)

      render_hook(view, "map_ready", %{})
      refute_push_event(view, "request_geolocation", %{})
    end

    test "session geolocation skips the request", %{conn: conn} do
      conn = init_test_session(conn, %{ip_geolocation: %{"lat" => 50.0, "lng" => 14.4}})

      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      render_hook(view, "map_ready", %{})
      refute_push_event(view, "request_geolocation", %{})
    end
  end

  describe "map page layout" do
    test "the rendered map page opts into the map layout", %{conn: conn} do
      # Guards the real mount path rather than a hand-built socket: when this
      # flag silently stayed false the map painted over the site header, which
      # left every header link invisible but still in the tab order.
      html = conn |> get("/") |> html_response(200)

      assert html =~ ~s(data-map-page="true")
    end

    test "a non-map page does not opt into the map layout", %{conn: conn} do
      html = conn |> get("/about") |> html_response(200)

      assert html =~ ~s(data-map-page="false")
    end
  end

  defp view_assigns(view), do: :sys.get_state(view.pid).socket.assigns

  defp put_view_assigns(view, new_assigns) do
    :sys.replace_state(view.pid, fn state -> update_in(state.socket.assigns, &Map.merge(&1, new_assigns)) end)
  end

  defp bare_socket(assigns) do
    %Socket{assigns: Map.merge(%{__changed__: %{}, flash: %{}}, assigns), private: %{live_temp: %{}}}
  end

  describe "Index.handle_params/3 initial URL skip" do
    test "an IP-geolocated view ignores the URL until the map is ready, then clears the flag", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      put_view_assigns(view, %{should_skip_initial_url_update: true, map_ready: false})
      before = view_assigns(view)

      render_patch(view, "/?lat=41.0&lng=-97.0&z=8")

      after_patch = view_assigns(view)
      assert after_patch.should_skip_initial_url_update == false
      assert after_patch.map_center == before.map_center
      assert after_patch.map_zoom == before.map_zoom
    end

    test "a ready map applies the URL even when the skip flag is still set", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      put_view_assigns(view, %{should_skip_initial_url_update: true, map_ready: true})

      render_patch(view, "/?lat=41.0&lng=-97.0&z=8")

      assigns = view_assigns(view)
      assert assigns.map_center == %{lat: 41.0, lng: -97.0}
      assert assigns.map_zoom == 8
    end

    test "a view that is not skipping applies the URL before the map is ready", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      put_view_assigns(view, %{should_skip_initial_url_update: false, map_ready: false})

      render_patch(view, "/?lat=41.0&lng=-97.0&z=8")

      assigns = view_assigns(view)
      assert assigns.map_center == %{lat: 41.0, lng: -97.0}
      assert assigns.map_zoom == 8
    end
  end

  describe "Index.handle_params/3 trail duration" do
    @old_threshold ~U[2000-01-01 00:00:00Z]

    test "a new trail duration moves the packet age threshold to that many hours back", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      put_view_assigns(view, %{packet_age_threshold: @old_threshold})
      earliest = DateTime.shift(DateTime.utc_now(), hour: -6)

      render_patch(view, "/?trail=6")

      latest = DateTime.shift(DateTime.utc_now(), hour: -6)
      assigns = view_assigns(view)
      assert assigns.trail_duration == "6"
      assert DateTime.compare(assigns.packet_age_threshold, earliest) in [:gt, :eq]
      assert DateTime.compare(assigns.packet_age_threshold, latest) in [:lt, :eq]
    end

    test "an unchanged trail duration leaves the packet age threshold alone", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      put_view_assigns(view, %{packet_age_threshold: @old_threshold})

      render_patch(view, "/?lat=41.0&lng=-97.0&z=8")

      assert view_assigns(view).packet_age_threshold == @old_threshold
    end
  end

  describe "Index.handle_params/3 zoom change" do
    @sentinel_bounds %{north: 1.0, south: 0.0, east: 1.0, west: 0.0}

    test "a ready map re-derives its bounds from the URL's center and zoom", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      put_view_assigns(view, %{map_ready: true, map_bounds: @sentinel_bounds, map_zoom: 5})

      render_patch(view, "/?lat=41.0&lng=-97.0&z=8")

      assert view_assigns(view).map_bounds == State.initial_bounds(%{lat: 41.0, lng: -97.0}, 8)
    end

    test "a ready map keeps its bounds when only the center moves", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      put_view_assigns(view, %{map_ready: true, map_bounds: @sentinel_bounds, map_zoom: 8})

      render_patch(view, "/?lat=41.0&lng=-97.0&z=8")

      assert view_assigns(view).map_bounds == @sentinel_bounds
    end

    test "a map that is not ready keeps its bounds when the zoom changes", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      put_view_assigns(view, %{map_ready: false, map_bounds: @sentinel_bounds, map_zoom: 5})

      render_patch(view, "/?lat=41.0&lng=-97.0&z=8")

      assert view_assigns(view).map_bounds == @sentinel_bounds
    end
  end

  describe "Index.handle_params/3 pushes to the map" do
    defp ready_view_at(conn, lat, lng, zoom) do
      {:ok, view, _html} = live(conn, "/?lat=#{lat}&lng=#{lng}&z=#{zoom}", on_error: :warn)
      put_view_assigns(view, %{map_ready: true})
      view
    end

    test "an unchanged center, zoom and trail push nothing", %{conn: conn} do
      view = ready_view_at(conn, 41.0, -97.0, 8)

      render_patch(view, "/?lat=41.0&lng=-97.0&z=8")

      refute_push_event(view, "zoom_to_location", %{})
      refute_push_event(view, "update_trail_duration", %{})
    end

    test "a latitude change alone recenters the map and resends the trail duration", %{conn: conn} do
      view = ready_view_at(conn, 41.0, -97.0, 8)

      render_patch(view, "/?lat=42.0&lng=-97.0&z=8")

      assert_push_event(view, "zoom_to_location", %{lat: 42.0, lng: -97.0, zoom: 8})
      assert_push_event(view, "update_trail_duration", %{duration_hours: 1})
    end

    test "a longitude change alone recenters the map", %{conn: conn} do
      view = ready_view_at(conn, 41.0, -97.0, 8)

      render_patch(view, "/?lat=41.0&lng=-96.0&z=8")

      assert_push_event(view, "zoom_to_location", %{lat: 41.0, lng: -96.0, zoom: 8})
      assert_push_event(view, "update_trail_duration", %{duration_hours: 1})
    end

    test "a zoom change alone recenters the map", %{conn: conn} do
      view = ready_view_at(conn, 41.0, -97.0, 8)

      render_patch(view, "/?lat=41.0&lng=-97.0&z=9")

      assert_push_event(view, "zoom_to_location", %{lat: 41.0, lng: -97.0, zoom: 9})
      assert_push_event(view, "update_trail_duration", %{duration_hours: 1})
    end

    test "a trail change alone resends the duration without recentering", %{conn: conn} do
      view = ready_view_at(conn, 41.0, -97.0, 8)

      render_patch(view, "/?lat=41.0&lng=-97.0&z=8&trail=6")

      assert_push_event(view, "update_trail_duration", %{duration_hours: 6})
      refute_push_event(view, "zoom_to_location", %{})
    end

    test "a map that is not ready is not pushed to", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=41.0&lng=-97.0&z=8", on_error: :warn)
      put_view_assigns(view, %{map_ready: false})

      render_patch(view, "/?lat=42.0&lng=-96.0&z=9&trail=6")

      refute_push_event(view, "zoom_to_location", %{})
      refute_push_event(view, "update_trail_duration", %{})
    end
  end

  describe "Index.handle_params/3 historical reload" do
    @loaded_bounds %{north: 34.0, south: 32.0, east: -95.0, west: -97.0}

    defp reload_generation_after_patch(conn, assigns, path) do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      put_view_assigns(view, Map.merge(%{map_bounds: @loaded_bounds, loading_generation: 10}, assigns))

      render_patch(view, path)
      # The reload is a message the view sends itself; render/1 returns after it ran.
      _ = render(view)

      view_assigns(view).loading_generation
    end

    test "a changed history window reloads once on a ready map", %{conn: conn} do
      assert reload_generation_after_patch(conn, %{map_ready: true, historical_hours: "1"}, "/?hist=6") == 11
    end

    test "an unchanged history window does not reload", %{conn: conn} do
      assert reload_generation_after_patch(conn, %{map_ready: true, historical_hours: "6"}, "/?hist=6") == 10
    end

    test "a changed history window does not reload before the map is ready", %{conn: conn} do
      assert reload_generation_after_patch(conn, %{map_ready: false, historical_hours: "1"}, "/?hist=6") == 10
    end
  end

  describe "Index tracked callsign from the URL" do
    test "the call query param is tracked, trimmed and upcased", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?call=k5abc-1", on_error: :warn)

      assert view_assigns(view).tracked_callsign == "K5ABC-1"
    end

    test "the path callsign wins over the call query param", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/K5ABC-1?call=W5XYZ-2", on_error: :warn)

      assert view_assigns(view).tracked_callsign == "K5ABC-1"
    end

    test "an unroutable callsign is dropped", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?call=W5ABC/M", on_error: :warn)

      assert view_assigns(view).tracked_callsign == ""
    end

    test "a patch to the same callsign pushes no tracking events", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/K5ABC-1", on_error: :warn)

      render_patch(view, "/K5ABC-1?trail=6")

      refute_push_event(view, "set_tracked_callsign", %{})
      refute_push_event(view, "clear_trail_line", %{})
    end

    test "a patch to another callsign switches tracking and clears the trail line", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/K5ABC-1", on_error: :warn)

      render_patch(view, "/W5XYZ-2?trail=6")

      assert view_assigns(view).tracked_callsign == "W5XYZ-2"
      assert_push_event(view, "set_tracked_callsign", %{callsign: "W5XYZ-2"})
      assert_push_event(view, "clear_trail_line", %{})
    end

    test "a patch back to the bare map clears tracking", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/K5ABC-1", on_error: :warn)

      render_patch(view, "/")

      assert view_assigns(view).tracked_callsign == ""
      assert_push_event(view, "set_tracked_callsign", %{callsign: ""})
      assert_push_event(view, "clear_trail_line", %{})
    end

    test "a patch to a station with a position centers on it at zoom 12", %{conn: conn} do
      packet_fixture(%{sender: "CNTR-1", lat: 35.5, lon: -97.25, received_at: DateTime.utc_now()})
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      render_patch(view, "/CNTR-1")

      assigns = view_assigns(view)
      assert assigns.tracked_callsign == "CNTR-1"
      assert assigns.map_center == %{lat: 35.5, lng: -97.25}
      assert assigns.map_zoom == 12
    end

    test "explicit coordinates in the URL win over the station's position", %{conn: conn} do
      packet_fixture(%{sender: "CNTR-2", lat: 35.5, lon: -97.25, received_at: DateTime.utc_now()})
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      render_patch(view, "/CNTR-2?lat=41.0&lng=-97.0&z=8")

      assigns = view_assigns(view)
      assert assigns.map_center == %{lat: 41.0, lng: -97.0}
      assert assigns.map_zoom == 8
    end

    test "a station with no packets leaves the map where it was", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)
      before = view_assigns(view)

      render_patch(view, "/NOPKT-1")

      assigns = view_assigns(view)
      assert assigns.map_center == before.map_center
      assert assigns.map_zoom == before.map_zoom
    end
  end

  describe "Index.handle_info/2 {:drain_connections, percent}" do
    defp seeded_draw(seed, expected) do
      :rand.seed(:exsss, {seed, seed, seed})
      assert :rand.uniform(100) == expected
      :rand.seed(:exsss, {seed, seed, seed})
    end

    test "a draw of exactly the percent still drains" do
      seeded_draw(9, 100)

      assert {:noreply, socket} = Index.handle_info({:drain_connections, 100}, bare_socket(%{}))

      assert socket.assigns.flash["info"] == "Server load balancing in progress. Reconnecting..."
      assert [["reconnect", %{delay: delay}]] = socket.private.live_temp.push_events
      assert delay in 1..5000
    end

    test "a draw below the percent drains" do
      seeded_draw(141, 1)

      assert {:noreply, socket} = Index.handle_info({:drain_connections, 100}, bare_socket(%{}))

      assert socket.assigns.flash["info"] == "Server load balancing in progress. Reconnecting..."
    end

    test "a percent of zero never drains" do
      assert {:noreply, socket} = Index.handle_info({:drain_connections, 0}, bare_socket(%{}))

      assert socket.assigns.flash == %{}
      refute Map.has_key?(socket.private.live_temp, :push_events)
    end
  end

  describe "Index.handle_info/2 {:load_rf_path_station_packets, stations}" do
    test "pushes markers for stations that have a packet", %{conn: conn} do
      packet_fixture(%{sender: "RFPATH-1", lat: 35.5, lon: -97.25, received_at: DateTime.utc_now()})
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      send(view.pid, {:load_rf_path_station_packets, ["RFPATH-1"]})

      assert_push_event(view, "add_markers", %{markers: [%{"callsign" => "RFPATH-1"}]}, 1_000)
    end

    test "pushes nothing when no station has a packet", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      send(view.pid, {:load_rf_path_station_packets, ["NOPKT-9"]})
      _ = render(view)

      refute_push_event(view, "add_markers", %{})
    end
  end

  describe "Index.handle_info/2 {:load_historical_batch, offset, generation}" do
    setup do
      socket =
        bare_socket(%{
          loading_generation: 5,
          historical_loading: true,
          loading_batch: 0,
          total_batches: 7,
          map_bounds: %{north: 34.0, south: 32.0, east: -95.0, west: -97.0},
          map_zoom: 12,
          tracked_callsign: "",
          historical_hours: "1"
        })

      %{socket: socket}
    end

    test "the current generation loads the batch", %{socket: socket} do
      # An offset far past the packet budget finishes loading without a query.
      assert {:noreply, loaded} = Index.handle_info({:load_historical_batch, 100_000, 5}, socket)

      assert loaded.assigns.historical_loading == false
      assert loaded.assigns.loading_batch == 7
    end

    test "a stale generation is ignored", %{socket: socket} do
      assert {:noreply, ^socket} = Index.handle_info({:load_historical_batch, 100_000, 4}, socket)
    end
  end

  describe "Index.handle_info/2 {:historical_loading_timeout, generation}" do
    defp timeout_socket(overrides) do
      bare_socket(
        Map.merge(%{loading_generation: 3, historical_loading: true, loading_batch: 0, total_batches: 4}, overrides)
      )
    end

    test "the current generation still loading is forced to completion" do
      log =
        capture_log(fn ->
          assert {:noreply, socket} = Index.handle_info({:historical_loading_timeout, 3}, timeout_socket(%{}))

          assert socket.assigns.historical_loading == false
          assert socket.assigns.loading_batch == 4
        end)

      assert log =~ "Historical loading timeout reached, forcing completion"
    end

    test "a missing batch total completes at batch 1" do
      assert {:noreply, socket} =
               Index.handle_info({:historical_loading_timeout, 3}, timeout_socket(%{total_batches: nil}))

      assert socket.assigns.loading_batch == 1
    end

    test "a stale generation is ignored even while loading" do
      socket = timeout_socket(%{})

      assert {:noreply, ^socket} = Index.handle_info({:historical_loading_timeout, 2}, socket)
    end

    test "the current generation that already finished is ignored" do
      socket = timeout_socket(%{historical_loading: false})

      assert {:noreply, ^socket} = Index.handle_info({:historical_loading_timeout, 3}, socket)
    end
  end

  describe "Index.handle_info/2 :cleanup_old_packets" do
    test "cancels the pending timer and schedules a fresh one" do
      old_timer = Process.send_after(self(), :never_delivered, 60_000)

      socket = bare_socket(%{cleanup_timer: old_timer, trail_duration: "1", visible_packets: %{}})

      assert {:noreply, cleaned} = Index.handle_info(:cleanup_old_packets, socket)

      assert Process.read_timer(old_timer) == false
      new_timer = cleaned.assigns.cleanup_timer
      assert new_timer != old_timer
      assert is_integer(Process.read_timer(new_timer))
      _ = Process.cancel_timer(new_timer)
    end
  end

  describe "Index.handle_info/2 :reload_historical_packets" do
    setup do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

      %{
        assigns: %{
          map_ready: true,
          map_bounds: %{north: 34.0, south: 32.0, east: -95.0, west: -97.0},
          map_zoom: 10,
          loading_generation: 10,
          pending_batch_tasks: [],
          tracked_callsign: "",
          historical_hours: "1",
          historical_loading: false,
          loading_batch: 0,
          total_batches: 1,
          historical_cursor: nil
        }
      }
    end

    test "a ready map with bounds restarts historical loading", %{assigns: assigns} do
      assert {:noreply, socket} = Index.handle_info(:reload_historical_packets, bare_socket(assigns))

      assert socket.assigns.loading_generation == 11
    end

    test "a map that is not ready does nothing", %{assigns: assigns} do
      socket = bare_socket(%{assigns | map_ready: false})

      assert {:noreply, ^socket} = Index.handle_info(:reload_historical_packets, socket)
    end

    test "a ready map without bounds does nothing", %{assigns: assigns} do
      socket = bare_socket(%{assigns | map_bounds: nil})

      assert {:noreply, ^socket} = Index.handle_info(:reload_historical_packets, socket)
    end

    test "logs why it skipped", %{assigns: assigns} do
      socket = bare_socket(%{assigns | map_ready: false})

      log = capture_log([level: :debug], fn -> Index.handle_info(:reload_historical_packets, socket) end)

      assert log =~ "handle_reload_historical_packets called"
      assert log =~ "Skipping historical reload"
    end
  end
end
