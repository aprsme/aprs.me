defmodule AprsmeWeb.MapLive.EventsTest do
  use Aprsme.DataCase, async: false

  alias Aprsme.PacketsFixtures
  alias AprsmeWeb.MapLive.Events
  alias Phoenix.LiveView.Socket

  @bounds %{north: 34.0, south: 32.0, east: -95.0, west: -97.0}

  defp socket(overrides \\ %{}) do
    assigns =
      Map.merge(
        %{
          __changed__: %{},
          client_ip: "events-test-#{System.unique_integer([:positive])}",
          map_bounds: @bounds,
          map_center: %{lat: 33.0, lng: -96.0},
          map_zoom: 10,
          map_ready: false,
          visible_packets: %{},
          historical_packets: %{},
          packet_age_threshold: DateTime.shift(DateTime.utc_now(), hour: -1),
          tracked_callsign: "",
          tracked_callsign_latest_packet: nil,
          trail_duration: "1",
          historical_hours: "1",
          overlay_callsign: "",
          other_ssids: [],
          should_skip_initial_url_update: true
        },
        overrides
      )

    %Socket{assigns: assigns, private: %{live_temp: %{}}}
  end

  # Pushed events are prepended, so reverse for chronological order.
  defp events(socket),
    do: socket |> get_in([Access.key(:private), :live_temp, :push_events]) |> Kernel.||([]) |> Enum.reverse()

  defp event_payloads(socket, name), do: for([^name, payload] <- events(socket), do: payload)

  defp packet(sender, attrs \\ %{}) do
    {base, ssid} = Aprsme.Callsign.extract_parts(sender)

    Map.merge(
      %{
        id: "id-#{sender}",
        sender: sender,
        base_callsign: base,
        ssid: ssid,
        lat: 33.0,
        lon: -96.0,
        received_at: DateTime.utc_now()
      },
      attrs
    )
  end

  describe "handle_clear_and_reload_markers/1" do
    test "re-sends only packets inside the bounds and the time window, as non-current markers" do
      visible = %{
        "IN-1" => packet("IN-1"),
        "OLD-1" => packet("OLD-1", %{received_at: DateTime.shift(DateTime.utc_now(), hour: -3)}),
        "FAR-1" => packet("FAR-1", %{lat: 50.0, lon: -80.0})
      }

      {:noreply, result} = Events.handle_clear_and_reload_markers(socket(%{visible_packets: visible}))

      assert [%{markers: markers}] = event_payloads(result, "add_markers")
      assert Enum.map(markers, & &1["callsign"]) == ["IN-1"]
      assert Enum.map(markers, & &1["is_most_recent_for_callsign"]) == [false]
    end

    test "adds the tracked station's latest packet even when it is outside the bounds" do
      far = packet("TRK-1", %{lat: 50.0, lon: -80.0})
      visible = %{"IN-1" => packet("IN-1")}

      {:noreply, result} =
        Events.handle_clear_and_reload_markers(
          socket(%{visible_packets: visible, tracked_callsign: "TRK-1", tracked_callsign_latest_packet: far})
        )

      assert [%{markers: markers}] = event_payloads(result, "add_markers")
      assert markers |> Enum.map(& &1["callsign"]) |> Enum.sort() == ["IN-1", "TRK-1"]
    end

    test "ignores a latest packet when nothing is tracked" do
      far = packet("TRK-1", %{lat: 50.0, lon: -80.0})
      visible = %{"IN-1" => packet("IN-1")}

      {:noreply, result} =
        Events.handle_clear_and_reload_markers(
          socket(%{visible_packets: visible, tracked_callsign: "", tracked_callsign_latest_packet: far})
        )

      assert [%{markers: markers}] = event_payloads(result, "add_markers")
      assert Enum.map(markers, & &1["callsign"]) == ["IN-1"]
    end

    for zoom <- [5, 7, 8] do
      test "zoom #{zoom} pushes a heat map instead of markers" do
        {:noreply, result} =
          Events.handle_clear_and_reload_markers(
            socket(%{map_zoom: unquote(zoom), visible_packets: %{"IN-1" => packet("IN-1")}})
          )

        assert [%{heat_points: [_point]}] = event_payloads(result, "show_heat_map")
        assert event_payloads(result, "add_markers") == []
      end
    end

    test "zoom 9 pushes markers instead of a heat map" do
      {:noreply, result} =
        Events.handle_clear_and_reload_markers(socket(%{map_zoom: 9, visible_packets: %{"IN-1" => packet("IN-1")}}))

      assert [%{markers: [_marker]}] = event_payloads(result, "add_markers")
      assert event_payloads(result, "show_heat_map") == []
    end
  end

  describe "handle_set_location/3" do
    test "moves the map to a valid location at zoom 12" do
      {:noreply, result} = Events.handle_set_location("33.5", "-96.5", socket())

      assert result.assigns.map_center == %{lat: 33.5, lng: -96.5}
      assert result.assigns.map_zoom == 12
      assert event_payloads(result, "zoom_to_location") == [%{lat: 33.5, lng: -96.5, zoom: 12}]
      assert result.assigns.should_skip_initial_url_update == false
    end

    test "accepts numeric coordinates" do
      {:noreply, result} = Events.handle_set_location(33, -96.25, socket())

      assert result.assigns.map_center == %{lat: 33.0, lng: -96.25}
    end

    test "ignores out-of-range coordinates" do
      {:noreply, result} = Events.handle_set_location(95, -96.5, socket())

      assert result.assigns.map_zoom == 10
      assert result.assigns.map_center == %{lat: 33.0, lng: -96.0}
      assert event_payloads(result, "zoom_to_location") == []
    end

    test "ignores coordinates that are not numbers" do
      {:noreply, result} = Events.handle_set_location("north", "west", socket())

      assert result.assigns.map_zoom == 10
      assert event_payloads(result, "zoom_to_location") == []
    end
  end

  describe "handle_map_ready/1" do
    test "marks the map ready" do
      {:noreply, result} = Events.handle_map_ready(socket())

      assert result.assigns.map_ready == true
    end

    test "requests browser geolocation once when mount flagged it" do
      flagged = Events.flag_geolocation_request(socket(), true)

      {:noreply, result} = Events.handle_map_ready(flagged)

      assert event_payloads(result, "request_geolocation") == [%{}]
      assert result.assigns.request_geolocation_pending == false
    end

    test "does not request browser geolocation when mount did not flag it" do
      {:noreply, result} = Events.handle_map_ready(socket())

      assert event_payloads(result, "request_geolocation") == []
    end

    test "does not request browser geolocation again after the flag is cleared" do
      flagged = Events.flag_geolocation_request(socket(), true)
      {:noreply, first} = Events.handle_map_ready(flagged)

      {:noreply, second} = Events.handle_map_ready(first)

      assert event_payloads(second, "request_geolocation") == [%{}]
    end

    test "tells the client an empty tracked callsign when nothing is tracked" do
      {:noreply, result} = Events.handle_map_ready(socket(%{tracked_callsign: nil}))

      assert event_payloads(result, "set_tracked_callsign") == [%{callsign: ""}]
    end

    test "tells the client the tracked callsign" do
      {:noreply, result} = Events.handle_map_ready(socket(%{tracked_callsign: "W5ISP-9"}))

      assert event_payloads(result, "set_tracked_callsign") == [%{callsign: "W5ISP-9"}]
    end

    test "sends the tracked station's latest packet as the first historical batch" do
      latest = packet("W5ISP-9")

      {:noreply, result} =
        Events.handle_map_ready(socket(%{tracked_callsign: "W5ISP-9", tracked_callsign_latest_packet: latest}))

      assert [%{packets: [%{"callsign" => "W5ISP-9"}], batch: 0, is_final: false}] =
               event_payloads(result, "add_historical_packets_batch")
    end

    test "sends no historical batch while nothing is tracked" do
      {:noreply, result} =
        Events.handle_map_ready(socket(%{tracked_callsign: "", tracked_callsign_latest_packet: packet("W5ISP-9")}))

      assert event_payloads(result, "add_historical_packets_batch") == []
    end

    test "sends no historical batch when the tracked station has no latest packet" do
      {:noreply, result} = Events.handle_map_ready(socket(%{tracked_callsign: "W5ISP-9"}))

      assert event_payloads(result, "add_historical_packets_batch") == []
    end
  end

  describe "handle_marker_hover_start/5" do
    test "cancels a pending hover end timer and clears it" do
      timer = Process.send_after(self(), :clear_rf_path, 60_000)

      {:noreply, result} = Events.handle_marker_hover_start("id", "", 33.0, -96.0, socket(%{hover_end_timer: timer}))

      assert result.assigns.hover_end_timer == nil
      assert Process.read_timer(timer) == false
    end

    test "draws the RF path when a path station has a known position" do
      PacketsFixtures.packet_fixture(%{
        sender: "K5ABC-1",
        lat: Decimal.new("33.25"),
        lon: Decimal.new("-96.75"),
        received_at: DateTime.utc_now()
      })

      {:noreply, result} = Events.handle_marker_hover_start("id", "K5ABC-1*,WIDE1-1", 33.5, -96.5, socket())

      assert [%{station_lat: 33.5, station_lng: -96.5, path_stations: [%{callsign: "K5ABC-1"}]}] =
               event_payloads(result, "draw_rf_path")
    end

    test "draws nothing when no path station has a known position" do
      {:noreply, result} = Events.handle_marker_hover_start("id", "N0POS-1*,WIDE1-1", 33.5, -96.5, socket())

      assert event_payloads(result, "draw_rf_path") == []
    end
  end

  describe "handle_update_trail_duration/2" do
    setup do
      %{tracked: socket(%{tracked_callsign: "W5ISP-9", visible_packets: %{"W5ISP-9" => packet("W5ISP-9")}})}
    end

    test "stores the duration and schedules cleanup", %{tracked: tracked} do
      {:noreply, result} = Events.handle_update_trail_duration("6", tracked)

      assert result.assigns.trail_duration == "6"
      assert event_payloads(result, "update_trail_duration") == [%{duration_hours: 6}]
      assert_received :cleanup_old_packets
    end

    test "redraws the tracked trail line below zoom 11", %{tracked: tracked} do
      {:noreply, result} =
        Events.handle_update_trail_duration("6", %{tracked | assigns: %{tracked.assigns | map_zoom: 10}})

      assert [%{callsign: "W5ISP-9", points: [_point]}] = event_payloads(result, "show_trail_line")
    end

    test "leaves the trail line to the client at zoom 11", %{tracked: tracked} do
      {:noreply, result} =
        Events.handle_update_trail_duration("6", %{tracked | assigns: %{tracked.assigns | map_zoom: 11}})

      assert event_payloads(result, "show_trail_line") == []
      assert event_payloads(result, "clear_trail_line") == []
    end

    test "sends no trail line while nothing is tracked" do
      {:noreply, result} = Events.handle_update_trail_duration("6", socket(%{map_zoom: 10}))

      assert event_payloads(result, "show_trail_line") == []
      assert event_payloads(result, "clear_trail_line") == []
    end
  end

  describe "handle_update_historical_hours/2" do
    test "stores the hours and reloads history once the map is ready" do
      {:noreply, result} = Events.handle_update_historical_hours("3", socket(%{map_ready: true}))

      assert result.assigns.historical_hours == "3"
      assert_received :reload_historical_packets
    end

    test "does not reload history before the map is ready" do
      {:noreply, result} = Events.handle_update_historical_hours("3", socket(%{map_ready: false}))

      assert result.assigns.historical_hours == "3"
      refute_received :reload_historical_packets
    end
  end

  describe "handle_update_map_state/4" do
    defp center(lat, lng), do: %{"lat" => lat, "lng" => lng}

    test "clamps an oversized zoom to the maximum" do
      {:noreply, result} = Events.handle_update_map_state(center(33.0, -96.0), 25, %{}, socket())

      assert result.assigns.map_zoom == 20
    end

    test "applies a center-only change" do
      {:noreply, result} = Events.handle_update_map_state(center(34.0, -95.0), 10, %{}, socket())

      assert result.assigns.map_center == %{lat: 34.0, lng: -95.0}
      assert result.assigns.should_skip_initial_url_update == false
    end

    test "applies a zoom-only change" do
      {:noreply, result} = Events.handle_update_map_state(center(33.0, -96.0), 12, %{}, socket())

      assert result.assigns.map_zoom == 12
      assert result.assigns.should_skip_initial_url_update == false
    end

    test "leaves the state alone when center and zoom are unchanged" do
      {:noreply, result} = Events.handle_update_map_state(center(33.0, -96.0), 10, %{}, socket())

      assert result.assigns.map_zoom == 10
      assert result.assigns.map_center == %{lat: 33.0, lng: -96.0}
      assert result.assigns.should_skip_initial_url_update == true
    end

    test "queues a bounds update when the bounds changed" do
      bounds = %{"north" => 35.0, "south" => 31.0, "east" => -94.0, "west" => -98.0}
      state = socket(%{initial_bounds_loaded: true, needs_initial_historical_load: false})

      {:noreply, result} = Events.handle_update_map_state(center(33.0, -96.0), 10, %{"bounds" => bounds}, state)

      assert result.assigns.map_zoom == 10
      assert_received {:process_bounds_update, %{north: 35.0, south: 31.0, east: -94.0, west: -98.0}}
    end

    test "skips the bounds update when nothing changed and history is loaded" do
      bounds = %{"north" => 34.0, "south" => 32.0, "east" => -95.0, "west" => -97.0}
      state = socket(%{initial_bounds_loaded: true, needs_initial_historical_load: false})

      {:noreply, _result} = Events.handle_update_map_state(center(33.0, -96.0), 10, %{"bounds" => bounds}, state)

      refute_received {:process_bounds_update, _bounds}
    end

    test "queues a bounds update for unchanged bounds before the initial load" do
      bounds = %{"north" => 34.0, "south" => 32.0, "east" => -95.0, "west" => -97.0}
      state = socket(%{initial_bounds_loaded: false})

      {:noreply, _result} = Events.handle_update_map_state(center(33.0, -96.0), 10, %{"bounds" => bounds}, state)

      assert_received {:process_bounds_update, _bounds}
    end

    test "queues a bounds update for unchanged bounds when the initial history load is pending" do
      bounds = %{"north" => 34.0, "south" => 32.0, "east" => -95.0, "west" => -97.0}
      state = socket(%{initial_bounds_loaded: true, needs_initial_historical_load: true})

      {:noreply, _result} = Events.handle_update_map_state(center(33.0, -96.0), 10, %{"bounds" => bounds}, state)

      assert_received {:process_bounds_update, _bounds}
    end

    test "drops invalid bounds" do
      bounds = %{"north" => "x", "south" => 32.0, "east" => -95.0, "west" => -97.0}

      {:noreply, _result} = Events.handle_update_map_state(center(33.0, -96.0), 10, %{"bounds" => bounds}, socket())

      refute_received {:process_bounds_update, _bounds}
    end
  end

  describe "URL updates" do
    defp patched_to(result) do
      assert {:live, :patch, %{to: to, kind: :replace}} = result.redirected
      to
    end

    test "replace the history entry for an untracked map" do
      {:noreply, result} = Events.handle_clear_tracking(socket(%{should_skip_initial_url_update: false}))

      assert patched_to(result) == "/?lat=33.0&lng=-96.0&z=10"
    end

    test "put the tracked callsign in the path and the non-default durations in the query" do
      state =
        socket(%{
          should_skip_initial_url_update: false,
          tracked_callsign: "W5ISP-9",
          historical_hours: "6",
          map_zoom: 12
        })

      {:noreply, result} = Events.handle_update_trail_duration("12", state)

      assert patched_to(result) == "/W5ISP-9?lat=33.0&lng=-96.0&z=12&trail=12&hist=6"
    end

    test "leave out the default durations" do
      {:noreply, result} =
        Events.handle_update_trail_duration("1", socket(%{should_skip_initial_url_update: false}))

      assert patched_to(result) == "/?lat=33.0&lng=-96.0&z=10"
    end
  end

  describe "handle_track_callsign/2" do
    defp tracking_state(overrides \\ %{}), do: socket(Map.merge(%{visible_packets: %{}}, overrides))

    test "centers on the latest packet when it has a position" do
      PacketsFixtures.packet_fixture(%{sender: "W5ISP-9", lat: Decimal.new("33.25"), lon: Decimal.new("-96.75")})

      {:noreply, result} = Events.handle_track_callsign("w5isp-9", tracking_state())

      assert [%{lat: 33.25, lng: -96.75, zoom: 12}] = event_payloads(result, "zoom_to_location")
      assert [%{packets: [_packet], batch: 0, is_final: false}] = event_payloads(result, "add_historical_packets_batch")
    end

    test "falls back to the newest positioned packet when the latest one has no position" do
      now = DateTime.utc_now()

      PacketsFixtures.packet_fixture(%{
        sender: "W5ISP-9",
        lat: Decimal.new("33.25"),
        lon: Decimal.new("-96.75"),
        received_at: DateTime.shift(now, minute: -30)
      })

      PacketsFixtures.packet_fixture(%{
        sender: "W5ISP-9",
        lat: nil,
        lon: nil,
        has_position: false,
        data_type: "status",
        received_at: DateTime.shift(now, minute: -5)
      })

      {:noreply, result} = Events.handle_track_callsign("W5ISP-9", tracking_state())

      assert [%{lat: 33.25, lng: -96.75, zoom: 12}] = event_payloads(result, "zoom_to_location")
    end

    test "does not center when the station has never sent a position" do
      PacketsFixtures.packet_fixture(%{
        sender: "W5ISP-9",
        lat: nil,
        lon: nil,
        has_position: false,
        data_type: "status"
      })

      {:noreply, result} = Events.handle_track_callsign("W5ISP-9", tracking_state())

      assert result.assigns.tracked_callsign == "W5ISP-9"
      assert event_payloads(result, "zoom_to_location") == []
    end

    test "does not center when the station has no packets" do
      {:noreply, result} = Events.handle_track_callsign("N0DATA-1", tracking_state())

      assert result.assigns.tracked_callsign == "N0DATA-1"
      assert event_payloads(result, "zoom_to_location") == []
    end
  end
end
