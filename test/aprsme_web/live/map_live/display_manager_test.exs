defmodule AprsmeWeb.MapLive.DisplayManagerTest do
  use Aprsme.DataCase, async: true

  alias AprsmeWeb.MapLive.DisplayManager
  alias Phoenix.LiveView.Socket

  setup do
    socket = %Socket{
      assigns: %{
        __changed__: %{},
        visible_packets: %{},
        tracked_callsign: nil,
        packet_age_threshold: nil,
        map_bounds: nil,
        map_zoom: 10,
        historical_packets: %{}
      },
      private: %{live_temp: %{}}
    }

    {:ok, socket: socket}
  end

  # Helper function to assert push events
  defp assert_push_event(socket, event_name, expected_data) do
    push_events = get_in(socket.private, [:live_temp, :push_events]) || []

    matching_event = Enum.find(push_events, fn [name, _data] -> name == event_name end)

    assert matching_event != nil, "Expected to find event '#{event_name}' in push_events"

    [_name, data] = matching_event

    # For partial matching, check if all expected keys are present
    Enum.each(expected_data, fn {key, value} ->
      assert Map.get(data, key) == value,
             "Expected #{key} to be #{inspect(value)}, got #{inspect(Map.get(data, key))}"
    end)

    socket
  end

  # Helper to update socket assigns without .assigns access in test source.
  # Builds from known base defaults so callers can pass only overrides.
  defp update_assigns(socket, overrides) do
    base = %{
      __changed__: %{},
      visible_packets: %{},
      tracked_callsign: nil,
      packet_age_threshold: nil,
      map_bounds: nil,
      map_zoom: 10,
      historical_packets: %{}
    }

    %{socket | assigns: Map.merge(base, overrides)}
  end

  describe "handle_zoom_threshold_crossing/2" do
    test "shows trail line for tracked callsign at low zoom", %{socket: socket} do
      packet1 = %{
        id: "1",
        sender: "W5ISP-9",
        lat: 30.123,
        lon: -97.456,
        received_at: ~U[2024-01-01 10:00:00Z]
      }

      visible_packets = %{"W5ISP-9:1" => packet1}

      socket =
        update_assigns(socket, %{
          visible_packets: visible_packets,
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 09:00:00Z],
          map_zoom: 8
        })

      # Zoom from 9 to 8 (crossing threshold) - socket already has new zoom
      result_socket = DisplayManager.handle_zoom_threshold_crossing(socket, 8)

      # Should clear markers and show trail line
      assert_push_event(result_socket, "clear_all_markers", %{})
      assert_push_event(result_socket, "show_trail_line", %{callsign: "W5ISP-9"})
    end

    test "shows heat map when no tracked callsign at low zoom", %{socket: socket} do
      socket =
        update_assigns(socket, %{
          visible_packets: %{},
          tracked_callsign: "",
          historical_packets: %{},
          map_bounds: %{north: 90, south: -90, east: 180, west: -180},
          map_zoom: 8
        })

      # Zoom from 9 to 8 (crossing threshold) - socket already has new zoom
      result_socket = DisplayManager.handle_zoom_threshold_crossing(socket, 8)

      # Should clear markers and show heat map
      assert_push_event(result_socket, "clear_all_markers", %{})
      assert_push_event(result_socket, "show_heat_map", %{heat_points: []})
    end

    test "shows markers for tracked callsign at high zoom", %{socket: socket} do
      packet1 = %{
        id: "1",
        sender: "W5ISP-9",
        lat: 30.123,
        lon: -97.456,
        received_at: ~U[2024-01-01 10:00:00Z]
      }

      visible_packets = %{"W5ISP-9:1" => packet1}

      socket =
        update_assigns(socket, %{
          visible_packets: visible_packets,
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 09:00:00Z],
          map_zoom: 9
        })

      # Zoom from 8 to 9 (crossing threshold) - socket already has new zoom
      result_socket = DisplayManager.handle_zoom_threshold_crossing(socket, 9)

      # Should show markers
      assert_push_event(result_socket, "show_markers", %{})
    end
  end

  describe "send_trail_line_for_tracked_callsign/1" do
    test "pushes trail line event with sorted points", %{socket: socket} do
      packet1 = %{
        id: "1",
        sender: "W5ISP-9",
        lat: 30.123,
        lon: -97.456,
        received_at: ~U[2024-01-01 10:00:00Z]
      }

      packet2 = %{
        id: "2",
        sender: "W5ISP-9",
        lat: 30.124,
        lon: -97.457,
        received_at: ~U[2024-01-01 10:05:00Z]
      }

      packet3 = %{
        id: "3",
        sender: "W5ISP-9",
        lat: 30.125,
        lon: -97.458,
        received_at: ~U[2024-01-01 10:10:00Z]
      }

      visible_packets = %{"W5ISP-9:1" => packet1, "W5ISP-9:2" => packet2, "W5ISP-9:3" => packet3}

      socket =
        update_assigns(socket, %{
          visible_packets: visible_packets,
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 09:00:00Z]
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []
      assert length(push_events) == 1

      [[event_name, event_data]] = push_events
      assert event_name == "show_trail_line"

      assert event_data == %{
               callsign: "W5ISP-9",
               points: [
                 %{lat: 30.123, lng: -97.456, timestamp: "2024-01-01T10:00:00Z"},
                 %{lat: 30.124, lng: -97.457, timestamp: "2024-01-01T10:05:00Z"},
                 %{lat: 30.125, lng: -97.458, timestamp: "2024-01-01T10:10:00Z"}
               ]
             }
    end

    test "filters by packet age threshold", %{socket: socket} do
      packet1 = %{
        id: "1",
        sender: "W5ISP-9",
        lat: 30.123,
        lon: -97.456,
        received_at: ~U[2024-01-01 09:00:00Z]
      }

      # Too old
      packet2 = %{
        id: "2",
        sender: "W5ISP-9",
        lat: 30.124,
        lon: -97.457,
        received_at: ~U[2024-01-01 10:05:00Z]
      }

      # Within threshold

      visible_packets = %{"W5ISP-9:1" => packet1, "W5ISP-9:2" => packet2}

      socket =
        update_assigns(socket, %{
          visible_packets: visible_packets,
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 10:00:00Z]
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []
      assert length(push_events) == 1

      [[event_name, event_data]] = push_events
      assert event_name == "show_trail_line"

      assert event_data == %{
               callsign: "W5ISP-9",
               points: [%{lat: 30.124, lng: -97.457, timestamp: "2024-01-01T10:05:00Z"}]
             }
    end

    test "includes historical packets in tracked trail at low zoom", %{socket: socket} do
      visible_packet = %{
        id: "1",
        sender: "W5ISP-9",
        lat: 30.124,
        lon: -97.457,
        received_at: ~U[2024-01-01 10:05:00Z]
      }

      historical_packet = %{
        id: "2",
        sender: "W5ISP-9",
        lat: 30.123,
        lon: -97.456,
        received_at: ~U[2024-01-01 10:00:00Z]
      }

      socket =
        update_assigns(socket, %{
          visible_packets: %{"W5ISP-9" => visible_packet},
          historical_packets: %{"hist-1" => historical_packet},
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 09:00:00Z]
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []
      [[event_name, event_data]] = push_events

      assert event_name == "show_trail_line"

      assert event_data.points == [
               %{lat: 30.123, lng: -97.456, timestamp: "2024-01-01T10:00:00Z"},
               %{lat: 30.124, lng: -97.457, timestamp: "2024-01-01T10:05:00Z"}
             ]
    end

    test "pushes clear_trail_line when the callsign has no packets", %{socket: socket} do
      socket =
        update_assigns(socket, %{
          visible_packets: %{},
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 10:00:00Z]
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []
      assert push_events == [["clear_trail_line", %{}]]
    end

    test "shows the last packet as a marker when every packet is outside the trail window",
         %{socket: socket} do
      old_packet = %{
        id: "1",
        sender: "W5ISP-9",
        base_callsign: "W5ISP",
        ssid: "9",
        lat: 30.123,
        lon: -97.456,
        received_at: ~U[2024-01-01 08:00:00Z]
      }

      older_packet = %{
        id: "2",
        sender: "W5ISP-9",
        base_callsign: "W5ISP",
        ssid: "9",
        lat: 30.111,
        lon: -97.444,
        received_at: ~U[2024-01-01 07:00:00Z]
      }

      socket =
        update_assigns(socket, %{
          visible_packets: %{"W5ISP-9:1" => old_packet, "W5ISP-9:2" => older_packet},
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 09:00:00Z]
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []
      assert ["clear_trail_line", %{}] in push_events
      assert [["add_markers", event_data]] = Enum.filter(push_events, &(hd(&1) == "add_markers"))

      assert [%{"id" => "tracked_W5ISP-9", "callsign" => "W5ISP-9", "lat" => 30.123, "lng" => -97.456}] =
               event_data.markers
    end

    test "skips a newer positionless packet and shows the older positioned one", %{socket: socket} do
      positioned = %{
        id: "1",
        sender: "W5ISP-9",
        base_callsign: "W5ISP",
        ssid: "9",
        lat: 30.123,
        lon: -97.456,
        received_at: ~U[2024-01-01 07:00:00Z]
      }

      status = %{
        id: "2",
        sender: "W5ISP-9",
        base_callsign: "W5ISP",
        ssid: "9",
        lat: nil,
        lon: nil,
        data_type: "status",
        received_at: ~U[2024-01-01 08:30:00Z]
      }

      socket =
        update_assigns(socket, %{
          visible_packets: %{"W5ISP-9:1" => positioned},
          historical_packets: %{"hist-2" => status},
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 09:00:00Z]
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []
      assert [["add_markers", event_data]] = Enum.filter(push_events, &(hd(&1) == "add_markers"))
      assert [%{"callsign" => "W5ISP-9", "lat" => 30.123, "lng" => -97.456}] = event_data.markers
    end

    test "repeated fallback refreshes reuse the same marker id", %{socket: socket} do
      packet = %{
        id: "1",
        sender: "W5ISP-9",
        base_callsign: "W5ISP",
        ssid: "9",
        lat: 30.123,
        lon: -97.456,
        received_at: ~U[2024-01-01 07:00:00Z]
      }

      socket =
        update_assigns(socket, %{
          visible_packets: %{"W5ISP-9:1" => packet},
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 09:00:00Z]
        })

      marker_ids = fn ->
        result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)
        push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []

        for ["add_markers", %{markers: markers}] <- push_events, marker <- markers, do: marker["id"]
      end

      assert marker_ids.() == ["tracked_W5ISP-9"]
      assert marker_ids.() == marker_ids.()
    end

    test "draws a trail for an object tracked by its name", %{socket: socket} do
      object_packet = %{
        id: "obj-packet-1",
        sender: "TRACKER-1",
        object_name: "OBJ1",
        item_name: nil,
        lat: 33.5,
        lon: -96.5,
        received_at: DateTime.utc_now()
      }

      socket =
        update_assigns(socket, %{
          tracked_callsign: "OBJ1",
          packet_age_threshold: DateTime.shift(DateTime.utc_now(), hour: -1),
          historical_packets: %{"TRACKER-1" => object_packet}
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []
      [["show_trail_line", data]] = push_events

      assert data.callsign == "OBJ1"
      assert length(data.points) == 1
    end

    test "skips object packets without a position instead of plotting null island", %{socket: socket} do
      now = DateTime.utc_now()

      positioned = %{
        id: "obj-packet-1",
        sender: "TRACKER-1",
        object_name: "OBJ1",
        item_name: nil,
        has_position: true,
        lat: 33.5,
        lon: -96.5,
        received_at: DateTime.shift(now, minute: -2)
      }

      unpositioned = %{
        id: "obj-packet-2",
        sender: "TRACKER-1",
        object_name: "OBJ1",
        item_name: nil,
        has_position: false,
        lat: nil,
        lon: nil,
        received_at: DateTime.shift(now, minute: -1)
      }

      socket =
        update_assigns(socket, %{
          tracked_callsign: "OBJ1",
          packet_age_threshold: DateTime.shift(now, hour: -1),
          historical_packets: %{"obj-packet-1" => positioned, "obj-packet-2" => unpositioned}
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      [["show_trail_line", data]] = get_in(result_socket.private, [:live_temp, :push_events])

      assert [%{lat: 33.5, lng: -96.5}] = data.points
    end

    test "keeps a station's own packets in its trail when it also beacons objects", %{socket: socket} do
      now = DateTime.utc_now()

      own = %{
        id: "own-1",
        sender: "TRACKER-1",
        object_name: nil,
        item_name: nil,
        lat: 33.0,
        lon: -96.0,
        received_at: DateTime.shift(now, minute: -2)
      }

      beaconed_object = %{
        id: "obj-1",
        sender: "TRACKER-1",
        object_name: "OBJ1",
        item_name: nil,
        lat: 34.0,
        lon: -97.0,
        received_at: DateTime.shift(now, minute: -1)
      }

      socket =
        update_assigns(socket, %{
          tracked_callsign: "TRACKER-1",
          packet_age_threshold: DateTime.shift(now, hour: -1),
          historical_packets: %{"own-1" => own, "obj-1" => beaconed_object}
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      [["show_trail_line", data]] = get_in(result_socket.private, [:live_temp, :push_events])

      assert Enum.map(data.points, & &1.lat) == [33.0, 34.0]
    end

    test "leaves out another station's object named after the tracked station", %{socket: socket} do
      now = DateTime.utc_now()

      own = %{
        id: "own-1",
        sender: "TRACKER-1",
        object_name: nil,
        item_name: nil,
        lat: 33.0,
        lon: -96.0,
        received_at: DateTime.shift(now, minute: -2)
      }

      namesake = %{
        id: "namesake-1",
        sender: "SOMEONE-ELSE",
        object_name: "TRACKER-1",
        item_name: nil,
        lat: 40.0,
        lon: -80.0,
        received_at: DateTime.shift(now, minute: -1)
      }

      socket =
        update_assigns(socket, %{
          tracked_callsign: "TRACKER-1",
          packet_age_threshold: DateTime.shift(now, hour: -1),
          historical_packets: %{"own-1" => own, "namesake-1" => namesake}
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      [["show_trail_line", data]] = get_in(result_socket.private, [:live_temp, :push_events])

      assert Enum.map(data.points, & &1.lat) == [33.0]
    end

    test "follows an object by name across reporting stations, live and stored", %{socket: socket} do
      now = DateTime.utc_now()

      stored = %{
        id: "obj-stored",
        sender: "TRACKER-1",
        object_name: "OBJ1",
        item_name: nil,
        lat: 33.0,
        lon: -96.0,
        received_at: DateTime.shift(now, minute: -2)
      }

      # Live payloads carry the object name in :sender and the station in
      # :original_sender.
      live = %{
        id: "obj-live",
        sender: "OBJ1",
        original_sender: "TRACKER-2",
        object_name: "OBJ1",
        item_name: nil,
        lat: 34.0,
        lon: -97.0,
        received_at: DateTime.shift(now, minute: -1)
      }

      socket =
        update_assigns(socket, %{
          tracked_callsign: "OBJ1",
          packet_age_threshold: DateTime.shift(now, hour: -1),
          visible_packets: %{"obj-live" => live},
          historical_packets: %{"obj-stored" => stored}
        })

      result_socket = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      [["show_trail_line", data]] = get_in(result_socket.private, [:live_temp, :push_events])

      assert Enum.map(data.points, & &1.lat) == [33.0, 34.0]
    end
  end

  describe "add_markers_if_any/2 and remove_markers_batch/2" do
    test "add_markers_if_any with [] returns socket unchanged", %{socket: socket} do
      assert ^socket = DisplayManager.add_markers_if_any(socket, [])
    end

    test "add_markers_if_any with markers pushes the add_markers event", %{socket: socket} do
      markers = [%{"id" => "m1"}, %{"id" => "m2"}]
      result_socket = DisplayManager.add_markers_if_any(socket, markers)
      push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []
      assert [["add_markers", %{markers: ^markers}]] = push_events
    end

    test "remove_markers_batch with [] returns socket unchanged", %{socket: socket} do
      assert ^socket = DisplayManager.remove_markers_batch(socket, [])
    end

    test "remove_markers_batch with ids pushes the remove_markers_batch event", %{socket: socket} do
      ids = ["m1", "m2", "m3"]
      result_socket = DisplayManager.remove_markers_batch(socket, ids)
      push_events = get_in(result_socket.private, [:live_temp, :push_events]) || []
      assert [["remove_markers_batch", %{ids: ^ids}]] = push_events
    end
  end

  defp push_events(socket), do: get_in(socket.private, [:live_temp, :push_events]) || []

  # LiveView prepends pushed events, so reverse for chronological order.
  defp event_names(socket), do: socket |> push_events() |> Enum.map(&hd/1) |> Enum.reverse()

  defp tracked_packet(attrs \\ %{}) do
    Map.merge(
      %{
        id: "1",
        sender: "W5ISP-9",
        base_callsign: "W5ISP",
        ssid: "9",
        lat: 30.123,
        lon: -97.456,
        received_at: ~U[2024-01-01 10:00:00Z]
      },
      attrs
    )
  end

  defp tracking_socket(socket, zoom, overrides \\ %{}) do
    update_assigns(
      socket,
      Map.merge(
        %{
          map_zoom: zoom,
          tracked_callsign: "W5ISP-9",
          packet_age_threshold: ~U[2024-01-01 09:00:00Z],
          visible_packets: %{"W5ISP-9:1" => tracked_packet()},
          map_bounds: nil
        },
        overrides
      )
    )
  end

  describe "apply_zoom_change/3 heat map and marker switch" do
    test "crossing up into marker zoom shows markers and starts history loading", %{socket: socket} do
      socket = update_assigns(socket, %{tracked_callsign: "", map_zoom: 9})

      result = DisplayManager.apply_zoom_change(socket, 8, 9)

      assert event_names(result) == ["show_markers"]
      assert result.assigns.historical_loading == true
    end

    test "crossing down into heat map zoom clears markers and shows the heat map", %{socket: socket} do
      socket =
        update_assigns(socket, %{
          tracked_callsign: "",
          map_zoom: 8,
          map_bounds: %{north: 90, south: -90, east: 180, west: -180}
        })

      result = DisplayManager.apply_zoom_change(socket, 9, 8)

      assert event_names(result) == ["clear_all_markers", "show_heat_map"]
    end

    test "a zoom change that does not cross the threshold pushes nothing", %{socket: socket} do
      socket = update_assigns(socket, %{tracked_callsign: "", map_zoom: 11})

      result = DisplayManager.apply_zoom_change(socket, 10, 11)

      assert push_events(result) == []
    end
  end

  describe "apply_zoom_change/3 tracked trail line" do
    test "entering the 9-10 band from client trails sends the trail line", %{socket: socket} do
      result = socket |> tracking_socket(10) |> DisplayManager.apply_zoom_change(11, 10)

      assert [["show_trail_line", %{callsign: "W5ISP-9", points: [%{lat: 30.123}]}]] = push_events(result)
    end

    test "entering the 9-10 band from heat map zoom sends the trail line once", %{socket: socket} do
      result = socket |> tracking_socket(9) |> DisplayManager.apply_zoom_change(8, 9)

      assert event_names(result) == ["show_markers", "add_markers", "show_trail_line"]
    end

    test "dropping into heat map zoom sends the trail line once", %{socket: socket} do
      result = socket |> tracking_socket(8) |> DisplayManager.apply_zoom_change(9, 8)

      assert event_names(result) == ["clear_all_markers", "show_trail_line"]
    end

    test "leaving the band for client trails clears the trail line", %{socket: socket} do
      result = socket |> tracking_socket(11) |> DisplayManager.apply_zoom_change(10, 11)

      assert push_events(result) == [["clear_trail_line", %{}]]
    end

    test "moving inside the band sends nothing", %{socket: socket} do
      result = socket |> tracking_socket(10) |> DisplayManager.apply_zoom_change(9, 10)

      assert push_events(result) == []
    end

    test "staying at the heat map cutoff sends nothing", %{socket: socket} do
      result = socket |> tracking_socket(8) |> DisplayManager.apply_zoom_change(8, 8)

      assert push_events(result) == []
    end

    test "staying below the heat map cutoff sends nothing", %{socket: socket} do
      result = socket |> tracking_socket(5) |> DisplayManager.apply_zoom_change(5, 5)

      assert push_events(result) == []
    end

    test "staying at client trail zoom sends nothing", %{socket: socket} do
      result = socket |> tracking_socket(12) |> DisplayManager.apply_zoom_change(12, 12)

      assert push_events(result) == []
    end

    test "moving from heat map zoom to client trail zoom clears the trail line once", %{socket: socket} do
      result = socket |> tracking_socket(12) |> DisplayManager.apply_zoom_change(8, 12)

      assert event_names(result) == ["show_markers", "add_markers", "clear_trail_line"]
    end

    test "an untracked view sends no trail line when entering the band", %{socket: socket} do
      socket = tracking_socket(socket, 10, %{tracked_callsign: ""})

      result = DisplayManager.apply_zoom_change(socket, 11, 10)

      assert push_events(result) == []
    end
  end

  describe "track_live_low_zoom/2" do
    defp live_packet(sender, id) do
      %{id: id, sender: sender, lat: 30.1, lon: -97.4, received_at: ~U[2024-01-01 10:00:00Z]}
    end

    test "stores a tracked station's packets and schedules one refresh in the band", %{socket: socket} do
      socket = tracking_socket(socket, 10, %{visible_packets: %{}})
      packets = [live_packet("W5ISP-9", "a"), live_packet("N0CALL", "b")]

      result = DisplayManager.track_live_low_zoom(socket, packets)

      assert Map.keys(result.assigns.historical_packets) == ["a"]
      assert is_integer(Process.read_timer(result.assigns.low_zoom_refresh_timer))
      Process.cancel_timer(result.assigns.low_zoom_refresh_timer)
    end

    test "treats a nil tracked callsign as untracked at heat map zoom", %{socket: socket} do
      socket = update_assigns(socket, %{tracked_callsign: nil, map_zoom: 8})

      result = DisplayManager.track_live_low_zoom(socket, [live_packet("N0CALL", "a")])

      assert is_integer(Process.read_timer(result.assigns.low_zoom_refresh_timer))
      Process.cancel_timer(result.assigns.low_zoom_refresh_timer)
    end

    test "untracked heat map zoom with packets schedules a refresh and stores nothing", %{socket: socket} do
      socket = update_assigns(socket, %{tracked_callsign: "", map_zoom: 8})

      result = DisplayManager.track_live_low_zoom(socket, [live_packet("N0CALL", "a")])

      assert result.assigns.historical_packets == %{}
      assert is_integer(Process.read_timer(result.assigns.low_zoom_refresh_timer))
      Process.cancel_timer(result.assigns.low_zoom_refresh_timer)
    end

    test "untracked heat map zoom with no packets schedules nothing", %{socket: socket} do
      socket = update_assigns(socket, %{tracked_callsign: "", map_zoom: 8})

      assert DisplayManager.track_live_low_zoom(socket, []) == socket
    end

    test "untracked band zoom is left alone", %{socket: socket} do
      socket = update_assigns(socket, %{tracked_callsign: "", map_zoom: 9})

      assert DisplayManager.track_live_low_zoom(socket, [live_packet("N0CALL", "a")]) == socket
    end

    test "tracked heat map zoom with only other stations' packets is left alone", %{socket: socket} do
      socket = tracking_socket(socket, 8, %{visible_packets: %{}})

      assert DisplayManager.track_live_low_zoom(socket, [live_packet("N0CALL", "a")]) == socket
    end

    test "does not schedule a second refresh while one is pending", %{socket: socket} do
      pending = make_ref()
      socket = tracking_socket(socket, 10, %{visible_packets: %{}, low_zoom_refresh_timer: pending})

      result = DisplayManager.track_live_low_zoom(socket, [live_packet("W5ISP-9", "a")])

      assert result.assigns.low_zoom_refresh_timer == pending
      assert Map.keys(result.assigns.historical_packets) == ["a"]
    end

    test "client trail zoom is left alone", %{socket: socket} do
      socket = tracking_socket(socket, 11, %{visible_packets: %{}})

      assert DisplayManager.track_live_low_zoom(socket, [live_packet("W5ISP-9", "a")]) == socket
    end
  end

  describe "refresh_low_zoom/1" do
    test "clears the timer and redraws the heat map at heat map zoom", %{socket: socket} do
      socket =
        update_assigns(socket, %{
          tracked_callsign: "",
          map_zoom: 8,
          map_bounds: %{north: 90, south: -90, east: 180, west: -180},
          low_zoom_refresh_timer: make_ref()
        })

      result = DisplayManager.refresh_low_zoom(socket)

      assert result.assigns.low_zoom_refresh_timer == nil
      assert event_names(result) == ["show_heat_map"]
    end

    test "redraws the tracked trail line in the band", %{socket: socket} do
      result = socket |> tracking_socket(10, %{low_zoom_refresh_timer: make_ref()}) |> DisplayManager.refresh_low_zoom()

      assert result.assigns.low_zoom_refresh_timer == nil
      assert event_names(result) == ["show_trail_line"]
    end

    test "does nothing in the band when nothing is tracked", %{socket: socket} do
      result = socket |> tracking_socket(10, %{tracked_callsign: ""}) |> DisplayManager.refresh_low_zoom()

      assert push_events(result) == []
    end

    test "does nothing at client trail zoom", %{socket: socket} do
      result = socket |> tracking_socket(11) |> DisplayManager.refresh_low_zoom()

      assert push_events(result) == []
    end
  end

  describe "reload_historical_packets/1" do
    test "requests a reload once the map is ready", %{socket: socket} do
      socket = update_assigns(socket, %{map_ready: true})

      assert ^socket = DisplayManager.reload_historical_packets(socket)
      assert_received :reload_historical_packets
    end

    test "does nothing before the map is ready", %{socket: socket} do
      socket = update_assigns(socket, %{map_ready: false})

      assert ^socket = DisplayManager.reload_historical_packets(socket)
      refute_received :reload_historical_packets
    end
  end

  describe "crossing_zoom_threshold?/2" do
    test "is true when rising from the cutoff zoom" do
      assert DisplayManager.crossing_zoom_threshold?(8, 9) == true
    end

    test "is true when falling to the cutoff zoom" do
      assert DisplayManager.crossing_zoom_threshold?(9, 8) == true
    end

    test "is true across the whole range" do
      assert DisplayManager.crossing_zoom_threshold?(1, 20) == true
      assert DisplayManager.crossing_zoom_threshold?(20, 1) == true
    end

    test "is false while staying at or below the cutoff" do
      assert DisplayManager.crossing_zoom_threshold?(8, 8) == false
      assert DisplayManager.crossing_zoom_threshold?(7, 8) == false
      assert DisplayManager.crossing_zoom_threshold?(8, 7) == false
    end

    test "is false while staying above the cutoff" do
      assert DisplayManager.crossing_zoom_threshold?(9, 9) == false
      assert DisplayManager.crossing_zoom_threshold?(9, 10) == false
      assert DisplayManager.crossing_zoom_threshold?(10, 9) == false
    end
  end

  describe "entering_marker_zoom?/2" do
    test "is true only when rising from the cutoff zoom" do
      assert DisplayManager.entering_marker_zoom?(8, 9) == true
      assert DisplayManager.entering_marker_zoom?(1, 20) == true
    end

    test "is false when falling or staying on one side" do
      assert DisplayManager.entering_marker_zoom?(9, 8) == false
      assert DisplayManager.entering_marker_zoom?(8, 8) == false
      assert DisplayManager.entering_marker_zoom?(9, 10) == false
      assert DisplayManager.entering_marker_zoom?(7, 8) == false
    end
  end

  describe "restrict_visible_to_tracked/1" do
    test "keeps only the tracked station and pushes a removal batch for the rest", %{socket: socket} do
      mine = tracked_packet()
      other = tracked_packet(%{id: "2", sender: "N0CALL", base_callsign: "N0CALL", ssid: nil})
      socket = tracking_socket(socket, 10, %{visible_packets: %{"W5ISP-9" => mine, "N0CALL" => other}})

      result = DisplayManager.restrict_visible_to_tracked(socket)

      assert result.assigns.visible_packets == %{"W5ISP-9" => mine}
      assert push_events(result) == [["remove_markers_batch", %{ids: ["N0CALL"]}]]
    end

    test "is a no-op when the callsign is the empty string", %{socket: socket} do
      socket = tracking_socket(socket, 10, %{tracked_callsign: ""})

      assert ^socket = DisplayManager.restrict_visible_to_tracked(socket)
    end

    test "is a no-op when the callsign is nil", %{socket: socket} do
      socket = tracking_socket(socket, 10, %{tracked_callsign: nil})

      assert ^socket = DisplayManager.restrict_visible_to_tracked(socket)
    end
  end

  describe "send_trail_line_for_tracked_callsign/1 edge cases" do
    test "the fallback marker is flagged as the most recent for its callsign", %{socket: socket} do
      old = tracked_packet(%{received_at: ~U[2024-01-01 07:00:00Z]})
      socket = tracking_socket(socket, 10, %{visible_packets: %{"W5ISP-9:1" => old}})

      result = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      assert [["add_markers", %{markers: [marker]}]] = Enum.filter(push_events(result), &(hd(&1) == "add_markers"))
      assert marker["is_most_recent_for_callsign"] == true
    end

    test "a packet with no sender is never chosen as the fallback marker", %{socket: socket} do
      senderless = tracked_packet(%{id: "9", received_at: ~U[2024-01-01 07:00:00Z]})
      senderless = Map.delete(senderless, :sender)
      socket = tracking_socket(socket, 10, %{visible_packets: %{"x" => senderless}})

      result = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      assert push_events(result) == [["clear_trail_line", %{}]]
    end

    test "a packet with no received_at is outside every trail window", %{socket: socket} do
      untimed = Map.delete(tracked_packet(), :received_at)
      socket = tracking_socket(socket, 10, %{visible_packets: %{"W5ISP-9:1" => untimed}})

      result = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      refute "show_trail_line" in event_names(result)
      assert "clear_trail_line" in event_names(result)
    end

    test "a naive received_at timestamp is accepted", %{socket: socket} do
      naive = tracked_packet(%{received_at: ~N[2024-01-01 10:00:00]})
      socket = tracking_socket(socket, 10, %{visible_packets: %{"W5ISP-9:1" => naive}})

      result = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      assert [["show_trail_line", %{points: [%{timestamp: "2024-01-01T10:00:00Z"}]}]] = push_events(result)
    end

    test "a packet flagged without position yields no point even with coordinates", %{socket: socket} do
      flagged = tracked_packet(%{has_position: false})
      socket = tracking_socket(socket, 10, %{visible_packets: %{"W5ISP-9:1" => flagged}})

      result = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      assert [["show_trail_line", %{points: []}]] = Enum.filter(push_events(result), &(hd(&1) == "show_trail_line"))
    end

    test "a packet with no latitude yields no point", %{socket: socket} do
      packet = tracked_packet(%{lat: nil})
      socket = tracking_socket(socket, 10, %{visible_packets: %{"W5ISP-9:1" => packet}})

      result = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      assert [["show_trail_line", %{points: []}]] = Enum.filter(push_events(result), &(hd(&1) == "show_trail_line"))
    end

    test "a packet with no longitude yields no point", %{socket: socket} do
      packet = tracked_packet(%{lon: nil})
      socket = tracking_socket(socket, 10, %{visible_packets: %{"W5ISP-9:1" => packet}})

      result = DisplayManager.send_trail_line_for_tracked_callsign(socket)

      assert [["show_trail_line", %{points: []}]] = Enum.filter(push_events(result), &(hd(&1) == "show_trail_line"))
    end
  end
end
