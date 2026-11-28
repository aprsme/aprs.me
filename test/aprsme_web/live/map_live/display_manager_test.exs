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
end
