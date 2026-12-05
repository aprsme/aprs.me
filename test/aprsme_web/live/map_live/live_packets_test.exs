defmodule AprsmeWeb.MapLive.LivePacketsTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.MapLive.LivePackets

  defp build_socket(assigns \\ %{}) do
    defaults = %{
      map_bounds: %{north: 34.0, south: 32.0, east: -95.0, west: -97.0},
      visible_packets: %{},
      map_zoom: 10,
      historical_packets: %{},
      station_popup_open: false,
      locale: "en",
      tracked_callsign: "",
      tracked_callsign_latest_packet: nil
    }

    merged = Map.merge(defaults, assigns)

    %Phoenix.LiveView.Socket{
      assigns: Map.put(merged, :__changed__, %{}),
      private: %{live_temp: %{}}
    }
  end

  defp build_packet(overrides \\ %{}) do
    Map.merge(
      %{
        id: "test-packet-1",
        sender: "K5GVL-10",
        base_callsign: "K5GVL",
        ssid: "10",
        lat: 33.1,
        lon: -96.5,
        symbol_table_id: "/",
        symbol_code: "-",
        comment: "Test station",
        received_at: DateTime.utc_now()
      },
      overrides
    )
  end

  # reduce_packets/3 is the batch-path equivalent of the old
  # PacketProcessor.process_packet_for_marker_data/2: same visibility
  # transition, but marker data and removals come back as lists.
  defp marker_result(packet, socket) do
    {socket, markers, removals} = LivePackets.reduce_packets([packet], socket)
    {socket, List.first(markers), List.first(removals)}
  end

  describe "reduce_packets/3 (was process_packet_for_marker_data)" do
    test "returns marker data for in-bounds packet at marker zoom level" do
      socket = build_socket()
      packet = build_packet()

      {updated_socket, marker_data, _removed} = marker_result(packet, socket)

      assert %{"id" => _} = marker_data
      assert %{assigns: %{visible_packets: visible}} = updated_socket
      assert map_size(visible) == 1
    end

    test "returns nil marker data for out-of-bounds packet" do
      socket = build_socket()
      # Packet outside the bounds (north: 34, south: 32, east: -95, west: -97)
      packet = build_packet(%{lat: 40.0, lon: -80.0})

      {updated_socket, marker_data, _removed} = marker_result(packet, socket)

      assert marker_data == nil
      assert %{assigns: %{visible_packets: visible}} = updated_socket
      assert visible == %{}
    end

    test "returns nil marker data for a known no-GPS-fix default position" do
      # Bounds covering the D-STAR default position 50.000, -3.000.
      socket = build_socket(%{map_bounds: %{north: 51.0, south: 49.0, east: -2.0, west: -4.0}})
      packet = build_packet(%{lat: 50.0, lon: -3.0})

      {updated_socket, marker_data, _removed} = marker_result(packet, socket)

      assert marker_data == nil
      assert updated_socket.assigns.visible_packets == %{}
    end

    test "returns nil marker data for packet with nil coordinates" do
      socket = build_socket()
      packet = build_packet(%{lat: nil, lon: nil})

      {updated_socket, marker_data, _removed} = marker_result(packet, socket)

      assert marker_data == nil
      assert %{assigns: %{visible_packets: visible}} = updated_socket
      assert visible == %{}
    end

    test "returns nil marker data in heat map mode (zoom <= 8)" do
      socket = build_socket(%{map_zoom: 7})
      packet = build_packet()

      {_updated_socket, marker_data, _removed} = marker_result(packet, socket)

      assert marker_data == nil
    end

    test "returns convert_from when replacing an existing visible packet" do
      first_packet = build_packet(%{id: "packet-1", lat: 33.1, lon: -96.5})
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => first_packet}})

      # Second packet for same callsign has a different packet ID but should still
      # replace the existing marker for that station.
      second_packet = build_packet(%{id: "packet-2", lat: 33.2, lon: -96.4})

      {_updated_socket, marker_data, _removed} = marker_result(second_packet, socket)

      assert %{"convert_from" => "K5GVL-10"} = marker_data
    end

    test "returns nil convert_from for first packet from a callsign" do
      socket = build_socket()
      packet = build_packet()

      {_updated_socket, marker_data, _removed} = marker_result(packet, socket)

      assert %{"id" => _} = marker_data
      refute Map.has_key?(marker_data, "convert_from")
    end

    test "returns removed callsign key when out-of-bounds packet had existing marker" do
      # Set up socket with an existing visible packet
      existing_packet = build_packet(%{id: "packet-1", lat: 33.1, lon: -96.5})
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => existing_packet}})

      # New packet from same callsign is out of bounds
      out_of_bounds_packet = build_packet(%{id: "packet-2", lat: 40.0, lon: -80.0})

      {updated_socket, marker_data, removed_id} = marker_result(out_of_bounds_packet, socket)

      assert marker_data == nil
      assert removed_id == "K5GVL-10"
      # The marker should be removed from visible_packets
      assert %{assigns: %{visible_packets: visible}} = updated_socket
      refute Map.has_key?(visible, "K5GVL-10")
    end

    test "killed packet removes the existing marker instead of redrawing it" do
      existing = build_packet(%{id: "packet-1"})
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => existing}})
      kill = build_packet(%{id: "packet-2", is_killed: true})

      {updated_socket, marker_data, removed_id} = marker_result(kill, socket)

      assert marker_data == nil
      assert removed_id == "K5GVL-10"
      assert %{assigns: %{visible_packets: visible}} = updated_socket
      refute Map.has_key?(visible, "K5GVL-10")
    end

    test "killed object packet removes the marker keyed by object name" do
      existing = build_packet(%{id: "packet-1", object_name: "MYOBJECT"})
      socket = build_socket(%{visible_packets: %{"MYOBJECT" => existing}})
      kill = build_packet(%{id: "packet-2", sender: "OWNER", object_name: "MYOBJECT", is_object: true, is_killed: true})

      {_updated_socket, marker_data, removed_id} = marker_result(kill, socket)

      assert marker_data == nil
      assert removed_id == "MYOBJECT"
    end

    test "returns nil removed_id for normal in-bounds packets" do
      socket = build_socket()
      packet = build_packet()

      {_updated_socket, _marker_data, removed_id} = marker_result(packet, socket)

      assert removed_id == nil
    end

    test "keeps one visible packet per station even when packet IDs change" do
      first_packet = build_packet(%{id: "packet-1", lat: 33.1, lon: -96.5})
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => first_packet}})
      second_packet = build_packet(%{id: "packet-2", lat: 33.2, lon: -96.4})

      {updated_socket, marker_data, _removed_id} = marker_result(second_packet, socket)

      assert marker_data["convert_from"] == "K5GVL-10"
      assert %{assigns: %{visible_packets: visible}} = updated_socket
      assert Map.keys(visible) == ["K5GVL-10"]
      assert visible["K5GVL-10"].id == "packet-2"
    end

    test "skips marker update when movement is below significance threshold" do
      # ~1m move — well below the 20m threshold LivePackets uses.
      existing = build_packet(%{id: "packet-1", lat: 33.10000, lon: -96.50000})
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => existing}})
      tiny_move = build_packet(%{id: "packet-2", lat: 33.10001, lon: -96.50000})

      {updated_socket, marker_data, removed_id} = marker_result(tiny_move, socket)

      assert marker_data == nil
      assert removed_id == nil
      # State is still updated silently so the newest packet is stored.
      assert %{assigns: %{visible_packets: visible}} = updated_socket
      assert visible["K5GVL-10"].id == "packet-2"
    end

    test "emits a marker when movement exceeds significance threshold" do
      existing = build_packet(%{id: "packet-1", lat: 33.10, lon: -96.50})
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => existing}})
      # ~0.03° ≈ 3 km — far above the threshold.
      big_move = build_packet(%{id: "packet-2", lat: 33.13, lon: -96.53})

      {_updated_socket, marker_data, _} = marker_result(big_move, socket)

      assert %{"id" => _} = marker_data
    end

    test "treats invalid existing coordinates as 'not moved' — no marker emitted" do
      existing_bad = build_packet(%{id: "packet-1", lat: nil, lon: nil})
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => existing_bad}})
      incoming = build_packet(%{id: "packet-2", lat: 33.11, lon: -96.51})

      {updated_socket, marker_data, _} = marker_result(incoming, socket)

      # No significant-move decision possible → replace silently (no marker emitted).
      assert marker_data == nil
      assert %{assigns: %{visible_packets: visible}} = updated_socket
      assert visible["K5GVL-10"].id == "packet-2"
    end

    test "tracked callsign filters out non-matching senders" do
      socket = build_socket(%{tracked_callsign: "OTHER-9"})
      packet = build_packet()

      {updated_socket, marker_data, removed_id} = marker_result(packet, socket)

      assert marker_data == nil
      assert removed_id == nil
      assert updated_socket.assigns.visible_packets == %{}
    end

    test "tracked callsign admits matching sender and records latest packet" do
      socket = build_socket(%{tracked_callsign: "K5GVL-10"})
      packet = build_packet()

      {updated_socket, marker_data, _} = marker_result(packet, socket)

      assert %{"id" => _} = marker_data
      assert updated_socket.assigns.tracked_callsign_latest_packet == packet
    end
  end

  describe "apply_single/2 (was process_packet_for_display)" do
    test "leaves visible_packets untouched when the packet has no coordinates" do
      socket = build_socket()
      packet = build_packet(%{lat: nil, lon: nil})

      new_socket = LivePackets.apply_single(packet, socket)

      assert %{assigns: %{visible_packets: visible}} = new_socket
      assert visible == %{}
    end

    test "removes only the out-of-bounds station's marker" do
      existing = build_packet()

      socket =
        build_socket(%{visible_packets: %{"K5GVL-10" => existing, "OTHER-1" => existing}})

      out_of_bounds = build_packet(%{lat: 40.0, lon: -80.0})

      new_socket = LivePackets.apply_single(out_of_bounds, socket)

      assert %{assigns: %{visible_packets: visible}} = new_socket
      refute Map.has_key?(visible, "K5GVL-10")
      assert Map.has_key?(visible, "OTHER-1")
    end

    test "updates last_update_at and adds the marker to visible_packets" do
      socket = build_socket()
      packet = build_packet()

      before = DateTime.utc_now()
      new_socket = LivePackets.apply_single(packet, socket)

      assert %{assigns: %{last_update_at: last_update, visible_packets: visible}} = new_socket
      assert DateTime.compare(last_update, before) in [:gt, :eq]
      assert Map.has_key?(visible, "K5GVL-10")
    end

    test "leaves state mostly intact for out-of-bounds packets" do
      socket = build_socket()
      packet = build_packet(%{lat: 50.0, lon: -50.0})

      new_socket = LivePackets.apply_single(packet, socket)

      assert %{assigns: %{visible_packets: visible, last_update_at: last_update}} = new_socket
      refute Map.has_key?(visible, "K5GVL-10")
      assert %DateTime{} = last_update
    end

    test "adds the marker to visible_packets at marker zoom" do
      socket = build_socket(%{map_zoom: 12})
      packet = build_packet()

      new_socket = LivePackets.apply_single(packet, socket)

      assert %{assigns: %{visible_packets: visible}} = new_socket
      assert Map.has_key?(visible, "K5GVL-10")
    end

    test "moving an existing in-bounds marker by < threshold keeps the existing visible packet" do
      existing_packet = build_packet()
      visible = %{"K5GVL-10" => existing_packet}
      socket = build_socket(%{visible_packets: visible})

      # New packet at almost the same coordinates as the existing one — well
      # under the significance threshold.
      tiny_move = build_packet(%{lat: 33.10001, lon: -96.50001})

      new_socket = LivePackets.apply_single(tiny_move, socket)

      # State updates with the new packet but the marker was not re-pushed.
      assert %{assigns: %{visible_packets: visible}} = new_socket
      assert Map.has_key?(visible, "K5GVL-10")
    end

    test "moving an existing in-bounds marker by a significant amount triggers full handling" do
      existing_packet = build_packet()
      visible = %{"K5GVL-10" => existing_packet}
      socket = build_socket(%{visible_packets: visible})

      # New packet ~5km north — clearly significant movement.
      big_move = build_packet(%{lat: 33.15, lon: -96.5})

      new_socket = LivePackets.apply_single(big_move, socket)
      assert %{assigns: %{visible_packets: visible}} = new_socket
      assert Map.has_key?(visible, "K5GVL-10")
    end
  end

  describe "handle_batch/2" do
    test "processes a batch end to end and stamps last_update_at" do
      socket = build_socket()
      packets = [build_packet(%{id: "p1"}), build_packet(%{id: "p2", sender: "OTHER-1", lat: 33.2, lon: -96.4})]

      {:noreply, new_socket} = LivePackets.handle_batch(packets, socket)

      assert %{assigns: %{last_update_at: %DateTime{}, visible_packets: visible}} = new_socket
      assert map_size(visible) == 2
    end

    test "skips packets from non-matching senders when a callsign is tracked" do
      socket = build_socket(%{tracked_callsign: "K5GVL-10"})

      packets = [
        build_packet(%{id: "p1", sender: "K5GVL-10"}),
        build_packet(%{id: "p2", sender: "OTHER-1", lat: 33.2, lon: -96.4})
      ]

      {:noreply, new_socket} = LivePackets.handle_batch(packets, socket)

      assert %{assigns: %{visible_packets: visible}} = new_socket
      assert map_size(visible) == 1
      assert Map.has_key?(visible, "K5GVL-10")
    end
  end

  describe "handle_batch/2 last_update_at" do
    test "assigns last_update_at at most once per interval across many batches" do
      socket = build_socket()
      packet = build_packet()

      {:noreply, socket} = LivePackets.handle_batch([packet], socket)
      assert %DateTime{} = first = socket.assigns.last_update_at

      socket =
        Enum.reduce(1..19, socket, fn _i, s ->
          {:noreply, s2} = LivePackets.handle_batch([packet], s)
          s2
        end)

      assert socket.assigns.last_update_at == first
    end
  end

  describe "expire_packets/2" do
    test "keeps packets inside the threshold and returns expired keys" do
      fresh = build_packet(%{id: "fresh", received_at: DateTime.utc_now()})
      old = build_packet(%{id: "old", received_at: DateTime.shift(DateTime.utc_now(), hour: -1)})

      visible = %{"FRESH-1" => fresh, "OLD-1" => old}
      threshold = DateTime.shift(DateTime.utc_now(), minute: -30)

      {kept, expired} = LivePackets.expire_packets(visible, threshold)

      assert Map.keys(kept) == ["FRESH-1"]
      assert expired == ["OLD-1"]
    end
  end

  describe "unmoved station popup refresh" do
    test "an unmoved packet pushes update_marker with the new popup, once per minute" do
      socket = build_socket()
      {socket, _markers, _removals} = marker_result(build_packet(), socket)

      second = build_packet(%{id: "test-packet-2", comment: "temp 72"})
      {socket, markers, _removals} = LivePackets.reduce_packets([second], socket)

      # No new marker goes into the batch, but the client gets an update event.
      refute Enum.any?(markers)

      events = get_in(socket.private, [:live_temp, :push_events]) || []

      assert Enum.any?(events, fn
               ["update_marker", data] -> is_binary(data["popup"]) and data["popup"] =~ "temp 72"
               _ -> false
             end)

      # The payload id is freshly minted, so the client resolves the station's
      # existing marker through its callsign group instead.
      assert Enum.any?(events, fn
               ["update_marker", data] -> is_binary(data["callsign_group"]) and data["callsign_group"] != ""
               _ -> false
             end)

      # A third unmoved packet inside the throttle window pushes nothing.
      third = build_packet(%{id: "test-packet-3", comment: "temp 73"})
      {socket, _markers, _removals} = LivePackets.reduce_packets([third], socket)

      events = get_in(socket.private, [:live_temp, :push_events]) || []

      refute Enum.any?(events, fn
               ["update_marker", data] -> is_binary(data["popup"]) and data["popup"] =~ "temp 73"
               _ -> false
             end)
    end
  end

  # push_event/3 stores [event, payload] pairs in socket.private.live_temp.
  defp pushed(socket, event) do
    (get_in(socket.private, [:live_temp, :push_events]) || [])
    |> Enum.filter(&match?([^event, _], &1))
    |> Enum.map(fn [_event, payload] -> payload end)
  end

  describe "marker data" do
    test "builds the marker as the most recent position of its callsign" do
      {_socket, marker_data, _removed} = marker_result(build_packet(), build_socket())

      assert marker_data["is_most_recent_for_callsign"] == true
    end
  end

  describe "packets with a single missing coordinate" do
    test "a packet with a latitude but no longitude leaves an existing marker alone" do
      existing = build_packet()
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => existing}})

      {new_socket, marker_data, removed} = marker_result(build_packet(%{id: "half-1", lon: nil}), socket)

      assert marker_data == nil
      assert removed == nil
      assert new_socket.assigns.visible_packets == %{"K5GVL-10" => existing}
    end

    test "a packet with a longitude but no latitude leaves an existing marker alone" do
      existing = build_packet()
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => existing}})

      {new_socket, marker_data, removed} = marker_result(build_packet(%{id: "half-2", lat: nil}), socket)

      assert marker_data == nil
      assert removed == nil
      assert new_socket.assigns.visible_packets == %{"K5GVL-10" => existing}
    end
  end

  describe "handle_batch/2 last_update_at throttle" do
    test "stamps again once the interval has fully elapsed" do
      recorded = System.monotonic_time(:second) - 10
      socket = build_socket(%{last_update_recorded_at: recorded})

      {:noreply, new_socket} = LivePackets.handle_batch([build_packet()], socket)

      assert %DateTime{} = new_socket.assigns.last_update_at
      assert new_socket.assigns.last_update_recorded_at > recorded
    end

    test "does not stamp while the interval is still running" do
      recorded = System.monotonic_time(:second) - 5
      socket = build_socket(%{last_update_recorded_at: recorded})

      {:noreply, new_socket} = LivePackets.handle_batch([build_packet()], socket)

      refute Map.has_key?(new_socket.assigns, :last_update_at)
      assert new_socket.assigns.last_update_recorded_at == recorded
    end

    test "does not stamp when the last stamp is in the future" do
      recorded = System.monotonic_time(:second) + 100
      socket = build_socket(%{last_update_recorded_at: recorded})

      {:noreply, new_socket} = LivePackets.handle_batch([build_packet()], socket)

      refute Map.has_key?(new_socket.assigns, :last_update_at)
    end
  end

  describe "popup refresh throttle for an unmoved station" do
    setup do
      existing = build_packet()
      %{existing: existing, repeat: build_packet(%{id: "refresh-2", comment: "fresh popup"})}
    end

    defp socket_refreshed_ago(existing, seconds) do
      build_socket(%{
        visible_packets: %{"K5GVL-10" => existing},
        popup_refresh_times: %{"K5GVL-10" => System.monotonic_time(:second) - seconds}
      })
    end

    test "refreshes once the full interval has elapsed", %{existing: existing, repeat: repeat} do
      {socket, _markers, _removals} = LivePackets.reduce_packets([repeat], socket_refreshed_ago(existing, 60))

      assert [%{"popup" => popup}] = pushed(socket, "update_marker")
      assert popup =~ "fresh popup"
    end

    test "refreshes when the last refresh is long past", %{existing: existing, repeat: repeat} do
      {socket, _markers, _removals} = LivePackets.reduce_packets([repeat], socket_refreshed_ago(existing, 600))

      assert [%{"popup" => _}] = pushed(socket, "update_marker")
    end

    test "does not refresh inside the interval and stores the newest packet", %{existing: existing, repeat: repeat} do
      {socket, _markers, _removals} = LivePackets.reduce_packets([repeat], socket_refreshed_ago(existing, 30))

      assert pushed(socket, "update_marker") == []
      assert socket.assigns.visible_packets["K5GVL-10"] == repeat
    end
  end

  describe "apply_single/2 pushed events" do
    test "new_packet drops convert_from and carries no openPopup flag when no popup is open" do
      socket = build_socket(%{visible_packets: %{"K5GVL-10" => build_packet()}})

      new_socket = LivePackets.apply_single(build_packet(%{id: "far-1", lat: 33.15}), socket)

      assert [payload] = pushed(new_socket, "new_packet")
      assert payload["callsign"] == "K5GVL-10"
      refute Map.has_key?(payload, "convert_from")
      refute Map.has_key?(payload, :openPopup)
    end

    test "new_packet sets openPopup to false when a station popup is open" do
      socket = build_socket(%{station_popup_open: true})

      new_socket = LivePackets.apply_single(build_packet(), socket)

      assert [payload] = pushed(new_socket, "new_packet")
      assert payload[:openPopup] == false
    end
  end

  describe "handle_batch/2 pushed new_packets event" do
    defp batch_socket(popup_open?) do
      build_socket(%{station_popup_open: popup_open?, visible_packets: %{"K5GVL-10" => build_packet()}})
    end

    test "strips convert_from and leaves openPopup unset when no popup is open" do
      {:noreply, socket} = LivePackets.handle_batch([build_packet(%{id: "far-2", lat: 33.15})], batch_socket(false))

      assert [%{packets: [marker], convert_to_historical: ["K5GVL-10"]}] = pushed(socket, "new_packets")
      assert marker["callsign"] == "K5GVL-10"
      refute Map.has_key?(marker, "convert_from")
      refute Map.has_key?(marker, :openPopup)
    end

    test "sets openPopup to false on every marker when a popup is open" do
      {:noreply, socket} = LivePackets.handle_batch([build_packet(%{id: "far-3", lat: 33.15})], batch_socket(true))

      assert [%{packets: [marker]}] = pushed(socket, "new_packets")
      assert marker[:openPopup] == false
      refute Map.has_key?(marker, "convert_from")
    end
  end
end
