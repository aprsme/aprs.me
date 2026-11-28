defmodule AprsmeWeb.MapLive.LivePackets do
  @moduledoc """
  The live-packet pipeline for the map LiveView: `{:spatial_packet}` →
  visible_packets transitions → batched marker events.

  Owns what used to be split between `Index`'s `handle_info` clauses,
  `Index.process_packet_batch/2`, and all of `PacketProcessor`. Every step
  works on plain assigns maps so the pipeline is testable without a LiveView;
  only the final `push_event` calls touch the socket.

  The tracked-callsign sender check lives in exactly one place
  (`tracked_match?/2`), shared by the single-packet fallback path and the
  batch path — previously two clauses re-implemented it.
  """

  import Phoenix.Component, only: [assign: 2, assign: 3]

  alias Aprsme.GeoUtils
  alias AprsmeWeb.Live.Shared.BoundsUtils
  alias AprsmeWeb.Live.Shared.CoordinateUtils
  alias AprsmeWeb.Live.Shared.PacketUtils, as: SharedPacketUtils
  alias AprsmeWeb.Live.Shared.TrackedCallsign
  alias AprsmeWeb.MapLive.DataBuilder
  alias AprsmeWeb.MapLive.DisplayManager
  alias AprsmeWeb.MapLive.PacketBatcher
  alias Phoenix.LiveView
  alias Phoenix.LiveView.Socket

  @max_visible_packets 1000
  @last_update_interval_seconds 10
  @popup_refresh_interval_seconds 60

  @doc """
  Route one live packet: through the batcher when it is running, else through
  the single-packet path. Returns `{:noreply, socket}` for `handle_info`.
  """
  @spec handle_packet(map(), Socket.t()) :: {:noreply, Socket.t()}
  def handle_packet(packet, %{assigns: %{batcher_pid: batcher_pid}} = socket) when not is_nil(batcher_pid) do
    PacketBatcher.add_packet(batcher_pid, packet)
    {:noreply, socket}
  end

  def handle_packet(packet, socket) do
    {:noreply, apply_single(packet, socket)}
  end

  @doc """
  Process a `{:packet_batch, packets}` message end to end: per-packet
  visibility transitions, batched marker adds/removes, low-zoom tracking,
  and the `last_update_at` heartbeat. Returns `{:noreply, socket}`.
  """
  @spec handle_batch([map()], Socket.t()) :: {:noreply, Socket.t()}
  def handle_batch(packets, socket) do
    {socket, marker_data_list, removal_ids} = reduce_packets(packets, socket)

    socket =
      socket
      |> remove_markers_if_needed(removal_ids)
      |> maybe_assign_last_update()
      |> update_display_for_batch(marker_data_list)
      |> DisplayManager.track_live_low_zoom(packets)

    {:noreply, socket}
  end

  # The control panel shows last_update_at at one-minute resolution, so a
  # batch-driven assign on every flush (up to 10/second) only churns the diff.
  # Assign at most once every @last_update_interval_seconds.
  defp maybe_assign_last_update(socket) do
    now = System.monotonic_time(:second)
    last = socket.assigns[:last_update_recorded_at]

    if is_nil(last) or now - last >= @last_update_interval_seconds do
      socket
      |> stamp_last_update()
      |> assign(:last_update_recorded_at, now)
    else
      socket
    end
  end

  @doc """
  Reduce a list of packets through the visibility pipeline.

  Returns `{socket, [marker_data], [removed_callsign_key]}` — the lists are
  in reverse arrival order; callers that push them must reverse first
  (`send_marker_batch/2` does).
  """
  @spec reduce_packets([map()], Socket.t()) :: {Socket.t(), [map()], [String.t()]}
  def reduce_packets(packets, socket) do
    # Build marker/removal lists by prepending (O(1)) then reverse at the end.
    # Batch size is capped at 10, so the double-pass cost is negligible.
    Enum.reduce(packets, {socket, [], []}, fn packet, {acc_socket, markers, removals} ->
      {new_socket, marker_data, removed_id} = visibility_transition(packet, acc_socket)
      markers = if marker_data, do: [marker_data | markers], else: markers
      removals = if removed_id, do: [removed_id | removals], else: removals
      {new_socket, markers, removals}
    end)
  end

  @doc """
  The single-packet path (PacketBatcher fallback window): applies the same
  visibility transition as the batch path but pushes `new_packet` /
  `remove_marker` events immediately.
  """
  @spec apply_single(map(), Socket.t()) :: Socket.t()
  def apply_single(packet, socket) do
    socket =
      case visibility_transition(packet, socket) do
        {socket, nil, removed_id} when is_binary(removed_id) ->
          remove_marker_now(removed_id, socket)

        {socket, nil, nil} ->
          socket

        {socket, marker_data, _removed_id} ->
          push_marker_now(socket, marker_data)
      end

    # The single-packet path stamped last_update_at for every packet,
    # tracked or not — keep that heartbeat identical.
    stamp_last_update(socket)
  end

  # Stamp the heartbeat and move the render clock with it, so the age is
  # measured from the same instant and never reads from a stale `now`.
  defp stamp_last_update(socket) do
    utc_now = DateTime.utc_now()
    assign(socket, last_update_at: utc_now, now: utc_now)
  end

  # --- Visibility transition ---------------------------------------------------

  # The tracked-callsign gate shared by both packet paths. When nothing is
  # tracked every packet is eligible; otherwise only packets whose sender
  # matches the tracked callsign pass — and the tracked-latest assign is
  # updated to prefer positioned packets.
  @spec tracked_match?(Socket.t(), map()) :: {Socket.t(), boolean()}
  defp tracked_match?(socket, packet) do
    tracked = socket.assigns[:tracked_callsign]

    if tracked in [nil, ""] do
      {socket, true}
    else
      sender = SharedPacketUtils.get_packet_field(packet, :sender)

      # The map's tracked-callsign display uses the :exact variant: sender
      # must equal the tracked callsign after normalization.
      if Aprsme.Callsign.matches?(sender, tracked, :exact) do
        latest =
          TrackedCallsign.preferred_latest(
            socket.assigns[:tracked_callsign_latest_packet],
            packet
          )

        {assign(socket, :tracked_callsign_latest_packet, latest), true}
      else
        {socket, false}
      end
    end
  end

  @spec visibility_transition(map(), Socket.t()) :: {Socket.t(), map() | nil, String.t() | nil}
  defp visibility_transition(packet, socket) do
    {socket, eligible?} = tracked_match?(socket, packet)

    if eligible? do
      do_visibility_transition(packet, socket)
    else
      {socket, nil, nil}
    end
  end

  defp do_visibility_transition(packet, socket) do
    callsign_key = SharedPacketUtils.get_callsign_key(packet)

    if killed_packet?(packet) do
      # A kill packet removes the object/item marker rather than redrawing
      # it with a fresh timestamp.
      {assign(socket, :visible_packets, Map.delete(socket.assigns.visible_packets, callsign_key)), nil, callsign_key}
    else
      position_transition(packet, socket, callsign_key)
    end
  end

  defp killed_packet?(packet), do: SharedPacketUtils.get_packet_field(packet, :is_killed) == true

  defp position_transition(packet, socket, callsign_key) do
    {lat, lon, _data_extended} = CoordinateUtils.get_coordinates(packet)

    cond do
      is_nil(lat) or is_nil(lon) ->
        {socket, nil, nil}

      GeoUtils.bogus_position?(lat, lon) ->
        {socket, nil, nil}

      true ->
        in_bounds = within_bounds?(%{lat: lat, lon: lon}, socket.assigns.map_bounds)
        has_marker = Map.has_key?(socket.assigns.visible_packets, callsign_key)
        dispatch_visibility({in_bounds, has_marker}, packet, lat, lon, callsign_key, socket)
    end
  end

  # Out of bounds but has marker — remove state only, return the removed key
  # so the caller can batch all removals into one push_event
  defp dispatch_visibility({false, true}, _packet, _lat, _lon, callsign_key, socket) do
    {assign(socket, :visible_packets, Map.delete(socket.assigns.visible_packets, callsign_key)), nil, callsign_key}
  end

  # In bounds, no existing marker — add it
  defp dispatch_visibility({true, false}, packet, _lat, _lon, _callsign_key, socket) do
    {socket, marker_data} = prepare_packet_state(packet, socket)
    {socket, marker_data, nil}
  end

  # In bounds, existing marker — update if significant movement.
  defp dispatch_visibility({true, true}, packet, lat, lon, callsign_key, socket) do
    existing = socket.assigns.visible_packets[callsign_key]

    if moved_significantly?(existing, lat, lon) do
      {socket, marker_data} = prepare_packet_state(packet, socket)
      {socket, marker_data, nil}
    else
      {maybe_refresh_popup(socket, packet, callsign_key), nil, nil}
    end
  end

  defp dispatch_visibility(_, _packet, _lat, _lon, _callsign_key, socket) do
    {socket, nil, nil}
  end

  # The station did not move, so its marker stays put, but its telemetry may
  # have changed. Push an update_marker event so the popup reflects the newest
  # packet, throttled to once per station per minute.
  defp maybe_refresh_popup(socket, packet, callsign_key) do
    if popup_refresh_due?(socket, callsign_key) do
      {socket, marker_data} = prepare_packet_state(packet, socket)
      socket = record_popup_refresh(socket, callsign_key)

      case marker_data do
        nil -> socket
        _ -> LiveView.push_event(socket, "update_marker", Map.delete(marker_data, "convert_from"))
      end
    else
      assign(socket, :visible_packets, Map.put(socket.assigns.visible_packets, callsign_key, packet))
    end
  end

  defp popup_refresh_due?(socket, callsign_key) do
    case get_in(socket.assigns, [:popup_refresh_times, callsign_key]) do
      nil -> true
      last -> System.monotonic_time(:second) - last >= @popup_refresh_interval_seconds
    end
  end

  defp record_popup_refresh(socket, callsign_key) do
    times =
      socket.assigns
      |> Map.get(:popup_refresh_times, %{})
      |> Map.put(callsign_key, System.monotonic_time(:second))
      |> prune_refresh_times(Map.keys(socket.assigns.visible_packets))

    assign(socket, :popup_refresh_times, times)
  end

  defp prune_refresh_times(times, visible_keys) when map_size(times) > @max_visible_packets do
    Map.take(times, visible_keys)
  end

  defp prune_refresh_times(times, _visible_keys), do: times

  # A station's marker is moved only if we can compare the two coordinates AND
  # the delta exceeds the 20-meter significance threshold. Any missing/invalid
  # existing coordinate means "not a significant move" (keep existing marker).
  defp moved_significantly?(existing_packet, new_lat, new_lon) do
    case CoordinateUtils.get_coordinates(existing_packet) do
      {elat, elon, _} when is_number(elat) and is_number(elon) ->
        GeoUtils.significant_movement?(elat, elon, new_lat, new_lon, 20)

      _ ->
        false
    end
  end

  # Shared: updates visible_packets state and builds marker data.
  # When an existing visible packet for the same callsign is replaced,
  # the marker_data includes a "convert_from" key with the old callsign_key
  # so the JS can convert the old marker to a historical dot via O(1) lookup.
  defp prepare_packet_state(packet, socket) do
    callsign_key = SharedPacketUtils.get_callsign_key(packet)
    had_existing = Map.has_key?(socket.assigns.visible_packets, callsign_key)

    new_visible_packets =
      socket.assigns.visible_packets
      |> Map.put(callsign_key, packet)
      |> prune_if_over_cap()

    socket = assign(socket, :visible_packets, new_visible_packets)
    marker_data = build_marker_data(socket.assigns.map_zoom, packet, callsign_key, had_existing, socket)

    {socket, marker_data}
  end

  # Cap the visible-packets map at @max_visible_packets; pattern-match on
  # map_size so we only call the pruner when we're actually over the cap.
  defp prune_if_over_cap(packets) when map_size(packets) > @max_visible_packets do
    SharedPacketUtils.prune_oldest_packets(packets, @max_visible_packets)
  end

  defp prune_if_over_cap(packets), do: packets

  # At low zoom, we use the heatmap instead of individual markers, so no
  # marker_data is built at all.
  defp build_marker_data(zoom, _packet, _key, _had_existing, _socket) when zoom <= 8, do: nil

  defp build_marker_data(_zoom, packet, callsign_key, had_existing, socket) do
    case DataBuilder.build_packet_data(packet, true, get_locale(socket)) do
      nil -> nil
      data -> maybe_tag_convert_from(data, had_existing, callsign_key)
    end
  end

  defp maybe_tag_convert_from(data, true, callsign_key), do: Map.put(data, "convert_from", callsign_key)
  defp maybe_tag_convert_from(data, false, _callsign_key), do: data

  # --- Display -----------------------------------------------------------------

  # Single-packet path pushes immediately (PacketBatcher fallback only).
  defp remove_marker_now(callsign_key, socket) do
    LiveView.push_event(socket, "remove_marker", %{id: callsign_key})
  end

  defp push_marker_now(socket, marker_data) do
    # Strip convert_from — the single-packet JS handler uses its own scan logic.
    marker_data = Map.delete(marker_data, "convert_from")

    if socket.assigns.station_popup_open do
      LiveView.push_event(socket, "new_packet", Map.put(marker_data, :openPopup, false))
    else
      LiveView.push_event(socket, "new_packet", marker_data)
    end
  end

  defp remove_markers_if_needed(socket, []), do: socket

  defp remove_markers_if_needed(socket, removal_ids) do
    DisplayManager.remove_markers_batch(socket, removal_ids)
  end

  defp update_display_for_batch(socket, []), do: socket

  # PacketProcessor.build_marker_data returns nil when zoom <= 8, so by the time
  # marker_data_list is non-empty here, zoom is always > 8. Heat-map / trail-line
  # rendering for low-zoom packet batches happens inside the per-packet handler.
  defp update_display_for_batch(socket, marker_data_list), do: send_marker_batch(socket, marker_data_list)

  defp send_marker_batch(socket, marker_data_list) do
    reversed = Enum.reverse(marker_data_list)

    # Deduplicate by callsign_group — when multiple senders track the same
    # object (e.g. two stations reporting the same radiosonde), keep only
    # the most recent packet per group to avoid duplicate "current" markers.
    deduped =
      reversed
      |> Enum.reduce(%{}, fn marker, acc ->
        group = marker["callsign_group"] || marker["callsign"]
        Map.put(acc, group, marker)
      end)
      |> Map.values()

    # Send callsign_groups so the frontend can look up existing markers
    # via its callsignIndex (keyed by callsign_group, not by packet UUID)
    convert_to_historical =
      deduped
      |> Enum.map(fn m -> m["callsign_group"] || m["callsign"] end)
      |> Enum.filter(& &1)
      |> Enum.uniq()

    markers = prepare_markers_for_push(deduped, socket.assigns.station_popup_open)

    LiveView.push_event(socket, "new_packets", %{
      packets: markers,
      convert_to_historical: convert_to_historical
    })
  end

  defp prepare_markers_for_push(markers, popup_open?) do
    Enum.map(markers, fn data ->
      data = Map.delete(data, "convert_from")
      if popup_open?, do: Map.put(data, :openPopup, false), else: data
    end)
  end

  # --- Shared helpers ----------------------------------------------------------

  @doc """
  Expire packets older than `threshold` out of a `{key => packet}` map.

  Returns `{kept_map, [expired_keys]}` — the keys the caller should batch-remove
  from the client. Used by the 60s cleanup sweep.
  """
  @spec expire_packets(map(), any()) :: {map(), [term()]}
  def expire_packets(visible_packets, threshold) do
    Enum.reduce(visible_packets, {%{}, []}, fn {key, packet}, {kept_acc, expired_acc} ->
      if SharedPacketUtils.packet_within_time_threshold?(packet, threshold) do
        {Map.put(kept_acc, key, packet), expired_acc}
      else
        {kept_acc, [key | expired_acc]}
      end
    end)
  end

  defp within_bounds?(coords, bounds) do
    BoundsUtils.within_bounds?(coords, bounds)
  end

  defp get_locale(socket) do
    Map.get(socket.assigns, :locale, "en")
  end
end
