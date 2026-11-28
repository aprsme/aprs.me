defmodule AprsmeWeb.MapLive.DisplayManager do
  @moduledoc """
  Handles heat maps, markers, and zoom threshold display logic.
  """

  import Phoenix.Component, only: [assign: 3]

  alias Aprsme.Callsign
  alias Aprsme.Packets.Clustering
  alias AprsmeWeb.Live.Shared.BoundsUtils
  alias AprsmeWeb.Live.Shared.CoordinateUtils
  alias AprsmeWeb.Live.Shared.PacketUtils
  alias AprsmeWeb.MapLive.DataBuilder
  alias AprsmeWeb.MapLive.HistoricalLoader
  alias Phoenix.LiveView
  alias Phoenix.LiveView.Socket

  # Zoom level at or below which the map switches to heat map mode
  @heat_map_max_zoom 8

  @doc """
  Handle zoom threshold crossing between heat map and marker modes.
  When tracking a callsign at low zoom, show trail line instead of heat map.
  """
  @spec handle_zoom_threshold_crossing(Socket.t(), integer()) :: Socket.t()
  def handle_zoom_threshold_crossing(socket, zoom) do
    if zoom <= @heat_map_max_zoom do
      # Switching to low zoom mode
      socket = LiveView.push_event(socket, "clear_all_markers", %{})

      low_zoom_display(socket)
    else
      # Switching to markers
      trigger_marker_display(socket)
    end
  end

  @doc """
  Apply every display change a move from `old_zoom` to `new_zoom` implies:
  the heat-map/marker switch at the cutoff, and the tracked trail line in the
  9-10 band.

  This is the single place that decides what a zoom change does, whatever
  caused it — the user zooming (the client's `update_map_state`), Locate, a
  `set_location`, or URL navigation. The caller assigns `map_zoom`; run this
  with the zoom from *before* that change so a crossing is still visible.
  """
  @spec apply_zoom_change(Socket.t(), integer(), integer()) :: Socket.t()
  def apply_zoom_change(socket, old_zoom, new_zoom) do
    socket =
      if crossing_zoom_threshold?(old_zoom, new_zoom) do
        handle_zoom_threshold_crossing(socket, new_zoom)
      else
        socket
      end

    sync_trail_line_for_zoom(socket, old_zoom, new_zoom)
  end

  # Zooms 9-10 sit between the heat-map cutoff (<= 8, where the trail line
  # is already sent) and client-side trails (>= 11). With unclustered
  # tracked markers the server trail line carries the full track in that
  # band: send it on entry, clear it when client trails take over.
  defp sync_trail_line_for_zoom(socket, old_zoom, zoom) do
    cond do
      socket.assigns.tracked_callsign == "" ->
        socket

      zoom > @heat_map_max_zoom and zoom < 11 and (old_zoom >= 11 or old_zoom <= @heat_map_max_zoom) ->
        send_trail_line_for_tracked_callsign(socket)

      zoom >= 11 and old_zoom < 11 ->
        LiveView.push_event(socket, "clear_trail_line", %{})

      true ->
        socket
    end
  end

  @doc """
  What the map shows at heat-map zooms (<= 8): the tracked station's trail line
  while a callsign is tracked, the heat map otherwise. Heat-map mode must not
  paint over a followed station's track.
  """
  @spec low_zoom_display(Socket.t()) :: Socket.t()
  def low_zoom_display(socket) do
    if (socket.assigns.tracked_callsign || "") == "" do
      send_heat_map_for_current_bounds(socket)
    else
      send_trail_line_for_tracked_callsign(socket)
    end
  end

  # At most one low-zoom refresh per view per interval, however many packets
  # arrive: the heat-map query and the trail line are rebuilt from the whole
  # stored set, so doing it per batch would cost far more than it shows.
  @low_zoom_refresh_ms 5_000

  @doc """
  Called for each batch of live packets. Below the client-trail zoom the map
  draws the heat map (<= 8, untracked) or the tracked trail line (< 11,
  tracked) from server-side data; the live packets must reach that data and
  schedule one coalesced redraw, or the display only changes when the user
  pans.
  """
  @spec track_live_low_zoom(Socket.t(), [map()]) :: Socket.t()
  def track_live_low_zoom(%{assigns: %{map_zoom: zoom}} = socket, packets) when zoom < 11 do
    tracked = socket.assigns.tracked_callsign || ""
    tracked_packets = tracked_live_packets(packets, tracked)

    cond do
      tracked_packets != [] ->
        socket |> HistoricalLoader.store_historical(tracked_packets) |> schedule_low_zoom_refresh()

      tracked == "" and zoom <= @heat_map_max_zoom and packets != [] ->
        schedule_low_zoom_refresh(socket)

      true ->
        socket
    end
  end

  def track_live_low_zoom(socket, _packets), do: socket

  @doc """
  Redraw the low-zoom display; the `:low_zoom_refresh` timer calls this.
  """
  @spec refresh_low_zoom(Socket.t()) :: Socket.t()
  def refresh_low_zoom(socket) do
    socket = assign(socket, :low_zoom_refresh_timer, nil)
    zoom = socket.assigns.map_zoom

    cond do
      zoom <= @heat_map_max_zoom -> low_zoom_display(socket)
      zoom < 11 and (socket.assigns.tracked_callsign || "") != "" -> send_trail_line_for_tracked_callsign(socket)
      true -> socket
    end
  end

  defp schedule_low_zoom_refresh(socket) do
    if socket.assigns[:low_zoom_refresh_timer] do
      socket
    else
      timer = Process.send_after(self(), :low_zoom_refresh, @low_zoom_refresh_ms)
      assign(socket, :low_zoom_refresh_timer, timer)
    end
  end

  defp tracked_live_packets(_packets, ""), do: []

  defp tracked_live_packets(packets, tracked) do
    Enum.filter(packets, fn packet ->
      sender = PacketUtils.get_packet_field(packet, :sender)
      Callsign.matches?(sender, tracked, :exact)
    end)
  end

  @doc """
  Reload historical data for the current viewport. Used when something other
  than the viewport changed what the history should contain (the tracked
  callsign). A no-op until the client map is ready.
  """
  @spec reload_historical_packets(Socket.t()) :: Socket.t()
  def reload_historical_packets(socket) do
    if socket.assigns[:map_ready] do
      send(self(), :reload_historical_packets)
    end

    socket
  end

  @doc """
  Check if zoom level crosses the threshold between heat map and marker modes.
  """
  @spec crossing_zoom_threshold?(integer(), integer()) :: boolean()
  def crossing_zoom_threshold?(old_zoom, new_zoom) do
    (old_zoom <= @heat_map_max_zoom and new_zoom > @heat_map_max_zoom) or
      (old_zoom > @heat_map_max_zoom and new_zoom <= @heat_map_max_zoom)
  end

  @doc """
  Check if a zoom change crosses from heat-map mode into marker mode. Only
  this direction reloads history in `apply_zoom_change/3`; the downward
  crossing redraws the heat map from the data already held.
  """
  @spec entering_marker_zoom?(integer(), integer()) :: boolean()
  def entering_marker_zoom?(old_zoom, new_zoom) do
    old_zoom <= @heat_map_max_zoom and new_zoom > @heat_map_max_zoom
  end

  @doc """
  Send heat map data for current bounds.
  """
  @spec send_heat_map_for_current_bounds(Socket.t()) :: Socket.t()
  def send_heat_map_for_current_bounds(socket) do
    # Get all packets within current bounds
    all_packets =
      Map.values(socket.assigns.visible_packets) ++
        Map.values(socket.assigns.historical_packets)

    # Filter by bounds
    filtered_packets =
      all_packets
      |> BoundsUtils.filter_packets_by_bounds(socket.assigns.map_bounds)
      |> Enum.uniq_by(fn packet ->
        PacketUtils.get_packet_field(packet, :id)
      end)

    send_heat_map_for_packets(socket, filtered_packets)
  end

  @spec send_heat_map_for_packets(Socket.t(), list()) :: Socket.t()
  defp send_heat_map_for_packets(socket, packets) do
    # Get clustering data
    case Clustering.cluster_packets(packets, socket.assigns.map_zoom) do
      {:heat_map, heat_points} ->
        LiveView.push_event(socket, "show_heat_map", %{heat_points: heat_points})

      {:raw_packets, _packets} ->
        # Shouldn't happen at zoom <= 8, but handle it anyway
        socket
    end
  end

  @doc """
  Send trail line data for tracked callsign.
  Connects all position points chronologically, regardless of distance.
  """
  @spec send_trail_line_for_tracked_callsign(Socket.t()) :: Socket.t()
  def send_trail_line_for_tracked_callsign(socket) do
    callsign = socket.assigns.tracked_callsign
    threshold = socket.assigns.packet_age_threshold

    packets =
      trail_packets_for_callsign(
        socket.assigns.visible_packets,
        socket.assigns.historical_packets,
        callsign,
        threshold
      )

    if packets == [] do
      # Nothing to draw for this callsign: clear any line left over from the
      # previously tracked station, then keep the station itself visible.
      socket
      |> LiveView.push_event("clear_trail_line", %{})
      |> show_last_packet_for_tracked_callsign(callsign)
    else
      push_trail_line(socket, callsign, packets)
    end
  end

  # With no packet inside the trail window the line cannot represent the
  # station at all, which would leave a blank map under a tracked callsign.
  # The docs promise the last received packet is always shown, so fall back
  # to a marker for the newest positioned packet at any age. Packets without
  # a real position (status, message) are skipped so they cannot mask an
  # older drawable one. The marker gets a stable per-station id so repeated
  # refreshes update it in place instead of stacking new markers.
  defp show_last_packet_for_tracked_callsign(socket, callsign) do
    last_packet =
      (Map.values(socket.assigns.visible_packets) ++ Map.values(socket.assigns.historical_packets))
      |> Enum.filter(fn packet ->
        case PacketUtils.get_packet_field(packet, :sender) do
          nil -> false
          sender -> Callsign.matches?(sender, callsign, :exact) and CoordinateUtils.has_position_data?(packet)
        end
      end)
      |> Enum.max_by(&packet_timestamp/1, fn -> nil end)

    case last_packet do
      nil ->
        socket

      packet ->
        markers =
          %{callsign => packet}
          |> DataBuilder.build_packet_data_list_from_map(true, socket)
          |> Enum.map(&Map.put(&1, "id", tracked_marker_id(callsign)))

        add_markers_if_any(socket, markers)
    end
  end

  defp tracked_marker_id(callsign), do: "tracked_" <> callsign

  @doc """
  Keep only the tracked callsign's markers in `visible_packets` and push a
  removal batch for the rest, so other stations do not freeze on the map while
  the live gate filters them out. A no-op when nothing is tracked.
  """
  @spec restrict_visible_to_tracked(Socket.t()) :: Socket.t()
  def restrict_visible_to_tracked(socket) do
    callsign = socket.assigns.tracked_callsign

    if callsign in [nil, ""] do
      socket
    else
      {kept, dropped} =
        Map.split_with(socket.assigns.visible_packets, fn {_key, packet} ->
          sender = PacketUtils.get_packet_field(packet, :sender)
          Callsign.matches?(sender, callsign, :exact)
        end)

      socket
      |> assign(:visible_packets, Map.new(kept))
      |> remove_markers_batch(Enum.map(dropped, &elem(&1, 0)))
    end
  end

  @spec trigger_marker_display(Socket.t()) :: Socket.t()
  defp trigger_marker_display(socket) do
    # Clear heat map and show markers
    socket = LiveView.push_event(socket, "show_markers", %{})

    # Re-send all visible packets as markers
    visible_packets_list = DataBuilder.build_packet_data_list_from_map(socket.assigns.visible_packets, true, socket)

    socket = add_markers_if_any(socket, visible_packets_list)

    # Trigger historical packet reload for markers
    start_progressive_historical_loading(socket)
  end

  @doc """
  Add markers to map if any exist.
  """
  @spec add_markers_if_any(Socket.t(), list()) :: Socket.t()
  def add_markers_if_any(socket, []), do: socket

  def add_markers_if_any(socket, markers) do
    LiveView.push_event(socket, "add_markers", %{markers: markers})
  end

  @doc """
  Remove multiple markers from map.
  """
  @spec remove_markers_batch(Socket.t(), list()) :: Socket.t()
  def remove_markers_batch(socket, []), do: socket

  def remove_markers_batch(socket, marker_ids) do
    LiveView.push_event(socket, "remove_markers_batch", %{ids: marker_ids})
  end

  defp start_progressive_historical_loading(socket) do
    HistoricalLoader.start_progressive_historical_loading(socket)
  end

  # credo:disable-for-next-line
  # TODO: Add hop-distance filtering (100km threshold) to match client-side
  # TrailManager segmentation. Currently shows all time-filtered positions
  # as a single polyline, which can create misleading long lines for
  # stations that jump between widely separated locations.
  defp trail_packets_for_callsign(visible_packets, historical_packets, callsign, threshold) do
    candidates =
      (Map.values(visible_packets) ++ Map.values(historical_packets))
      |> Enum.reduce(%{}, fn p, acc ->
        Map.put_new(acc, trail_packet_key(p), p)
      end)
      |> Map.values()
      |> Enum.filter(&within_threshold?(&1, threshold))

    candidates
    |> tracked_trail_packets(callsign)
    |> Enum.sort_by(&packet_timestamp/1, :asc)
  end

  # When the tracked name is a station heard in the window, the trail follows
  # that station: everything it sent, its own objects included. An object or
  # item another station named after it is a different thing on the map and
  # stays out. Otherwise the name belongs to an object or item, which is
  # tracked by name whichever station reported it.
  defp tracked_trail_packets(packets, callsign) do
    case Enum.filter(packets, &station_match?(&1, callsign)) do
      [] -> Enum.filter(packets, &name_match?(&1, callsign))
      station_packets -> station_packets
    end
  end

  # The reporting station: live payloads carry it in `:original_sender`
  # (their `:sender` is the object name), stored rows in `:sender`.
  defp station_match?(packet, callsign) do
    callsign_matches?(PacketUtils.display_sender(packet), callsign)
  end

  defp name_match?(packet, callsign) do
    callsign_matches?(PacketUtils.display_name(packet), callsign)
  end

  defp callsign_matches?(name, callsign) when is_binary(name) and name != "",
    do: Callsign.matches?(name, callsign, :exact)

  defp callsign_matches?(_name, _callsign), do: false

  defp within_threshold?(packet, threshold) do
    case normalized_received_at(packet) do
      nil -> false
      received_at -> DateTime.compare(received_at, threshold) != :lt
    end
  end

  defp push_trail_line(socket, callsign, packets) do
    points = packets |> Enum.map(&trail_point/1) |> Enum.reject(&is_nil/1)

    LiveView.push_event(socket, "show_trail_line", %{
      callsign: callsign,
      points: points
    })
  end

  # A packet without a position yields no point: defaulting a missing lat or
  # lon to 0.0 would draw a line to null island.
  defp trail_point(packet) do
    lat = packet |> PacketUtils.get_packet_field(:lat) |> Aprsme.EncodingUtils.to_float()
    lon = packet |> PacketUtils.get_packet_field(:lon) |> Aprsme.EncodingUtils.to_float()
    received_at = normalized_received_at(packet)

    if PacketUtils.get_packet_field(packet, :has_position) == false or is_nil(lat) or is_nil(lon) or
         is_nil(received_at) do
      nil
    else
      %{lat: lat, lng: lon, timestamp: DateTime.to_iso8601(received_at)}
    end
  end

  defp packet_received_at(packet) do
    PacketUtils.get_packet_field(packet, :received_at)
  end

  # Live packets may carry a NaiveDateTime (or none at all); normalize so the
  # DateTime operations below never crash the LiveView. Packets without a
  # usable timestamp are not tracked and contribute no trail point.
  defp normalized_received_at(packet) do
    case packet_received_at(packet) do
      %DateTime{} = dt -> dt
      %NaiveDateTime{} = naive -> DateTime.from_naive!(naive, "Etc/UTC")
      _other -> nil
    end
  end

  defp packet_timestamp(packet) do
    case normalized_received_at(packet) do
      nil -> 0
      received_at -> DateTime.to_unix(received_at, :microsecond)
    end
  end

  defp trail_packet_key(packet) do
    PacketUtils.get_packet_field(packet, :id) ||
      {
        PacketUtils.get_packet_field(packet, :sender),
        PacketUtils.get_packet_field(packet, :lat),
        PacketUtils.get_packet_field(packet, :lon),
        packet_received_at(packet)
      }
  end
end
