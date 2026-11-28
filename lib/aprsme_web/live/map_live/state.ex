defmodule AprsmeWeb.MapLive.State do
  @moduledoc """
  Builds the initial LiveView socket state for the map view.

  `setup/2` is the single entry point: it assigns every default AND every
  mount-computed value in one pass (previously split across `default/2` and
  `finalize/2`, which wrote overlapping assigns twice).
  """

  import Phoenix.Component, only: [assign: 2]
  import Phoenix.LiveView, only: [connected?: 1, get_connect_params: 1]

  alias AprsmeWeb.Live.Shared.BoundsUtils
  alias AprsmeWeb.Live.Shared.TrackedCallsign
  alias AprsmeWeb.MapLive.PacketBatcher
  alias Phoenix.LiveView.Socket

  @doc """
  Assign the complete initial socket state.

  `socket` must already carry `:trail_duration`, `:historical_hours`,
  `:initial_historical_completed` (set by the caller before setup, since
  they come from URL params) — everything else is assigned here.

  `opts` carries the mount-computed values:

    * `:packet_age_threshold` — DateTime cutoff for the trail window
    * `:initial_bounds` — viewport bounds for the spatial subscription
    * `:final_map_center`, `:final_map_zoom` — resolved map position
    * `:should_skip_initial_url_update` — IP-geolocation flag
    * `:tracked_callsign` — normalized tracked callsign or `""`
  """
  @spec setup(Socket.t(), map()) :: Socket.t()
  def setup(socket, %{
        packet_age_threshold: packet_age_threshold,
        initial_bounds: initial_bounds,
        final_map_center: final_map_center,
        final_map_zoom: final_map_zoom,
        should_skip_initial_url_update: should_skip_initial_url_update,
        tracked_callsign: tracked_callsign
      }) do
    # If tracking a specific callsign, fetch its latest packet, positioned
    # packet, and other SSIDs once — the three assigns always move together.
    tracked = TrackedCallsign.fetch(tracked_callsign)

    # Start the packet batcher only for the connected mount. During the dead
    # HTTP render `self()` is the connection process, so a batcher started
    # there idles for the whole keep-alive lifetime without ever seeing a
    # packet. {:DOWN} handling and the spatial_packet fallback both tolerate
    # a nil batcher_pid.
    batcher_pid =
      if connected?(socket) do
        {:ok, pid} = PacketBatcher.start(self())
        Process.monitor(pid)
        pid
      end

    # Determine initial slideover state from client viewport width
    slideover_open = slideover_open?(socket)

    # Preserve caller-set values (URL params) over defaults.
    trail_duration = Map.get(socket.assigns, :trail_duration, "1")
    historical_hours = Map.get(socket.assigns, :historical_hours, "1")

    # `now` is the clock the "Last Update" age is measured against; the
    # cleanup tick advances it so the age climbs while the feed is stalled.
    now = DateTime.utc_now()

    # Loading state management
    # Overlay controls
    # Track when last update occurred for real-time display in map sidebar
    # Updated when packets are processed or map bounds change
    # Add missing assigns for components
    # Always load historical data on initial page load
    assign(socket,
      packets: [],
      visible_packets: %{},
      historical_packets: %{},
      page_title: "APRS Map",
      station_popup_open: false,
      map_bounds: initial_bounds,
      map_center: final_map_center,
      map_zoom: final_map_zoom,
      packet_age_threshold: packet_age_threshold,
      map_ready: false,
      historical_loaded: false,
      initial_bounds_loaded: false,
      historical_loading: false,
      loading_batch: 0,
      total_batches: 1,
      loading_generation: 0,
      pending_batch_tasks: [],
      overlay_callsign: "",
      slideover_open: slideover_open,
      last_update_at: now,
      now: now,
      loading: false,
      connection_status: connection_status(),
      show_all_packets: true,
      should_skip_initial_url_update: should_skip_initial_url_update,
      tracked_callsign: tracked.callsign,
      tracked_callsign_latest_packet: tracked.latest_packet,
      other_ssids: tracked.other_ssids,
      trail_duration: trail_duration,
      historical_hours: historical_hours,
      buffer_timer: nil,
      low_zoom_refresh_timer: nil,
      batcher_pid: batcher_pid,
      needs_initial_historical_load: true
    )
  end

  @spec slideover_open?(Socket.t()) :: boolean()
  defp slideover_open?(socket) do
    if connected?(socket) do
      viewport_width = get_connect_params(socket)["viewport_width"] || 1024
      viewport_width >= 1024
    else
      true
    end
  end

  @spec connection_status() :: String.t()
  defp connection_status do
    # Check if APRS connection is disabled
    connection_disabled = Application.get_env(:aprsme, :disable_aprs_connection, false)
    if connection_disabled, do: "disconnected", else: "connected"
  end

  @doc """
  Calculate initial bounds from center and zoom.
  """
  @spec initial_bounds(%{lat: float(), lng: float()}, integer()) :: map()
  def initial_bounds(center, zoom) do
    BoundsUtils.calculate_bounds_from_center_and_zoom(center, zoom)
  end
end
