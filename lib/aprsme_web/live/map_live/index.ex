defmodule AprsmeWeb.MapLive.Index do
  @moduledoc """
  LiveView for displaying real-time APRS packets on a map.

  Routing + assigns + render shell: mount orchestration, `handle_event`
  delegation to `Events`, `handle_info` dispatch to the owning modules
  (`BoundsUpdater`, `HistoricalLoader`, `LivePackets`, `DisplayManager`),
  and the HEEX shell. Packet-batch assembly lives in `LivePackets`;
  tracked-callsign data lives in `TrackedCallsign`; viewport subscription
  lifecycle lives in `Subscriptions`/`ViewportSubscription`.
  """
  use AprsmeWeb, :live_view

  import AprsmeWeb.MapLive.Components
  import AprsmeWeb.MapLive.Controls

  import Phoenix.LiveView,
    only: [push_event: 3, put_flash: 3]

  alias Aprsme.Packets
  alias AprsmeWeb.Live.Shared.PacketUtils, as: SharedPacketUtils
  alias AprsmeWeb.Live.Shared.ParamUtils
  alias AprsmeWeb.Live.Shared.TrackedCallsign
  alias AprsmeWeb.MapLive.BoundsUpdater
  alias AprsmeWeb.MapLive.DataBuilder
  alias AprsmeWeb.MapLive.DisplayManager
  alias AprsmeWeb.MapLive.Events
  alias AprsmeWeb.MapLive.HistoricalLoader
  alias AprsmeWeb.MapLive.LivePackets
  alias AprsmeWeb.MapLive.Navigation
  alias AprsmeWeb.MapLive.PacketBatcher
  alias AprsmeWeb.MapLive.State
  alias AprsmeWeb.MapLive.Subscriptions
  alias AprsmeWeb.MapLive.UrlParams

  require Logger

  @impl true
  def mount(params, session, socket) do
    # Parse and determine map location
    {map_center, map_zoom, should_skip_initial_url_update} = Navigation.determine_map_location(params, session)

    # Parse trail duration and historical hours from URL
    trail_duration = params |> Map.get("trail", "1") |> parse_trail_duration() |> to_string()
    historical_hours = params |> Map.get("hist", "1") |> parse_historical_hours() |> to_string()

    # Calculate packet age threshold based on trail duration
    hours = String.to_integer(trail_duration)
    packet_age_threshold = DateTime.shift(DateTime.utc_now(), hour: -hours)

    # Setup defaults with parsed values
    socket =
      assign(socket,
        initial_historical_completed: false,
        trail_duration: trail_duration,
        historical_hours: historical_hours
      )

    # Handle callsign tracking - check path params first, then query params
    tracked_callsign = url_tracked_callsign(params)

    {final_map_center, final_map_zoom} =
      Navigation.handle_callsign_tracking(
        tracked_callsign,
        map_center,
        map_zoom,
        UrlParams.has_explicit_url_params?(params)
      )

    # Calculate initial bounds
    initial_bounds = State.initial_bounds(final_map_center, final_map_zoom)
    socket = Subscriptions.setup(socket, initial_bounds)

    # Store client IP for rate-limiting in event handlers
    socket = Events.store_client_ip(socket)

    # Final socket assignment — State.setup merges the old default/2 +
    # finalize/2 into a single pass.
    {:ok,
     socket
     |> State.setup(%{
       packet_age_threshold: packet_age_threshold,
       initial_bounds: initial_bounds,
       final_map_center: final_map_center,
       final_map_zoom: final_map_zoom,
       should_skip_initial_url_update: should_skip_initial_url_update,
       tracked_callsign: tracked_callsign
     })
     |> maybe_request_browser_geolocation(params, session, tracked_callsign)}
  end

  # A first visit that lands on the default view (no URL params, no session
  # geolocation, no tracked callsign) has no other source for a nearby center,
  # so ask the browser for its location once. Granting centers the map through
  # the normal "set_location" event; denial or an unsupported browser errors
  # silently into handle_geolocation_error.
  #
  # The request is only flagged here, not pushed: a push from mount rides the
  # join patch, which the client dispatches before the lazily loaded map
  # bundle has registered its "request_geolocation" listener. The push is sent
  # from Events.handle_map_ready/1 once the hook is listening.
  defp maybe_request_browser_geolocation(socket, params, session, tracked_callsign) do
    pending? =
      Phoenix.LiveView.connected?(socket) and is_nil(session["ip_geolocation"]) and
        not UrlParams.has_explicit_url_params?(params) and tracked_callsign == ""

    Events.flag_geolocation_request(socket, pending?)
  end

  # A callsign from the URL can contain characters the router cannot match
  # (e.g. the `W5ABC/M` portable suffix, or `%2F`-encoded variants Plug
  # decodes first): assigning it poisons every later push_patch, so
  # unroutable values are dropped before reaching an assign. Format
  # validation stays in the track-callsign form and the search box.

  # Handle both bounds_changed and update_bounds events
  @impl true
  def handle_event(event, %{"bounds" => bounds}, socket) when event in ["bounds_changed", "update_bounds"] do
    BoundsUpdater.handle_bounds_update(bounds, socket)
  end

  @impl true
  def handle_event("locate_me", _params, socket), do: Events.handle_locate_me(socket)

  @impl true
  def handle_event("set_location", %{"lat" => lat, "lng" => lng}, socket),
    do: Events.handle_set_location(lat, lng, socket)

  @impl true
  def handle_event("clear_and_reload_markers", _params, socket), do: Events.handle_clear_and_reload_markers(socket)

  @impl true
  def handle_event("map_ready", _params, socket), do: Events.handle_map_ready(socket)

  @impl true
  def handle_event("marker_clicked", _params, socket), do: Events.handle_marker_clicked(socket)

  @impl true
  def handle_event("marker_hover_start", %{"id" => id, "path" => path, "lat" => lat, "lng" => lng}, socket),
    do: Events.handle_marker_hover_start(id, path, lat, lng, socket)

  @impl true
  def handle_event("marker_hover_end", _params, socket), do: Events.handle_marker_hover_end(socket)

  @impl true
  def handle_event("update_callsign", %{"callsign" => callsign}, socket),
    do: Events.handle_update_callsign(callsign, socket)

  @impl true
  def handle_event("track_callsign", %{"callsign" => callsign}, socket),
    do: Events.handle_track_callsign(callsign, socket)

  @impl true
  def handle_event("clear_tracking", _params, socket), do: Events.handle_clear_tracking(socket)

  @impl true
  def handle_event("update_trail_duration", %{"trail_duration" => duration}, socket),
    do: Events.handle_update_trail_duration(duration, socket)

  @impl true
  def handle_event("update_historical_hours", %{"historical_hours" => hours}, socket),
    do: Events.handle_update_historical_hours(hours, socket)

  @impl true
  def handle_event("search_callsign", %{"callsign" => callsign}, socket),
    do: Events.handle_search_callsign(callsign, socket)

  @impl true
  def handle_event("toggle_slideover", _params, socket), do: Events.handle_toggle_slideover(socket)

  @impl true
  def handle_event("set_slideover_state", %{"open" => open}, socket),
    do: Events.handle_set_slideover_state(open, socket)

  @impl true
  def handle_event("geolocation_error", %{"error" => error}, socket), do: Events.handle_geolocation_error(error, socket)

  @impl true
  def handle_event("request_geolocation", _params, socket), do: Events.handle_request_geolocation(socket)

  @impl true
  def handle_event("popup_closed", _params, socket), do: Events.handle_popup_closed(socket)

  @impl true
  def handle_event("update_map_state", %{"center" => center, "zoom" => zoom} = params, socket),
    do: Events.handle_update_map_state(center, zoom, params, socket)

  @impl true
  def handle_event(
        "error_boundary_triggered",
        %{"message" => message, "stack" => stack, "component_id" => component_id},
        socket
      ), do: Events.handle_error_boundary_triggered(message, stack, component_id, socket)

  @impl true
  def handle_params(params, _url, socket) do
    # Check if we should skip this update (e.g., when using IP geolocation on initial load)
    if Map.get(socket.assigns, :should_skip_initial_url_update, false) and
         not Map.get(socket.assigns, :map_ready, false) do
      # Skip the URL parameter update to preserve IP geolocation
      socket = assign(socket, should_skip_initial_url_update: false)
      {:noreply, socket}
    else
      # Capture pre-update values so change detection below compares the parsed
      # URL state against the previous assigns, not against itself.
      previous_trail_duration = socket.assigns.trail_duration
      previous_historical_hours = socket.assigns.historical_hours
      previous_map_center = socket.assigns.map_center
      previous_map_zoom = socket.assigns.map_zoom

      # Parse new map state from URL parameters
      {map_center, map_zoom} = UrlParams.parse_map_params(params)

      # Parse trail duration and historical hours from URL
      trail_duration = params |> Map.get("trail", "1") |> parse_trail_duration() |> to_string()
      historical_hours = params |> Map.get("hist", "1") |> parse_historical_hours() |> to_string()

      # Reconcile callsign tracking with the URL: `/` and `/:callsign` are the
      # same LiveView, so patch/history navigation must clear or switch the
      # tracked callsign instead of leaving the previous one active.
      {socket, map_center, map_zoom} = reconcile_tracked_callsign(socket, params, map_center, map_zoom)

      # Update socket state
      socket =
        socket
        |> assign(map_center: map_center, map_zoom: map_zoom)
        |> assign(trail_duration: trail_duration, historical_hours: historical_hours)

      # Update packet age threshold based on trail duration
      hours = String.to_integer(trail_duration)

      socket =
        if trail_duration == previous_trail_duration do
          socket
        else
          # Read by DisplayManager and Events; the cleanup handler recomputes
          # it each sweep, but updating on a trail-duration change keeps
          # display paths that read the assign directly consistent now.
          assign(socket, packet_age_threshold: DateTime.shift(DateTime.utc_now(), hour: -hours))
        end

      # A zoom that arrives through the URL (back/forward, a link) is as real a
      # zoom as one the user makes on the map, and the client's own
      # update_map_state report of it finds map_zoom already current. Apply its
      # display transition here. Self-issued patches have map_zoom assigned
      # already, so they see no change and skip this.
      socket =
        if socket.assigns.map_ready and map_zoom != previous_map_zoom do
          # The transition can start a history load: point it at the destination
          # viewport, not the one being left.
          socket
          |> assign(map_bounds: State.initial_bounds(map_center, map_zoom))
          |> DisplayManager.apply_zoom_change(previous_map_zoom, map_zoom)
        else
          socket
        end

      # If map is ready, update the client-side map and trail duration
      socket =
        maybe_push_map_update(
          socket,
          map_center,
          map_zoom,
          hours,
          previous_map_center,
          previous_map_zoom,
          trail_duration != previous_trail_duration
        )

      socket = maybe_reload_after_params(socket, historical_hours != previous_historical_hours)

      {:noreply, socket}
    end
  end

  # Historical packets reload only when the window actually changed; expired
  # markers are swept by the recurring 60s cleanup timer scheduled in
  # Subscriptions.setup and rescheduled in handle_cleanup_old_packets, so a pan
  # or patch never needs an immediate O(n) sweep. Self-issued patches from
  # update_map_state already trigger a reload through the bounds update, so an
  # unconditional send here duplicated every pan's historical query.
  defp maybe_reload_after_params(socket, hist_changed) do
    if socket.assigns[:map_ready] and hist_changed do
      send(self(), :reload_historical_packets)
    end

    socket
  end

  # Normalize a callsign taken from the URL (path param first, then `call`
  # query param). Unroutable values are dropped so they can never reach an
  # assign and poison later push_patch URLs.
  defp url_tracked_callsign(params) do
    case Map.get(params, "callsign") || Map.get(params, "call") do
      callsign when is_binary(callsign) and callsign != "" ->
        normalized = callsign |> String.trim() |> String.upcase()
        if ParamUtils.routable_callsign?(normalized), do: normalized, else: ""

      _ ->
        ""
    end
  end

  defp reconcile_tracked_callsign(socket, params, map_center, map_zoom) do
    callsign = url_tracked_callsign(params)

    if callsign == socket.assigns.tracked_callsign do
      {socket, map_center, map_zoom}
    else
      tracked = TrackedCallsign.fetch(callsign)
      socket = TrackedCallsign.apply(socket, tracked)
      socket = Events.clear_search_overlay(socket)
      socket = DisplayManager.restrict_visible_to_tracked(socket)

      socket = push_event(socket, "set_tracked_callsign", %{callsign: callsign})

      # Any change of tracked callsign drops the drawn trail line; the new
      # station's line is drawn when its packets arrive.
      socket = push_event(socket, "clear_trail_line", %{})

      # What the history should contain depends on who is tracked.
      socket = DisplayManager.reload_historical_packets(socket)

      # With no explicit coordinates in the URL, center on the tracked
      # station's latest packet — the same behavior mount applies.
      {map_center, map_zoom} =
        center_on_latest_packet(callsign, params, tracked, map_center, map_zoom)

      {socket, map_center, map_zoom}
    end
  end

  defp center_on_latest_packet("", _params, _tracked, map_center, map_zoom), do: {map_center, map_zoom}

  defp center_on_latest_packet(callsign, params, tracked, map_center, map_zoom) do
    if UrlParams.has_explicit_url_params?(params) do
      {map_center, map_zoom}
    else
      case positioned_packet_for_centering(callsign, tracked) do
        %{lat: lat, lon: lon} when is_number(lat) and is_number(lon) ->
          {%{lat: lat, lng: lon}, 12}

        _ ->
          {map_center, map_zoom}
      end
    end
  end

  # The newest packet may be a status/object/item packet without a position;
  # fall back to the latest positioned packet for centering.
  defp positioned_packet_for_centering(_callsign, tracked) do
    TrackedCallsign.positioned_for_centering(tracked)
  end

  defp maybe_push_map_update(socket, map_center, map_zoom, hours, previous_map_center, previous_map_zoom, trail_changed) do
    map_changed =
      map_center.lat != previous_map_center.lat or
        map_center.lng != previous_map_center.lng or
        map_zoom != previous_map_zoom

    socket =
      if socket.assigns.map_ready and map_changed do
        push_event(socket, "zoom_to_location", %{lat: map_center.lat, lng: map_center.lng, zoom: map_zoom})
      else
        socket
      end

    if socket.assigns.map_ready and (map_changed or trail_changed) do
      push_event(socket, "update_trail_duration", %{duration_hours: hours})
    else
      socket
    end
  end

  # Parse trail duration with validation and bounds checking
  defp parse_trail_duration(duration), do: SharedPacketUtils.parse_trail_duration(duration)

  # Parse historical hours with validation
  defp parse_historical_hours(hours), do: SharedPacketUtils.parse_historical_hours(hours)

  @impl true
  def handle_info({:process_bounds_update, map_bounds}, socket),
    do: handle_info_process_bounds_update(map_bounds, socket)

  def handle_info(:initialize_replay, socket), do: handle_info_initialize_replay(socket)

  def handle_info(:cleanup_old_packets, socket), do: handle_cleanup_old_packets(socket)

  def handle_info(:reload_historical_packets, socket), do: handle_reload_historical_packets(socket)

  def handle_info({:spatial_packet, packet}, socket) do
    LivePackets.handle_packet(packet, socket)
  end

  # Retained for targeted callsign topics used by non-map LiveViews and for
  # rolling cluster upgrades. MapLive no longer subscribes to the global topic.
  def handle_info({:postgres_packet, packet}, socket) do
    handle_info({:spatial_packet, packet}, socket)
  end

  def handle_info({:packet_batch, packets}, socket) do
    LivePackets.handle_batch(packets, socket)
  end

  def handle_info(:low_zoom_refresh, socket), do: {:noreply, DisplayManager.refresh_low_zoom(socket)}

  def handle_info({:DOWN, _ref, :process, pid, _reason}, socket) when pid == socket.assigns.batcher_pid do
    # PacketBatcher crashed — restart it
    {:ok, new_pid} = PacketBatcher.start(self())
    Process.monitor(new_pid)
    {:noreply, assign(socket, :batcher_pid, new_pid)}
  end

  def handle_info(:clear_rf_path, socket) do
    # Clear the RF path lines with debouncing
    {:noreply, push_event(socket, "clear_rf_path", %{})}
  end

  def handle_info({:drain_connections, percent}, socket) do
    if :rand.uniform(100) <= percent do
      {:noreply,
       socket
       |> put_flash(:info, "Server load balancing in progress. Reconnecting...")
       |> push_event("reconnect", %{delay: :rand.uniform(5000)})}
    else
      {:noreply, socket}
    end
  end

  def handle_info({:load_rf_path_station_packets, stations}, socket) do
    # Load the most recent packet for each RF path station in a single batch query
    station_packets = Packets.get_latest_packets_for_callsigns(stations)

    socket =
      if Enum.any?(station_packets) do
        # Build packet data for the RF path stations
        packet_data_list =
          DataBuilder.build_packet_data_list(station_packets, Map.get(socket.assigns, :locale, "en"))

        # Send these packets to the frontend
        DisplayManager.add_markers_if_any(socket, packet_data_list)
      else
        socket
      end

    {:noreply, socket}
  end

  def handle_info({:process_pending_bounds}, socket) do
    if socket.assigns.pending_bounds && !socket.assigns.historical_loading do
      bounds = socket.assigns.pending_bounds
      socket = assign(socket, pending_bounds: nil)
      BoundsUpdater.handle_bounds_update(bounds, socket)
    else
      {:noreply, socket}
    end
  end

  def handle_info({:load_historical_batch, batch_offset}, socket) do
    # For backward compatibility with old messages
    socket =
      HistoricalLoader.load_historical_batch(socket, batch_offset, Map.get(socket.assigns, :loading_generation, 0))

    {:noreply, socket}
  end

  def handle_info({:load_historical_batch, batch_offset, generation}, socket) do
    # Only process if generation matches current loading generation
    if generation == Map.get(socket.assigns, :loading_generation, 0) do
      socket = HistoricalLoader.load_historical_batch(socket, batch_offset, generation)
      {:noreply, socket}
    else
      # Stale request, ignore it
      {:noreply, socket}
    end
  end

  def handle_info({:historical_loading_timeout, generation}, socket) do
    # Only process if generation matches current loading generation and we're still loading
    if generation == Map.get(socket.assigns, :loading_generation, 0) && socket.assigns.historical_loading do
      Logger.warning("Historical loading timeout reached, forcing completion")

      socket =
        socket
        |> assign(:historical_loading, false)
        # credo:disable-for-next-line
        |> assign(:loading_batch, socket.assigns.total_batches || 1)

      {:noreply, socket}
    else
      # Stale timeout or already completed, ignore it
      {:noreply, socket}
    end
  end

  def handle_info({:show_error, message}, socket) do
    socket = put_flash(socket, :error, message)
    {:noreply, socket}
  end

  defp handle_info_process_bounds_update(map_bounds, socket) do
    # Check if this is a stale update (newer bounds have been scheduled)
    if socket.assigns[:pending_bounds] && socket.assigns.pending_bounds != map_bounds do
      Logger.debug("Skipping stale bounds update, newer bounds pending")
      {:noreply, socket}
    else
      # Clear the timer reference since we're processing this update
      socket = assign(socket, bounds_update_timer: nil, pending_bounds: nil)

      socket = BoundsUpdater.process_bounds_update(map_bounds, socket)
      {:noreply, socket}
    end
  end

  defp handle_info_initialize_replay(socket) do
    if not socket.assigns.historical_loaded and socket.assigns.map_ready do
      # Only proceed if we have actual map bounds - don't use world bounds
      if socket.assigns.map_bounds do
        # Use progressive loading for better performance
        socket = HistoricalLoader.start_progressive_historical_loading(socket)
        socket = assign(socket, historical_loaded: true)
        {:noreply, socket}
      else
        # Wait a bit longer for map bounds to be available
        # Increase delay to give client more time to send real bounds
        Process.send_after(self(), :initialize_replay, 500)
        {:noreply, socket}
      end
    else
      {:noreply, socket}
    end
  end

  @impl true
  def render(assigns) do
    ~H"""
    <.map_styles />

    <%!-- The map is its own page name visually; screen readers still need one. --%>
    <h1 class="sr-only">
      <%= if @tracked_callsign == "" do %>
        {gettext("APRS Map")}
      <% else %>
        {gettext("APRS Map tracking %{callsign}", callsign: @tracked_callsign)}
      <% end %>
    </h1>

    <AprsmeWeb.Components.ErrorBoundary.error_boundary id="map-error-boundary">
      <.map_container
        slideover_open={@slideover_open}
        map_center={@map_center}
        map_zoom={@map_zoom}
      />

      <.locate_button />

      <.bottom_controls {assigns} />
    </AprsmeWeb.Components.ErrorBoundary.error_boundary>
    """
  end

  # Fallback path: only reached when PacketBatcher is not running (e.g., during
  # batcher restart window). In normal operation, packets route through the batcher.
  # (Moved to LivePackets.apply_single/2 — see LivePackets.handle_packet/2.)

  # Clean up expired markers from visible_packets and client, but do not re-query the DB
  defp handle_cleanup_old_packets(socket) do
    # Reschedule the next cleanup, replacing any pending timer so immediate
    # `:cleanup_old_packets` sends (handle_params, trail-duration changes) can
    # never spawn a parallel recurring chain.
    socket = cancel_cleanup_timer(socket)
    timer_ref = Process.send_after(self(), :cleanup_old_packets, 60_000)
    socket = assign(socket, :cleanup_timer, timer_ref)

    # Recompute the cutoff each sweep — packet_age_threshold is frozen at
    # mount (or at the last trail-duration change), so a long-lived view would
    # never expire markers for stations that went silent.
    trail_hours = SharedPacketUtils.parse_trail_duration(socket.assigns.trail_duration)
    threshold = DateTime.shift(DateTime.utc_now(), hour: -trail_hours)
    socket = assign(socket, :packet_age_threshold, threshold)

    # Partition visible_packets into kept and expired
    {kept, expired_keys} = LivePackets.expire_packets(socket.assigns.visible_packets, threshold)

    socket = DisplayManager.remove_markers_batch(socket, expired_keys)

    {:noreply, assign(socket, :visible_packets, kept)}
  end

  defp cancel_cleanup_timer(socket) do
    if socket.assigns[:cleanup_timer] do
      _ = Process.cancel_timer(socket.assigns.cleanup_timer)
      assign(socket, :cleanup_timer, nil)
    else
      socket
    end
  end

  defp handle_reload_historical_packets(socket) do
    Logger.debug(
      "handle_reload_historical_packets called - map_ready: #{socket.assigns.map_ready}, map_bounds: #{inspect(socket.assigns.map_bounds)}"
    )

    if socket.assigns.map_ready and socket.assigns.map_bounds do
      # Clear existing historical packets
      socket = push_event(socket, "clear_historical_packets", %{})

      # Start progressive loading using LiveView's efficient batching
      socket = HistoricalLoader.start_progressive_historical_loading(socket)

      {:noreply, socket}
    else
      Logger.debug("Skipping historical reload - conditions not met")
      {:noreply, socket}
    end
  end

  @impl true
  def terminate(_reason, socket) do
    Subscriptions.teardown(socket)
    :ok
  end
end
