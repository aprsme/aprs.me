defmodule AprsmeWeb.MapLive.BoundsUpdater do
  @moduledoc """
  Handles bounds-change processing pipeline for the map LiveView.
  Extracted from Index to reduce module size.
  """

  import Phoenix.Component, only: [assign: 2]
  import Phoenix.LiveView, only: [push_event: 3]

  alias AprsmeWeb.Live.Shared.BoundsUtils
  alias AprsmeWeb.MapLive.DisplayManager
  alias AprsmeWeb.MapLive.HistoricalLoader
  alias AprsmeWeb.MapLive.Subscriptions
  alias Phoenix.LiveView.Socket

  require Logger

  @bounds_update_debounce_ms Application.compile_env(:aprsme, :bounds_update_debounce_ms, 400)

  # Maximum viewport area in square degrees. Aprsme.SpatialPubSub indexes
  # clients on a 1.0-degree grid, so a viewport's cell count is approximately
  # (north - south) * (east - west). The entire globe is 180° × 360° =
  # 64_800 deg² — the largest canonical map view that exists — so this cap
  # bounds a single anonymous client to at most ~64_800 grid cells and can
  # never be exceeded by a finite, in-range viewport.
  @max_viewport_area_degrees 64_800.0

  @doc """
  Main entry point for bounds updates from client events.
  Delegates to debounce pipeline or processes immediately.
  """
  @spec handle_bounds_update(map(), Socket.t()) :: {:noreply, Socket.t()}
  def handle_bounds_update(bounds, socket) do
    case validate_bounds(bounds) do
      {:ok, map_bounds} ->
        if socket.assigns.historical_loading do
          {:noreply, assign(socket, pending_bounds: map_bounds)}
        else
          handle_valid_bounds_update(map_bounds, socket)
        end

      :error ->
        Logger.warning("Rejected invalid map bounds update")
        {:noreply, socket}
    end
  end

  @doc """
  Process a pending bounds update from the debounce timer or from a forced initial load.

  This is the single funnel into the spatial subscription and the historical
  query, so it revalidates: an invalid payload leaves the socket — and the
  client's previous bounds — untouched.
  """
  @spec process_bounds_update(map(), Socket.t()) :: Socket.t()
  def process_bounds_update(bounds, socket) do
    case validate_bounds(bounds) do
      {:ok, map_bounds} ->
        # map_ready, update_map_state and bounds_changed can each queue a
        # {:process_bounds_update, bounds} message before the first one is
        # processed, so send-time dedupe can't catch them. Drop repeats here
        # instead of re-running the whole historical load for identical bounds.
        if duplicate_bounds_update?(socket, map_bounds) do
          socket
        else
          do_process_bounds_update(map_bounds, socket)
        end

      :error ->
        Logger.warning("Rejected invalid map bounds before processing")
        socket
    end
  end

  defp duplicate_bounds_update?(socket, map_bounds) do
    not socket.assigns[:needs_initial_historical_load] and
      socket.assigns[:initial_historical_completed] == true and
      BoundsUtils.compare_bounds(map_bounds, socket.assigns.map_bounds)
  end

  defp do_process_bounds_update(map_bounds, socket) do
    Logger.debug("process_bounds_update called with bounds: #{inspect(map_bounds)}")

    Subscriptions.update_viewport(socket, map_bounds)

    bounds_state = bounds_update_state(socket, map_bounds)
    log_bounds_update_state(bounds_state)

    {new_visible_packets, packets_to_remove} = filtered_packets_for_bounds(socket.assigns.visible_packets, map_bounds)

    socket =
      socket
      |> DisplayManager.remove_markers_batch(packets_to_remove)
      |> maybe_trim_historical_markers(bounds_state, map_bounds)
      |> assign(map_bounds: map_bounds, visible_packets: new_visible_packets)
      |> assign(needs_initial_historical_load: false)

    log_historical_reload(socket)

    socket = HistoricalLoader.start_progressive_historical_loading(socket)

    # Zooms 9-10 draw the tracked station's track from historical_packets.
    # Send from already-loaded data now; for a fresh load HistoricalLoader
    # stores those batches server-side and re-sends the trail on completion.
    socket =
      if socket.assigns.tracked_callsign != "" and socket.assigns.map_zoom < 11 do
        DisplayManager.send_trail_line_for_tracked_callsign(socket)
      else
        socket
      end

    # Mark initial loads as completed. `initial_bounds_loaded` stays false
    # forever otherwise, which kept is_initial_load true on every update.
    if bounds_state.is_initial_load do
      assign(socket, initial_historical_completed: true, initial_bounds_loaded: true)
    else
      socket
    end
  end

  # Schedule a debounced bounds update. Cancels any pending timer first.
  @spec schedule_bounds_update(map(), Socket.t()) :: {:noreply, Socket.t()}
  defp schedule_bounds_update(map_bounds, socket) do
    if socket.assigns[:bounds_update_timer] do
      case Process.cancel_timer(socket.assigns.bounds_update_timer) do
        false ->
          receive do
            {:process_bounds_update, _} -> :ok
          after
            0 -> :ok
          end

        _ ->
          :ok
      end
    end

    socket = HistoricalLoader.cancel_pending_loads(socket)

    timer_ref = Process.send_after(self(), {:process_bounds_update, map_bounds}, @bounds_update_debounce_ms)
    {:noreply, assign(socket, bounds_update_timer: timer_ref, pending_bounds: map_bounds)}
  end

  # --- Bounds validation -----------------------------------------------------

  @doc """
  Validate a raw bounds payload, returning normalized floats or `:error`.

  Accepts both string-keyed (browser JSON) and atom-keyed maps. Every
  coordinate is treated as untrusted: it must be finite and numeric (or a
  numeric string), latitude in `[-90, 90]` with `south <= north`. Longitudes
  wrap modulo 360 into `[-180, 180]` instead of being rejected — the real
  client (`worldCopyJump: true`) wraps the map center but not the bounds
  edges, so a viewport at the antimeridian arrives as e.g.
  `west: 170, east: 190`, and rejecting it froze the client on stale bounds.
  A viewport at least 360° wide is the whole world. An antimeridian
  viewport with `west > east` is legal, and the area must not exceed
  `max_viewport_area/0`.
  """
  @spec validate_bounds(map()) :: {:ok, %{north: float(), south: float(), east: float(), west: float()}} | :error
  def validate_bounds(bounds) when is_map(bounds) do
    case Aprsme.Bounds.validate(bounds, policy: :web, max_area: @max_viewport_area_degrees) do
      {:ok, normalized} -> {:ok, normalized}
      {:error, _reason} -> :error
    end
  end

  def validate_bounds(_), do: :error

  @doc "Maximum viewport area (square degrees) a single client may subscribe to."
  @spec max_viewport_area() :: float()
  def max_viewport_area, do: @max_viewport_area_degrees

  @doc """
  Area of a viewport in square degrees on the 1.0-degree SpatialPubSub grid,
  honoring antimeridian wrap (`west > east` spans the date line).
  """
  @spec viewport_area(map()) :: float()
  defdelegate viewport_area(bounds), to: Aprsme.Bounds, as: :area

  @doc """
  Clamp a bounds map to the canonical range. Used defensively by the historical
  loader so a non-canonical viewport can never inflate the database query.
  """
  @spec clamp_bounds(map()) :: map()
  def clamp_bounds(%{north: north, south: south, east: east, west: west}) do
    %{
      north: clamp_coordinate(north, -90.0, 90.0),
      south: clamp_coordinate(south, -90.0, 90.0),
      east: clamp_coordinate(east, -180.0, 180.0),
      west: clamp_coordinate(west, -180.0, 180.0)
    }
  end

  def clamp_bounds(_), do: %{north: 0.0, south: 0.0, east: 0.0, west: 0.0}

  # --- Private helpers ---

  defp clamp_coordinate(value, lower, upper) do
    Aprsme.Bounds.clamp_coordinate(value, lower, upper)
  end

  defp handle_valid_bounds_update(map_bounds, socket) do
    cond do
      socket.assigns[:needs_initial_historical_load] ->
        Logger.debug("Processing initial bounds update immediately (forced): #{inspect(map_bounds)}")
        socket = process_bounds_update(map_bounds, socket)
        {:noreply, socket}

      BoundsUtils.compare_bounds(map_bounds, socket.assigns.map_bounds) ->
        {:noreply, socket}

      true ->
        schedule_bounds_update(map_bounds, socket)
    end
  end

  defp bounds_update_state(socket, map_bounds) do
    %{
      is_initial_load: socket.assigns[:needs_initial_historical_load] || !socket.assigns[:initial_bounds_loaded],
      bounds_changed:
        socket.assigns.map_bounds && not BoundsUtils.compare_bounds(map_bounds, socket.assigns.map_bounds),
      initial_historical_completed: socket.assigns[:initial_historical_completed] || false
    }
  end

  defp log_bounds_update_state(bounds_state) do
    Logger.debug(
      "is_initial_load: #{bounds_state.is_initial_load}, bounds_changed: #{bounds_state.bounds_changed}, " <>
        "initial_historical_completed: #{bounds_state.initial_historical_completed}"
    )
  end

  defp filtered_packets_for_bounds(visible_packets, map_bounds) do
    {
      BoundsUtils.filter_packets_by_bounds(visible_packets, map_bounds),
      BoundsUtils.reject_packets_by_bounds(visible_packets, map_bounds)
    }
  end

  defp maybe_trim_historical_markers(
         socket,
         %{bounds_changed: true, is_initial_load: false, initial_historical_completed: true},
         map_bounds
       ) do
    # A pan keeps history markers still in view: the client prunes markers
    # outside the padded viewport instead of clearing every marker, which
    # would close an open popup bound to a removed marker.
    Logger.debug("Bounds changed after initial load - trimming out-of-view markers")
    push_event(socket, "filter_markers_by_bounds", %{bounds: map_bounds})
  end

  defp maybe_trim_historical_markers(socket, _bounds_state, _map_bounds) do
    Logger.debug("Initial load or no significant change - keeping existing markers")
    socket
  end

  defp log_historical_reload(socket) do
    Logger.debug("Starting progressive historical loading for new bounds")

    Logger.debug(
      "Current assigns: historical_loading=#{socket.assigns.historical_loading}, map_bounds=#{inspect(socket.assigns.map_bounds)}"
    )
  end
end
