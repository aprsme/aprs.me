defmodule AprsmeWeb.MapLive.BoundsUpdaterTest do
  # Shares Mox stubs via the app-level :packets_module env, same as
  # HistoricalLoaderTest — pinned to async: false.
  use ExUnit.Case, async: false

  import Mox

  alias AprsmeWeb.MapLive.BoundsUpdater
  alias Phoenix.LiveView.Socket

  setup :verify_on_exit!
  setup :set_mox_from_context

  @bounds %{north: 34.0, south: 32.0, east: -95.0, west: -97.0}

  defp build_socket(assigns) do
    defaults = %{
      map_bounds: nil,
      map_zoom: 10,
      visible_packets: %{},
      historical_packets: %{},
      loading_generation: 0,
      pending_batch_tasks: [],
      pending_bounds: nil,
      bounds_update_timer: nil,
      tracked_callsign: "",
      historical_hours: "1",
      historical_loading: false,
      loading_batch: 0,
      total_batches: 1,
      historical_cursor: nil,
      needs_initial_historical_load: false,
      initial_historical_completed: false,
      initial_bounds_loaded: false,
      __changed__: %{}
    }

    %Socket{assigns: Map.merge(defaults, assigns), private: %{live_temp: %{}}}
  end

  describe "process_bounds_update/2 duplicate suppression" do
    test "skips reprocessing identical bounds after the initial load completed" do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

      socket =
        build_socket(%{
          map_bounds: @bounds,
          needs_initial_historical_load: false,
          initial_historical_completed: true,
          loading_generation: 3
        })

      result = BoundsUpdater.process_bounds_update(@bounds, socket)

      # A duplicate {:process_bounds_update, bounds} message (map_ready,
      # update_map_state and bounds_changed all race one in at startup) must
      # not restart progressive historical loading.
      assert result.assigns.loading_generation == 3
      refute result.assigns.historical_loading
    end

    test "processes when the bounds actually changed" do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

      socket =
        build_socket(%{
          map_bounds: @bounds,
          needs_initial_historical_load: false,
          initial_historical_completed: true,
          loading_generation: 3
        })

      new_bounds = %{north: 40.0, south: 38.0, east: -90.0, west: -92.0}
      result = BoundsUpdater.process_bounds_update(new_bounds, socket)

      assert result.assigns.map_bounds == new_bounds
      assert result.assigns.loading_generation == 4
    end

    test "processes identical bounds while the initial load is still pending" do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

      socket =
        build_socket(%{
          map_bounds: @bounds,
          needs_initial_historical_load: true,
          loading_generation: 0
        })

      result = BoundsUpdater.process_bounds_update(@bounds, socket)

      assert result.assigns.loading_generation == 1
      refute result.assigns.needs_initial_historical_load
    end
  end
end
