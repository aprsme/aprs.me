defmodule AprsmeWeb.MapLive.BoundsUpdaterTest do
  # Shares Mox stubs via the app-level :packets_module env, same as
  # HistoricalLoaderTest — pinned to async: false.
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog
  import Mox

  alias Aprsme.SpatialPubSub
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

      # A duplicate {:process_bounds_update, bounds} message (map_ready
      # and update_map_state race one in at startup) must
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

  describe "validate_bounds/1" do
    test "normalizes a canonical viewport across string/atom/number inputs" do
      bounds = %{"north" => 34, "south" => "32.0", "east" => -95, "west" => "-97.0"}

      assert BoundsUpdater.validate_bounds(bounds) == {:ok, %{north: 34.0, south: 32.0, east: -95.0, west: -97.0}}
    end

    test "accepts an antimeridian viewport" do
      bounds = %{north: 30.0, south: 20.0, east: -170.0, west: 170.0}

      assert BoundsUpdater.validate_bounds(bounds) == {:ok, bounds}
    end

    test "rejects non-numeric, nil, NaN and infinity coordinates" do
      assert :error = BoundsUpdater.validate_bounds(%{north: "abc", south: 20.0, east: -170.0, west: 170.0})
      assert :error = BoundsUpdater.validate_bounds(%{north: nil, south: 20.0, east: -170.0, west: 170.0})
      assert :error = BoundsUpdater.validate_bounds(%{north: "NaN", south: 20.0, east: -170.0, west: 170.0})
      assert :error = BoundsUpdater.validate_bounds(%{north: "Infinity", south: 20.0, east: -170.0, west: 170.0})
    end

    test "rejects out-of-range latitude" do
      assert :error = BoundsUpdater.validate_bounds(%{north: 100.0, south: 20.0, east: -170.0, west: 170.0})
      assert :error = BoundsUpdater.validate_bounds(%{north: 20.0, south: -100.0, east: -170.0, west: 170.0})
    end

    test "rejects an inverted viewport (south > north)" do
      assert :error = BoundsUpdater.validate_bounds(%{north: 20.0, south: 30.0, east: -170.0, west: 170.0})
    end

    test "wraps unwrapped antimeridian longitudes instead of rejecting" do
      # The real client (worldCopyJump) sends raw Leaflet edges: a viewport
      # over the date line arrives as west: 170, east: 190, and zoomed way
      # out as west < -180. Rejection froze the viewport on stale bounds.
      assert {:ok, %{north: 30.0, south: 20.0, east: -170.0, west: 170.0}} =
               BoundsUpdater.validate_bounds(%{north: 30.0, south: 20.0, east: 190.0, west: 170.0})

      assert {:ok, %{north: 30.0, south: 20.0, east: -170.0, west: 170.0}} =
               BoundsUpdater.validate_bounds(%{north: 30.0, south: 20.0, east: -170.0, west: -190.0})

      # Both edges beyond +180 stay a plain 20° viewport after wrapping.
      assert {:ok, %{north: 30.0, south: 20.0, east: -150.0, west: -170.0}} =
               BoundsUpdater.validate_bounds(%{north: 30.0, south: 20.0, east: 210.0, west: 190.0})
    end

    test "collapses a viewport 360° wide or more to the whole world" do
      assert BoundsUpdater.validate_bounds(%{north: 10.0, south: 0.0, east: 200.0, west: -200.0}) ==
               {:ok, %{north: 10.0, south: 0.0, east: 180.0, west: -180.0}}

      assert BoundsUpdater.validate_bounds(%{north: 10.0, south: 0.0, east: 1.0e9, west: -1.0e9}) ==
               {:ok, %{north: 10.0, south: 0.0, east: 180.0, west: -180.0}}
    end
  end

  describe "viewport_area/1" do
    test "honors antimeridian wrap" do
      area = BoundsUpdater.viewport_area(%{north: 30.0, south: 20.0, east: -170.0, west: 170.0})

      assert_in_delta area, 200.0, 0.0001
    end

    test "returns zero for a degenerate viewport" do
      assert BoundsUpdater.viewport_area(%{north: 30.0, south: 30.0, east: -170.0, west: 170.0}) == 0.0
    end
  end

  describe "clamp_bounds/1" do
    test "clamps out-of-range coordinates to the canonical range" do
      clamped = BoundsUpdater.clamp_bounds(%{north: 100.0, south: -100.0, east: 190.0, west: -190.0})

      assert clamped == %{north: 90.0, south: -90.0, east: 180.0, west: -180.0}
    end
  end

  describe "process_bounds_update/2 rejection" do
    test "invalid bounds run no subscription update and no historical query" do
      socket =
        build_socket(%{
          map_bounds: @bounds,
          needs_initial_historical_load: true,
          loading_generation: 7
        })

      result = BoundsUpdater.process_bounds_update(%{north: 100.0, south: 0.0, east: 1.0, west: 0.0}, socket)

      assert result == socket
      assert result.assigns.map_bounds == @bounds
      # loading_generation only advances when progressive loading actually starts.
      assert result.assigns.loading_generation == 7
      assert result.assigns.needs_initial_historical_load
    end

    test "invalid bounds from a stale message leave prior bounds intact" do
      socket = build_socket(%{map_bounds: @bounds, loading_generation: 2})

      result = BoundsUpdater.process_bounds_update(%{north: 34.0, south: 32.0, east: "east", west: -97.0}, socket)

      assert result == socket
      assert result.assigns.loading_generation == 2
    end
  end

  describe "process_bounds_update/2 duplicate detection needs every condition" do
    @moved %{north: 40.0, south: 38.0, east: -90.0, west: -92.0}

    test "processes identical bounds when the initial load never completed" do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

      socket =
        build_socket(%{
          map_bounds: @bounds,
          needs_initial_historical_load: false,
          initial_historical_completed: false,
          loading_generation: 5
        })

      result = BoundsUpdater.process_bounds_update(@bounds, socket)

      assert result.assigns.loading_generation == 6
    end

    test "processes identical bounds when a pending initial load is flagged as completed" do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

      socket =
        build_socket(%{
          map_bounds: @bounds,
          needs_initial_historical_load: true,
          initial_historical_completed: true,
          loading_generation: 5
        })

      result = BoundsUpdater.process_bounds_update(@bounds, socket)

      assert result.assigns.loading_generation == 6
    end

    test "processes changed bounds even though the initial load completed" do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

      socket =
        build_socket(%{
          map_bounds: @bounds,
          initial_historical_completed: true,
          initial_bounds_loaded: true,
          loading_generation: 5
        })

      result = BoundsUpdater.process_bounds_update(@moved, socket)

      assert result.assigns.loading_generation == 6
    end
  end

  describe "process_bounds_update/2 initial load bookkeeping" do
    setup do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)
      :ok
    end

    test "a pending initial load marks the load completed" do
      socket = build_socket(%{needs_initial_historical_load: true, initial_bounds_loaded: false})

      result = BoundsUpdater.process_bounds_update(@bounds, socket)

      assert result.assigns.initial_historical_completed == true
      assert result.assigns.initial_bounds_loaded == true
      assert result.assigns.needs_initial_historical_load == false
    end

    test "a pending initial load counts even when the bounds were already loaded" do
      socket = build_socket(%{needs_initial_historical_load: true, initial_bounds_loaded: true})

      result = BoundsUpdater.process_bounds_update(@bounds, socket)

      assert result.assigns.initial_historical_completed == true
    end

    test "unloaded bounds count as an initial load even when no load is pending" do
      socket = build_socket(%{needs_initial_historical_load: false, initial_bounds_loaded: false})

      result = BoundsUpdater.process_bounds_update(@bounds, socket)

      assert result.assigns.initial_historical_completed == true
      assert result.assigns.initial_bounds_loaded == true
    end

    test "a later update leaves the completion flags alone" do
      socket =
        build_socket(%{
          needs_initial_historical_load: false,
          initial_bounds_loaded: true,
          initial_historical_completed: false
        })

      result = BoundsUpdater.process_bounds_update(@bounds, socket)

      assert result.assigns.initial_historical_completed == false
      assert result.assigns.initial_bounds_loaded == true
    end
  end

  describe "process_bounds_update/2 spatial subscription" do
    test "moves the view's spatial registration to the new bounds" do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)
      client_id = "liveview_bounds_#{System.unique_integer([:positive])}"
      socket = build_socket(%{spatial_client_id: client_id, needs_initial_historical_load: true})
      refute :sys.get_state(SpatialPubSub).clients[client_id]

      _ = BoundsUpdater.process_bounds_update(@bounds, socket)

      assert :sys.get_state(SpatialPubSub).clients[client_id]
      SpatialPubSub.unregister_client(client_id)
    end
  end

  describe "process_bounds_update/2 logging" do
    test "warns when it rejects invalid bounds" do
      socket = build_socket(%{map_bounds: @bounds})

      log =
        capture_log(fn ->
          BoundsUpdater.process_bounds_update(%{north: 100.0, south: 0.0, east: 1.0, west: 0.0}, socket)
        end)

      assert log =~ "Rejected invalid map bounds before processing"
    end

    test "debug-logs the bounds it processes" do
      Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)
      socket = build_socket(%{needs_initial_historical_load: true})

      log = capture_log([level: :debug], fn -> BoundsUpdater.process_bounds_update(@bounds, socket) end)

      assert log =~ "process_bounds_update called with bounds"
    end
  end
end
