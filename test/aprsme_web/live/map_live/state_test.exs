defmodule AprsmeWeb.MapLive.StateTest do
  # async: false because one test flips the global :disable_aprs_connection flag.
  use ExUnit.Case, async: false

  alias AprsmeWeb.MapLive.State
  alias Phoenix.LiveView.Socket

  @center %{lat: 33.0, lng: -96.0}
  @bounds %{north: 34.0, south: 32.0, east: -95.0, west: -97.0}
  @threshold ~U[2026-01-01 00:00:00Z]

  defp opts do
    %{
      packet_age_threshold: @threshold,
      initial_bounds: @bounds,
      final_map_center: @center,
      final_map_zoom: 9,
      should_skip_initial_url_update: false,
      tracked_callsign: ""
    }
  end

  defp dead_socket, do: %Socket{assigns: %{__changed__: %{}}}

  defp connected_socket(connect_params) do
    %Socket{
      transport_pid: self(),
      private: %{connect_params: connect_params},
      assigns: %{__changed__: %{}}
    }
  end

  describe "setup/2 defaults" do
    test "assigns every flag and counter its initial value" do
      assigns = State.setup(dead_socket(), opts()).assigns

      assert assigns.packets == []
      assert assigns.visible_packets == %{}
      assert assigns.historical_packets == %{}
      assert assigns.station_popup_open == false
      assert assigns.map_ready == false
      assert assigns.historical_loaded == false
      assert assigns.initial_bounds_loaded == false
      assert assigns.historical_loading == false
      assert assigns.loading == false
      assert assigns.show_all_packets == true
      assert assigns.needs_initial_historical_load == true
      assert assigns.loading_batch == 0
      assert assigns.total_batches == 1
      assert assigns.loading_generation == 0
      assert assigns.pending_batch_tasks == []
      assert assigns.overlay_callsign == ""
      assert assigns.buffer_timer == nil
      assert assigns.low_zoom_refresh_timer == nil
    end

    test "copies the mount-computed values from opts" do
      assigns = State.setup(dead_socket(), %{opts() | should_skip_initial_url_update: true}).assigns

      assert assigns.map_bounds == @bounds
      assert assigns.map_center == @center
      assert assigns.map_zoom == 9
      assert assigns.packet_age_threshold == @threshold
      assert assigns.should_skip_initial_url_update == true
      assert assigns.tracked_callsign == ""
      assert assigns.other_ssids == []
    end

    test "keeps caller-set trail duration and historical hours, defaulting both to 1" do
      defaults = State.setup(dead_socket(), opts()).assigns
      assert defaults.trail_duration == "1"
      assert defaults.historical_hours == "1"

      socket = %Socket{assigns: %{__changed__: %{}, trail_duration: "12", historical_hours: "6"}}
      preset = State.setup(socket, opts()).assigns
      assert preset.trail_duration == "12"
      assert preset.historical_hours == "6"
    end

    test "last_update_at and now share one clock reading" do
      assigns = State.setup(dead_socket(), opts()).assigns

      assert %DateTime{} = assigns.now
      assert assigns.last_update_at == assigns.now
    end
  end

  describe "setup/2 batcher" do
    test "does not start a batcher on the dead render" do
      assert State.setup(dead_socket(), opts()).assigns.batcher_pid == nil
    end

    test "starts and monitors a batcher on the connected render" do
      pid = State.setup(connected_socket(%{}), opts()).assigns.batcher_pid

      assert is_pid(pid)
      assert Process.alive?(pid)

      GenServer.stop(pid)
      assert_receive {:DOWN, _ref, :process, ^pid, :normal}
    end
  end

  describe "setup/2 slideover" do
    test "is open on the dead render" do
      assert State.setup(dead_socket(), opts()).assigns.slideover_open == true
    end

    test "is closed for a viewport one pixel under 1024" do
      assigns = State.setup(connected_socket(%{"viewport_width" => 1023}), opts()).assigns
      assert assigns.slideover_open == false
      GenServer.stop(assigns.batcher_pid)
    end

    test "is open for a viewport of exactly 1024" do
      assigns = State.setup(connected_socket(%{"viewport_width" => 1024}), opts()).assigns
      assert assigns.slideover_open == true
      GenServer.stop(assigns.batcher_pid)
    end

    test "is open for a viewport wider than 1024" do
      assigns = State.setup(connected_socket(%{"viewport_width" => 1600}), opts()).assigns
      assert assigns.slideover_open == true
      GenServer.stop(assigns.batcher_pid)
    end

    test "is closed for a narrow phone viewport" do
      assigns = State.setup(connected_socket(%{"viewport_width" => 400}), opts()).assigns
      assert assigns.slideover_open == false
      GenServer.stop(assigns.batcher_pid)
    end

    test "defaults to open when the client sent no viewport width" do
      assigns = State.setup(connected_socket(%{}), opts()).assigns
      assert assigns.slideover_open == true
      GenServer.stop(assigns.batcher_pid)
    end
  end

  describe "setup/2 connection status" do
    setup do
      previous = Application.fetch_env!(:aprsme, :disable_aprs_connection)
      on_exit(fn -> Application.put_env(:aprsme, :disable_aprs_connection, previous) end)
    end

    test "is disconnected when the APRS connection is disabled" do
      Application.put_env(:aprsme, :disable_aprs_connection, true)
      assert State.setup(dead_socket(), opts()).assigns.connection_status == "disconnected"
    end

    test "is connected when the setting is absent" do
      Application.delete_env(:aprsme, :disable_aprs_connection)
      assert State.setup(dead_socket(), opts()).assigns.connection_status == "connected"
    end

    test "is connected when the APRS connection is enabled" do
      Application.put_env(:aprsme, :disable_aprs_connection, false)
      assert State.setup(dead_socket(), opts()).assigns.connection_status == "connected"
    end
  end

  describe "initial_bounds/2" do
    test "returns bounds around the center" do
      bounds = State.initial_bounds(@center, 9)

      assert bounds.south < @center.lat and @center.lat < bounds.north
      assert bounds.west < @center.lng and @center.lng < bounds.east
    end
  end
end
