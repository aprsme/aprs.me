defmodule AprsmeWeb.MapLive.MapDisplayTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures
  import Phoenix.ConnTest, except: [build_conn: 0]
  import Phoenix.LiveViewTest

  alias AprsmeWeb.MapLive.DataBuilder

  setup do
    Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)
    :ok
  end

  describe "trail duration from the URL" do
    test "is pushed to the client when the map becomes ready", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=10&trail=24&hist=24", on_error: :warn)

      render_hook(view, "map_ready", %{})

      assert_push_event(view, "update_trail_duration", %{duration_hours: 24})
    end

    test "defaults to one hour", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=10", on_error: :warn)

      render_hook(view, "map_ready", %{})

      assert_push_event(view, "update_trail_duration", %{duration_hours: 1})
    end
  end

  describe "zoom changes that do not come from the map" do
    test "Locate / set_location from heat-map zoom switches to markers", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=5", on_error: :warn)
      render_hook(view, "map_ready", %{})

      render_hook(view, "set_location", %{"lat" => 33.2, "lng" => -96.4})

      assert_push_event(view, "show_markers", %{})
      assert_push_event(view, "zoom_to_location", %{zoom: 12})
      assert :sys.get_state(view.pid).socket.assigns.map_zoom == 12
    end

    test "the move updates the URL, so a reload or shared link lands where the map is", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=5", on_error: :warn)
      render_hook(view, "map_ready", %{})

      render_hook(view, "set_location", %{"lat" => 33.2, "lng" => -96.4})

      assert_patch(view, "/?lat=33.2&lng=-96.4&z=12")
    end

    test "the transition loads history for the destination viewport, not the one being left", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=45&lng=-100&z=5", on_error: :warn)
      render_hook(view, "map_ready", %{})
      old_bounds = :sys.get_state(view.pid).socket.assigns.map_bounds

      render_hook(view, "set_location", %{"lat" => 41.0, "lng" => -8.6})

      bounds = :sys.get_state(view.pid).socket.assigns.map_bounds
      assert bounds != old_bounds
      assert bounds.west < -8.6 and bounds.east > -8.6
      assert bounds.south < 41.0 and bounds.north > 41.0
      # Nowhere near the continental US the map just left.
      assert bounds.west > -50
    end

    test "URL navigation from marker zoom into heat-map zoom switches to the heat map", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=12", on_error: :warn)
      render_hook(view, "map_ready", %{})

      render_patch(view, "/?lat=33&lng=-96&z=5")

      assert_push_event(view, "clear_all_markers", %{})
      assert_push_event(view, "show_heat_map", %{})
    end

    test "URL navigation from heat-map zoom into marker zoom switches to markers", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=5", on_error: :warn)
      render_hook(view, "map_ready", %{})

      render_patch(view, "/?lat=33&lng=-96&z=12")

      assert_push_event(view, "show_markers", %{})
    end

    test "the client's own report of a zoom it already applied does not repeat the transition", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=5", on_error: :warn)
      render_hook(view, "map_ready", %{})

      render_hook(view, "update_map_state", %{"center" => %{"lat" => 33.0, "lng" => -96.0}, "zoom" => 12})
      assert_push_event(view, "show_markers", %{})

      # Same zoom reported again (moveend after a pan): nothing to switch.
      render_hook(view, "update_map_state", %{"center" => %{"lat" => 33.1, "lng" => -96.0}, "zoom" => 12})
      refute_push_event(view, "show_markers", %{}, 50)
    end
  end

  describe "changing the tracked callsign" do
    test "clearing tracking reloads history without a pan", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/W5ABC?lat=33&lng=-96&z=10", on_error: :warn)
      render_hook(view, "map_ready", %{})

      render_hook(view, "update_map_state", %{
        "center" => %{"lat" => 33, "lng" => -96},
        "zoom" => 10,
        "bounds" => %{"north" => 34.0, "south" => 32.0, "east" => -95.0, "west" => -97.0}
      })

      generation = :sys.get_state(view.pid).socket.assigns.loading_generation

      render_hook(view, "clear_tracking", %{})

      assert_push_event(view, "clear_historical_packets", %{})
      assert :sys.get_state(view.pid).socket.assigns.loading_generation > generation
    end

    test "tracking a callsign reloads history without a pan", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=10", on_error: :warn)
      render_hook(view, "map_ready", %{})

      render_hook(view, "update_map_state", %{
        "center" => %{"lat" => 33, "lng" => -96},
        "zoom" => 10,
        "bounds" => %{"north" => 34.0, "south" => 32.0, "east" => -95.0, "west" => -97.0}
      })

      generation = :sys.get_state(view.pid).socket.assigns.loading_generation

      render_hook(view, "track_callsign", %{"callsign" => "W5ABC"})

      assert_push_event(view, "clear_historical_packets", %{})
      assert :sys.get_state(view.pid).socket.assigns.loading_generation > generation
    end
  end

  describe "live packets at low zoom" do
    test "a tracked station's new position reaches its trail line within the refresh interval", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/W5LIVE-1?lat=33&lng=-96&z=9", on_error: :warn)
      render_hook(view, "map_ready", %{})

      render_hook(view, "update_map_state", %{
        "center" => %{"lat" => 33, "lng" => -96},
        "zoom" => 9,
        "bounds" => %{"north" => 34.0, "south" => 32.0, "east" => -95.0, "west" => -97.0}
      })

      packet =
        packet_fixture(%{
          sender: "W5LIVE-1",
          base_callsign: "W5LIVE",
          ssid: "1",
          lat: 33.4,
          lon: -96.4,
          has_position: true
        })

      send(view.pid, {:packet_batch, [packet]})

      # Armed once, redrawn when the timer fires; fire it instead of sleeping.
      assert is_reference(:sys.get_state(view.pid).socket.assigns.low_zoom_refresh_timer)
      send(view.pid, :low_zoom_refresh)

      assert_push_event(view, "show_trail_line", %{callsign: "W5LIVE-1", points: points})
      assert Enum.any?(points, &(&1.lat == 33.4))
      assert :sys.get_state(view.pid).socket.assigns.low_zoom_refresh_timer == nil
    end

    test "untracked live packets at heat-map zoom arm one refresh, not one per batch", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=5", on_error: :warn)
      render_hook(view, "map_ready", %{})

      render_hook(view, "update_map_state", %{
        "center" => %{"lat" => 33, "lng" => -96},
        "zoom" => 5,
        "bounds" => %{"north" => 36.0, "south" => 30.0, "east" => -93.0, "west" => -99.0}
      })

      first =
        packet_fixture(%{sender: "HEAT-1", base_callsign: "HEAT", ssid: "1", lat: 33.4, lon: -96.4, has_position: true})

      second =
        packet_fixture(%{sender: "HEAT-2", base_callsign: "HEAT", ssid: "2", lat: 33.5, lon: -96.5, has_position: true})

      send(view.pid, {:packet_batch, [first]})
      timer = :sys.get_state(view.pid).socket.assigns.low_zoom_refresh_timer
      send(view.pid, {:packet_batch, [second]})

      assert is_reference(timer)
      assert :sys.get_state(view.pid).socket.assigns.low_zoom_refresh_timer == timer

      send(view.pid, :low_zoom_refresh)
      assert_push_event(view, "show_heat_map", %{heat_points: _})
    end

    test "no refresh is armed at marker zoom", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=12", on_error: :warn)
      render_hook(view, "map_ready", %{})

      packet =
        packet_fixture(%{sender: "NEAR-1", base_callsign: "NEAR", ssid: "1", lat: 33.0, lon: -96.0, has_position: true})

      send(view.pid, {:packet_batch, [packet]})

      assert :sys.get_state(view.pid).socket.assigns.low_zoom_refresh_timer == nil
    end
  end

  describe "popup links" do
    test "encode the station name so the link target equals the displayed name" do
      packet = %{
        id: 1,
        base_callsign: "A&B+1",
        sender: "A&B+1",
        ssid: nil,
        data_type: "object",
        symbol_table_id: "/",
        symbol_code: "O",
        lat: 33.0,
        lon: -96.0,
        received_at: DateTime.utc_now()
      }

      popup = DataBuilder.build_packet_data(packet, true, "en")["popup"]

      assert popup =~ ~s(href="/?call=A%26B%2B1")
      assert popup =~ ~s(href="/info/A%26B%2B1")
      refute popup =~ "call=A&amp;B"
    end
  end

  describe "packet batcher crash" do
    test "the map stays mounted and gets a new batcher", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=10", on_error: :warn)

      old_pid = :sys.get_state(view.pid).socket.assigns.batcher_pid
      assert is_pid(old_pid) and Process.alive?(old_pid)

      ref = Process.monitor(view.pid)
      Process.exit(old_pid, :kill)
      refute_receive {:DOWN, ^ref, :process, _, _}, 100

      new_pid = :sys.get_state(view.pid).socket.assigns.batcher_pid
      assert is_pid(new_pid) and new_pid != old_pid and Process.alive?(new_pid)
      assert render(view) =~ "aprs-map"
    end
  end
end
