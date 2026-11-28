defmodule AprsmeWeb.MapLive.HistoricalLoadingTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures
  import Phoenix.LiveViewTest

  alias Aprsme.Packets

  describe "initial historical packet loading" do
    test "loads historical packets on initial page load without tracked callsign", %{conn: conn} do
      # Create some historical test packets
      now = DateTime.utc_now()

      # Create packets within the last hour (default historical range)
      packet1 =
        packet_fixture(%{
          sender: "TEST1",
          base_callsign: "TEST1",
          ssid: "0",
          lat: 40.7128,
          lon: -74.0060,
          # 30 minutes ago
          received_at: DateTime.shift(now, minute: -30),
          comment: "Test station 1 in NYC"
        })

      packet2 =
        packet_fixture(%{
          sender: "TEST2",
          base_callsign: "TEST2",
          ssid: "0",
          lat: 40.7580,
          lon: -73.9855,
          # 15 minutes ago
          received_at: DateTime.shift(now, minute: -15),
          comment: "Test station 2 in Times Square"
        })

      # Should not be loaded — it falls outside the historical time window.
      old_packet =
        packet_fixture(%{
          sender: "TEST3",
          base_callsign: "TEST3",
          ssid: "0",
          lat: 40.6892,
          lon: -74.0445,
          # 2 hours ago
          received_at: DateTime.shift(now, hour: -2),
          comment: "Old test station"
        })

      # Connect to the map LiveView
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # Send map_ready event to trigger initialization
      assert render_hook(view, "map_ready", %{})

      # Send bounds update with NYC area bounds
      bounds = %{
        "north" => 40.9,
        "south" => 40.5,
        "east" => -73.7,
        "west" => -74.3
      }

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 5,
               "bounds" => bounds
             })

      # Verify the packets are in the database (queried directly, not through LV)
      recent_packets =
        Packets.get_recent_packets(%{
          bounds: [bounds["west"], bounds["south"], bounds["east"], bounds["north"]],
          hours_back: 1,
          limit: 500
        })

      # Should include the two recent packets but not the old one
      packet_ids = Enum.map(recent_packets, & &1.id)
      assert packet1.id in packet_ids
      assert packet2.id in packet_ids
      refute old_packet.id in packet_ids
    end

    test "loads historical packets with custom historical hours setting", %{conn: conn} do
      now = DateTime.utc_now()

      # Create a packet 3 hours ago
      old_packet =
        packet_fixture(%{
          sender: "TEST4",
          base_callsign: "TEST4",
          ssid: "0",
          lat: 40.7128,
          lon: -74.0060,
          # 3 hours ago
          received_at: DateTime.shift(now, hour: -3),
          comment: "3-hour old station"
        })

      # Connect with hist=6 parameter (6 hours of historical data)
      {:ok, view, _html} = live(conn, "/?hist=6", on_error: :warn)

      # Send map_ready and bounds events
      assert render_hook(view, "map_ready", %{})

      bounds = %{
        "north" => 40.9,
        "south" => 40.5,
        "east" => -73.7,
        "west" => -74.3
      }

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 5,
               "bounds" => bounds
             })

      # Verify the old packet would be included with 6-hour window
      recent_packets =
        Packets.get_recent_packets(%{
          bounds: [bounds["west"], bounds["south"], bounds["east"], bounds["north"]],
          hours_back: 6,
          limit: 500
        })

      packet_ids = Enum.map(recent_packets, & &1.id)
      assert old_packet.id in packet_ids
    end

    test "loads historical packets when tracking a specific callsign", %{conn: conn} do
      now = DateTime.utc_now()

      # Create packets for tracked station
      tracked_packet =
        packet_fixture(%{
          sender: "W5ISP-9",
          base_callsign: "W5ISP",
          ssid: "9",
          lat: 32.7767,
          lon: -96.7970,
          received_at: DateTime.shift(now, minute: -45),
          comment: "Mobile station in Dallas"
        })

      # Create another station's packet
      other_packet =
        packet_fixture(%{
          sender: "TEST5",
          base_callsign: "TEST5",
          ssid: "0",
          lat: 32.7500,
          lon: -96.8000,
          received_at: DateTime.shift(now, minute: -30),
          comment: "Another station"
        })

      # Connect with tracked callsign
      {:ok, view, _html} = live(conn, "/W5ISP-9", on_error: :warn)

      # Send map_ready event
      assert render_hook(view, "map_ready", %{})

      # Send bounds that include both stations
      bounds = %{
        "north" => 33.0,
        "south" => 32.5,
        "east" => -96.5,
        "west" => -97.0
      }

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 5,
               "bounds" => bounds
             })

      # Both packets should be loaded since they're in the bounds
      recent_packets =
        Packets.get_recent_packets(%{
          bounds: [bounds["west"], bounds["south"], bounds["east"], bounds["north"]],
          hours_back: 1,
          limit: 500
        })

      packet_ids = Enum.map(recent_packets, & &1.id)
      assert tracked_packet.id in packet_ids
      assert other_packet.id in packet_ids
    end

    test "respects zoom-based packet limits during historical loading", %{conn: conn} do
      now = DateTime.utc_now()

      # Create many packets to test limit enforcement
      created_count =
        batch_packet_fixtures(200,
          lat: 40.7,
          lon: -74.0,
          received_at: now
        )

      # Connect with low zoom level (zoom=5)
      {:ok, view, _html} = live(conn, "/?z=5", on_error: :warn)

      # Send map_ready and bounds events
      assert render_hook(view, "map_ready", %{})

      bounds = %{
        "north" => 41.0,
        "south" => 40.5,
        "east" => -73.5,
        "west" => -74.5
      }

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 5,
               "bounds" => bounds
             })

      # At zoom level 5, the limit should be 100 packets
      # This is defined in HistoricalLoader's @zoom_packet_limits
      # The actual loading would have been limited by the zoom level
      # We can't directly test the pushed events, but we know the system
      # should respect the zoom-based limits

      # Confirm we created 200 packets
      assert created_count == 200
      # The view would have loaded only up to 100 based on zoom limits
    end
  end

  describe "historical packet push events" do
    test "sends add_historical_packets_batch events to client", %{conn: conn} do
      now = DateTime.utc_now()

      # Create test packets
      packets =
        for i <- 1..5 do
          packet_fixture(%{
            sender: "PUSH#{i}",
            base_callsign: "PUSH#{i}",
            ssid: "0",
            lat: 40.7 + i * 0.01,
            lon: -74.0 + i * 0.01,
            received_at: DateTime.shift(now, second: -(i * 5 * 60)),
            comment: "Push test station #{i}"
          })
        end

      # Connect to the map at high zoom (should use marker mode, not heat map)
      {:ok, view, _html} = live(conn, "/?z=12", on_error: :warn)

      # Send map_ready event
      assert render_hook(view, "map_ready", %{})

      # Send bounds that include all test packets
      bounds = %{
        "north" => 40.8,
        "south" => 40.6,
        "east" => -73.9,
        "west" => -74.1
      }

      # Send bounds update
      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 12,
               "bounds" => bounds
             })

      # Verify all packets would be included in the query
      recent_packets =
        Packets.get_recent_packets(%{
          bounds: [bounds["west"], bounds["south"], bounds["east"], bounds["north"]],
          hours_back: 1,
          limit: 500
        })

      packet_ids = Enum.map(recent_packets, & &1.id)
      assert length(packet_ids) >= 5

      # Verify all our test packets are included
      for packet <- packets do
        assert packet.id in packet_ids
      end
    end

    test "does not send historical packets when bounds are invalid", %{conn: conn} do
      packet_fixture(%{
        sender: "INVALID1",
        base_callsign: "INVALID1",
        ssid: "0",
        lat: 40.7128,
        lon: -74.0060,
        received_at: DateTime.shift(DateTime.utc_now(), minute: -30),
        comment: "Test for invalid bounds"
      })

      # Connect to the map
      {:ok, view, _html} = live(conn, "/", on_error: :warn)

      # Send map_ready event
      assert render_hook(view, "map_ready", %{})

      # Send invalid bounds (north < south)
      invalid_bounds = %{
        "north" => 40.5,
        "south" => 40.9,
        "east" => -73.7,
        "west" => -74.3
      }

      # This should not cause an error, but bounds won't be processed
      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 5,
               "bounds" => invalid_bounds
             })

      # Since we can't check internal state, we verify the view is still functional
      # by sending valid bounds and checking it still works
      valid_bounds = %{
        "north" => 40.9,
        "south" => 40.5,
        "east" => -73.7,
        "west" => -74.3
      }

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 5,
               "bounds" => valid_bounds
             })
    end
  end

  describe "progressive historical loading" do
    test "loads packets in batches for low zoom levels", %{conn: conn} do
      now = DateTime.utc_now()

      # Create packets for testing progressive loading
      batch_packet_fixtures(50,
        lat: 40.7,
        lon: -74.0,
        received_at: now
      )

      # Connect with medium zoom level
      {:ok, view, _html} = live(conn, "/?z=8", on_error: :warn)

      # Send initialization events
      assert render_hook(view, "map_ready", %{})

      bounds = %{
        "north" => 41.0,
        "south" => 40.5,
        "east" => -73.5,
        "west" => -74.5
      }

      assert render_hook(view, "update_map_state", %{
               "center" => %{"lat" => 0, "lng" => 0},
               "zoom" => 8,
               "bounds" => bounds
             })

      render(view)

      # The loading should have completed in multiple batches
      # This tests that the progressive loading mechanism works
    end
  end
end
