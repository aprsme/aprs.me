defmodule AprsmeWeb.InfoLive.ShowFullRenderTest do
  use AprsmeWeb.ConnCase

  import Aprsme.PacketsFixtures
  import Phoenix.LiveViewTest

  @moduletag :capture_log

  describe "InfoLive.Show with real packet data" do
    test "renders full station info for a callsign with a position packet", %{conn: conn} do
      _packet =
        packet_fixture(%{
          sender: "INFO1",
          base_callsign: "INFO1",
          ssid: "0",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.5"),
          has_position: true,
          path: "WIDE1-1,qAC,T2TEXAS",
          data_type: "position"
        })

      {:ok, _lv, html} = live(conn, ~p"/info/INFO1", on_error: :warn)

      assert html =~ "INFO1"
    end

    test "renders info with a weather packet", %{conn: conn} do
      _packet =
        packet_fixture(%{
          sender: "INFO2",
          base_callsign: "INFO2",
          ssid: "0",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("40.7"),
          lon: Decimal.new("-74.0"),
          has_position: true,
          temperature: 72.5,
          humidity: 50,
          pressure: 1013.2,
          path: "qAC,T2NY"
        })

      {:ok, _lv, html} = live(conn, ~p"/info/INFO2", on_error: :warn)
      assert html =~ "INFO2"
    end

    test "renders info with a mic-e data_extended packet", %{conn: conn} do
      _packet =
        packet_fixture(%{
          sender: "MICE1",
          base_callsign: "MICE1",
          ssid: "9",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("35.0"),
          lon: Decimal.new("-90.0"),
          has_position: true,
          data_type: "mic_e",
          course: 45,
          speed: 10.5,
          altitude: 100.0,
          path: "WIDE1-1"
        })

      {:ok, _lv, html} = live(conn, ~p"/info/MICE1-9", on_error: :warn)
      assert html =~ "MICE1"
    end

    test "renders info with an SSID-only path query (e.g., K1ABC-15)", %{conn: conn} do
      _packet =
        packet_fixture(%{
          sender: "K1ABC-15",
          base_callsign: "K1ABC",
          ssid: "15",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("42.0"),
          lon: Decimal.new("-72.0"),
          has_position: true,
          path: "WIDE1-1,WIDE2-1,qAO,K5XYZ*"
        })

      {:ok, _lv, html} = live(conn, ~p"/info/K1ABC-15", on_error: :warn)
      assert html =~ "K1ABC-15"
    end

    test "renders info for a station with a weather-only packet", %{conn: conn} do
      _packet =
        packet_fixture(%{
          sender: "WXONLY",
          base_callsign: "WXONLY",
          ssid: "0",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("38.0"),
          lon: Decimal.new("-77.0"),
          has_position: true,
          has_weather: true,
          data_type: "weather",
          temperature: 68.0,
          humidity: 80.0,
          pressure: 1010.0,
          wind_speed: 3.0,
          wind_direction: 270,
          wind_gust: 5.0,
          rain_1h: 0.0,
          rain_24h: 0.5,
          rain_since_midnight: 0.3
        })

      {:ok, _lv, html} = live(conn, ~p"/info/WXONLY", on_error: :warn)
      assert html =~ "WXONLY"
    end

    test "renders a station with a rich APRS path exercising decoders", %{conn: conn} do
      _packet =
        packet_fixture(%{
          sender: "PATH2",
          base_callsign: "PATH2",
          ssid: "0",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("30.0"),
          lon: Decimal.new("-90.0"),
          has_position: true,
          # Mixes q-construct, WIDE, TRACE, RELAY, TCPIP, generic digi, and bare station.
          path: "WIDE1-1,WIDE2-2,TRACE3-3,RELAY,TCPIP*,K5ABC-1,N0CALL,qAC"
        })

      {:ok, _lv, html} = live(conn, ~p"/info/PATH2", on_error: :warn)
      assert html =~ "PATH2"
    end

    test "renders a station with a packet that has a nil path", %{conn: conn} do
      _packet =
        packet_fixture(%{
          sender: "NOPATH",
          base_callsign: "NOPATH",
          ssid: "0",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("30.0"),
          lon: Decimal.new("-90.0"),
          has_position: true,
          path: nil
        })

      {:ok, _lv, html} = live(conn, ~p"/info/NOPATH", on_error: :warn)
      assert html =~ "NOPATH"
    end

    test "posts a postgres_packet broadcast to InfoLive.Show without crashing", %{conn: conn} do
      _packet =
        packet_fixture(%{
          sender: "BC1",
          base_callsign: "BC1",
          ssid: "0",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.5"),
          has_position: true,
          path: "WIDE1-1"
        })

      {:ok, lv, _html} = live(conn, ~p"/info/BC1", on_error: :warn)

      broadcast_payload = %{
        sender: "BC1",
        base_callsign: "BC1",
        ssid: "0",
        lat: 33.1,
        lon: -96.6,
        received_at: DateTime.utc_now(),
        has_position: true,
        path: "WIDE1-1"
      }

      send(lv.pid, {:postgres_packet, broadcast_payload})
      Process.sleep(50)
      assert render(lv) =~ "BC1"
    end
  end
end
