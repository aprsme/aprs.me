defmodule AprsmeWeb.InfoLive.ShowHelpersTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures
  import AprsmeWeb.TestHelpers, only: [wait_until: 2]
  import Phoenix.LiveViewTest

  alias AprsmeWeb.InfoLive.Show

  @moduletag :capture_log

  # `format_distance/2`, `haversine/4`, `calculate_course/4`, `parse_path_with_links/1`
  # and `render_symbol_html/1` are private render helpers of AprsmeWeb.InfoLive.Show,
  # so they are exercised here through the page that renders them: the "Nearby
  # Stations" table (distance + bearing + symbol) and the "Path" list (path links).

  defp station(sender, lat, lon, attrs \\ %{}) do
    %{
      sender: sender,
      received_at: DateTime.utc_now(),
      lat: Decimal.new(lat),
      lon: Decimal.new(lon),
      has_position: true
    }
    |> Map.merge(attrs)
    |> packet_fixture()
  end

  # The neighbour cell renders `{distance} @ {bearing}°`.
  defp neighbor_cell(html) do
    Regex.run(~r/([\d.]+ (?:m|km)) @ ([\d.]+)°/, html)
  end

  describe "nearby-station distance" do
    test "renders kilometres with two decimals for distances of 1 km or more", %{conn: conn} do
      station("DISTA", "33.0", "-96.0")
      # 0.1° of latitude due north is ~11.12 km.
      station("DISTB", "33.1", "-96.0")

      {:ok, _lv, html} = live(conn, ~p"/info/DISTA", on_error: :warn)

      assert [_, "11.12 km", _bearing] = neighbor_cell(html)
    end

    test "renders metres with one decimal for distances under 1 km", %{conn: conn} do
      station("NEARA", "33.0", "-96.0")
      # 0.005° of latitude due north is ~556 m.
      station("NEARB", "33.005", "-96.0")

      {:ok, _lv, html} = live(conn, ~p"/info/NEARA", on_error: :warn)

      assert [_, "556.0 m", _bearing] = neighbor_cell(html)
    end
  end

  describe "nearby-station bearing" do
    test "renders 0° for a station due north", %{conn: conn} do
      station("CRSN1", "33.0", "-96.0")
      station("CRSN2", "33.1", "-96.0")

      {:ok, _lv, html} = live(conn, ~p"/info/CRSN1", on_error: :warn)

      assert [_, _distance, "0.0"] = neighbor_cell(html)
    end

    test "renders 90° for a station due east", %{conn: conn} do
      station("CRSE1", "33.0", "-96.0")
      station("CRSE2", "33.0", "-95.9")

      {:ok, _lv, html} = live(conn, ~p"/info/CRSE1", on_error: :warn)

      assert [_, _distance, "90.0"] = neighbor_cell(html)
    end

    test "renders 180° for a station due south", %{conn: conn} do
      station("CRSS1", "33.0", "-96.0")
      station("CRSS2", "32.9", "-96.0")

      {:ok, _lv, html} = live(conn, ~p"/info/CRSS1", on_error: :warn)

      assert [_, _distance, "180.0"] = neighbor_cell(html)
    end

    test "normalizes a westward bearing into 0..360 instead of a negative angle", %{conn: conn} do
      station("CRSW1", "33.0", "-96.0")
      station("CRSW2", "33.0", "-96.1")

      {:ok, _lv, html} = live(conn, ~p"/info/CRSW1", on_error: :warn)

      assert [_, _distance, "270.0"] = neighbor_cell(html)
    end
  end

  describe "nearby-station symbol rendering" do
    test "renders a two-sprite overlay style for an alphanumeric overlay table", %{conn: conn} do
      station("SYMA", "33.0", "-96.0")

      station("SYMB", "33.01", "-96.0", %{
        symbol_table_id: "D",
        symbol_code: "&",
        data_extended: %{symbol_table_id: "D", symbol_code: "&"}
      })

      {:ok, _lv, html} = live(conn, ~p"/info/SYMA", on_error: :warn)

      # Overlay symbols stack the character sprite on top of the symbol sprite.
      assert html =~ "background-repeat: no-repeat, no-repeat"
      # The collapsed default display size.
      assert html =~ "width: 32px; height: 32px"
    end

    test "renders a single-sprite style for a standard symbol table", %{conn: conn} do
      station("SYMC", "33.0", "-96.0")

      station("SYMD", "33.01", "-96.0", %{
        symbol_table_id: "/",
        symbol_code: ">",
        data_extended: %{symbol_table_id: "/", symbol_code: ">"}
      })

      {:ok, _lv, html} = live(conn, ~p"/info/SYMC", on_error: :warn)

      # AprsSymbol.render_style/3 is the single-sprite path; only it emits opacity.
      assert html =~ "opacity: 1.0"
      assert html =~ "width: 32px; height: 32px"
      refute html =~ "background-repeat: no-repeat, no-repeat"
    end
  end

  describe "path rendering" do
    test "links real callsigns and leaves aliases and q-constructs as plain text", %{conn: conn} do
      station("PATHA", "33.0", "-96.0", %{path: "K5ABC-1,WIDE1-1,TRACE3-3,RELAY,TCPIP*,qAC"})

      {:ok, _lv, html} = live(conn, ~p"/info/PATHA", on_error: :warn)

      assert html =~ ~s(href="/info/K5ABC-1")

      refute html =~ ~s(href="/info/WIDE1-1")
      refute html =~ ~s(href="/info/TRACE3-3")
      refute html =~ ~s(href="/info/RELAY")
      refute html =~ ~s(href="/info/TCPIP")
      refute html =~ ~s(href="/info/qAC")
    end

    test "strips the heard-via asterisk from the link target but keeps it in the label", %{conn: conn} do
      station("PATHB", "33.0", "-96.0", %{path: "N0XYZ*"})

      {:ok, _lv, html} = live(conn, ~p"/info/PATHB", on_error: :warn)

      assert html =~ ~s(href="/info/N0XYZ")
      refute html =~ ~s(href="/info/N0XYZ*")
      assert html =~ "N0XYZ*"
    end

    test "trims whitespace around path elements before linking", %{conn: conn} do
      station("PATHC", "33.0", "-96.0", %{path: " K5DEF , WIDE2-2 "})

      {:ok, _lv, html} = live(conn, ~p"/info/PATHC", on_error: :warn)

      assert html =~ ~s(href="/info/K5DEF")
      refute html =~ ~s(href="/info/WIDE2-2")
    end
  end

  defp assigns(lv), do: :sys.get_state(lv.pid).socket.assigns

  defp ago(minutes), do: DateTime.shift(DateTime.utc_now(), minute: -minutes)

  # Settles the :load_aggregations message sent at mount: render/1 is a
  # GenServer.call, so it queues behind it.
  defp connected_assigns(conn, callsign) do
    {:ok, lv, _html} = live(conn, ~p"/info/#{callsign}", on_error: :warn)
    _ = render(lv)
    assigns(lv)
  end

  describe "mount on the dead render" do
    test "neither subscribes the request process nor schedules aggregations", %{conn: conn} do
      station("DEADINFO", "33.0", "-96.0")

      conn = get(conn, ~p"/info/DEADINFO")
      assert html_response(conn, 200) =~ "DEADINFO"

      Phoenix.PubSub.broadcast(Aprsme.PubSub, "packets:DEADINFO", {:postgres_packet, %{sender: "DEADINFO"}})

      refute_received {:postgres_packet, _}
      refute_received :load_aggregations
    end
  end

  describe "live updates" do
    test "a packet broadcast on the callsign topic refreshes the page with the newest packet", %{conn: conn} do
      station("LIVEINFO", "33.0", "-96.0", %{received_at: ago(2), comment: "first beacon"})
      {:ok, lv, html} = live(conn, ~p"/info/LIVEINFO", on_error: :warn)
      assert html =~ "first beacon"

      station("LIVEINFO", "33.0", "-96.0", %{received_at: ago(1), comment: "second beacon"})
      Phoenix.PubSub.broadcast(Aprsme.PubSub, "packets:LIVEINFO", {:postgres_packet, %{sender: "LIVEINFO"}})

      wait_until(fn -> render(lv) =~ "second beacon" end, 5_000)
    end

    test "ignores unrelated messages", %{conn: conn} do
      station("IGNINFO", "33.0", "-96.0")
      {:ok, lv, _html} = live(conn, ~p"/info/IGNINFO", on_error: :warn)

      send(lv.pid, :unrelated_message)
      _ = render(lv)

      assert Process.alive?(lv.pid)
    end

    test "a flush loads the newest packet and enriches it with device info", %{conn: conn} do
      older = station("FLUSHINFO", "33.0", "-96.0", %{received_at: ago(2)})
      {:ok, lv, _html} = live(conn, ~p"/info/FLUSHINFO", on_error: :warn)
      assert assigns(lv).packet.id == older.id

      newer = station("FLUSHINFO", "33.0", "-96.0", %{received_at: ago(1)})
      send(lv.pid, :flush_packets)
      _ = render(lv)

      assert assigns(lv).packet.id == newer.id
      assert Map.has_key?(assigns(lv).packet, :device_model)
    end

    test "a flush with a moved station recomputes the neighbors", %{conn: conn} do
      station("MOVINFO", "33.0", "-96.0", %{received_at: ago(2)})
      station("MOVNEAR1", "33.01", "-96.0")
      {:ok, lv, _html} = live(conn, ~p"/info/MOVINFO", on_error: :warn)
      assert Enum.map(assigns(lv).neighbors, & &1.callsign) == ["MOVNEAR1"]

      station("MOVINFO", "34.0", "-96.0", %{received_at: ago(1)})
      station("MOVNEAR2", "34.01", "-96.0")
      send(lv.pid, :flush_packets)
      _ = render(lv)

      assert [%{callsign: "MOVNEAR2"} | _] = assigns(lv).neighbors
    end

    test "a flush with an unmoved station keeps the neighbors", %{conn: conn} do
      station("STAYINFO", "33.0", "-96.0", %{received_at: ago(2)})
      station("STAYNEAR1", "33.01", "-96.0")
      {:ok, lv, _html} = live(conn, ~p"/info/STAYINFO", on_error: :warn)

      station("STAYINFO", "33.0", "-96.0", %{received_at: ago(1)})
      station("STAYNEAR2", "33.02", "-96.0")
      send(lv.pid, :flush_packets)
      _ = render(lv)

      assert Enum.map(assigns(lv).neighbors, & &1.callsign) == ["STAYNEAR1"]
    end
  end

  describe "latest packet position fill" do
    test "a latest packet without a position takes the station's own newest complete position", %{conn: conn} do
      station("FILLINFO", "33.0", "-96.0", %{received_at: ago(30)})
      # Newer but only half a position: neither coordinate pair is usable.
      packet_fixture(%{
        sender: "FILLINFO",
        received_at: ago(20),
        lat: Decimal.new("35.0"),
        lon: nil,
        has_position: false
      })

      # Another station's newer position must not be borrowed.
      station("FILLOTHER", "40.0", "-100.0", %{received_at: ago(10)})

      packet_fixture(%{
        sender: "FILLINFO",
        received_at: ago(1),
        lat: nil,
        lon: nil,
        has_position: false,
        data_type: "status",
        comment: "latest status report"
      })

      packet = connected_assigns(conn, "FILLINFO").packet

      assert packet.comment == "latest status report"
      assert_in_delta packet.lat, 33.0, 0.000001
      assert_in_delta packet.lon, -96.0, 0.000001
    end

    test "a station that never reported a position stays without one and has no neighbors", %{conn: conn} do
      # A neighbor near (0, 0), where a missing position would be searched if it were coerced to 0.0.
      station("ZERONEAR", "0.5", "0.5")

      packet_fixture(%{
        sender: "NOPOSINFO",
        received_at: ago(1),
        lat: nil,
        lon: nil,
        has_position: false,
        data_type: "status"
      })

      assigns = connected_assigns(conn, "NOPOSINFO")

      assert assigns.packet.lat == nil
      assert assigns.neighbors == []
    end

    test "an unknown station has no packet and no neighbors", %{conn: conn} do
      assigns = connected_assigns(conn, "NOBODYINFO")

      assert assigns.packet == nil
      assert assigns.neighbors == []
    end
  end

  describe "imperial nearby-station distances" do
    test "an English locale shows feet under a mile and miles from a mile up", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/info/IMPINFO", on_error: :warn)

      station("IMPINFO", "33.0", "-96.0")
      station("IMPNEAR", "33.005", "-96.0")
      station("IMPFAR", "33.1", "-96.0")
      :sys.replace_state(lv.pid, fn state -> put_in(state.socket.assigns[:locale], "en") end)

      send(lv.pid, :flush_packets)
      _ = render(lv)

      distances = Map.new(assigns(lv).neighbors, &{&1.callsign, &1.distance})
      assert distances["IMPNEAR"] == "1824.0 ft"
      assert distances["IMPFAR"] == "6.91 mi"
    end
  end

  describe "heard-by aggregations" do
    defp seed_path(sender, path, lat, lon) do
      station(sender, lat, lon, %{path: path, received_at: ago(5)})
    end

    test "a digipeater with a known position is listed with its distance", %{conn: conn} do
      seed_path("HBSRC1", "HBDIG1*,WIDE2-1", "33.5", "-96.8")
      seed_path("HBDIG1", "", "33.0", "-96.0")

      assert [row] = connected_assigns(conn, "HBSRC1").heard_by_stations

      assert row.digipeater == "HBDIG1"
      assert row.packet_count == 1
      assert is_float(row.longest_distance_km)
      assert row.longest_distance =~ " km"
    end

    test "a digipeater without a known position is listed without a distance", %{conn: conn} do
      seed_path("HBSRC2", "HBDIG2*,WIDE2-1", "33.5", "-96.8")

      assert [row] = connected_assigns(conn, "HBSRC2").heard_by_stations

      assert row.digipeater == "HBDIG2"
      assert row.packet_count == 1
      assert row.longest_distance_km == nil
      assert row.longest_distance == nil
    end

    test "stations heard by a digipeater with a known position carry a distance", %{conn: conn} do
      # Distances are measured at ingest, so the digipeater reports first.
      seed_path("HBDIG3", "", "33.0", "-96.0")
      seed_path("HBSRC3", "HBDIG3*,WIDE2-1", "33.5", "-96.8")

      assert [row] = connected_assigns(conn, "HBDIG3").stations_heard_by

      assert row.station == "HBSRC3"
      assert row.packet_count == 1
      assert is_float(row.longest_distance_km)
      assert row.longest_distance =~ " km"
    end

    test "stations heard by a digipeater without a known position carry no distance", %{conn: conn} do
      seed_path("HBSRC4", "HBDIG4*,WIDE2-1", "33.5", "-96.8")

      assert [row] = connected_assigns(conn, "HBDIG4").stations_heard_by

      assert row.station == "HBSRC4"
      assert row.longest_distance_km == nil
      assert row.longest_distance == nil
    end
  end

  describe "decoded path" do
    test "decodes each element and joins them with arrows", %{conn: conn} do
      station("DECINFO", "33.0", "-96.0", %{
        path: "WIDE1-1, WIDE2-1,WIDE3-1,WIDE4-1,WIDE5-1,TRACE6-1,TRACE7-1,qAR,K5XYZ"
      })

      {:ok, _lv, html} = live(conn, ~p"/info/DECINFO", on_error: :warn)

      assert html =~
               "WIDE1-1 (Wide area digipeater, 1 hop) → WIDE2-1 (Wide area digipeater, 2 hops) → " <>
                 "WIDE3-1 (Wide area digipeater, 3 hops) → WIDE4-1 (Wide area digipeater, 4 hops) → " <>
                 "WIDE5-1 (Wide area digipeater, 5 hops) → TRACE6-1 (Trace digipeater, 6 hops) → " <>
                 "TRACE7-1 (Trace digipeater, 7 hops) → qAR (APRS-IS relay) → K5XYZ (Station)"
    end

    test "a packet with a nil path renders without a decoded path", %{conn: conn} do
      station("NILPATH", "33.0", "-96.0", %{path: nil})

      {:ok, _lv, html} = live(conn, ~p"/info/NILPATH", on_error: :warn)

      assert html =~ "NILPATH"
      refute html =~ "Decoded Path"
    end

    test "a packet with an empty path renders without a decoded path", %{conn: conn} do
      station("EMPTYPATH", "33.0", "-96.0", %{path: ""})

      {:ok, _lv, html} = live(conn, ~p"/info/EMPTYPATH", on_error: :warn)

      assert html =~ "EMPTYPATH"
      refute html =~ "Decoded Path"
    end
  end

  describe "position_changed_for_test/2" do
    test "returns true when current packet is nil" do
      assert Show.position_changed_for_test(nil, %{lat: 1.0, lon: 1.0})
    end

    test "returns false when new packet is nil" do
      refute Show.position_changed_for_test(%{lat: 1.0, lon: 1.0}, nil)
    end

    test "returns false when positions are identical" do
      current = %{lat: 33.0, lon: -96.0}
      new = %{lat: 33.0, lon: -96.0}
      refute Show.position_changed_for_test(current, new)
    end

    test "returns true when position changes by more than threshold" do
      current = %{lat: 33.0, lon: -96.0}
      new = %{lat: 33.01, lon: -96.0}
      assert Show.position_changed_for_test(current, new)
    end

    test "returns true when either coordinate is nil" do
      assert Show.position_changed_for_test(%{lat: nil, lon: -96.0}, %{lat: 33.0, lon: -96.0})
      assert Show.position_changed_for_test(%{lat: 33.0, lon: nil}, %{lat: 33.0, lon: -96.0})
      assert Show.position_changed_for_test(%{lat: 33.0, lon: -96.0}, %{lat: nil, lon: -96.0})
      assert Show.position_changed_for_test(%{lat: 33.0, lon: -96.0}, %{lat: 33.0, lon: nil})
    end
  end
end
