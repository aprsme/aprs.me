defmodule AprsmeWeb.InfoLive.ShowHelpersTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures
  import Phoenix.LiveViewTest

  alias AprsmeWeb.InfoLive.Show

  @moduletag :capture_log

  # `format_distance/2`, `haversine/4`, `calculate_course/4`, `parse_path_with_links/1`
  # and `render_symbol_html/1` are private render helpers of AprsmeWeb.InfoLive.Show,
  # so they are exercised here through the page that renders them: the "Nearby
  # Stations" table (distance + bearing + symbol) and the "Path" list (path links).

  defp station(sender, lat, lon, attrs \\ %{}) do
    attrs
    |> Map.merge(%{
      sender: sender,
      received_at: DateTime.utc_now(),
      lat: Decimal.new(lat),
      lon: Decimal.new(lon),
      has_position: true
    })
    |> Map.new()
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
