defmodule AprsmeWeb.PacketsLive.IndexTest do
  use AprsmeWeb.ConnCase, async: true

  import Phoenix.LiveViewTest

  # `extract_coordinate/2` and `format_coordinate/1` are private render helpers of
  # AprsmeWeb.PacketsLive.Index, so they are exercised through the latitude and
  # longitude columns of the live packet table. Rows arrive on the
  # "postgres:aprsme_packets" topic and are flushed into the stream on a 150 ms
  # timer, so each test pushes a packet and then waits for the flush.

  @flush_wait_ms 250

  defp push_packet(view, packet) do
    send(view.pid, {:postgres_packet, packet})
    Process.sleep(@flush_wait_ms)
    render(view)
  end

  defp coordinate_cells(view, id) do
    lat = view |> element("#packets-#{id} td:nth-child(7) span") |> render()
    lon = view |> element("#packets-#{id} td:nth-child(8) span") |> render()
    {strip_tags(lat), strip_tags(lon)}
  end

  defp strip_tags(html) do
    html |> String.replace(~r{<[^>]*>}, "") |> String.trim()
  end

  describe "latitude and longitude columns" do
    test "renders direct :lat/:lon floats to six decimal places", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      _ = push_packet(view, %{id: 1, sender: "K5AAA", lat: 35.123456789, lon: -75.654321})

      assert {"35.123457", "-75.654321"} = coordinate_cells(view, 1)
    end

    test "falls back to the PostGIS location of a Packet struct", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      _ =
        push_packet(view, %Aprsme.Packet{
          id: 2,
          sender: "K5BBB",
          base_callsign: "K5BBB",
          location: %Geo.Point{coordinates: {-75.0, 35.0}, srid: 4326}
        })

      assert {"35.000000", "-75.000000"} = coordinate_cells(view, 2)
    end

    test "falls back to data_extended latitude/longitude", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      _ =
        push_packet(view, %{
          id: 3,
          sender: "K5CCC",
          data_extended: %{latitude: 35.5, longitude: -75.5}
        })

      assert {"35.500000", "-75.500000"} = coordinate_cells(view, 3)
    end

    test "prefers direct keys over data_extended", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      _ =
        push_packet(view, %{
          id: 4,
          sender: "K5DDD",
          lat: 10.0,
          lon: 20.0,
          data_extended: %{latitude: 30.0, longitude: 40.0}
        })

      assert {"10.000000", "20.000000"} = coordinate_cells(view, 4)
    end

    test "renders empty cells for a packet with no coordinates anywhere", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      _ = push_packet(view, %{id: 5, sender: "K5EEE"})

      assert {"", ""} = coordinate_cells(view, 5)
    end

    test "truncates an over-precise string coordinate to six decimals", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      _ = push_packet(view, %{id: 6, sender: "K5FFF", lat: "35.12345678901", lon: "-75.12"})

      # Long strings are truncated; short ones pass through untouched.
      assert {"35.123456", "-75.12"} = coordinate_cells(view, 6)
    end

    test "stringifies a non-float, non-binary coordinate", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      _ = push_packet(view, %{id: 7, sender: "K5GGG", lat: 35, lon: -75})

      assert {"35", "-75"} = coordinate_cells(view, 7)
    end
  end

  describe "page rendering" do
    test "renders one page heading, a table caption, and a polite status region", %{conn: conn} do
      {:ok, _view, html} = live(conn, ~p"/packets", on_error: :warn)

      assert html =~ ~r{<h1[^>]*>Live packets</h1>}
      assert html =~ "<caption"
      assert html =~ ~s(aria-live="polite")
    end
  end

  describe "the bounded packet stream" do
    test "keeps only the newest 100 rows", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      # One flush timer covers the whole burst, so all 105 land in a single
      # flush and the stream's :limit has to shed the 5 oldest.
      for id <- 1..105 do
        send(view.pid, {:postgres_packet, %{id: id, sender: "K5HHH", base_callsign: "K5HHH"}})
      end

      Process.sleep(@flush_wait_ms)
      html = render(view)

      assert length(Regex.scan(~r/id="packets-\d+"/, html)) == 100
      # at: 0 puts the newest at the front and a positive limit keeps the front.
      assert html =~ ~s(id="packets-105")
      assert html =~ ~s(id="packets-6")
      refute html =~ ~s(id="packets-5")
      refute html =~ ~s(id="packets-1")
      assert html =~ "Showing 100 packets"
    end
  end
end
