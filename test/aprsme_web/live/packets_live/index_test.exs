defmodule AprsmeWeb.PacketsLive.IndexTest do
  # async: false — PacketsLive subscribes to the shared
  # "postgres:aprsme_packets" topic, so packets broadcast by any concurrently
  # running test land in this view's buffer too. The bounded-stream test asserts
  # exactly which of its own 105 rows survive the stream's :limit, which only
  # holds when this view is the sole producer.
  use AprsmeWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  # `extract_coordinate/2` and `format_coordinate/1` are private render helpers of
  # AprsmeWeb.PacketsLive.Index, so they are exercised through the latitude and
  # longitude columns of the live packet table. Rows arrive on the
  # "postgres:aprsme_packets" topic and are buffered in socket.private until a
  # :flush_packets message drains them into the stream.

  # Rather than sleeping past the LiveView's 150 ms flush timer, send the very
  # message that timer would send and then use render/1 as a barrier: render/1
  # is a GenServer.call, so it queues behind both the packet and the flush
  # already sitting in the LiveView's mailbox. The pending timer still fires
  # later and flushes an empty buffer, which is a no-op.
  defp flush(view) do
    send(view.pid, :flush_packets)
    render(view)
  end

  defp push_packet(view, packet) do
    send(view.pid, {:postgres_packet, packet})
    flush(view)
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

  describe "symbol and sender columns" do
    # The broadcast payload is the flattened packet: the symbol is at the top
    # level (:data_extended is dropped before broadcast).
    defp live_packet(id, attrs) do
      Map.merge(
        %{
          id: id,
          sender: "W5ABC-9",
          base_callsign: "W5ABC",
          ssid: "9",
          data_type: "position",
          path: "WIDE1-1",
          received_at: DateTime.utc_now()
        },
        attrs
      )
    end

    test "shows the packet's actual symbol table and code", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets", on_error: :warn)

      push_packet(view, live_packet("sym-1", %{symbol_table_id: "\\", symbol_code: "k"}))
      push_packet(view, live_packet("sym-2", %{sender: "W5ABC-1", ssid: "1", symbol_table_id: "/", symbol_code: "["}))

      assert view |> element("#packets-sym-1 td:nth-child(5) span") |> render() |> strip_tags() == "\\k"
      assert view |> element("#packets-sym-2 td:nth-child(5) span") |> render() |> strip_tags() == "/["
    end

    test "an overlay character is shown as the table", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets", on_error: :warn)

      push_packet(view, live_packet("sym-3", %{symbol_table_id: "D", symbol_code: "#"}))

      assert view |> element("#packets-sym-3 td:nth-child(5) span") |> render() |> strip_tags() == "D#"
    end

    test "the sender links to the packets of that exact sender, SSID included", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets", on_error: :warn)

      push_packet(view, live_packet("lnk-1", %{symbol_table_id: "/", symbol_code: ">"}))

      assert view |> element(~s|#packets-lnk-1 td:nth-child(1) a[href="/packets/W5ABC-9"]|) |> has_element?()
      assert view |> element(~s|#packets-lnk-1 td:nth-child(3) a[href="/packets/W5ABC"]|) |> has_element?()
    end
  end

  describe "pubsub subscription" do
    test "the connected view receives packets broadcast on postgres:aprsme_packets", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      :ok =
        Phoenix.PubSub.broadcast(
          Aprsme.PubSub,
          "postgres:aprsme_packets",
          {:postgres_packet, %{id: 41, sender: "K5SUB"}}
        )

      html = flush(view)

      assert html =~ ~s(id="packets-41")
    end

    test "the dead render does not subscribe the request process", %{conn: conn} do
      conn = get(conn, ~p"/packets")
      assert html_response(conn, 200) =~ "Live packets"

      :ok = Phoenix.PubSub.broadcast(Aprsme.PubSub, "postgres:aprsme_packets", {:postgres_packet, %{id: 42}})

      refute_received {:postgres_packet, _}
    end
  end

  describe "announced packet count throttle" do
    defp set_last_announce_at(view, value) do
      :sys.replace_state(view.pid, fn state -> put_in(state.socket.private[:last_announce_at], value) end)
    end

    defp announced_count(view), do: :sys.get_state(view.pid).socket.assigns.announced_packet_count

    test "the first flush announces immediately", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)
      assert announced_count(view) == 0

      html = push_packet(view, %{id: 51, sender: "K5ONE"})

      assert announced_count(view) == 1
      assert html =~ "Showing 1 packet"
    end

    test "a flush exactly 5 seconds after the last announcement announces again", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)
      push_packet(view, %{id: 52, sender: "K5ONE"})
      assert announced_count(view) == 1

      set_last_announce_at(view, System.monotonic_time(:second) - 5)
      push_packet(view, %{id: 53, sender: "K5TWO"})

      assert announced_count(view) == 2
    end

    test "a flush within 5 seconds of the last announcement keeps the old announced count", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)
      push_packet(view, %{id: 54, sender: "K5ONE"})
      assert announced_count(view) == 1

      set_last_announce_at(view, System.monotonic_time(:second))
      push_packet(view, %{id: 55, sender: "K5TWO"})

      assert :sys.get_state(view.pid).socket.assigns.packet_count == 2
      assert announced_count(view) == 1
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

      # A single flush covers the whole burst, so all 105 land at once and the
      # stream's :limit has to shed the 5 oldest.
      for id <- 1..105 do
        send(view.pid, {:postgres_packet, %{id: id, sender: "K5HHH", base_callsign: "K5HHH"}})
      end

      html = flush(view)

      assert length(Regex.scan(~r/id="packets-\d+"/, html)) == 100
      # at: 0 puts the newest at the front and a positive limit keeps the front.
      assert html =~ ~s(id="packets-105")
      assert html =~ ~s(id="packets-6")
      refute html =~ ~s(id="packets-5")
      refute html =~ ~s(id="packets-1")
      assert html =~ "Showing 100 packets"
    end
  end

  describe "object packets" do
    test "the sender cell shows the originating station and a working link, not the object name", %{
      conn: conn
    } do
      {:ok, view, _html} = live(conn, ~p"/packets", on_error: :warn)

      {_insert_attrs, bcast} =
        Aprsme.PacketIngest.prepare(%{
          sender: "OBJPAGE-10",
          base_callsign: "OBJPAGE",
          ssid: "10",
          data_type: "object",
          lat: 35.0,
          lon: -75.0,
          path: "APRS,qAR,IGATE",
          information_field: ";146.94-TX*192200z3500.00N/07500.00W#Test",
          raw_packet: "OBJPAGE-10>APRS:;146.94-TX*192200z3500.00N/07500.00W#Test"
        })

      html = push_packet(view, bcast.payload)

      assert html =~ ~s(/packets/OBJPAGE-10)
      refute html =~ ~s(/packets/146.94-TX)
      assert html =~ "(146.94-TX)"
    end
  end
end
