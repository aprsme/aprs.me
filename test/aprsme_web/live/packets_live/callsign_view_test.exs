defmodule AprsmeWeb.PacketsLive.CallsignViewTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures
  import Phoenix.LiveViewTest

  alias AprsmeWeb.PacketsLive.CallsignView

  describe "mount" do
    test "renders the page for a callsign with no existing packets", %{conn: conn} do
      {:ok, _view, html} = live(conn, "/packets/NOPACKETS", on_error: :warn)
      assert html =~ "NOPACKETS"
    end

    test "normalizes a lowercase callsign", %{conn: conn} do
      {:ok, _view, html} = live(conn, "/packets/abc1xyz", on_error: :warn)
      assert html =~ "ABC1XYZ"
    end

    test "renders with existing packet in db", %{conn: conn} do
      _packet =
        packet_fixture(%{
          sender: "LIVEPKT-1",
          base_callsign: "LIVEPKT",
          ssid: "1",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.0")
        })

      {:ok, _view, html} = live(conn, "/packets/LIVEPKT-1", on_error: :warn)
      assert html =~ "LIVEPKT-1"
    end

    test "names the callsign in the page heading and captions the table", %{conn: conn} do
      {:ok, _view, html} = live(conn, "/packets/CAPTION1", on_error: :warn)

      assert html =~ ~r{<h1[^>]*>\s*Packets for CAPTION1\s*</h1>}
      assert html =~ "<caption"
      assert html =~ ~s(aria-live="polite")
    end
  end

  describe "identical beacons" do
    test "repeated byte-identical packets get distinct row ids", %{conn: conn} do
      now = DateTime.utc_now()

      # Same raw text => same packet id; only received_at tells them apart.
      stored =
        for minutes <- [30, 20, 10] do
          packet_fixture(%{
            sender: "SAMEBCN-1",
            base_callsign: "SAMEBCN",
            ssid: "1",
            id: "5a3f0c4e-1111-4222-8333-444455556666",
            received_at: DateTime.shift(now, minute: -minutes),
            raw_packet: "SAMEBCN-1>APRS:!3300.00N/09600.00W-same"
          })
        end

      assert stored |> Enum.map(& &1.id) |> Enum.uniq() |> length() == 1

      {:ok, view, _html} = live(conn, "/packets/SAMEBCN-1", on_error: :warn)

      ids =
        ~r/<tr[^>]*\sid="(packet-[^"]+)"/
        |> Regex.scan(render(view), capture: :all_but_first)
        |> List.flatten()

      assert length(ids) == 3
      assert ids |> Enum.uniq() |> length() == 3
    end
  end

  describe "live packet broadcast edge cases" do
    test "broadcasts exceeding 100 packets carry the oldest out of live buffer", %{conn: conn} do
      # Pre-seed a packet so stored=[packet], live=[].
      _p =
        packet_fixture(%{
          sender: "OVERFLOW-1",
          base_callsign: "OVERFLOW",
          ssid: "1",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.0")
        })

      {:ok, view, _html} = live(conn, "/packets/OVERFLOW-1", on_error: :warn)

      # Broadcast enough live packets to overflow the 100-packet total.
      for i <- 1..110 do
        payload = %{
          sender: "OVERFLOW-1",
          base_callsign: "OVERFLOW",
          ssid: "1",
          received_at: DateTime.shift(DateTime.utc_now(), second: i),
          data_type: :position,
          destination: "APRS",
          path: "",
          device_identifier: "APRS",
          data_extended: %{symbol_table_id: "/", symbol_code: ">"}
        }

        Phoenix.PubSub.broadcast(
          Aprsme.PubSub,
          "packets:OVERFLOW-1",
          {:postgres_packet, payload}
        )
      end

      html = render(view)
      assert html =~ "OVERFLOW-1"
    end

    test "handles broadcast with iso8601 string timestamp", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets/STRTIME-1", on_error: :warn)

      payload = %{
        sender: "STRTIME-1",
        base_callsign: "STRTIME",
        ssid: "1",
        received_at: DateTime.to_iso8601(DateTime.utc_now()),
        data_type: :position,
        destination: "APRS",
        path: "",
        data_extended: %{symbol_table_id: "/", symbol_code: ">"}
      }

      Phoenix.PubSub.broadcast(Aprsme.PubSub, "packets:STRTIME-1", {:postgres_packet, payload})
      assert render(view) =~ "STRTIME-1"
    end

    test "ignores unknown messages without crashing", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets/UNKMSG-1", on_error: :warn)
      send(view.pid, :some_random)
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(view)
      assert Process.alive?(view.pid)
    end
  end

  describe "live packet broadcast" do
    test "handles raw broadcast packet without :data key", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets/DB0WUN-13")

      # Simulate a raw broadcast payload (as it arrives from the APRS pipeline)
      # This map does NOT have a :data key — only %Packet{} structs do
      raw_payload = %{
        sender: "DB0WUN-13",
        data_type: :weather,
        destination: "APN000",
        path: "TCPIP*,qAC,T2EISBERG",
        base_callsign: "DB0WUN",
        ssid: "13",
        received_at: DateTime.utc_now(),
        latitude: Decimal.new("50.0001"),
        longitude: Decimal.new("12.1393"),
        temperature: 31,
        humidity: 89,
        wind_speed: 3,
        comment: "232/003g009t031r000p000P000b10215h89L000eMB63",
        device_identifier: "APN000",
        data_extended: %{
          data_type: :weather,
          comment: "232/003g009t031r000p000P000b10215h89L000eMB63",
          latitude: Decimal.new("50.0001"),
          longitude: Decimal.new("12.1393"),
          symbol_code: "_",
          symbol_table_id: "/"
        }
      }

      Phoenix.PubSub.broadcast(Aprsme.PubSub, "packets:DB0WUN-13", {:postgres_packet, raw_payload})

      # Should render without crashing
      html = render(view)
      assert html =~ "DB0WUN-13"
    end
  end

  describe "base callsign page" do
    test "lists stored packets from every SSID of the base callsign", %{conn: conn} do
      _p1 =
        packet_fixture(%{
          sender: "BASEV-9",
          base_callsign: "BASEV",
          ssid: "9",
          received_at: DateTime.utc_now()
        })

      _p2 =
        packet_fixture(%{
          sender: "OTHERX-1",
          base_callsign: "OTHERX",
          ssid: "1",
          received_at: DateTime.utc_now()
        })

      {:ok, _view, html} = live(conn, "/packets/BASEV", on_error: :warn)

      assert html =~ "BASEV-9"
      refute html =~ "OTHERX-1"
    end

    test "updates live when any SSID of the base callsign transmits", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets/BASEL", on_error: :warn)

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet,
         %{
           sender: "BASEL-7",
           base_callsign: "BASEL",
           data_type: "status",
           path: "APRS",
           received_at: DateTime.utc_now()
         }}
      )

      send(view.pid, :flush_packets)

      assert render(view) =~ "BASEL-7"
    end

    test "ignores live packets from other stations", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets/BASEF", on_error: :warn)

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet,
         %{
           sender: "NOPE-2",
           base_callsign: "NOPE",
           data_type: "status",
           path: "APRS",
           received_at: DateTime.utc_now()
         }}
      )

      send(view.pid, :flush_packets)

      refute render(view) =~ "NOPE-2"
    end

    test "a full callsign page still shows only that sender", %{conn: conn} do
      _p1 =
        packet_fixture(%{
          sender: "EXACT-9",
          base_callsign: "EXACT",
          ssid: "9",
          received_at: DateTime.utc_now()
        })

      _p2 =
        packet_fixture(%{
          sender: "EXACT-1",
          base_callsign: "EXACT",
          ssid: "1",
          received_at: DateTime.utc_now()
        })

      {:ok, _view, html} = live(conn, "/packets/EXACT-9", on_error: :warn)

      assert html =~ "EXACT-9"
      refute html =~ "EXACT-1"
    end

    test "a non-numeric suffix page still updates live from its exact topic", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets/NFOXR-R", on_error: :warn)

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "packets:NFOXR-R",
        {:postgres_packet,
         %{
           sender: "NFOXR-R",
           base_callsign: "NFOXR",
           data_type: "status",
           path: "APRS",
           received_at: DateTime.utc_now()
         }}
      )

      send(view.pid, :flush_packets)

      assert render(view) =~ "NFOXR-R"
    end

    test "a non-numeric suffix page ignores the all-packets topic", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets/NFOXQ-R", on_error: :warn)

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet,
         %{
           sender: "NFOXQ-R-1",
           base_callsign: "NFOXQ",
           data_type: "status",
           path: "APRS",
           received_at: DateTime.utc_now()
         }}
      )

      send(view.pid, :flush_packets)

      refute render(view) =~ "NFOXQ-R-1"
    end

    test "a non-numeric suffix page lists only that exact sender", %{conn: conn} do
      _p1 =
        packet_fixture(%{
          sender: "NFOXS-R",
          base_callsign: "NFOXS",
          received_at: DateTime.utc_now()
        })

      _p2 =
        packet_fixture(%{
          sender: "NFOXS-R-2",
          base_callsign: "NFOXS",
          received_at: DateTime.utc_now()
        })

      {:ok, _view, html} = live(conn, "/packets/NFOXS-R", on_error: :warn)

      assert html =~ "NFOXS-R"
      refute html =~ "NFOXS-R-2"
    end
  end

  describe "pubsub subscription on the dead render" do
    test "a full callsign request does not subscribe the request process", %{conn: conn} do
      conn = get(conn, "/packets/DEADSUB-1")
      assert html_response(conn, 200) =~ "DEADSUB-1"

      Phoenix.PubSub.broadcast(Aprsme.PubSub, "packets:DEADSUB-1", {:postgres_packet, %{sender: "DEADSUB-1"}})

      refute_received {:postgres_packet, _}
    end

    test "a base callsign request does not subscribe the request process", %{conn: conn} do
      conn = get(conn, "/packets/DEADSUB")
      assert html_response(conn, 200) =~ "DEADSUB"

      Phoenix.PubSub.broadcast(Aprsme.PubSub, "postgres:aprsme_packets", {:postgres_packet, %{sender: "DEADSUB-2"}})

      refute_received {:postgres_packet, _}
    end
  end

  describe "base callsign family matching on payload fields" do
    test "a payload carrying only a sender is matched by that sender", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets/BASEO", on_error: :warn)

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet, %{sender: "BASEO-3", data_type: "status", path: "APRS", received_at: DateTime.utc_now()}}
      )

      send(view.pid, :flush_packets)

      assert render(view) =~ "BASEO-3"
    end
  end

  describe "packet_row_id/1" do
    test "combines the id with the microsecond timestamp of an ISO 8601 string" do
      packet = %{"id" => "abc", "received_at" => "2026-01-01T00:00:00Z"}

      assert CallsignView.packet_row_id(packet) == "abc-1767225600000000"
    end

    test "an unparseable timestamp string counts as 0" do
      packet = %{"id" => "abc", "received_at" => "not a time"}

      assert CallsignView.packet_row_id(packet) == "abc-0"
    end

    test "a DateTime timestamp keeps microsecond precision" do
      packet = %{id: "abc", received_at: ~U[2026-01-01 00:00:00.123456Z]}

      assert CallsignView.packet_row_id(packet) == "abc-1767225600123456"
    end

    test "a missing timestamp counts as 0" do
      assert CallsignView.packet_row_id(%{"id" => "abc"}) == "abc-0"
    end
  end

  describe "object packets" do
    test "a live object packet shows the originating station, matching reloaded rows", %{conn: conn} do
      {:ok, view, _html} = live(conn, "/packets/OBJPG2-10", on_error: :warn)

      {_insert_attrs, bcast} =
        Aprsme.PacketIngest.prepare(%{
          sender: "OBJPG2-10",
          base_callsign: "OBJPG2",
          ssid: "10",
          data_type: "object",
          lat: 35.0,
          lon: -75.0,
          path: "APRS,qAR,IGATE",
          information_field: ";146.94-TX*192200z3500.00N/07500.00W#Test",
          raw_packet: "OBJPG2-10>APRS:;146.94-TX*192200z3500.00N/07500.00W#Test"
        })

      send(view.pid, {:postgres_packet, bcast.payload})
      send(view.pid, :flush_packets)
      html = render(view)

      assert html =~ "OBJPG2-10"
      assert html =~ "(146.94-TX)"
    end
  end
end
