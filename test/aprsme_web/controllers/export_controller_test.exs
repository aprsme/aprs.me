defmodule AprsmeWeb.ExportControllerTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures

  describe "GET /export/:callsign/track.gpx" do
    test "downloads a GPX track of positioned packets", %{conn: conn} do
      packet_fixture(%{
        sender: "TRK-1",
        lat: Decimal.new("35.1234"),
        lon: Decimal.new("-97.5678"),
        altitude: 420.0,
        course: 90,
        speed: 15.5,
        comment: "rolling",
        received_at: DateTime.utc_now()
      })

      # A status packet without a position is part of the history but must not
      # become a track point.
      packet_fixture(%{
        sender: "TRK-1",
        lat: nil,
        lon: nil,
        has_position: false,
        data_type: "status",
        raw_packet: "TRK-1>APRS:>status"
      })

      conn = get(conn, ~p"/export/TRK-1/track.gpx")

      assert ["application/gpx+xml" <> _rest] = get_resp_header(conn, "content-type")
      assert get_resp_header(conn, "content-disposition") == [~s(attachment; filename="TRK-1-track.gpx")]

      body = response(conn, 200)
      assert body =~ ~s(<name>TRK-1</name>)
      assert body =~ ~s(<trkpt lat="35.1234" lon="-97.5678">)
      # Altitude is stored in feet; GPX 1.1 elevation is metres.
      assert body =~ "<ele>128.02</ele>"
      assert body =~ "<time>"
      assert body =~ "<cmt>rolling</cmt>"
      # Course and speed are not GPX 1.1 wptType elements, so they live in extensions.
      assert body =~ ~s(xmlns:aprs="https://aprs.me/gpx/1")
      assert body =~ "<extensions><aprs:course>90</aprs:course><aprs:speed>15.5</aprs:speed></extensions>"
      refute body =~ "<course>"
      refute body =~ "<speed>"
      assert Enum.count(String.split(body, "<trkpt")) - 1 == 1
    end

    test "skips no-GPS-fix default positions the map hides", %{conn: conn} do
      packet_fixture(%{
        sender: "BOG-1",
        lat: Decimal.new("50.0"),
        lon: Decimal.new("-3.0"),
        received_at: DateTime.shift(DateTime.utc_now(), minute: -1)
      })

      packet_fixture(%{
        sender: "BOG-1",
        lat: Decimal.new("0"),
        lon: Decimal.new("0"),
        received_at: DateTime.shift(DateTime.utc_now(), second: -30)
      })

      packet_fixture(%{
        sender: "BOG-1",
        lat: Decimal.new("35.1234"),
        lon: Decimal.new("-97.5678"),
        received_at: DateTime.utc_now()
      })

      body = conn |> get(~p"/export/BOG-1/track.gpx") |> response(200)

      assert body =~ ~s(<trkpt lat="35.1234" lon="-97.5678">)
      assert Enum.count(String.split(body, "<trkpt")) - 1 == 1
    end

    test "returns 404 for an invalid callsign", %{conn: conn} do
      conn = get(conn, "/export/not%20a%20call/track.gpx")

      assert response(conn, 404)
    end
  end

  describe "GET /export/:callsign/packets.csv" do
    test "downloads a CSV of packet history", %{conn: conn} do
      received_at = DateTime.truncate(DateTime.utc_now(), :second)

      packet_fixture(%{
        sender: "CSV-1",
        lat: Decimal.new("35.1234"),
        lon: Decimal.new("-97.5678"),
        course: 90,
        speed: 15.5,
        temperature: 21.5,
        comment: "contains, a comma",
        received_at: received_at
      })

      conn = get(conn, ~p"/export/CSV-1/packets.csv")

      assert ["text/csv" <> _rest] = get_resp_header(conn, "content-type")
      assert get_resp_header(conn, "content-disposition") == [~s(attachment; filename="CSV-1-packets.csv")]

      body = response(conn, 200)
      [header | rows] = String.split(String.trim(body), "\n")

      assert header =~ "received_at"
      assert header =~ "latitude"
      assert header =~ "temperature"
      assert header =~ "raw_packet"
      assert length(rows) == 1

      row = hd(rows)
      assert row =~ "CSV-1"
      assert row =~ DateTime.to_iso8601(received_at)
      assert row =~ "35.1234"
      assert row =~ "-97.5678"
      assert row =~ "21.5"
      # Comma-bearing fields are quoted so columns do not drift.
      assert row =~ ~s("contains, a comma")
    end

    test "neutralizes formula-leading text cells but keeps negative numbers", %{conn: conn} do
      packet_fixture(%{
        sender: "INJ-1",
        lat: Decimal.new("35.1234"),
        lon: Decimal.new("-97.5678"),
        comment: ~s{=HYPERLINK("http://x","click")},
        raw_packet: "@cmd",
        received_at: DateTime.utc_now()
      })

      [_header, row] =
        conn |> get(~p"/export/INJ-1/packets.csv") |> response(200) |> String.trim() |> String.split("\n")

      assert row =~ ~s|"'=HYPERLINK(""http://x"",""click"")"|
      assert row =~ ",'@cmd"
      assert row =~ ",-97.5678,"
      refute row =~ "'-97.5678"
    end

    test "honors the hours window", %{conn: conn} do
      packet_fixture(%{
        sender: "OLD-1",
        received_at: DateTime.shift(DateTime.utc_now(), day: -2)
      })

      packet_fixture(%{
        sender: "OLD-1",
        received_at: DateTime.utc_now()
      })

      conn = get(conn, ~p"/export/OLD-1/packets.csv?hours=1")

      [header | rows] = conn |> response(200) |> String.trim() |> String.split("\n")
      assert header =~ "received_at"
      assert length(rows) == 1
    end

    test "returns 404 for an invalid callsign", %{conn: conn} do
      conn = get(conn, "/export/%/packets.csv")

      assert response(conn, 404)
    end
  end
end
