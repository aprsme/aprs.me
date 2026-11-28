defmodule AprsmeWeb.InfoLive.HeardByTest do
  # async: false — the info page reads and seeds the process-global :query_cache ETS table.
  use AprsmeWeb.ConnCase

  import Aprsme.PacketsFixtures
  import Phoenix.LiveViewTest

  @moduletag :capture_log

  defp seed(sender, path, lat, lon) do
    [base | _] = String.split(sender, "-")

    packet_fixture(%{
      sender: sender,
      base_callsign: base,
      ssid: sender |> String.split("-") |> Enum.at(1, "0"),
      received_at: DateTime.utc_now(),
      lat: Decimal.new(lat),
      lon: Decimal.new(lon),
      has_position: true,
      path: path
    })
  end

  # `render/1` queues behind the :load_aggregations message sent after mount.
  defp info_html(conn, callsign) do
    {:ok, lv, _html} = live(conn, ~p"/info/#{callsign}", on_error: :warn)
    render(lv)
  end

  defp heard_by_section(html) do
    # The "Stations which heard X directly on radio" table lists the digipeaters;
    # return just that section so assertions are not satisfied by the decoded
    # path text elsewhere on the page.
    [_, rest] = String.split(html, "directly on radio", parts: 2)
    rest |> String.split("Stations heard directly by", parts: 2) |> hd()
  end

  test "a traced fill-in digipeater is credited, not the WIDE alias that carries the star", %{conn: conn} do
    seed("TRACED", "WA5VHU-8,WIDE1*,WIDE2-1,qAR,K5VOM-10", "47.0", "-110.0")
    seed("WA5VHU-8", "", "33.5", "-96.8")

    section = conn |> info_html("TRACED") |> heard_by_section()

    assert section =~ ~s(/info/WA5VHU-8)
    refute section =~ "/info/WIDE1"
  end

  test "a digipeater that wrote WIDE1* lists the station it was the first hop for", %{conn: conn} do
    seed("TRACED", "WA5VHU-8,WIDE1*,WIDE2-1,qAR,K5VOM-10", "47.0", "-110.0")
    seed("WA5VHU-8", "", "33.5", "-96.8")

    html = info_html(conn, "WA5VHU-8")

    assert html =~ "Stations heard directly by"
    assert html =~ ~s(/info/TRACED)
  end

  test "the first of several used hops is the one that heard the station", %{conn: conn} do
    seed("MULTI", "DIGI1,DIGI2*,qAR,IGATE", "47.0", "-110.0")
    seed("DIGI1", "", "33.5", "-96.8")

    section = conn |> info_html("MULTI") |> heard_by_section()

    assert section =~ ~s(/info/DIGI1)
    refute section =~ "/info/DIGI2"
  end

  test "a callsign that merely ends in the digipeater's callsign is not credited", %{conn: conn} do
    seed("NEAR", "KW5ABC*,WIDE2-1,qAR,IGATE", "47.0", "-110.0")
    seed("W5ABC", "", "33.5", "-96.8")

    html = info_html(conn, "W5ABC")

    refute html =~ ~s(/info/NEAR)
  end

  test "a path used only through aliases still credits the receiving igate", %{conn: conn} do
    # WIDE1* means an unnamed digipeater was the first hop, so the path has no
    # real digipeater to credit; the igate after qAR heard the packet on RF.
    seed("ALIASONLY", "WIDE1*,WIDE2-1,qAR,IGATE", "47.0", "-110.0")

    section = conn |> info_html("ALIASONLY") |> heard_by_section()

    assert section =~ ~s(/info/IGATE)
  end

  test "a direct igate reception with no starred hop credits the igate", %{conn: conn} do
    seed("DIRECTRX", "WIDE1-1,WIDE2-1,qAR,N5XYZ-10", "47.0", "-110.0")

    section = conn |> info_html("DIRECTRX") |> heard_by_section()

    assert section =~ ~s(/info/N5XYZ-10)
  end

  test "the sender of a direct igate reception appears on the igate's page", %{conn: conn} do
    seed("GATED", "WIDE1-1,WIDE2-1,qAR,IGATE2", "47.0", "-110.0")
    seed("IGATE2", "", "33.5", "-96.8")

    html = info_html(conn, "IGATE2")

    assert html =~ "Stations heard directly by"
    assert html =~ ~s(/info/GATED)
  end

  test "the lowercase-q igate variants qAr and qAo also credit the igate", %{conn: conn} do
    seed("QLOWER", "WIDE1-1,qAo,GATE1", "47.0", "-110.0")
    seed("QMIXED", "WIDE1-1,qAr,GATE2", "47.0", "-110.0")

    assert conn |> info_html("QLOWER") |> heard_by_section() =~ ~s(/info/GATE1)
    assert conn |> info_html("QMIXED") |> heard_by_section() =~ ~s(/info/GATE2)
  end

  test "qAO with no RF path credits nobody, since APRS-IS stamps it on packets that were never gated", %{
    conn: conn
  } do
    seed("HGXFFW", "qAO,AE5PL-WX", "47.0", "-110.0")
    seed("AE5PL-WX", "", "33.5", "-96.8")

    refute info_html(conn, "HGXFFW") =~ "directly on radio"
    refute info_html(conn, "AE5PL-WX") =~ ~s(/info/HGXFFW)
  end

  test "qAO behind only APRS-IS plumbing credits nobody", %{conn: conn} do
    seed("NORFQAO", "NOGATE,qAO,INJECT1", "47.0", "-110.0")

    refute info_html(conn, "NORFQAO") =~ "directly on radio"
  end

  test "qAO with an RF path credits the receive-only igate on both pages", %{conn: conn} do
    seed("SM4EPR-8", "WIDE1-1,WIDE2-1,qAO,SK4EA-1", "47.0", "-110.0")
    seed("SK4EA-1", "", "33.5", "-96.8")

    assert conn |> info_html("SM4EPR-8") |> heard_by_section() =~ ~s(/info/SK4EA-1)

    html = info_html(conn, "SK4EA-1")
    assert html =~ "Stations heard directly by"
    assert html =~ ~s(/info/SM4EPR-8)
  end

  test "an igate's own packets do not credit it as having heard itself", %{conn: conn} do
    callsign = "9Y4R-11"
    seed(callsign, "qAR,9Y4R-11", "47.0", "-110.0")

    html = info_html(conn, callsign)

    refute html =~ "directly on radio"
    refute html =~ "Stations heard directly by #{callsign}"
  end

  test "a digipeater's own packets do not credit it as having heard itself", %{conn: conn} do
    callsign = "VE3DAC"
    seed(callsign, "VE3DAC,DMR*,qAR,VE3DAC", "47.0", "-110.0")

    html = info_html(conn, callsign)

    refute html =~ "directly on radio"
    refute html =~ "Stations heard directly by #{callsign}"
  end

  test "a lowercase igate element is credited on both pages", %{conn: conn} do
    seed("AJ4UG-9", "DMR*,qAR,n3fe-10", "47.0", "-110.0")
    seed("N3FE-10", "", "33.5", "-96.8")

    assert conn |> info_html("AJ4UG-9") |> heard_by_section() =~ ~s(/info/N3FE-10)

    html = info_html(conn, "N3FE-10")
    assert html =~ "Stations heard directly by"
    assert html =~ ~s(/info/AJ4UG-9)
  end

  test "qAC, qAS and TCPIP paths credit nobody", %{conn: conn} do
    seed("NOSERVER", "WIDE1-1,qAC,LOGIN1", "47.0", "-110.0")
    seed("NOSERV2", "WIDE1-1,qAS,SERVER2", "47.0", "-110.0")
    seed("NOTCP", "TCPIP*,qAR,IGATE", "47.0", "-110.0")

    refute info_html(conn, "NOSERVER") =~ "directly on radio"
    refute info_html(conn, "NOSERV2") =~ "directly on radio"
    refute info_html(conn, "NOTCP") =~ "directly on radio"
  end
end
