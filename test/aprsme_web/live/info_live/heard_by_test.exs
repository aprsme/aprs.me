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

  test "an alias-only path has no station that heard it directly", %{conn: conn} do
    seed("ALIASONLY", "WIDE1*,WIDE2-1,qAR,IGATE", "47.0", "-110.0")

    html = info_html(conn, "ALIASONLY")

    refute html =~ "directly on radio"
  end
end
