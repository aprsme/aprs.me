defmodule AprsmeWeb.WeatherLive.WeatherPrecisionTest do
  # async: false — the locale only takes effect when :env is :prod, which is
  # global application state.
  use AprsmeWeb.ConnCase, async: false

  import Aprsme.PacketsFixtures
  import Phoenix.LiveViewTest

  setup do
    original_env = Application.get_env(:aprsme, :env)
    on_exit(fn -> Application.put_env(:aprsme, :env, original_env) end)
    :ok
  end

  defp wx_station(callsign, attrs) do
    %{
      sender: callsign,
      received_at: DateTime.utc_now(),
      lat: Decimal.new("33.0"),
      lon: Decimal.new("-96.0"),
      has_position: true,
      has_weather: true,
      data_type: "weather"
    }
    |> Map.merge(attrs)
    |> packet_fixture()
  end

  # The <td> cells (time is a <th>) of the first history-table row, in column
  # order: temperature, dew point, humidity, pressure, wind dir, wind speed,
  # rain 1h, rain 24h, luminosity.
  defp first_row_cells(html) do
    [_, body] = String.split(html, "<tbody>", parts: 2)
    [row | _] = Regex.run(~r{<tr[^>]*>.*?</tr>}s, body)

    ~r{<td[^>]*>\s*(.*?)\s*</td>}s
    |> Regex.scan(row, capture: :all_but_first)
    |> Enum.map(&hd/1)
  end

  describe "metric locale details panel" do
    test "temperature and wind read to a tenth, rain to a hundredth", %{conn: conn} do
      Application.put_env(:aprsme, :env, :prod)

      wx_station("WXMET-1", %{temperature: 72.0, wind_speed: 5.0, wind_gust: 9.0, rain_1h: 0.07})

      {:ok, _lv, html} =
        conn
        |> put_req_header("accept-language", "de")
        |> live(~p"/weather/WXMET-1", on_error: :warn)

      assert html =~ "22.2°C"
      assert html =~ "8.0 km/h"
      assert html =~ "14.5 km/h"
      assert html =~ "1.78 mm"
      # (The chart JSON carries full-precision values; only the displayed text matters.)
      refute html =~ "22.22222222222222°C"
      refute html =~ "1.7779999999999998 mm"
    end
  end

  describe "imperial locale" do
    test "the table keeps hundredths of an inch of rain", %{conn: conn} do
      wx_station("WXRAIN-1", %{temperature: 60.0, rain_1h: 0.03, rain_24h: 0.27})

      {:ok, _lv, html} = live(conn, ~p"/weather/WXRAIN-1", on_error: :warn)

      # Rain (1h), Rain (24h) columns of the history table: 0.03 must not
      # collapse to 0.0, nor 0.27 round up to 0.3.
      cells = first_row_cells(html)
      assert Enum.at(cells, 6) == "0.03"
      assert Enum.at(cells, 7) == "0.27"
    end
  end

  describe "luminosity" do
    test "the luminosity chart renders when samples carry luminosity", %{conn: conn} do
      wx_station("WXLUM-1", %{temperature: 60.0, data: %{"luminosity" => 423}})

      {:ok, _lv, html} = live(conn, ~p"/weather/WXLUM-1", on_error: :warn)

      assert html =~ ~s(id="luminosity-chart")
    end

    test "no luminosity chart without luminosity samples", %{conn: conn} do
      wx_station("WXNOLUM-1", %{temperature: 60.0})

      {:ok, _lv, html} = live(conn, ~p"/weather/WXNOLUM-1", on_error: :warn)

      refute html =~ ~s(id="luminosity-chart")
    end
  end
end
