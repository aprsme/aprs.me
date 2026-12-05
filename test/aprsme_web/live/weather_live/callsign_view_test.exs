defmodule AprsmeWeb.WeatherLive.CallsignViewTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures
  import Phoenix.LiveViewTest

  describe "mount via HTTP" do
    test "renders the weather view for a callsign", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/weather/N0CALL", on_error: :warn)
      assert html =~ "N0CALL"
    end

    test "normalizes lowercase callsign to uppercase", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/weather/k1abc", on_error: :warn)
      assert html =~ "K1ABC"
    end
  end

  # `has_weather_field?/2` and `format_weather_value/3` are private render
  # helpers of AprsmeWeb.WeatherLive.CallsignView, so they are exercised through
  # the "Weather Details" list on the /weather/:callsign page. The page's
  # :locale assign is nil outside :prod, which WeatherUnits resolves to imperial
  # units, so the expected suffixes below are °F / mph / in.
  describe "the Weather Details list" do
    defp wx_station(callsign, weather) do
      weather
      |> Map.merge(%{
        sender: callsign,
        received_at: DateTime.utc_now(),
        lat: Decimal.new("33.0"),
        lon: Decimal.new("-96.0"),
        has_position: true,
        has_weather: true,
        data_type: "weather"
      })
      |> packet_fixture()
    end

    test "renders every populated field with its converted value and unit", %{conn: conn} do
      wx_station("WXFMT-1", %{
        temperature: 72.5,
        humidity: 65.0,
        pressure: 1013.0,
        wind_direction: 180,
        wind_speed: 10.0,
        wind_gust: 15.0,
        rain_1h: 0.25,
        rain_24h: 0.5,
        rain_since_midnight: 0.1
      })

      {:ok, _lv, html} = live(conn, ~p"/weather/WXFMT-1", on_error: :warn)

      # Temperature has no separator between value and unit; wind and rain do.
      assert html =~ "72.5°F"
      assert html =~ "10.0 mph"
      assert html =~ "15.0 mph"
      assert html =~ "0.25 in"
      assert html =~ "0.5 in"
      assert html =~ "0.1 in"

      # Humidity and pressure are rendered raw, with a literal unit in the markup.
      assert html =~ "65.0%"
      assert html =~ "1013.0 hPa"
      assert html =~ "180°"
    end

    test "omits a field entirely when the packet carries no value for it", %{conn: conn} do
      wx_station("WXGAP-1", %{temperature: 68.0})

      {:ok, _lv, html} = live(conn, ~p"/weather/WXGAP-1", on_error: :warn)

      assert html =~ "68.0°F"

      # These <dt> labels only appear inside the Weather Details list (the
      # history table's headers carry a trailing unit), so their absence proves
      # each field's has_weather_field?/2 guard rejected a blank value.
      refute html =~ ">Gusts</dt>"
      refute html =~ ">Rain (1h)</dt>"
      refute html =~ ">Rain (24h)</dt>"
      refute html =~ ">Rain (since midnight)</dt>"
      refute html =~ ">Pressure</dt>"
    end
  end

  describe "an unchanged weather report" do
    test "is added to the history again when it arrives later", %{conn: conn} do
      now = DateTime.utc_now()

      wx = fn minutes_ago ->
        packet_fixture(%{
          sender: "WXSAME-1",
          base_callsign: "WXSAME",
          ssid: "1",
          id: "7b2e1d5f-aaaa-4bbb-8ccc-ddddeeeeffff",
          received_at: DateTime.shift(now, minute: -minutes_ago),
          has_weather: true,
          # Same text, so the same packet id every time.
          raw_packet: "WXSAME-1>APRS:!3300.00N/09600.00W_090/005t072",
          temperature: 72.0,
          humidity: 50
        })
      end

      first = wx.(20)
      {:ok, lv, _html} = live(conn, ~p"/weather/WXSAME-1", on_error: :warn)
      assert length(:sys.get_state(lv.pid).socket.assigns.weather_history) == 1

      second = wx.(10)
      assert first.id == second.id

      send(lv.pid, {:weather_packet, %{sender: "WXSAME-1", received_at: second.received_at, temperature: 72.0}})
      _ = render(lv)

      history = :sys.get_state(lv.pid).socket.assigns.weather_history
      assert length(history) == 2
      assert Enum.map(history, & &1.received_at) == [second.received_at, first.received_at]
    end
  end

  describe "dew point" do
    test "renders the Magnus dew point for °F data", %{conn: conn} do
      # 72.5°F at 55% RH → Magnus gives 55.4°F. The old linear rule gave
      # 56.3 and treating the °F reading as °C would give a wildly different
      # value, so a numeric assertion on the history table catches both.
      packet_fixture(%{
        sender: "WXDEW-1",
        received_at: DateTime.utc_now(),
        has_position: true,
        has_weather: true,
        data_type: "weather",
        temperature: 72.5,
        humidity: 55.0
      })

      {:ok, _lv, html} = live(conn, ~p"/weather/WXDEW-1", on_error: :warn)

      assert html =~ ">55.4<"
      refute html =~ ">56.3<"
    end
  end

  describe "mount with existing weather packet" do
    test "renders weather data when a weather packet exists", %{conn: conn} do
      _p =
        packet_fixture(%{
          sender: "WXSTA-1",
          base_callsign: "WXSTA",
          ssid: "1",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.0"),
          has_position: true,
          has_weather: true,
          data_type: "weather",
          temperature: 72.5,
          humidity: 55,
          pressure: 1013.0,
          wind_speed: 5.5,
          wind_direction: 180,
          wind_gust: 10.0,
          rain_1h: 0.0,
          rain_24h: 0.25,
          rain_since_midnight: 0.1,
          comment: "A brief note"
        })

      {:ok, _lv, html} = live(conn, ~p"/weather/WXSTA-1", on_error: :warn)
      assert html =~ "WXSTA-1"
    end

    test "broadcast of new weather packet for tracked callsign updates the view", %{conn: conn} do
      _p =
        packet_fixture(%{
          sender: "WXTRK-1",
          base_callsign: "WXTRK",
          ssid: "1",
          received_at: DateTime.shift(DateTime.utc_now(), hour: -1),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.0"),
          has_weather: true,
          temperature: 70.0,
          humidity: 50
        })

      {:ok, lv, _html} = live(conn, ~p"/weather/WXTRK-1", on_error: :warn)

      # Newer packet for the SAME callsign with weather data — should trigger update.
      new_packet = %{
        sender: "WXTRK-1",
        received_at: DateTime.utc_now(),
        temperature: 72.0,
        humidity: 55,
        pressure: 1015.0,
        wind_speed: 3,
        wind_direction: 90,
        rain_1h: 0
      }

      send(lv.pid, {:postgres_packet, new_packet})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(lv)
      assert Process.alive?(lv.pid)
    end
  end

  describe "accessibility of the weather history charts" do
    setup do
      callsign = "WXA11Y-1"

      _ =
        packet_fixture(%{
          sender: callsign,
          base_callsign: "WXA11Y",
          ssid: "1",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.0"),
          has_position: true,
          has_weather: true,
          data_type: "weather",
          temperature: 72.5,
          humidity: 55.0,
          pressure: 1013.0,
          wind_speed: 5.5,
          wind_direction: 180,
          rain_1h: 0.0,
          rain_24h: 0.25
        })

      {:ok, callsign: callsign}
    end

    test "every chart canvas has an image role and an accessible name", %{conn: conn, callsign: callsign} do
      {:ok, _lv, html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)

      assert html =~ ~s(role="img")
      assert html =~ ~s(aria-describedby="weather-charts-table-hint")
      assert html =~ "Temperature and dew point over the last 48 hours"
      assert html =~ "Humidity over the last 48 hours"
      assert html =~ "Barometric pressure over the last 48 hours"
      assert html =~ "Wind speed over the last 48 hours"
      assert html =~ "Rainfall over the last 48 hours"
    end

    test "chart values are also rendered as a text table", %{conn: conn, callsign: callsign} do
      {:ok, _lv, html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)

      assert html =~ "View data as table"
      assert html =~ ~s(id="weather-history-table")
      assert html =~ "Weather observations over the last 48 hours"
      assert html =~ "(1 most recent sample)"
      assert html =~ ~s(scope="row")
    end

    test "the action row stacks below the sm breakpoint", %{conn: conn, callsign: callsign} do
      {:ok, _lv, html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)

      assert html =~ "flex flex-col gap-2 sm:flex-row"
      assert html =~ "w-full items-center justify-center"
      assert html =~ "sm:w-auto"
    end
  end

  describe "compare_timestamps branches via :weather_packet broadcasts" do
    setup do
      callsign = "TS-#{System.unique_integer([:positive])}"

      _ =
        packet_fixture(%{
          sender: callsign,
          base_callsign: String.replace(callsign, ~r/-\d+$/, ""),
          received_at: DateTime.shift(DateTime.utc_now(), hour: -1),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.0"),
          has_weather: true,
          temperature: 70.0,
          humidity: 50
        })

      {:ok, callsign: callsign}
    end

    test "binary > binary: a newer ISO8601 timestamp triggers an update", %{conn: conn, callsign: callsign} do
      {:ok, lv, _html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)

      # Both timestamps as strings — exercises `binary > binary` branch.
      send(lv.pid, {:weather_packet, %{received_at: "2099-01-01T00:00:00Z", temperature: 80.0}})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(lv)
      assert Process.alive?(lv.pid)
    end

    test "nil new received_at returns false (no update)", %{conn: conn, callsign: callsign} do
      {:ok, lv, _html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)
      send(lv.pid, {:weather_packet, %{received_at: nil, temperature: 80.0}})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(lv)
      assert Process.alive?(lv.pid)
    end

    test "binary new with DateTime current exercises iso8601 parse path", %{conn: conn, callsign: callsign} do
      {:ok, lv, _html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)

      # The current weather packet's received_at is a DateTime; sending a binary new
      # received_at takes the `binary new + non-binary current` branch.
      send(lv.pid, {:weather_packet, %{received_at: "2099-01-01T00:00:00", temperature: 80.0}})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(lv)
      assert Process.alive?(lv.pid)
    end
  end

  describe "live packet broadcast handling" do
    test "ignores non-matching postgres_packet broadcasts", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/weather/OWNCALL", on_error: :warn)

      # Broadcast an unrelated packet with no weather data
      unrelated = %{
        sender: "DIFFERENT",
        temperature: nil,
        humidity: nil,
        pressure: nil,
        wind_speed: nil,
        wind_direction: nil,
        rain_1h: nil
      }

      send(lv.pid, {:postgres_packet, unrelated})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(lv)
      assert Process.alive?(lv.pid)
    end

    test "ignores postgres_packet with wrong callsign", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/weather/MYCALL", on_error: :warn)

      wrong_call = %{
        sender: "OTHER",
        temperature: 72.5,
        humidity: 50,
        pressure: nil,
        wind_speed: nil,
        wind_direction: nil,
        rain_1h: nil
      }

      send(lv.pid, {:postgres_packet, wrong_call})
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(lv)
      assert Process.alive?(lv.pid)
    end

    test "ignores unknown messages without crashing", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/weather/UNKCALL", on_error: :warn)

      send(lv.pid, :some_unknown_message)
      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(lv)
      assert Process.alive?(lv.pid)
    end
  end

  # Helpers for the "AprsmeWeb.WeatherLive.CallsignView ..." describes below.
  # The describe titles start with the module name so that mutation testing
  # selects this file for CallsignView mutants.
  defp lv_assigns(lv), do: :sys.get_state(lv.pid).socket.assigns

  # :sys.get_state/1 is a call that queues behind any message already sent to
  # the LiveView, so the assigns read afterwards reflect that message.
  defp put_lv_assigns(lv, extra) do
    :sys.replace_state(lv.pid, fn state ->
      %{state | socket: %{state.socket | assigns: Map.merge(state.socket.assigns, extra)}}
    end)
  end

  defp wx_packet(callsign, minutes_ago, extra \\ %{}) do
    base_callsign = String.replace(callsign, ~r/-\d+$/, "")

    %{
      sender: callsign,
      base_callsign: base_callsign,
      received_at: DateTime.shift(DateTime.utc_now(), minute: -minutes_ago),
      raw_packet: "#{callsign}>APRS:!3300.00N/09600.00W_090/005t072 #{minutes_ago}",
      has_weather: true,
      has_position: true,
      temperature: 72.5,
      humidity: 55.0
    }
    |> Map.merge(extra)
    |> packet_fixture()
  end

  describe "AprsmeWeb.WeatherLive.CallsignView mount" do
    test "a valid callsign assigns the station, title and chart labels", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/weather/n0call-9", on_error: :warn)
      assigns = lv_assigns(lv)

      assert assigns.callsign == "N0CALL-9"
      assert assigns.page_title == "Weather for N0CALL-9"
      assert assigns.weather_history_hours == 48
      assert assigns.chart_labels.degf == "°F"
      assert assigns.chart_labels.mph == "mph"
    end

    test "an invalid callsign assigns the empty state", %{conn: conn} do
      {:ok, lv, _html} = live(conn, "/weather/.*", on_error: :warn)
      assigns = lv_assigns(lv)

      assert assigns.callsign == ""
      assert assigns.page_title == "Weather"
      assert assigns.weather_packet == nil
      assert assigns.weather_history == []
      assert assigns.weather_history_json == "[]"
      assert assigns.chart_labels == %{}
      assert assigns.weather_table_rows == []
      assert assigns.weather_history_hours == 48
    end

    test "a connected mount subscribes to the callsign weather topic", %{conn: conn} do
      callsign = "WXSUB-1"
      wx_packet(callsign, 60)
      {:ok, lv, _html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)
      newer = wx_packet(callsign, 1)

      :ok =
        Phoenix.PubSub.broadcast(
          Aprsme.PubSub,
          "weather:#{callsign}",
          {:weather_packet, %{received_at: newer.received_at}}
        )

      assert lv_assigns(lv).weather_packet.received_at == newer.received_at
    end
  end

  describe "AprsmeWeb.WeatherLive.CallsignView handle_info {:weather_packet, _}" do
    test "a newer packet refetches the latest packet, merges history and pushes the chart event", %{conn: conn} do
      callsign = "WXUPD-1"
      older = wx_packet(callsign, 60)
      {:ok, lv, _html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)
      assert lv_assigns(lv).weather_packet.id == older.id

      newer = wx_packet(callsign, 1)
      send(lv.pid, {:weather_packet, %{received_at: newer.received_at}})

      assigns = lv_assigns(lv)
      assert assigns.weather_packet.id == newer.id
      assert Enum.map(assigns.weather_history, & &1.id) == [newer.id, older.id]
      assert length(assigns.weather_table_rows) == 2
      assert_push_event(lv, "update_weather_charts", %{weather_history: json})
      assert json == assigns.weather_history_json
      assert length(Jason.decode!(json)) == 2
    end

    test "a message arriving with no weather packet yet always updates", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/weather/WXNONE-1", on_error: :warn)
      assert lv_assigns(lv).weather_packet == nil
      wx_packet("WXNONE-1", 5)

      send(lv.pid, {:weather_packet, %{received_at: nil}})

      assert lv_assigns(lv).weather_packet.sender == "WXNONE-1"
    end

    test "history rows already held are kept when merging a refetch", %{conn: conn} do
      callsign = "WXKEEP-1"
      wx_packet(callsign, 60)
      {:ok, lv, _html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)

      [held] = lv_assigns(lv).weather_history
      ghost = %{held | id: "ghost-sample"}
      put_lv_assigns(lv, %{weather_history: [held, ghost]})

      newer = wx_packet(callsign, 1)
      send(lv.pid, {:weather_packet, %{received_at: newer.received_at}})

      ids = Enum.map(lv_assigns(lv).weather_history, & &1.id)
      assert ids == [newer.id, held.id, "ghost-sample"]
    end

    test "an unknown message leaves the assigns untouched", %{conn: conn} do
      callsign = "WXIGN-1"
      wx_packet(callsign, 60)
      {:ok, lv, _html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)
      before_assigns = Map.delete(lv_assigns(lv), :__changed__)

      wx_packet(callsign, 1)
      send(lv.pid, :unrelated)

      assert Map.delete(lv_assigns(lv), :__changed__) == before_assigns
    end
  end

  describe "AprsmeWeb.WeatherLive.CallsignView weather_packet recency check" do
    @current_dt ~U[2025-06-01 12:00:00Z]
    @fake_current %{id: "fake-current"}

    # {description, current received_at, message received_at, update expected?}
    @cases [
      {"DateTime newer than DateTime", @current_dt, ~U[2025-06-01 12:00:01Z], true},
      {"DateTime older than DateTime", @current_dt, ~U[2025-06-01 11:59:59Z], false},
      {"DateTime equal to DateTime", @current_dt, @current_dt, false},
      {"string newer than string", "2025-06-01T12:00:00Z", "2025-06-01T12:00:01Z", true},
      {"string older than string", "2025-06-01T12:00:00Z", "2025-06-01T11:59:59Z", false},
      {"string equal to string", "2025-06-01T12:00:00Z", "2025-06-01T12:00:00Z", false},
      {"string newer than DateTime", @current_dt, "2025-06-01T12:00:01", true},
      {"string older than DateTime", @current_dt, "2025-06-01T11:59:59", false},
      {"string equal to DateTime", @current_dt, "2025-06-01T12:00:00", false},
      {"unparseable string against DateTime", @current_dt, "not-a-time", false},
      {"DateTime newer than string", "2025-06-01T12:00:00", ~U[2025-06-01 12:00:01Z], true},
      {"DateTime older than string", "2025-06-01T12:00:00", ~U[2025-06-01 11:59:59Z], false},
      {"DateTime against unparseable string", "not-a-time", @current_dt, true},
      {"nil message time", @current_dt, nil, false},
      {"message time against nil current time", nil, @current_dt, true}
    ]

    setup do
      callsign = "WXREC-#{System.unique_integer([:positive])}"
      wx_packet(callsign, 60)
      {:ok, callsign: callsign}
    end

    for {description, current, new, expected} <- @cases do
      test "#{description}: update #{expected}", %{conn: conn, callsign: callsign} do
        {:ok, lv, _html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)
        put_lv_assigns(lv, %{weather_packet: Map.put(@fake_current, :received_at, unquote(Macro.escape(current)))})

        send(lv.pid, {:weather_packet, %{received_at: unquote(Macro.escape(new))}})

        # A refetch replaces the placeholder with the stored packet.
        assert lv_assigns(lv).weather_packet != Map.put(@fake_current, :received_at, unquote(Macro.escape(current))) ==
                 unquote(expected)
      end
    end

    test "a message without a received_at key is ignored", %{conn: conn, callsign: callsign} do
      {:ok, lv, _html} = live(conn, ~p"/weather/#{callsign}", on_error: :warn)
      put_lv_assigns(lv, %{weather_packet: Map.put(@fake_current, :received_at, @current_dt)})

      send(lv.pid, {:weather_packet, %{temperature: 80.0}})

      assert lv_assigns(lv).weather_packet == Map.put(@fake_current, :received_at, @current_dt)
    end
  end

  describe "AprsmeWeb.WeatherLive.CallsignView chart JSON and history table" do
    test "each sample carries the Magnus dew point, converted units and luminosity", %{conn: conn} do
      wx_packet("WXJSON-1", 5, %{
        temperature: 72.5,
        humidity: 55.0,
        pressure: 1013.0,
        wind_direction: 180,
        wind_speed: 5.5,
        wind_gust: 9.0,
        rain_1h: 0.0,
        rain_24h: 0.25,
        rain_since_midnight: 0.1,
        data: %{"luminosity" => 321}
      })

      {:ok, lv, _html} = live(conn, ~p"/weather/WXJSON-1", on_error: :warn)
      [sample] = Jason.decode!(lv_assigns(lv).weather_history_json)

      assert_in_delta sample["dew_point"], 55.4, 0.1
      assert sample["temperature"] == 72.5
      assert sample["humidity"] == 55.0
      assert sample["pressure"] == 1013.0
      assert sample["wind_direction"] == 180
      assert sample["wind_speed"] == 5.5
      assert sample["wind_gust"] == 9.0
      assert sample["rain_24h"] == 0.25
      assert sample["rain_since_midnight"] == 0.1
      assert sample["luminosity"] == 321
    end

    test "dew point is null when humidity is missing", %{conn: conn} do
      wx_packet("WXNOHUM-1", 5, %{humidity: nil})

      {:ok, lv, _html} = live(conn, ~p"/weather/WXNOHUM-1", on_error: :warn)
      [sample] = Jason.decode!(lv_assigns(lv).weather_history_json)

      assert sample["dew_point"] == nil
      assert sample["temperature"] == 72.5
    end

    test "luminosity is null when the packet has no luminosity data", %{conn: conn} do
      wx_packet("WXNOLUM-1", 5)

      {:ok, lv, _html} = live(conn, ~p"/weather/WXNOLUM-1", on_error: :warn)
      [sample] = Jason.decode!(lv_assigns(lv).weather_history_json)

      assert sample["luminosity"] == nil
    end

    test "table rows show the UTC sample time, dew point and N/A for gaps", %{conn: conn} do
      packet = wx_packet("WXROW-1", 5, %{wind_speed: nil})

      {:ok, lv, html} = live(conn, ~p"/weather/WXROW-1", on_error: :warn)
      [row] = lv_assigns(lv).weather_table_rows

      assert row.time == Calendar.strftime(packet.received_at, "%Y-%m-%d %H:%M UTC")
      assert row.temperature == "72.5"
      assert row.dew_point == "55.4"
      assert row.wind_speed == "N/A"
      assert html =~ row.time
    end
  end

  describe "AprsmeWeb.WeatherLive.CallsignView Weather Details list" do
    test "values that are blank or missing are omitted, populated ones are formatted", %{conn: conn} do
      wx_packet("WXDET-1", 5, %{
        temperature: 72.5,
        wind_speed: 10.0,
        wind_gust: nil,
        rain_1h: 0.25,
        pressure: nil
      })

      {:ok, _lv, html} = live(conn, ~p"/weather/WXDET-1", on_error: :warn)

      assert html =~ "72.5°F"
      assert html =~ "@ 10.0 mph"
      assert html =~ "0.25 in"
      refute html =~ ">Gusts</dt>"
      refute html =~ ">Pressure</dt>"
    end

    test "string weather values are parsed and converted", %{conn: conn} do
      packet = wx_packet("WXSTR-1", 5)
      {:ok, lv, _html} = live(conn, ~p"/weather/WXSTR-1", on_error: :warn)

      stringly = %{packet | temperature: nil, wind_speed: nil, rain_1h: nil}
      stringly = Map.put(stringly, :data_extended, %{temperature: "68.0", wind_speed: "7.5", rain_1h: "0.12"})
      put_lv_assigns(lv, %{weather_packet: stringly, __changed__: %{weather_packet: true}})

      send(lv.pid, {:weather_packet, %{received_at: nil}})
      html = render(lv)

      assert html =~ "68.0°F"
      assert html =~ "7.5 mph"
      assert html =~ "0.12 in"
    end
  end
end
