defmodule AprsmeWeb.WeatherLive.CallsignView do
  @moduledoc false
  use AprsmeWeb, :live_view
  use Gettext, backend: AprsmeWeb.Gettext

  import Phoenix.LiveView, only: [push_event: 3, connected?: 1]

  alias Aprsme.Callsign
  alias AprsmeWeb.Live.Shared.PacketUtils
  alias AprsmeWeb.MapLive.WeatherQueries
  alias AprsmeWeb.TimeHelpers
  alias AprsmeWeb.WeatherUnits

  # The charts and their text-table alternative cover the same window as default_time_range/0.
  @history_hours 48

  # Cap the text alternative: the history query returns up to 500 samples.
  @table_row_limit 48

  @impl true
  def mount(%{"callsign" => callsign}, _session, socket) do
    normalized_callsign = Callsign.normalize(callsign)

    if Callsign.valid?(normalized_callsign) do
      mount_valid(normalized_callsign, socket)
    else
      mount_invalid(socket)
    end
  end

  defp mount_valid(normalized_callsign, socket) do
    # Subscribe to weather-specific topic for targeted updates
    _ =
      if connected?(socket) do
        weather_topic = "weather:#{normalized_callsign}"
        Phoenix.PubSub.subscribe(Aprsme.PubSub, weather_topic)
      end

    weather_packet = get_latest_weather_packet(normalized_callsign)
    {start_time, end_time} = default_time_range()
    weather_history = get_weather_history(normalized_callsign, start_time, end_time)

    # Get locale from socket assigns (set by LocaleHook)
    locale = Map.get(socket.assigns, :locale, "en")
    unit_labels = WeatherUnits.unit_labels(locale)

    weather_history_json = convert_weather_history_to_json(weather_history, locale)

    # Add chart labels for translation with locale-aware units.
    # Keys must match what assets/js/features/weather_charts.ts reads from
    # data-chart-labels (dataset.chartLabels).
    chart_labels = %{
      temp_title: gettext("Temperature & Dew Point (%{unit})", unit: unit_labels.temperature),
      temp_label: gettext("Temperature (%{unit})", unit: unit_labels.temperature),
      dew_label: gettext("Dew Point (%{unit})", unit: unit_labels.temperature),
      degf: unit_labels.temperature,
      hum_title: gettext("Humidity (%)"),
      hum_label: gettext("Humidity (%)"),
      percent: gettext("%"),
      prs_title: gettext("Pressure (mb)"),
      prs_label: gettext("Pressure (mb)"),
      mb: gettext("mb"),
      wnd_title: gettext("Wind (%{unit})", unit: unit_labels.wind_speed),
      spd_label: gettext("Wind Speed (%{unit})", unit: unit_labels.wind_speed),
      gst_label: gettext("Wind Gust (%{unit})", unit: unit_labels.wind_speed),
      mph: unit_labels.wind_speed,
      rain_title: gettext("Rainfall (%{unit})", unit: unit_labels.rain),
      h1_label: gettext("Rain 1h (%{unit})", unit: unit_labels.rain),
      h24_label: gettext("Rain 24h (%{unit})", unit: unit_labels.rain),
      inches: unit_labels.rain,
      lum_title: gettext("Solar Radiation (W/m²)"),
      lum_label: gettext("Luminosity (W/m²)"),
      wm2: gettext("W/m²"),
      time: gettext("Time")
    }

    socket =
      socket
      |> assign(:callsign, normalized_callsign)
      |> assign(:weather_packet, weather_packet)
      |> assign(:page_title, "Weather for #{normalized_callsign}")
      |> assign(:weather_history, weather_history)
      |> assign(:weather_history_json, weather_history_json)
      |> assign(:chart_labels, chart_labels)
      |> assign(:unit_labels, unit_labels)
      |> assign(:weather_history_hours, @history_hours)
      |> assign(:weather_table_rows, build_table_rows(weather_history, locale))

    {:ok, socket}
  end

  defp mount_invalid(socket) do
    # Reject malformed path segments before any subscription or database read
    # (the history query alone scans up to 500 rows). The page renders the
    # same "no data" state as an unknown-but-valid callsign so the response
    # does not reveal whether the input was invalid versus simply absent.
    locale = Map.get(socket.assigns, :locale, "en")

    socket =
      socket
      |> assign(:callsign, "")
      |> assign(:weather_packet, nil)
      |> assign(:page_title, "Weather")
      |> assign(:weather_history, [])
      |> assign(:weather_history_json, "[]")
      |> assign(:chart_labels, %{})
      |> assign(:unit_labels, WeatherUnits.unit_labels(locale))
      |> assign(:weather_history_hours, @history_hours)
      |> assign(:weather_table_rows, [])

    {:ok, socket}
  end

  @impl true
  def handle_info({:weather_packet, packet}, socket) do
    # Check if this packet is actually newer than what we have
    current_packet = socket.assigns.weather_packet

    if should_update_weather?(current_packet, packet) do
      update_weather_data(socket)
    else
      {:noreply, socket}
    end
  end

  def handle_info(_message, socket), do: {:noreply, socket}

  defp should_update_weather?(nil, _new_packet), do: true

  defp should_update_weather?(current_packet, new_packet) do
    new_received_at = Map.get(new_packet, :received_at)
    current_received_at = Map.get(current_packet, :received_at)

    compare_timestamps(new_received_at, current_received_at)
  end

  defp compare_timestamps(nil, _), do: false
  defp compare_timestamps(_, nil), do: true

  defp compare_timestamps(new_time, current_time) when is_binary(new_time) and is_binary(current_time) do
    new_time > current_time
  end

  defp compare_timestamps(new_time, current_time) when is_binary(new_time) do
    case DateTime.from_iso8601(new_time <> "Z") do
      {:ok, new_dt, _} -> DateTime.after?(new_dt, current_time)
      _ -> false
    end
  end

  defp compare_timestamps(new_time, current_time) when is_binary(current_time) do
    case DateTime.from_iso8601(current_time <> "Z") do
      {:ok, current_dt, _} -> DateTime.after?(new_time, current_dt)
      _ -> true
    end
  end

  defp compare_timestamps(new_time, current_time) do
    DateTime.after?(new_time, current_time)
  end

  defp update_weather_data(socket) do
    # Fetch updated data only once
    weather_packet = get_latest_weather_packet(socket.assigns.callsign)
    {start_time, end_time} = default_time_range()

    # Append-only merge: refetch only samples newer than the newest row we
    # already hold. Without the cutoff every broadcast re-scanned and
    # re-encoded up to 500 rows to send the chart one new point.
    current_history = Map.get(socket.assigns, :weather_history) || []

    cutoff =
      case List.first(current_history) do
        %{received_at: %DateTime{} = dt} -> dt
        _ -> start_time
      end

    new_rows = get_weather_history(socket.assigns.callsign, cutoff, end_time)
    # `id` hashes the packet text, so an unchanged report repeats it; a sample
    # is identified by (id, received_at), the packets table's own unique key.
    known_samples = MapSet.new(current_history, &{&1.id, &1.received_at})

    weather_history =
      new_rows
      |> Enum.reject(fn row -> MapSet.member?(known_samples, {row.id, row.received_at}) end)
      |> Enum.concat(current_history)
      |> Enum.take(500)

    # Get locale from socket assigns
    locale = Map.get(socket.assigns, :locale, "en")

    weather_history_json = convert_weather_history_to_json(weather_history, locale)

    socket =
      socket
      |> assign(:weather_packet, weather_packet)
      |> assign(:weather_history, weather_history)
      |> assign(:weather_history_json, weather_history_json)
      |> assign(:weather_table_rows, build_table_rows(weather_history, locale))

    # Push event to update all charts with new data
    socket = push_event(socket, "update_weather_charts", %{weather_history: weather_history_json})

    {:noreply, socket}
  end

  defp get_latest_weather_packet(callsign) do
    # Use optimized cached query that checks recent data first
    Aprsme.Packets.get_latest_weather_packet(callsign)
  end

  defp get_weather_history(callsign, start_time, end_time) do
    # One sample per 10-minute bucket: the labeled window always holds at most
    # 288 points, so a station reporting every minute still spans the whole
    # range instead of truncating to its newest 500 packets.
    Aprsme.Packets.get_weather_packets(callsign, start_time, end_time, %{limit: 500, sample_seconds: 600})
  end

  defp default_time_range do
    TimeHelpers.time_range(:last_two_days)
  end

  @doc """
  Dew point in °F from a °F temperature and relative humidity, via the Magnus
  formula (a = 17.625, b = 243.04 °C). The old linear rule
  `T - (100 - RH) * 9 / 25` was only honest above ~50% RH and overstated dew
  point by up to ~19 °F in dry air.
  """
  @spec calc_dew_point(number(), number() | nil) :: float() | nil
  def calc_dew_point(temp, humidity) when is_number(temp) and is_number(humidity) and humidity > 0 do
    temp_c = (temp - 32) * 5 / 9
    gamma = :math.log(humidity / 100) + 17.625 * temp_c / (243.04 + temp_c)
    dew_c = 243.04 * gamma / (17.625 - gamma)
    dew_c * 9 / 5 + 32
  end

  def calc_dew_point(_, _), do: nil

  defp convert_weather_history_to_json(weather_history, locale) do
    weather_history
    |> Enum.map(&normalize_sample(&1, locale))
    |> Jason.encode!()
  end

  defp normalize_sample(pkt, locale) do
    dew_point =
      if is_number(pkt.temperature) and is_number(pkt.humidity) do
        calc_dew_point(pkt.temperature, pkt.humidity)
      end

    # Convert units based on locale
    {temp_value, _} = WeatherUnits.format_temperature(pkt.temperature, locale)
    {dew_value, _} = if dew_point, do: WeatherUnits.format_temperature(dew_point, locale), else: {nil, nil}
    {wind_speed_value, _} = WeatherUnits.format_wind_speed(pkt.wind_speed, locale)
    {wind_gust_value, _} = WeatherUnits.format_wind_speed(pkt.wind_gust, locale)
    {rain_1h_value, _} = WeatherUnits.format_rain(pkt.rain_1h, locale)
    {rain_24h_value, _} = WeatherUnits.format_rain(pkt.rain_24h, locale)
    {rain_since_midnight_value, _} = WeatherUnits.format_rain(pkt.rain_since_midnight, locale)

    %{
      timestamp: pkt.received_at,
      temperature: temp_value,
      dew_point: dew_value,
      humidity: pkt.humidity,
      pressure: pkt.pressure,
      wind_direction: pkt.wind_direction,
      wind_speed: wind_speed_value,
      wind_gust: wind_gust_value,
      rain_1h: rain_1h_value,
      rain_24h: rain_24h_value,
      rain_since_midnight: rain_since_midnight_value,
      luminosity: get_in(pkt.data || %{}, ["luminosity"])
    }
  end

  # Text alternative for the canvas charts. The history query returns newest samples first,
  # so taking the head of the list yields the most recent @table_row_limit samples.
  defp build_table_rows(weather_history, locale) do
    na = gettext("N/A")

    weather_history
    |> Enum.take(@table_row_limit)
    |> Enum.map(fn pkt ->
      sample = normalize_sample(pkt, locale)

      %{
        time: format_sample_time(sample.timestamp, na),
        temperature: format_sample_value(sample.temperature, na),
        dew_point: format_sample_value(sample.dew_point, na),
        humidity: format_sample_value(sample.humidity, na),
        pressure: format_sample_value(sample.pressure, na),
        wind_direction: format_sample_value(sample.wind_direction, na),
        wind_speed: format_sample_value(sample.wind_speed, na),
        # Rain is reported in hundredths of an inch, so one decimal would show
        # 0.03 as 0.0.
        rain_1h: format_sample_value(sample.rain_1h, na, 2),
        rain_24h: format_sample_value(sample.rain_24h, na, 2),
        luminosity: format_sample_value(sample.luminosity, na)
      }
    end)
  end

  defp format_sample_time(timestamp, na) do
    case TimeHelpers.to_datetime(timestamp) do
      nil -> na
      dt -> Calendar.strftime(dt, "%Y-%m-%d %H:%M UTC")
    end
  end

  defp format_sample_value(value, na, decimals \\ 1)

  defp format_sample_value(value, _na, decimals) when is_float(value),
    do: value |> Float.round(decimals) |> Float.to_string()

  defp format_sample_value(value, _na, _decimals) when is_integer(value), do: Integer.to_string(value)
  defp format_sample_value("", na, _decimals), do: na
  defp format_sample_value(value, _na, _decimals) when is_binary(value), do: value
  defp format_sample_value(_value, na, _decimals), do: na

  # Weather formatters mapping (runtime function to avoid compile-time dependency)
  defp weather_formatters do
    %{
      temperature: {&WeatherUnits.format_temperature/2, ""},
      wind_speed: {&WeatherUnits.format_wind_speed/2, " "},
      wind_gust: {&WeatherUnits.format_wind_speed/2, " "},
      rain_1h: {&WeatherUnits.format_rain/2, " "},
      rain_24h: {&WeatherUnits.format_rain/2, " "},
      rain_since_midnight: {&WeatherUnits.format_rain/2, " "}
    }
  end

  # Checks if a weather field has a valid value (not nil, "N/A", or empty).
  defp has_weather_field?(packet, field) do
    value = WeatherQueries.get_weather_field(packet, field)

    case value do
      "N/A" -> false
      "" -> false
      _ -> true
    end
  end

  # Formats weather values with appropriate units based on locale.
  defp format_weather_value(packet, key, locale) do
    value = WeatherQueries.get_weather_field(packet, key)

    case value do
      v when v == "N/A" or is_nil(v) ->
        nil

      value when is_binary(value) ->
        format_string_value(value, key, locale)

      value when is_number(value) ->
        format_numeric_value(value, key, locale)
    end
  end

  defp format_string_value(value, key, locale) do
    case weather_formatters()[key] do
      {formatter, separator} ->
        case Float.parse(value) do
          {num_value, _} ->
            {converted_value, unit} = formatter.(num_value, locale)
            "#{round_for(converted_value, key)}#{separator}#{unit}"

          :error ->
            nil
        end

      nil ->
        "#{value}"
    end
  end

  defp format_numeric_value(value, key, locale) do
    case weather_formatters()[key] do
      {formatter, separator} ->
        {converted_value, unit} = formatter.(value, locale)
        "#{round_for(converted_value, key)}#{separator}#{unit}"

      nil ->
        "#{value}"
    end
  end

  # A unit conversion leaves a float tail (72 °F -> 22.22222222222222 °C).
  # Temperature and wind read to a tenth; rain to a hundredth, since it is
  # reported in hundredths of an inch.
  defp round_for(value, key) when is_float(value), do: Float.round(value, precision(key))
  defp round_for(value, _key), do: value

  defp precision(key) when key in [:rain_1h, :rain_24h, :rain_since_midnight], do: 2
  defp precision(_key), do: 1
end
