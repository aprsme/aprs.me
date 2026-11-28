defmodule AprsmeWeb.MapLive.DataBuilder do
  @moduledoc """
  Centralizes all packet data building logic for map display.

  This module consolidates data building functions that were previously 
  scattered across multiple modules (index.ex, display_manager.ex, 
  packet_utils.ex, and historical_loader.ex).

  The refactoring eliminates code duplication and provides a single 
  source of truth for:
  - Building packet data for real-time display
  - Building minimal packet data for historical display
  - Creating popup content for both weather and standard packets
  - Converting packet data structures for frontend consumption

  All functions handle both real-time and historical packet data with
  proper coordinate validation, symbol rendering, and weather data processing.
  """

  alias Aprsme.WeatherCache
  alias AprsmeWeb.Live.Shared.CoordinateUtils
  alias AprsmeWeb.Live.Shared.PacketUtils, as: SharedPacketUtils
  alias AprsmeWeb.Live.Shared.ParamUtils
  alias AprsmeWeb.MapLive.PopupComponent
  alias AprsmeWeb.TimeHelpers
  alias Phoenix.HTML.Safe
  alias Phoenix.LiveView.Socket

  require Logger

  @doc """
  Build packet data list from a map of packets.
  Replaces the duplicated function in both index.ex and display_manager.ex.
  """
  @spec build_packet_data_list_from_map(map(), boolean(), Socket.t()) :: list()
  def build_packet_data_list_from_map(packets_map, is_most_recent, socket) do
    locale = get_locale(socket)

    callsigns =
      packets_map
      |> Map.values()
      |> Enum.map(&display_name/1)
      |> Enum.uniq()

    WeatherCache.cache_weather_callsigns(callsigns)

    packets_map
    |> Enum.map(fn {_callsign, packet} ->
      build_packet_data(packet, is_most_recent, locale)
    end)
    |> Enum.filter(& &1)
    |> deduplicate_by_callsign_group()
  end

  @doc """
  Build packet data for display on the map.
  Main function moved from packet_utils.ex.
  """
  @spec build_packet_data(map(), boolean(), String.t()) :: map() | nil
  def build_packet_data(packet, is_most_recent_for_callsign, locale) when is_boolean(is_most_recent_for_callsign) do
    {lat, lon, data_extended} = CoordinateUtils.get_coordinates(packet)
    callsign = generate_callsign(packet)

    # Validate coordinates and callsign before building packet data
    if valid_coordinates?(lat, lon) && callsign != "" do
      packet_data = build_packet_map(packet, to_float(lat), to_float(lon), data_extended, locale)
      Map.put(packet_data, "is_most_recent_for_callsign", is_most_recent_for_callsign)
    else
      # Log invalid data for debugging
      if not valid_coordinates?(lat, lon) do
        Logger.debug("Invalid coordinates in packet #{get_packet_id(packet)}: lat=#{inspect(lat)}, lon=#{inspect(lon)}")
      end

      nil
    end
  end

  @doc """
  Build packet data with default parameters.
  """
  @spec build_packet_data(map()) :: nil | %{<<_::16, _::_*8>> => any()}
  def build_packet_data(packet) when is_map(packet) do
    build_packet_data(packet, false, "en")
  end

  defp build_minimal_packet_data(packet, is_most_recent, has_weather, locale) do
    # Build minimal packet data without calling expensive build_packet_data
    {lat, lon, _} = get_coordinates(packet)

    # Validate coordinates are numeric and within valid ranges
    if valid_coordinates?(lat, lon) do
      # Use get_packet_field to get symbol information properly (includes data_extended fallback)
      symbol_table_id = get_packet_field(packet, :symbol_table_id, "/")
      symbol_code = get_packet_field(packet, :symbol_code, ">")

      callsign = display_name(packet)
      label = display_name(packet)

      raw_comment = get_packet_field(packet, :comment, "")
      clean_comment = Aprsme.EncodingUtils.sanitize_comment(raw_comment)

      packet_data = %{
        "id" => if(is_most_recent, do: "current_#{get_packet_id(packet)}", else: "hist_#{get_packet_id(packet)}"),
        "lat" => to_float(lat),
        "lng" => to_float(lon),
        "callsign" => label,
        "callsign_group" => callsign,
        "symbol_table_id" => symbol_table_id,
        "symbol_code" => symbol_code,
        "comment" => clean_comment,
        "timestamp" => get_packet_timestamp_unix(packet),
        "historical" => !is_most_recent,
        "is_most_recent_for_callsign" => is_most_recent,
        "path" => get_packet_field(packet, :path, "")
      }

      if is_most_recent do
        Map.put(packet_data, "popup", build_simple_popup(packet, has_weather, locale))
      else
        Map.merge(packet_data, build_lazy_popup_data(packet, has_weather, locale))
      end
    else
      # Log invalid coordinates for debugging
      Logger.debug("Invalid coordinates in packet #{get_packet_id(packet)}: lat=#{inspect(lat)}, lon=#{inspect(lon)}")
      nil
    end
  end

  # Validate coordinates are numeric and within valid ranges
  @spec valid_coordinates?(number() | nil, number() | nil) :: boolean()
  defp valid_coordinates?(lat, lon) when is_number(lat) and is_number(lon) do
    # Range checks ensure finite values; infinity would be outside these ranges
    lat >= -90 and lat <= 90 and lon >= -180 and lon <= 180
  end

  defp valid_coordinates?(_, _), do: false

  @doc """
  Build packet data list for historical display.
  Moved from historical_loader.ex.
  """
  @spec build_packet_data_list(list(), String.t()) :: list()
  def build_packet_data_list(historical_packets, locale \\ "en") do
    historical_packets
    |> build_packet_data_list(%{}, locale)
    |> elem(0)
  end

  @doc """
  Builds the marker data for one batch. `already_current` maps each callsign
  group whose current marker a previous (newer) batch already emitted to that
  marker's `{lat, lon}`; those groups come back entirely as history so a later
  batch cannot demote the true newest position to a trail dot, and history
  within 10 m of the claimed marker is dropped as it is for unclaimed groups.
  Returns `{list, newly_current}`, where `newly_current` maps the groups this
  batch gave a current marker to its position, so the caller can accumulate
  claimed groups across batches.
  """
  @spec build_packet_data_list(list(), %{optional(String.t()) => {number() | nil, number() | nil}}, String.t()) ::
          {list(), %{optional(String.t()) => {number() | nil, number() | nil}}}
  def build_packet_data_list(historical_packets, already_current, locale) do
    # Group by display name so objects/items are grouped by their name, not sender
    grouped_packets =
      Enum.group_by(historical_packets, fn packet ->
        display_name(packet)
      end)

    # Build weather callsign set from packets themselves (no DB query needed)
    weather_callsigns = build_weather_callsign_set(historical_packets)

    # For each callsign group, find the most recent packet and mark it appropriately.
    # Output is grouped by callsign with chronological (oldest first) order within
    # each group, so the JS can iterate directly for trail drawing without re-sorting.
    {group_lists, newly_current} =
      Enum.map_reduce(grouped_packets, %{}, fn
        {_callsign, []}, acc ->
          {[], acc}

        {callsign, packets_list}, acc ->
          has_weather = MapSet.member?(weather_callsigns, String.upcase(callsign))

          case Map.fetch(already_current, callsign) do
            {:ok, {current_lat, current_lon}} ->
              {build_claimed_group_data(packets_list, current_lat, current_lon, has_weather, locale), acc}

            :error ->
              {data, position} = build_unclaimed_group_data(packets_list, has_weather, locale)
              {data, Map.put(acc, callsign, position)}
          end
      end)

    list = group_lists |> List.flatten() |> Enum.filter(& &1)

    {list, newly_current}
  end

  # A newer batch already placed this group's current marker; every row here
  # is history, minus rows sitting within 10 m of that marker.
  defp build_claimed_group_data(packets_list, current_lat, current_lon, has_weather, locale) do
    packets_list
    |> filter_historical_by_distance(current_lat, current_lon)
    |> build_historical_packet_data(has_weather, locale)
    |> Enum.sort_by(& &1["timestamp"])
  end

  defp build_unclaimed_group_data(packets_list, has_weather, locale) do
    # Find the best packet to display as "current" - prioritize position over weather
    selected_packet = select_best_packet_for_display(packets_list)
    historical = Enum.reject(packets_list, &(get_packet_id(&1) == get_packet_id(selected_packet)))

    # Always include the selected packet
    most_recent_data = build_minimal_packet_data(selected_packet, true, has_weather, locale)

    # Get coordinates of selected packet for distance filtering
    {most_recent_lat, most_recent_lon, _} = get_coordinates(selected_packet)

    # Filter historical packets that are too close to most recent position
    filtered_historical =
      filter_historical_by_distance(historical, most_recent_lat, most_recent_lon)

    # Build data for remaining historical packets
    historical_data = build_historical_packet_data(filtered_historical, has_weather, locale)

    # Sort chronologically (oldest first) within the group for proper trail drawing
    group_packets = Enum.filter([most_recent_data | historical_data], & &1)
    {Enum.sort_by(group_packets, & &1["timestamp"]), {most_recent_lat, most_recent_lon}}
  end

  @spec build_simple_popup(map(), boolean(), String.t()) :: String.t()
  defp build_simple_popup(packet, has_weather, locale) do
    packet
    |> build_simple_popup_data(locale)
    |> Map.put(:weather_link, has_weather || SharedPacketUtils.has_weather_data?(packet))
    |> render_popup()
  end

  defp build_lazy_popup_data(packet, has_weather, locale) do
    is_weather = SharedPacketUtils.has_weather_data?(packet)

    popup_data = %{
      "weather" => is_weather,
      "weather_link" => has_weather || is_weather
    }

    if is_weather do
      weather =
        packet
        |> weather_fields(locale)
        |> Map.new(fn {key, value} -> {Atom.to_string(key), value} end)

      Map.merge(popup_data, weather)
    else
      popup_data
    end
  end

  defp build_simple_popup_data(packet, locale) do
    is_weather = SharedPacketUtils.has_weather_data?(packet)

    if is_weather do
      Map.merge(
        %{
          callsign: display_name(packet),
          comment: nil,
          timestamp_dt: get_packet_received_at(packet),
          cache_buster: System.system_time(:millisecond),
          weather: true
        },
        weather_fields(packet, locale)
      )
    else
      raw_comment = get_packet_field(packet, :comment, "")
      clean_comment = Aprsme.EncodingUtils.sanitize_comment(raw_comment)

      %{
        callsign: display_name(packet),
        comment: clean_comment,
        timestamp_dt: get_packet_received_at(packet),
        cache_buster: System.system_time(:millisecond),
        weather: false
      }
    end
  end

  defp render_popup(data) do
    data
    |> PopupComponent.popup()
    |> Safe.to_iodata()
    |> IO.iodata_to_binary()
  end

  @spec select_best_packet_for_display(list()) :: map()
  defp select_best_packet_for_display(packets) do
    # Separate position and weather packets using the same logic as weather_packet?
    {position_packets, weather_packets} =
      Enum.split_with(packets, fn packet ->
        # A packet is a position packet if it's NOT a weather packet
        not SharedPacketUtils.has_weather_data?(packet)
      end)

    # Prefer the most recent position packet, fall back to most recent weather packet
    case position_packets do
      [] ->
        # No position packets, use most recent weather packet
        hd(weather_packets)

      [single_position] ->
        # Only one position packet, use it
        single_position

      position_list ->
        # Multiple position packets, use most recent one
        Enum.max_by(position_list, &get_packet_received_at(&1), DateTime)
    end
  end

  @spec build_weather_callsign_set(list()) :: MapSet.t()
  defp build_weather_callsign_set(packets) do
    packets
    |> Enum.filter(&SharedPacketUtils.has_weather_data?/1)
    |> MapSet.new(fn packet -> String.upcase(display_name(packet)) end)
  end

  # Private functions moved from packet_utils.ex

  @spec build_packet_map(map(), float(), float(), map(), String.t()) :: map()
  defp build_packet_map(packet, lat, lon, data_extended, locale) do
    data_extended = data_extended || %{}
    packet_info = extract_packet_info(packet, data_extended)
    popup = build_popup_content(packet, packet_info, lat, lon, locale)

    build_packet_result(packet, packet_info, lat, lon, popup)
  end

  @spec extract_packet_info(map(), map()) :: map()
  defp extract_packet_info(packet, data_extended) do
    raw_comment = get_packet_field(packet, :comment, "")
    clean_comment = Aprsme.EncodingUtils.sanitize_comment(raw_comment)

    %{
      callsign: display_name(packet),
      callsign_group: display_name(packet),
      symbol_table_id: get_packet_field(packet, :symbol_table_id, "/"),
      symbol_code: get_packet_field(packet, :symbol_code, ">"),
      timestamp: get_timestamp(packet),
      comment: clean_comment,
      safe_data_extended: convert_tuples_to_strings(data_extended),
      is_weather_packet: SharedPacketUtils.has_weather_data?(packet)
    }
  end

  @spec build_popup_content(map(), map(), float(), float(), String.t()) :: String.t()
  defp build_popup_content(packet, packet_info, lat, lon, locale) do
    if packet_info.is_weather_packet do
      build_weather_popup_html(packet, packet_info.callsign, locale)
    else
      build_standard_popup_html(packet_info, lat, lon)
    end
  end

  @spec build_standard_popup_html(
          %{
            :callsign => binary(),
            :callsign_group => binary(),
            :comment => any(),
            :is_weather_packet => boolean(),
            :safe_data_extended => any(),
            :symbol_code => any(),
            :symbol_table_id => any(),
            :timestamp => binary()
          },
          float(),
          float()
        ) :: binary()
  defp build_standard_popup_html(packet_info, _lat, _lon) do
    timestamp_dt = TimeHelpers.to_datetime(packet_info.timestamp)
    cache_buster = System.system_time(:millisecond)
    weather_link = has_weather_packets?(packet_info.callsign)

    popup_data = %{
      callsign: packet_info.callsign,
      comment: packet_info.comment,
      timestamp_dt: timestamp_dt,
      cache_buster: cache_buster,
      weather: false,
      weather_link: weather_link
    }

    # Optimize string conversion - avoid intermediate iodata step
    popup_data
    |> PopupComponent.popup()
    |> Safe.to_iodata()
    |> IO.iodata_to_binary()
  end

  @spec build_weather_popup_html(map(), String.t(), String.t()) :: String.t()
  defp build_weather_popup_html(packet, sender, locale) do
    received_at = SharedPacketUtils.get_received_at(packet)
    timestamp_dt = TimeHelpers.to_datetime(received_at)
    cache_buster = System.system_time(:millisecond)

    %{
      callsign: sender,
      comment: nil,
      timestamp_dt: timestamp_dt,
      cache_buster: cache_buster,
      weather: true,
      weather_link: true
    }
    |> Map.merge(weather_fields(packet, locale))
    |> PopupComponent.popup()
    |> Safe.to_iodata()
    |> IO.iodata_to_binary()
  end

  # The one place weather units are read and converted for a locale. Every
  # popup builder (live HTML, historical simple popup, historical lazy popup
  # data) merges this map so a metric visitor never sees imperial units on
  # any path.
  defp weather_fields(packet, locale) do
    {temperature, temp_unit} = convert_temperature(get_weather_field(packet, :temperature), locale)
    {wind_speed, wind_unit} = convert_wind_speed(get_weather_field(packet, :wind_speed), locale)
    {wind_gust, gust_unit} = convert_wind_speed(get_weather_field(packet, :wind_gust), locale)
    {rain_1h, rain_1h_unit} = convert_rain(get_weather_field(packet, :rain_1h), locale)
    {rain_24h, rain_24h_unit} = convert_rain(get_weather_field(packet, :rain_24h), locale)

    {rain_since_midnight, rain_since_midnight_unit} =
      convert_rain(get_weather_field(packet, :rain_since_midnight), locale)

    %{
      temperature: temperature,
      temp_unit: temp_unit,
      humidity: get_weather_field(packet, :humidity),
      wind_direction: get_weather_field(packet, :wind_direction),
      wind_speed: wind_speed,
      wind_unit: wind_unit,
      wind_gust: wind_gust,
      gust_unit: gust_unit,
      pressure: get_weather_field(packet, :pressure),
      rain_1h: rain_1h,
      rain_24h: rain_24h,
      rain_since_midnight: rain_since_midnight,
      rain_1h_unit: rain_1h_unit,
      rain_24h_unit: rain_24h_unit,
      rain_since_midnight_unit: rain_since_midnight_unit
    }
  end

  @spec build_packet_result(
          map(),
          %{
            :callsign => binary(),
            :callsign_group => binary(),
            :comment => any(),
            :is_weather_packet => boolean(),
            :safe_data_extended => any(),
            :symbol_code => nil | binary(),
            :symbol_table_id => nil | binary(),
            :timestamp => binary()
          },
          float(),
          float(),
          binary()
        ) :: %{<<_::16, _::_*8>> => any()}
  defp build_packet_result(packet, packet_info, lat, lon, popup) do
    # Generate unique ID for live packets to prevent conflicts
    packet_id =
      if Map.has_key?(packet, :id) do
        "live_#{packet.id}_#{System.unique_integer([:positive])}"
      else
        "live_#{packet_info.callsign}_#{System.unique_integer([:positive])}"
      end

    path_value = get_packet_field(packet, :path, "")

    %{
      "id" => packet_id,
      "callsign" => packet_info.callsign,
      "callsign_group" => packet_info.callsign_group,
      "base_callsign" => get_packet_field(packet, :base_callsign, ""),
      "ssid" => get_packet_field(packet, :ssid, nil),
      "lat" => to_float(lat),
      "lng" => to_float(lon),
      "data_type" => to_string(get_packet_field(packet, :data_type, "unknown")),
      "path" => path_value,
      "comment" => packet_info.comment,
      "data_extended" => packet_info.safe_data_extended || %{},
      "symbol_table_id" => packet_info.symbol_table_id,
      "symbol_code" => packet_info.symbol_code,
      "symbol_description" => "Symbol: #{packet_info.symbol_table_id}#{packet_info.symbol_code}",
      "timestamp" => packet_info.timestamp,
      "popup" => popup
    }
  end

  # Utility functions for packet field access

  @spec get_packet_field(
          map(),
          :base_callsign | :comment | :data_type | :path | :ssid | :symbol_code | :symbol_table_id,
          nil | binary()
        ) :: any()
  defp get_packet_field(packet, field, default) do
    SharedPacketUtils.get_packet_field(packet, field, default)
  end

  @spec get_timestamp(map()) :: String.t()
  defp get_timestamp(packet) do
    SharedPacketUtils.get_timestamp(packet)
  end

  @spec to_float(number() | nil) :: float()
  defp to_float(value) do
    ParamUtils.to_float(value)
  end

  @spec generate_callsign(map()) :: String.t()
  defp generate_callsign(packet) do
    SharedPacketUtils.generate_callsign(packet)
  end

  @spec display_name(map()) :: String.t()
  defp display_name(packet) do
    SharedPacketUtils.display_name(packet)
  end

  @spec has_weather_packets?(String.t()) :: boolean()
  defp has_weather_packets?(callsign) when is_binary(callsign) do
    case WeatherCache.weather_callsign?(callsign) do
      :unknown ->
        WeatherCache.cache_weather_callsigns([callsign])
        WeatherCache.weather_callsign?(callsign) == true

      result when is_boolean(result) ->
        result
    end
  end

  @spec convert_tuples_to_strings(any()) :: any()
  defp convert_tuples_to_strings(map) when is_map(map) do
    # Avoid processing structs entirely
    case map do
      %{__struct__: _} -> map
      _ -> Map.new(map, &convert_tuple_entry/1)
    end
  end

  defp convert_tuples_to_strings(list) when is_list(list) do
    Enum.map(list, &convert_tuples_to_strings/1)
  end

  defp convert_tuples_to_strings(tuple) when is_tuple(tuple) do
    # Optimize tuple string conversion - avoid inspect for common cases
    case tuple_size(tuple) do
      2 ->
        {a, b} = tuple
        "#{a}, #{b}"

      3 ->
        {a, b, c} = tuple
        "#{a}, #{b}, #{c}"

      _ ->
        inspect(tuple)
    end
  end

  defp convert_tuples_to_strings(other), do: other

  defp convert_tuple_entry({k, v}), do: {k, convert_tuples_to_strings(v)}

  @typep weather_field ::
           :humidity
           | :pressure
           | :rain_1h
           | :rain_24h
           | :rain_since_midnight
           | :temperature
           | :wind_direction
           | :wind_gust
           | :wind_speed

  @spec get_weather_field(map(), weather_field()) :: any()
  defp get_weather_field(packet, key) do
    case SharedPacketUtils.get_weather_field(packet, key) do
      nil -> "N/A"
      value -> value
    end
  end

  # Helper to get locale from socket
  @spec get_locale(Socket.t()) :: String.t()
  defp get_locale(socket) do
    Map.get(socket.assigns, :locale, "en")
  end

  # Helper to get coordinates from packet
  @spec get_coordinates(map()) :: {float() | nil, float() | nil, map()}
  defp get_coordinates(packet) do
    CoordinateUtils.get_coordinates(packet)
  end

  # Helper to get packet ID
  @spec get_packet_id(map()) :: any()
  defp get_packet_id(packet) do
    Map.get(packet, :id, Map.get(packet, "id"))
  end

  # Helper to get packet received_at datetime
  @spec get_packet_received_at(map()) :: DateTime.t()
  defp get_packet_received_at(packet) do
    SharedPacketUtils.get_received_at(packet) || DateTime.utc_now()
  end

  # Helper to get packet timestamp as unix milliseconds
  @spec get_packet_timestamp_unix(map()) :: integer()
  defp get_packet_timestamp_unix(packet) do
    received_at = get_packet_received_at(packet)
    DateTime.to_unix(received_at, :millisecond)
  end

  # Weather unit conversion helpers
  @typep unit_formatter :: (number(), String.t() -> {number() | String.t(), String.t()})
  @typep unit_result :: {number() | String.t(), String.t()}

  @spec convert_temperature(any(), String.t()) :: unit_result()
  defp convert_temperature(value, locale) do
    value
    |> convert_unit(locale, &AprsmeWeb.WeatherUnits.format_temperature/2, "°F")
    |> round_metric("°C", 1)
  end

  @spec convert_wind_speed(any(), String.t()) :: unit_result()
  defp convert_wind_speed(value, locale) do
    value
    |> convert_unit(locale, &AprsmeWeb.WeatherUnits.format_wind_speed/2, "mph")
    |> round_metric("km/h", 0)
  end

  @spec convert_rain(any(), String.t()) :: unit_result()
  defp convert_rain(value, locale) do
    value
    |> convert_unit(locale, &AprsmeWeb.WeatherUnits.format_rain/2, "in")
    |> round_metric("mm", 1)
  end

  # Metric conversions leave a float tail (71 °F -> 21.666666666666668 °C).
  # The popup rounds them for display: 1 decimal for temperature and rain,
  # whole km/h for wind. Imperial values pass through untouched, and the
  # shared WeatherUnits formatter stays unrounded so the weather detail page
  # can apply its own precision.
  defp round_metric({value, unit}, unit, 0) when is_number(value), do: {round(value), unit}
  defp round_metric({value, unit}, unit, decimals) when is_float(value), do: {Float.round(value, decimals), unit}
  defp round_metric(result, _metric_unit, _decimals), do: result

  @spec convert_unit(any(), String.t(), unit_formatter(), String.t()) :: unit_result()
  defp convert_unit("N/A", _locale, _formatter, default_unit), do: {"N/A", default_unit}

  defp convert_unit(value, locale, formatter, _default_unit) when is_number(value), do: formatter.(value, locale)

  defp convert_unit(value, locale, formatter, default_unit) when is_binary(value) do
    case Float.parse(value) do
      {num_value, _} -> formatter.(num_value, locale)
      :error -> {value, default_unit}
    end
  end

  defp convert_unit(value, _locale, _formatter, default_unit), do: {value, default_unit}

  defp filter_historical_by_distance(historical, most_recent_lat, most_recent_lon) do
    if most_recent_lat && most_recent_lon do
      Enum.filter(historical, fn packet ->
        packet_far_enough_from_most_recent?(packet, most_recent_lat, most_recent_lon)
      end)
    else
      # If most recent has no coordinates, include all historical
      historical
    end
  end

  defp packet_far_enough_from_most_recent?(packet, most_recent_lat, most_recent_lon) do
    {lat, lon, _} = get_coordinates(packet)

    if lat && lon do
      distance_meters =
        CoordinateUtils.calculate_distance_meters(
          most_recent_lat,
          most_recent_lon,
          lat,
          lon
        )

      # Only show if 10+ meters away
      distance_meters >= 10.0
    else
      # Skip packets without coordinates
      false
    end
  end

  defp build_historical_packet_data(filtered_historical, has_weather, locale) do
    filtered_historical
    |> Enum.map(fn packet -> build_minimal_packet_data(packet, false, has_weather, locale) end)
    |> Enum.filter(& &1)
  end

  # When multiple senders track the same object, keep only one "current" marker
  # per callsign_group to avoid duplicate labels on the map.
  defp deduplicate_by_callsign_group(marker_list) do
    marker_list
    |> Enum.reduce(%{}, fn marker, acc ->
      group = marker["callsign_group"] || marker["callsign"]
      Map.put(acc, group, marker)
    end)
    |> Map.values()
  end
end
