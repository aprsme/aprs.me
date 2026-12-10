defmodule Aprsme.Packets.WeatherStations do
  @moduledoc """
  Maintains `weather_stations`, the narrow read model behind nearby-weather
  lookups.

  The table holds the newest positioned weather packet for each base callsign.
  Updates only move `received_at` forward, so replayed or out-of-order batches
  cannot replace a newer observation with an older one. As with the `stations`
  upsert, failures are logged and skipped: a stale weather row is cheap, a
  crashed packet writer is not.
  """

  alias Aprsme.EncodingUtils
  alias Aprsme.Repo

  require Logger

  @doc """
  Upserts the newest positioned weather packet for each base callsign.
  """
  @spec upsert([map()]) :: :ok
  def upsert(attrs_list) when is_list(attrs_list) do
    weather_stations =
      attrs_list
      |> Enum.filter(&weather_station_packet?/1)
      |> Enum.group_by(& &1[:base_callsign])
      |> Enum.map(fn {_base_callsign, list} ->
        list
        |> Enum.max_by(& &1[:received_at], DateTime)
        |> weather_station_row()
      end)
      |> Enum.reject(&is_nil/1)

    if weather_stations != [] do
      run_upsert(weather_stations)
    end

    :ok
  rescue
    error ->
      Logger.warning("Weather station upsert failed: #{inspect(error)}")
      :ok
  end

  defp weather_station_packet?(attrs) do
    is_binary(attrs[:base_callsign]) and match?(%DateTime{}, attrs[:received_at]) and
      attrs[:has_weather] == true and attrs[:has_position] == true
  end

  defp weather_station_row(attrs) do
    case position_coordinates(attrs) do
      {lat, lon} ->
        %{
          base_callsign: attrs[:base_callsign],
          sender: attrs[:sender],
          received_at: attrs[:received_at],
          lat: lat,
          lon: lon,
          temperature: EncodingUtils.to_float(attrs[:temperature]),
          humidity: EncodingUtils.to_float(attrs[:humidity]),
          pressure: EncodingUtils.to_float(attrs[:pressure]),
          wind_speed: EncodingUtils.to_float(attrs[:wind_speed]),
          wind_direction: to_integer(attrs[:wind_direction]),
          wind_gust: EncodingUtils.to_float(attrs[:wind_gust]),
          rain_1h: EncodingUtils.to_float(attrs[:rain_1h]),
          rain_24h: EncodingUtils.to_float(attrs[:rain_24h]),
          rain_since_midnight: EncodingUtils.to_float(attrs[:rain_since_midnight]),
          symbol_table_id: attrs[:symbol_table_id],
          symbol_code: attrs[:symbol_code],
          comment: attrs[:comment]
        }

      nil ->
        nil
    end
  end

  defp position_coordinates(attrs) do
    lat = EncodingUtils.to_float(attrs[:lat])
    lon = EncodingUtils.to_float(attrs[:lon])

    if is_number(lat) and is_number(lon) do
      {lat, lon}
    else
      geometry_coordinates(attrs[:location])
    end
  end

  defp geometry_coordinates(%Geo.Point{coordinates: {point_lon, point_lat}, srid: 4326}) do
    lat = EncodingUtils.to_float(point_lat)
    lon = EncodingUtils.to_float(point_lon)
    if is_number(lat) and is_number(lon), do: {lat, lon}
  end

  defp geometry_coordinates(_location), do: nil

  defp to_integer(nil), do: nil
  defp to_integer(value) when is_integer(value), do: value
  defp to_integer(value) when is_float(value), do: round(value)
  defp to_integer(%Decimal{} = value), do: value |> Decimal.to_float() |> round()
  defp to_integer(_value), do: nil

  # As with the stations upsert, ORDER BY 1 gives concurrent writers one lock
  # acquisition order. The conflict WHERE clause is what keeps replayed packets
  # from rewriting the row (and its location GiST index) backwards or for no
  # newer observation.
  defp run_upsert(rows) do
    sql = """
    INSERT INTO weather_stations (
      base_callsign, sender, received_at, location,
      temperature, humidity, pressure, wind_speed, wind_direction, wind_gust,
      rain_1h, rain_24h, rain_since_midnight, symbol_table_id, symbol_code, comment
    )
    SELECT rows.base_callsign, rows.sender, rows.received_at,
           ST_SetSRID(ST_MakePoint(rows.lon, rows.lat), 4326),
           rows.temperature, rows.humidity, rows.pressure, rows.wind_speed, rows.wind_direction, rows.wind_gust,
           rows.rain_1h, rows.rain_24h, rows.rain_since_midnight, rows.symbol_table_id, rows.symbol_code, rows.comment
    FROM unnest($1::text[], $2::text[], $3::timestamp[], $4::float8[], $5::float8[],
                $6::float8[], $7::float8[], $8::float8[], $9::float8[], $10::integer[],
                $11::float8[], $12::float8[], $13::float8[], $14::float8[],
                $15::text[], $16::text[], $17::text[])
      AS rows(base_callsign, sender, received_at, lat, lon, temperature, humidity, pressure,
              wind_speed, wind_direction, wind_gust, rain_1h, rain_24h, rain_since_midnight,
              symbol_table_id, symbol_code, comment)
    ORDER BY rows.base_callsign
    ON CONFLICT (base_callsign) DO UPDATE SET
      sender = EXCLUDED.sender,
      received_at = EXCLUDED.received_at,
      location = EXCLUDED.location,
      temperature = EXCLUDED.temperature,
      humidity = EXCLUDED.humidity,
      pressure = EXCLUDED.pressure,
      wind_speed = EXCLUDED.wind_speed,
      wind_direction = EXCLUDED.wind_direction,
      wind_gust = EXCLUDED.wind_gust,
      rain_1h = EXCLUDED.rain_1h,
      rain_24h = EXCLUDED.rain_24h,
      rain_since_midnight = EXCLUDED.rain_since_midnight,
      symbol_table_id = EXCLUDED.symbol_table_id,
      symbol_code = EXCLUDED.symbol_code,
      comment = EXCLUDED.comment
    WHERE EXCLUDED.received_at > weather_stations.received_at
    """

    params = [
      Enum.map(rows, & &1.base_callsign),
      Enum.map(rows, & &1.sender),
      Enum.map(rows, & &1.received_at),
      Enum.map(rows, & &1.lat),
      Enum.map(rows, & &1.lon),
      Enum.map(rows, & &1.temperature),
      Enum.map(rows, & &1.humidity),
      Enum.map(rows, & &1.pressure),
      Enum.map(rows, & &1.wind_speed),
      Enum.map(rows, & &1.wind_direction),
      Enum.map(rows, & &1.wind_gust),
      Enum.map(rows, & &1.rain_1h),
      Enum.map(rows, & &1.rain_24h),
      Enum.map(rows, & &1.rain_since_midnight),
      Enum.map(rows, & &1.symbol_table_id),
      Enum.map(rows, & &1.symbol_code),
      Enum.map(rows, & &1.comment)
    ]

    case Repo.query(sql, params) do
      {:ok, _} -> :ok
      {:error, error} -> Logger.warning("Weather station upsert failed: #{inspect(error)}")
    end
  end
end
