defmodule Aprsme.Export do
  @moduledoc """
  Renders stored packets as downloadable files: a GPX track of a station's
  positions and a CSV of its packet history.

  GPX output follows GPX 1.1, which is metric: stored altitudes (feet) are
  converted to metres for `<ele>`. Course (degrees) and speed (knots, as
  reported by the parser for every format) have no place in the 1.1 `wptType`,
  so they are written under `<extensions>` in the `aprs` namespace.
  The CSV keeps the raw stored values (altitude in feet, speed in knots).
  """

  alias Aprsme.GeoUtils

  @gpx_extension_ns "https://aprs.me/gpx/1"
  @feet_to_meters 0.3048

  # Spreadsheets evaluate cells that start with these characters as formulas.
  @formula_leaders ["=", "+", "-", "@", "\t", "\r"]

  # Free-text columns carry verbatim APRS-IS payloads chosen by whoever sent
  # the packet, so they get formula neutralization. Numeric columns are left
  # alone so negative coordinates and values stay numeric.
  @text_columns [:sender, :destination, :path, :data_type, :comment, :raw_packet]

  @csv_columns [
    :received_at,
    :sender,
    :destination,
    :path,
    :data_type,
    :latitude,
    :longitude,
    :altitude,
    :course,
    :speed,
    :comment,
    :temperature,
    :humidity,
    :pressure,
    :wind_speed,
    :wind_direction,
    :wind_gust,
    :rain_1h,
    :rain_24h,
    :rain_since_midnight,
    :snow,
    :raw_packet
  ]

  @doc """
  Renders a station's positioned packets as a GPX 1.1 track, oldest first.
  """
  @spec track_gpx(String.t(), [map()]) :: String.t()
  def track_gpx(callsign, packets) when is_binary(callsign) and is_list(packets) do
    points =
      packets
      |> Enum.filter(&positioned?/1)
      |> Enum.map(&track_point/1)
      |> IO.iodata_to_binary()

    """
    <?xml version="1.0" encoding="UTF-8"?>
    <gpx version="1.1" creator="aprs.me" xmlns="http://www.topografix.com/GPX/1/1" xmlns:aprs="#{@gpx_extension_ns}">
      <trk>
        <name>#{xml_escape(callsign)}</name>
        <trkseg>
    #{points}    </trkseg>
      </trk>
    </gpx>
    """
  end

  @doc """
  Renders packets as CSV with a fixed header. Weather and motion columns are
  left blank when the packet does not carry them.
  """
  @spec packets_csv([map()]) :: String.t()
  def packets_csv(packets) when is_list(packets) do
    header = Enum.map_join(@csv_columns, ",", &to_string/1)

    rows =
      Enum.map_join(packets, "\n", fn packet ->
        Enum.map_join(@csv_columns, ",", fn column ->
          packet |> csv_field(column) |> neutralize_formula(column) |> csv_escape()
        end)
      end)

    header <> "\n" <> rows <> "\n"
  end

  defp positioned?(packet) do
    # Match the map: no-GPS-fix default positions (e.g. 50.0,-3.0 or 0,0)
    # are never drawn, so they must not appear in the exported track either.
    not is_nil(packet.lat) and not is_nil(packet.lon) and
      not GeoUtils.bogus_position?(packet.lat, packet.lon)
  end

  defp track_point(packet) do
    lat = format_decimal(packet.lat)
    lon = format_decimal(packet.lon)

    # Element order follows the GPX 1.1 wptType sequence: ele, time, cmt, extensions.
    inner =
      xml_elements([
        {"ele", format_number(meters(packet.altitude))},
        {"time", format_time(packet.received_at)},
        {"cmt", packet.comment}
      ])

    "      <trkpt lat=\"#{lat}\" lon=\"#{lon}\">#{inner}#{motion_extensions(packet)}</trkpt>\n"
  end

  defp motion_extensions(packet) do
    inner =
      xml_elements([
        {"aprs:course", format_number(packet.course)},
        {"aprs:speed", format_number(packet.speed)}
      ])

    if inner == "", do: "", else: "<extensions>#{inner}</extensions>"
  end

  defp xml_elements(pairs) do
    Enum.map_join(pairs, "", fn {tag, value} ->
      if value in [nil, ""], do: "", else: "<#{tag}>#{xml_escape(value)}</#{tag}>"
    end)
  end

  defp meters(feet) when is_number(feet), do: Float.round(feet * @feet_to_meters, 2)
  defp meters(_other), do: nil

  defp csv_field(packet, :received_at), do: format_time(packet.received_at)
  defp csv_field(packet, :latitude), do: format_decimal(packet.lat)
  defp csv_field(packet, :longitude), do: format_decimal(packet.lon)
  defp csv_field(packet, column), do: Map.get(packet, column)

  defp format_time(%DateTime{} = time), do: DateTime.to_iso8601(time)
  defp format_time(%NaiveDateTime{} = time), do: NaiveDateTime.to_iso8601(time) <> "Z"
  defp format_time(_other), do: nil

  defp format_decimal(%Decimal{} = value), do: Decimal.to_string(value, :normal)
  defp format_decimal(value) when is_number(value), do: to_string(value)
  defp format_decimal(_other), do: nil

  defp format_number(value) when is_number(value), do: to_string(value)
  defp format_number(_other), do: nil

  defp neutralize_formula(value, column) when is_binary(value) and column in @text_columns do
    if String.starts_with?(value, @formula_leaders), do: "'" <> value, else: value
  end

  defp neutralize_formula(value, _column), do: value

  defp csv_escape(nil), do: ""

  defp csv_escape(value) do
    value = to_string(value)

    if String.contains?(value, [",", "\"", "\n", "\r"]) do
      "\"" <> String.replace(value, "\"", "\"\"") <> "\""
    else
      value
    end
  end

  defp xml_escape(value) do
    value
    |> to_string()
    |> String.replace("&", "&amp;")
    |> String.replace("<", "&lt;")
    |> String.replace(">", "&gt;")
    |> String.replace("\"", "&quot;")
    |> String.replace("'", "&apos;")
  end
end
