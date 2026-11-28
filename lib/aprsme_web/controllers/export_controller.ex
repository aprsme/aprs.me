defmodule AprsmeWeb.ExportController do
  @moduledoc false
  use AprsmeWeb, :controller

  alias Aprsme.Callsign
  alias Aprsme.Export
  alias Aprsme.Packets

  # Bounds match the map's trail-duration options; anything past the retention
  # window just returns whatever rows remain.
  @default_hours 24
  @max_hours 24 * 31
  @max_rows 5000

  def track_gpx(conn, %{"callsign" => callsign} = params) do
    case normalize_callsign(callsign) do
      {:ok, normalized} ->
        hours = parse_hours(params["hours"])

        gpx =
          normalized
          |> Packets.get_callsign_history(hours, @max_rows)
          |> then(&Export.track_gpx(normalized, &1))

        download(conn, gpx, "application/gpx+xml", "#{normalized}-track.gpx")

      :error ->
        not_found(conn)
    end
  end

  def packets_csv(conn, %{"callsign" => callsign} = params) do
    case normalize_callsign(callsign) do
      {:ok, normalized} ->
        hours = parse_hours(params["hours"])

        csv =
          normalized
          |> Packets.get_callsign_history(hours, @max_rows)
          |> Export.packets_csv()

        download(conn, csv, "text/csv", "#{normalized}-packets.csv")

      :error ->
        not_found(conn)
    end
  end

  defp normalize_callsign(callsign) when is_binary(callsign) do
    normalized = Callsign.normalize(callsign)

    if Callsign.valid?(normalized), do: {:ok, normalized}, else: :error
  end

  defp normalize_callsign(_callsign), do: :error

  defp parse_hours(value) when is_binary(value) do
    case Integer.parse(value) do
      {hours, ""} -> hours |> max(1) |> min(@max_hours)
      _other -> @default_hours
    end
  end

  defp parse_hours(_value), do: @default_hours

  defp download(conn, body, content_type, filename) do
    conn
    |> put_resp_content_type(content_type)
    |> put_resp_header("content-disposition", ~s(attachment; filename="#{filename}"))
    |> send_resp(200, body)
  end

  defp not_found(conn) do
    conn
    |> put_resp_content_type("text/plain")
    |> send_resp(404, "not found")
  end
end
