defmodule AprsmeWeb.MapLive.WeatherQueries do
  @moduledoc """
  Map-specific packet utilities. Provides weather-check queries against the
  database and a convenience wrapper for weather field display.

  For general packet field access, symbol info, timestamps, callsign
  generation, and weather-packet detection, use
  `AprsmeWeb.Live.Shared.PacketUtils` directly.

  For building marker/popup data, use `AprsmeWeb.MapLive.DataBuilder` directly.
  """

  import Ecto.Query

  alias AprsmeWeb.Live.Shared.PacketUtils, as: SharedPacketUtils

  @doc """
  Checks if a station has sent weather packets by looking at recent packets.
  """
  @spec has_weather_packets?(String.t()) :: boolean()
  def has_weather_packets?(callsign) when is_binary(callsign) do
    query = build_weather_check_query(callsign)
    Aprsme.Repo.exists?(query)
  rescue
    _ -> false
  end

  def has_weather_packets?(_), do: false

  @doc """
  Extracts weather field data with "N/A" fallback for display.
  """
  @spec get_weather_field(map(), atom()) :: term()
  def get_weather_field(packet, key) do
    case SharedPacketUtils.get_weather_field(packet, key) do
      nil -> "N/A"
      value -> value
    end
  end

  # `Aprsme.Packet.put_has_weather/1` sets `has_weather` for every packet that
  # ends up with a weather column populated, whatever shape the parser used, so
  # the flag covers exactly the rows the old 11-way `IS NOT NULL` disjunction
  # matched. `upper(sender)` matches the `idx_packets_upper_sender_pattern_time` expression
  # index, making this an index-only probe instead of a scan over every packet
  # from the station.
  defp build_weather_check_query(callsign) do
    normalized = Aprsme.Callsign.normalize(callsign)

    from p in Aprsme.Packet,
      where: fragment("upper(?::text)", p.sender) == ^normalized,
      where: p.has_weather == true,
      select: fragment("1"),
      limit: 1
  end
end
