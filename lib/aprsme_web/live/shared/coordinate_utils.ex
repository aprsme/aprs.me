defmodule AprsmeWeb.Live.Shared.CoordinateUtils do
  @moduledoc """
  Shared coordinate parsing, validation, and calculation utilities.
  Used across multiple LiveView modules for consistent coordinate handling.
  """

  alias Aprsme.GeoUtils
  alias AprsmeWeb.Live.Shared.ParamUtils

  @doc """
  Extract coordinates from various packet formats.
  Returns {lat, lon, data_extended} tuple.
  """
  @spec get_coordinates(map() | struct()) :: {number() | nil, number() | nil, map() | nil}
  def get_coordinates(%{data_extended: %{latitude: lat, longitude: lon}} = packet) do
    {lat, lon, packet.data_extended}
  end

  def get_coordinates(packet) do
    lat = Map.get(packet, :lat, Map.get(packet, "lat"))
    lon = Map.get(packet, :lon, Map.get(packet, "lon"))
    data_extended = Map.get(packet, :data_extended, Map.get(packet, "data_extended"))
    {lat, lon, data_extended}
  end

  @doc """
  Check if packet has position data in any format.
  """
  @spec has_position_data?(map()) :: boolean()
  def has_position_data?(packet) do
    lat = Map.get(packet, :lat, Map.get(packet, "lat"))
    lon = Map.get(packet, :lon, Map.get(packet, "lon"))

    has_direct_coordinates?(lat, lon) or has_position_in_data_extended?(packet)
  end

  @doc """
  Validate that coordinates are within reasonable ranges.
  """
  @spec valid_coordinates?(number(), number()) :: boolean()
  def valid_coordinates?(lat, lng) when is_number(lat) and is_number(lng) do
    lat >= -90 and lat <= 90 and lng >= -180 and lng <= 180
  end

  def valid_coordinates?(_, _), do: false

  @doc """
  Calculate distance between two lat/lon points in meters using Haversine formula.
  """
  @spec calculate_distance_meters(number(), number(), number(), number()) :: float()
  defdelegate calculate_distance_meters(lat1, lon1, lat2, lon2), to: GeoUtils, as: :haversine_distance

  # Private helper functions

  defp has_direct_coordinates?(lat, lon) when not is_nil(lat) and not is_nil(lon), do: true
  defp has_direct_coordinates?(_, _), do: false

  defp has_position_in_data_extended?(packet) do
    data_extended = Map.get(packet, :data_extended, Map.get(packet, "data_extended"))
    has_position_in_data_extended_case?(data_extended)
  end

  defp has_position_in_data_extended_case?(%{latitude: lat, longitude: lon}) when not is_nil(lat) and not is_nil(lon),
    do: true

  defp has_position_in_data_extended_case?(_), do: false

  @doc """
  Parse center coordinates from client update with validation.
  """
  @spec parse_center_coordinates(map() | any(), Phoenix.LiveView.Socket.t()) :: {float(), float()}
  def parse_center_coordinates(center, socket) when is_map(center) do
    default_lat = socket.assigns.map_center.lat
    default_lng = socket.assigns.map_center.lng

    lat = ParamUtils.safe_parse_coordinate(Map.get(center, "lat"), default_lat, -90.0, 90.0)
    lng = ParamUtils.safe_parse_coordinate(Map.get(center, "lng"), default_lng, -180.0, 180.0)

    {lat, lng}
  end

  def parse_center_coordinates(_, socket) do
    # Invalid center format, return current center
    {socket.assigns.map_center.lat, socket.assigns.map_center.lng}
  end
end
