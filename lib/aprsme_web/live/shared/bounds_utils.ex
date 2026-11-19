defmodule AprsmeWeb.Live.Shared.BoundsUtils do
  @moduledoc """
  Shared bounds validation, comparison, and filtering utilities.
  Used across multiple LiveView modules for consistent bounds handling.
  """

  alias AprsmeWeb.Live.Shared.CoordinateUtils

  @doc """
  Compare two bounds maps for equality (with rounding for floating point comparison).
  """
  @spec compare_bounds(map() | nil, map() | nil) :: boolean()
  def compare_bounds(nil, nil), do: true
  def compare_bounds(nil, _), do: false
  def compare_bounds(_, nil), do: false
  def compare_bounds(b1, b2), do: compare_bounds_maps(b1, b2)

  @doc """
  Check if a packet is within the specified bounds.
  """
  @spec within_bounds?({number(), number()} | map(), map()) :: boolean()
  def within_bounds?({lat, lon}, bounds) when is_number(lat) and is_number(lon) do
    check_coordinate_bounds(lat, lon, bounds)
  end

  def within_bounds?(packet, bounds) do
    {lat, lon, _data_extended} = CoordinateUtils.get_coordinates(packet)
    check_coordinate_bounds(lat, lon, bounds)
  end

  @doc """
  Filter packets by bounds - works with both maps and lists.
  """
  @spec filter_packets_by_bounds(map() | list(), map()) :: map() | list()
  def filter_packets_by_bounds(packets_map, bounds) when is_map(packets_map) do
    packets_map
    |> Enum.filter(fn {_k, packet} -> within_bounds?(packet, bounds) end)
    |> Map.new()
  end

  def filter_packets_by_bounds(packets_list, bounds) when is_list(packets_list) do
    Enum.filter(packets_list, &within_bounds?(&1, bounds))
  end

  @doc """
  Get packet keys that are outside the specified bounds.
  """
  @spec reject_packets_by_bounds(map(), map()) :: list()
  def reject_packets_by_bounds(packets_map, bounds) when is_map(packets_map) do
    packets_map
    |> Enum.reject(fn {_k, packet} -> within_bounds?(packet, bounds) end)
    |> Enum.map(fn {k, _} -> k end)
  end

  @doc """
  Calculate approximate bounds based on center point and zoom level.
  """
  @spec calculate_bounds_from_center_and_zoom(map(), integer()) :: map()
  def calculate_bounds_from_center_and_zoom(center, zoom) do
    # Approximate degrees per pixel at different zoom levels
    degrees_per_pixel = calculate_degrees_per_pixel(zoom)

    # Assume viewport is roughly 800x600 pixels
    # Half of 600px height
    lat_offset = degrees_per_pixel * 300
    # Half of 800px width
    lng_offset = degrees_per_pixel * 400

    # Aprsme.SpatialPubSub rejects non-canonical bounds, and at low zoom the
    # fixed offsets overflow the coordinate range for extreme centers
    # (lat=89&lng=179&z=1 would emit north: 119.0, east: 219.0), which would
    # silently drop the viewport's spatial subscription. Latitude saturates at
    # the poles; longitude wraps across the antimeridian, so an overflowing
    # viewport comes back as a legal wrapping viewport with west > east.
    %{
      north: clamp_latitude(center.lat + lat_offset),
      south: clamp_latitude(center.lat - lat_offset),
      east: Aprsme.Bounds.normalize_longitude(center.lng + lng_offset),
      west: Aprsme.Bounds.normalize_longitude(center.lng - lng_offset)
    }
  end

  # Private helper functions

  defp clamp_latitude(lat) when is_number(lat), do: lat |> max(-90.0) |> min(90.0)

  # Longitude wrapping for generated bounds is delegated to
  # Aprsme.Bounds.normalize_longitude/1 (used in
  # calculate_bounds_from_center_and_zoom/2 above).

  defp compare_bounds_maps(b1, b2) do
    Enum.all?([:north, :south, :east, :west], fn key ->
      round_to_4_places(Map.get(b1, key)) == round_to_4_places(Map.get(b2, key))
    end)
  end

  defp check_coordinate_bounds(lat, lon, bounds) do
    # Latitude and longitude membership — including the antimeridian wrap —
    # live in Aprsme.Bounds so every consumer shares one definition.
    Aprsme.Bounds.point_in_bounds?(lat, lon, bounds)
  end

  defp calculate_degrees_per_pixel(zoom) when zoom >= 15, do: 0.000005
  defp calculate_degrees_per_pixel(zoom) when zoom >= 12, do: 0.00005
  defp calculate_degrees_per_pixel(zoom) when zoom >= 10, do: 0.0002
  defp calculate_degrees_per_pixel(zoom) when zoom >= 8, do: 0.001
  defp calculate_degrees_per_pixel(zoom) when zoom >= 6, do: 0.005
  defp calculate_degrees_per_pixel(zoom) when zoom >= 4, do: 0.02
  defp calculate_degrees_per_pixel(_), do: 0.1

  defp round_to_4_places(n) when is_float(n), do: Float.round(n, 4)
  defp round_to_4_places(n) when is_integer(n), do: n * 1.0
  defp round_to_4_places(x), do: x
end
