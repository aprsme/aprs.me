defmodule Aprsme.GeoUtils do
  @moduledoc """
  Geographic utility functions for calculating distances and related operations.
  """

  @earth_radius_meters 6_371_000

  @doc """
  Calculate the Haversine distance between two points in meters.

  Returns `nil` when any coordinate is not a number.

  ## Examples

      iex> Aprsme.GeoUtils.haversine_distance(33.16961, -96.4921, 33.16962, -96.4921) |> Float.round(2)
      1.11
  """
  @spec haversine_distance(number(), number(), number(), number()) :: float()
  @spec haversine_distance(any(), any(), any(), any()) :: nil
  def haversine_distance(lat1, lon1, lat2, lon2)
      when is_number(lat1) and is_number(lon1) and is_number(lat2) and is_number(lon2) do
    # Convert to radians
    lat1_rad = lat1 * :math.pi() / 180
    lat2_rad = lat2 * :math.pi() / 180
    dlat_rad = (lat2 - lat1) * :math.pi() / 180
    dlon_rad = (lon2 - lon1) * :math.pi() / 180

    # Haversine formula
    a =
      :math.sin(dlat_rad / 2) * :math.sin(dlat_rad / 2) +
        :math.cos(lat1_rad) * :math.cos(lat2_rad) *
          :math.sin(dlon_rad / 2) * :math.sin(dlon_rad / 2)

    c = 2 * :math.atan2(:math.sqrt(a), :math.sqrt(1 - a))

    # Distance in meters
    @earth_radius_meters * c
  end

  def haversine_distance(_, _, _, _), do: nil

  @doc """
  Check if the distance between two points exceeds a minimum threshold.
  This helps filter out GPS drift and insignificant movements.

  Default threshold is 50 meters to account for typical GPS accuracy variations.
  """
  @spec significant_movement?(any(), any(), any(), any(), number()) :: boolean()
  def significant_movement?(lat1, lon1, lat2, lon2, threshold_meters \\ 50) do
    case haversine_distance(lat1, lon1, lat2, lon2) do
      nil -> false
      distance -> distance > threshold_meters
    end
  end

  # Known no-GPS-fix default positions: D-STAR/Fusion radios beacon exactly
  # 50.000, -3.000; some trackers emit 0, 0. Hundreds of stations stack on
  # these points, so map display paths skip them (the DB map query filters
  # the same list via bogus_positions/0).
  @default_bogus_positions [{50.0, -3.0}, {0.0, 0.0}]

  @doc """
  The list of `{lat, lon}` no-GPS-fix default positions excluded from map
  display. Extend it via `config :aprsme, :bogus_positions, [...]`.
  """
  @spec bogus_positions() :: [{float(), float()}]
  def bogus_positions do
    Application.get_env(:aprsme, :bogus_positions) || @default_bogus_positions
  end

  @doc """
  True when the coordinates are a known no-GPS-fix default position that
  should not be displayed on the map. Accepts numbers or Decimals.
  """
  @spec bogus_position?(any(), any()) :: boolean()
  def bogus_position?(lat, lon) do
    case {to_number(lat), to_number(lon)} do
      {nil, _} -> false
      {_, nil} -> false
      {lat_f, lon_f} -> {lat_f, lon_f} in bogus_positions()
    end
  end

  defp to_number(%Decimal{} = value), do: Decimal.to_float(value)
  defp to_number(value) when is_integer(value), do: value / 1
  defp to_number(value) when is_float(value), do: value
  defp to_number(_), do: nil
end
