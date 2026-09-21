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

    # Near-antipodal points can round `a` slightly above 1, which would make
    # sqrt(1 - a) raise ArithmeticError; clamp to the valid domain.
    a = min(1.0, max(0.0, a))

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

  # Conservative metres per degree of latitude. WGS84 ranges from 110 574 m at
  # the equator to 111 694 m at the poles; using a value below the minimum makes
  # `radius_envelope/3` a strict superset of the geodesic circle, so the
  # bounding-box prefilter can never drop a row the exact `ST_DWithin`
  # refinement would have kept.
  @meters_per_degree 110_000

  @doc """
  Bounding box `{west, south, east, north}` in degrees that contains every point
  within `radius_meters` of `{lat, lon}`.

  Intended as a cheap geometry prefilter (`location && ST_MakeEnvelope(...)`)
  ahead of an exact `ST_DWithin(...::geography, ...)` refinement, so it is
  deliberately generous: latitude is clamped to the poles and the full
  longitude range is returned whenever the box would cross the antimeridian or
  the longitude span exceeds a hemisphere.

  ## Examples

      iex> Aprsme.GeoUtils.radius_envelope(0.0, 179.99, 10_000)
      {-180.0, -0.09090909090909091, 180.0, 0.09090909090909091}
  """
  @spec radius_envelope(number(), number(), number()) :: {float(), float(), float(), float()}
  def radius_envelope(lat, lon, radius_meters) when is_number(lat) and is_number(lon) and is_number(radius_meters) do
    lat_delta = radius_meters / @meters_per_degree
    south = max(lat - lat_delta, -90.0) * 1.0
    north = min(lat + lat_delta, 90.0) * 1.0

    # A degree of longitude shrinks towards the poles, so scale by the widest
    # parallel the box touches rather than by the centre latitude.
    lon_delta = lon_delta(lat_delta, max(abs(south), abs(north)))

    if lon_delta >= 180.0 or lon - lon_delta < -180.0 or lon + lon_delta > 180.0 do
      {-180.0, south, 180.0, north}
    else
      {lon - lon_delta, south, lon + lon_delta, north}
    end
  end

  defp lon_delta(_lat_delta, max_abs_lat) when max_abs_lat >= 90.0, do: 180.0

  defp lon_delta(lat_delta, max_abs_lat) do
    lat_delta / :math.cos(max_abs_lat * :math.pi() / 180)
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
