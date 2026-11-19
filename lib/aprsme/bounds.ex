defmodule Aprsme.Bounds do
  @moduledoc """
  Canonical viewport-bounds validation, normalization, and point membership.

  One code path serves every consumer of `{north, south, east, west}` bounds:

    * `AprsmeWeb.MapLive.BoundsUpdater` — the map LiveView. Its client sends
      raw Leaflet edges (`worldCopyJump: true`), so longitudes are wrapped into
      `[-180, 180]` rather than rejected, a span of 360° or more collapses to
      the whole world, and the area cap is `BoundsUpdater.max_viewport_area/0`
      (the whole globe at the 1.0° SpatialPubSub grid).
    * `AprsmeWeb.MobileChannel` — the mobile WebSocket API. Longitudes are NOT
      wrapped (a client that sends `east: 190` gets an error, not a silent
      viewport), and the area cap is the stricter 1_000 deg² policy.
    * `Aprsme.SpatialPubSub` — the authoritative registration boundary. It
      accepts only atom-keyed maps with numeric coordinates and enforces its
      grid-cell cap (`@max_grid_cells`), which is a cell-count policy rather
      than an area policy.

  Policies are options, not separate validators: `:web` wraps longitudes and
  allows string/atom keys, `:strict` rejects out-of-range longitudes, and both
  share the same coercion, latitude ordering, and area arithmetic. Mobile's
  distinct error messages are produced by mapping `{:error, reason}` onto
  user-facing strings in the channel.
  """

  # SpatialPubSub indexes clients on a 1.0-degree grid; its cell-count cap is
  # 180 x 360 = 64_800, the whole globe. Kept here so the grid size has one
  # owner alongside the arithmetic that sizes it.
  @grid_size 1.0
  @max_grid_cells 64_800

  @type t :: %{north: float(), south: float(), east: float(), west: float()}
  @type policy :: :web | :strict
  @type error ::
          :invalid_bounds
          | :non_numeric
          | :latitude_out_of_range
          | :longitude_out_of_range
          | :inverted
          | :area_too_large

  @doc """
  Validate and normalize a bounds map.

  Returns `{:ok, %{north: f, south: f, east: f, west: f}}` or
  `{:error, reason}` where `reason` is one of `t:error/0`. With
  `policy: :web` (the default for map clients) longitudes wrap modulo 360 into
  `[-180, 180]` and a span of 360° or more collapses to the whole world; with
  `policy: :strict` out-of-range longitudes are rejected instead. Both
  policies accept string- or atom-keyed maps and fully numeric strings.

  Options:

    * `:policy` — `:web` (wrap longitudes) or `:strict` (reject them).
      Default `:web`.
    * `:max_area` — maximum viewport area in square degrees, or `:any`.
      Default `:any`. The web passes `BoundsUpdater.max_viewport_area/0`,
      mobile passes its 1_000 deg² cap.
    * `:max_grid_cells` — `true` to enforce the SpatialPubSub grid-cell cap
      (`max_grid_cells/0`), an integer for a custom cap, or `:any`.
      Default `:any`.
  """
  @spec validate(map(), keyword()) :: {:ok, t()} | {:error, error()}
  def validate(bounds, opts \\ [])

  def validate(bounds, opts) when is_map(bounds) do
    policy = Keyword.get(opts, :policy, :web)
    max_area = Keyword.get(opts, :max_area, :any)
    max_cells = Keyword.get(opts, :max_grid_cells, :any)

    with {:ok, north} <- coordinate(bounds, :north, "north"),
         {:ok, south} <- coordinate(bounds, :south, "south"),
         {:ok, east} <- coordinate(bounds, :east, "east"),
         {:ok, west} <- coordinate(bounds, :west, "west"),
         :ok <- validate_latitudes(north, south),
         {:ok, east, west} <- validate_longitudes(east, west, policy),
         :ok <- validate_area(%{north: north, south: south, east: east, west: west}, max_area),
         :ok <- validate_cells(%{north: north, south: south, east: east, west: west}, max_cells) do
      {:ok, %{north: north, south: south, east: east, west: west}}
    else
      :error -> {:error, :non_numeric}
      other -> other
    end
  end

  def validate(_bounds, _opts), do: {:error, :invalid_bounds}

  @doc """
  Coerce a single coordinate to a float.

  Integers, floats and fully numeric strings are accepted; everything else —
  `nil`, atoms, partially numeric strings — is rejected. Erlang floats are
  always finite (the VM raises before producing NaN or an infinity, and
  `Float.parse/1` answers `:error` for "nan", "inf" and overflowing literals
  like "1.0e309"), so a successful coercion cannot yield a non-finite value.
  """
  @spec coerce(term()) :: {:ok, float()} | :error
  def coerce(value) when is_integer(value), do: {:ok, value * 1.0}
  def coerce(value) when is_float(value), do: {:ok, value}

  def coerce(value) when is_binary(value) do
    case Float.parse(value) do
      {float, ""} -> {:ok, float}
      _ -> :error
    end
  end

  def coerce(_value), do: :error

  @doc """
  Wrap a longitude into `[-180, 180)`.

  `(:math.fmod/2` keeps the dividend's sign, so the result is folded into
  `[0, 360)` before shifting back. `180.0` maps to `-180.0`, matching the
  canonical whole-world viewport.
  """
  @spec normalize_longitude(number()) :: float()
  def normalize_longitude(value) when is_number(value) do
    wrapped = :math.fmod(value + 180.0, 360.0)
    wrapped = if wrapped < 0.0, do: wrapped + 360.0, else: wrapped
    wrapped - 180.0
  end

  @doc """
  Area of a viewport in square degrees on the 1.0° SpatialPubSub grid,
  honoring antimeridian wrap (`west > east` spans the date line). Returns `0.0`
  for degenerate or non-map input.
  """
  @spec area(map() | term()) :: float()
  def area(%{north: north, south: south, east: east, west: west})
      when is_number(north) and is_number(south) and is_number(east) and is_number(west) do
    lat_span = max(north - south, 0.0)
    lon_span = if west > east, do: east - west + 360.0, else: east - west
    lat_span * max(lon_span, 0.0)
  end

  def area(_), do: 0.0

  @doc """
  Number of SpatialPubSub grid cells a viewport would occupy, computed
  arithmetically without materialising ranges. Both axes are cell spans; the
  inclusive materialised grid is one cell wider per axis, which is why the
  whole globe measures 180 x 360 = #{@max_grid_cells}.
  """
  @spec grid_cells(map()) :: non_neg_integer()
  def grid_cells(%{north: north, south: south, east: east, west: west}) do
    min_lat_cell = floor(south / @grid_size)
    max_lat_cell = floor(north / @grid_size)
    min_lon_cell = floor(west / @grid_size)
    max_lon_cell = floor(east / @grid_size)

    lat_cells = max_lat_cell - min_lat_cell

    # Wrap is decided on the coordinates, the same predicate
    # point_in_bounds?/3 uses. Comparing cell indices instead misses a
    # viewport whose edges share one cell (west -100.2, east -100.3): that is
    # the whole globe minus a 0.1 degree sliver, not a single cell.
    lon_cells =
      if west > east do
        max_positive = floor(180.0 / @grid_size)
        min_negative = floor(-180.0 / @grid_size)
        max_positive - min_lon_cell + (max_lon_cell - min_negative)
      else
        max_lon_cell - min_lon_cell
      end

    lat_cells * lon_cells
  end

  @doc """
  Maximum grid cells one viewport may occupy — SpatialPubSub's registration
  cap (`@max_grid_cells`, the whole globe at the 1.0° grid).
  """
  @spec max_grid_cells() :: 64_800
  def max_grid_cells, do: @max_grid_cells

  @doc """
  Whether a `{lat, lon}` point lies inside `bounds`, honoring antimeridian
  wrap (`west > east` spans the date line). Non-numeric coordinates never
  match.
  """
  @spec point_in_bounds?(number() | term(), number() | term(), map()) :: boolean()
  def point_in_bounds?(lat, lon, %{north: n, south: s, east: e, west: w}) when is_number(lat) and is_number(lon) do
    lat_in_bounds = lat >= s and lat <= n

    lon_in_bounds =
      if w > e do
        # Bounds cross the date line
        lon >= w or lon <= e
      else
        # Normal bounds
        lon >= w and lon <= e
      end

    lat_in_bounds and lon_in_bounds
  end

  def point_in_bounds?(_lat, _lon, _bounds), do: false

  @doc """
  Clamp a single coordinate into `[lower, upper]`, coercing first. Unusable
  input collapses to `0.0` — used only defensively (e.g. the historical
  loader's query bounds), never as admission control.
  """
  @spec clamp_coordinate(term(), number(), number()) :: float()
  def clamp_coordinate(value, lower, upper) do
    case coerce(value) do
      :error -> 0.0
      {:ok, float} -> float |> max(lower) |> min(upper)
    end
  end

  # --- Private ----------------------------------------------------------------

  # Atom key wins over the string key, matching every historical consumer.
  defp coordinate(bounds, atom_key, string_key) do
    case Map.fetch(bounds, atom_key) do
      {:ok, value} ->
        coerce(value)

      :error ->
        case Map.fetch(bounds, string_key) do
          {:ok, value} -> coerce(value)
          :error -> :error
        end
    end
  end

  # `{:error, reason}` propagates through `with`; `:error` from `coerce/1`
  # normalizes to `:non_numeric` so callers can distinguish a bad type from a
  # bad value. Latitude ordering and range share one check: `south <= north`
  # with both inside [-90, 90] is exactly "valid latitudes, not inverted".
  defp validate_latitudes(north, south) do
    cond do
      not latitude?(north) or not latitude?(south) -> {:error, :latitude_out_of_range}
      south > north -> {:error, :inverted}
      true -> :ok
    end
  end

  defp latitude?(value), do: value >= -90.0 and value <= 90.0

  defp validate_longitudes(east, west, :web) do
    if east - west >= 360.0 do
      {:ok, 180.0, -180.0}
    else
      {:ok, normalize_longitude(east), normalize_longitude(west)}
    end
  end

  defp validate_longitudes(east, west, :strict) do
    if longitude?(east) and longitude?(west) do
      {:ok, east, west}
    else
      {:error, :longitude_out_of_range}
    end
  end

  defp longitude?(value), do: value >= -180.0 and value <= 180.0

  defp validate_area(bounds, max_area) when is_number(max_area) do
    if area(bounds) > max_area, do: {:error, :area_too_large}, else: :ok
  end

  defp validate_area(_bounds, _max_area), do: :ok

  defp validate_cells(bounds, true), do: validate_cells(bounds, @max_grid_cells)

  defp validate_cells(bounds, cap) when is_integer(cap) and cap > 0 do
    if grid_cells(bounds) > cap, do: {:error, :area_too_large}, else: :ok
  end

  defp validate_cells(_bounds, _cap), do: :ok
end
