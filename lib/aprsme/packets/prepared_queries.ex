defmodule Aprsme.Packets.PreparedQueries do
  @moduledoc """
  High-performance queries using prepared statements and efficient patterns.
  These queries are designed for frequently executed operations.
  """

  import Ecto.Query

  alias Aprsme.GeoUtils
  alias Aprsme.Packet
  alias Aprsme.Packets.QueryBuilder
  alias Aprsme.Repo

  @doc """
  Get the latest packet for a callsign using a prepared statement.
  This is one of the most frequently called queries.
  Searches by sender, object_name, or item_name.

  Bounded by the configured `:packet_retention_days` so PostgreSQL can prune
  unrelated daily partitions. Data older than retention is already cleaned up
  by `Aprsme.Workers.PacketCleanupWorker`, so this bound does not exclude any
  packets that would otherwise exist.
  """
  @spec get_latest_packet_for_callsign(String.t()) :: Packet.t() | nil
  def get_latest_packet_for_callsign(callsign) when is_binary(callsign) do
    cutoff = retention_cutoff()

    from(p in Packet, where: p.received_at >= ^cutoff)
    |> latest_for_tracked_name(callsign)
    |> Repo.one()
  end

  @doc """
  Get the latest *positioned* packet for a callsign — same query as
  `get_latest_packet_for_callsign/1` restricted to rows with a location.
  Used by map-centering paths, which need coordinates even when the
  station's newest packet is a status/object/item packet.
  """
  @spec get_latest_positioned_packet_for_callsign(String.t()) :: Packet.t() | nil
  def get_latest_positioned_packet_for_callsign(callsign) when is_binary(callsign) do
    cutoff = retention_cutoff()

    from(p in Packet, where: p.received_at >= ^cutoff, where: not is_nil(p.location))
    |> latest_for_tracked_name(callsign)
    |> Repo.one()
  end

  # One ordered index scan per name column, merged: a plain OR across them
  # cannot be read in received_at order and scans every partition instead.
  defp latest_for_tracked_name(query, callsign) do
    from s in QueryBuilder.recent_for_tracked_name(query, callsign, 1),
      select: %{s | lat: fragment("ST_Y(?)", s.location), lon: fragment("ST_X(?)", s.location)}
  end

  @doc """
  Start of the oldest retained UTC day: the oldest `received_at` that can
  still be in `packets` under the configured `:packet_retention_days`.
  """
  @spec retention_cutoff() :: DateTime.t()
  def retention_cutoff do
    # A value below 1 is refused by the cleanup paths ("keep everything"),
    # so reads must not turn it into a cutoff at or after today, which would
    # hide every stored row. Fall back to the same default they use.
    retention_days =
      case Application.get_env(:aprsme, :packet_retention_days, 7) do
        days when is_integer(days) and days >= 1 -> days
        _ -> 7
      end

    # Partitions drop on a UTC day boundary, so the oldest readable row is
    # the start of the oldest retained day, not this instant minus
    # retention. A rolling cutoff hid early-morning packets that still live
    # in the previous day's partition.
    Date.utc_today()
    |> Date.add(-retention_days)
    |> DateTime.new!(~T[00:00:00], "Etc/UTC")
  end

  @doc """
  Get the latest full packet for each callsign in a single query.
  Returns a list of `Packet` structs with lat/lon populated.
  Uses DISTINCT ON to get only the most recent packet per callsign.
  """
  @spec get_latest_packets_for_callsigns(list(String.t())) :: [Packet.t()]
  def get_latest_packets_for_callsigns([]), do: []

  def get_latest_packets_for_callsigns(callsigns) when is_list(callsigns) do
    normalized = Enum.map(callsigns, &String.upcase(String.trim(&1)))
    limit = length(callsigns)

    Repo.all(
      from(p in Packet,
        where: fragment("upper(?)", p.sender) in ^normalized,
        distinct: fragment("upper(?)", p.sender),
        order_by: [asc: fragment("upper(?)", p.sender), desc: p.received_at],
        limit: ^limit,
        select: %{p | lat: fragment("ST_Y(?)", p.location), lon: fragment("ST_X(?)", p.location)}
      )
    )
  end

  @doc """
  Get latest positions for multiple callsigns in a single query.
  Returns a list of `%{callsign: String.t(), lat: float(), lng: float()}` maps.
  Uses DISTINCT ON to get only the most recent packet per callsign.
  """
  @spec get_latest_positions_for_callsigns(list(String.t())) :: [map()]
  def get_latest_positions_for_callsigns([]), do: []

  def get_latest_positions_for_callsigns(callsigns) when is_list(callsigns) do
    normalized = Enum.map(callsigns, &String.upcase(String.trim(&1)))
    limit = length(callsigns)

    cutoff = retention_cutoff()

    Repo.all(
      # One row per station, so no packet scan is needed for per-sender
      # latest positions. `stations.sender` is stored uppercased. The
      # retention bound keeps the answer to positions still in `packets`.
      from(s in "stations",
        where: field(s, :sender) in ^normalized,
        where: not is_nil(field(s, :lat)),
        where: field(s, :position_seen_at) >= ^cutoff,
        limit: ^limit,
        select: %{callsign: field(s, :sender), lat: field(s, :lat), lng: field(s, :lon)}
      )
    )
  end

  @doc """
  Check which callsigns from a list have weather packets.
  Returns a MapSet of callsigns (uppercased) that have weather data.
  A single query covers the whole list.
  """
  @spec weather_callsigns(list(String.t())) :: MapSet.t(String.t())
  def weather_callsigns(callsigns) when is_list(callsigns) do
    if callsigns == [] do
      MapSet.new()
    else
      normalized = Enum.map(callsigns, &String.upcase(String.trim(&1)))

      cutoff = retention_cutoff()

      # A station has weather when a weather packet is still retained, so a
      # sensor that stopped reporting drops the badge once its packets age
      # out. `stations.sender` is stored uppercased.
      from(s in "stations",
        where: field(s, :sender) in ^normalized,
        where: field(s, :weather_seen_at) >= ^cutoff,
        select: field(s, :sender)
      )
      |> Repo.all()
      |> MapSet.new()
    end
  end

  @doc """
  Get nearby stations using spatial index prefiltering.
  Deduplicates to the latest packet per base callsign before distance sorting.

  Options:
    * `:limit` - max number of stations to return (default 10)
    * `:hours_back` - only consider packets received in the last N hours (default 1)
    * `:max_radius_km` - only consider stations within N kilometers of the point
      (default 500 km / ~310 mi). This bound lets PostgreSQL pre-filter via
      the GiST geography index before the DISTINCT ON sort, which is otherwise
      the hot spot in this query.
  """
  @spec get_nearby_stations_knn(float(), float(), String.t() | nil, map()) :: [map()]
  def get_nearby_stations_knn(lat, lon, exclude_callsign \\ nil, opts \\ %{}) do
    limit = Map.get(opts, :limit, 10)
    hours_back = Map.get(opts, :hours_back, 1)
    max_radius_meters = Map.get(opts, :max_radius_km, 500) * 1000
    cutoff_time = DateTime.shift(DateTime.utc_now(), hour: -hours_back)

    # Build point for KNN search
    point = %Geo.Point{coordinates: {lon, lat}, srid: 4326}

    # `&&` against the envelope is a bounding-box test the partial geometry
    # GiST index (`idx_packets_location`) can answer; `ST_DWithin(::geography)`
    # then refines the superset to the exact geodesic circle. Without the
    # prefilter only a geography GiST index could serve this predicate.
    {west, south, east, north} = GeoUtils.radius_envelope(lat, lon, max_radius_meters)

    base_query =
      from(p in Packet,
        where: p.has_position == true,
        # Object and item packets carry the object's position, not the
        # beaconing station's: including them would place the station at
        # wherever it parked an object.
        where: p.is_object == false,
        where: p.is_item == false,
        where: p.is_killed == false,
        where: p.received_at >= ^cutoff_time,
        where: not is_nil(p.location),
        where: fragment("? && ST_MakeEnvelope(?, ?, ?, ?, 4326)", p.location, ^west, ^south, ^east, ^north),
        where: fragment("ST_DWithin(?::geography, ?::geography, ?)", p.location, ^point, ^max_radius_meters),
        distinct: p.base_callsign,
        order_by: [
          asc: p.base_callsign,
          desc: p.received_at
        ]
      )

    query =
      if exclude_callsign do
        from(p in base_query,
          where: p.sender != ^exclude_callsign
        )
      else
        base_query
      end

    # First get the most recent packet per base callsign, then compute the
    # expensive geography distance once per deduplicated station. The final
    # query orders by that computed value instead of calculating one expression
    # for sorting and another for the returned distance.
    with_distance =
      from(p in subquery(query),
        select: %{
          callsign: p.sender,
          base_callsign: p.base_callsign,
          lat: fragment("ST_Y(?)", p.location),
          lon: fragment("ST_X(?)", p.location),
          distance: fragment("ST_Distance(?::geography, ?::geography)", p.location, ^point),
          received_at: p.received_at,
          symbol_table_id: p.symbol_table_id,
          symbol_code: p.symbol_code,
          comment: p.comment
        }
      )

    final_query =
      from(station in subquery(with_distance),
        order_by: [asc: station.distance],
        limit: ^limit,
        select: %{
          callsign: station.callsign,
          base_callsign: station.base_callsign,
          lat: station.lat,
          lon: station.lon,
          distance: station.distance,
          received_at: station.received_at,
          symbol_table_id: station.symbol_table_id,
          symbol_code: station.symbol_code,
          comment: station.comment
        }
      )

    Repo.all(final_query)
  end

  @doc """
  Get nearby weather stations within a radius.

  Returns weather stations within the specified radius (in miles) that have reported
  weather data within the time window. Results are ordered by distance (closest first)
  and deduplicated by base_callsign to avoid duplicate SSIDs.

  ## Parameters

    * `lat` - Latitude of center point
    * `lon` - Longitude of center point
    * `radius_miles` - Search radius in miles
    * `opts` - Options keyword list
      * `:hours` - Time window in hours (default: 6)
      * `:limit` - Maximum number of results (default: 50)

  ## Returns

  List of maps with fields:
    * `callsign` - Station callsign with SSID
    * `base_callsign` - Base callsign without SSID
    * `lat` - Latitude
    * `lon` - Longitude
    * `distance_miles` - Distance from center point in miles
    * `temperature` - Temperature in Fahrenheit (may be nil)
    * `humidity` - Humidity percentage (may be nil)
    * `pressure` - Atmospheric pressure in hPa (may be nil)
    * `wind_speed` - Wind speed in MPH (may be nil)
    * `wind_direction` - Wind direction in degrees (may be nil)
    * `wind_gust` - Wind gust in MPH (may be nil)
    * `rain_1h` - Rain in last hour in inches (may be nil)
    * `rain_24h` - Rain in last 24 hours in inches (may be nil)
    * `rain_since_midnight` - Rain since midnight in inches (may be nil)
    * `symbol_table_id` - APRS symbol table ID
    * `symbol_code` - APRS symbol code
    * `comment` - Station comment
    * `received_at` - Time packet was received
  """
  @spec get_nearby_weather_stations(float(), float(), float(), keyword()) :: [map()]
  def get_nearby_weather_stations(lat, lon, radius_miles, opts \\ []) do
    hours = Keyword.get(opts, :hours, 6)
    limit = Keyword.get(opts, :limit, 50)

    # Convert miles to meters for PostGIS (1 mile = 1609.34 meters)
    radius_meters = radius_miles * 1609.34

    cutoff_time =
      DateTime.utc_now()
      |> DateTime.truncate(:second)
      |> DateTime.shift(hour: -hours)

    # Build point for spatial query
    point = %Geo.Point{coordinates: {lon, lat}, srid: 4326}

    # Bounding-box prefilter served by `weather_stations_location_idx`; the
    # geodesic `ST_DWithin(::geography)` below refines the superset.
    {west, south, east, north} = GeoUtils.radius_envelope(lat, lon, radius_meters)

    # `weather_stations` already carries the newest positioned weather packet
    # for each base callsign, maintained at ingest. Reading it avoids the old
    # scan of every weather packet in the radius followed by a wide DISTINCT ON
    # sort. The retention bound mirrors the packets that partitioning makes
    # visible; `hours` may be longer than the configured packet retention.
    retention_cutoff = retention_cutoff()

    cutoff_time =
      if DateTime.before?(cutoff_time, retention_cutoff) do
        retention_cutoff
      else
        cutoff_time
      end

    query =
      from(ws in "weather_stations",
        where: field(ws, :received_at) >= ^cutoff_time,
        where: fragment("? && ST_MakeEnvelope(?, ?, ?, ?, 4326)", field(ws, :location), ^west, ^south, ^east, ^north),
        where:
          fragment(
            "ST_DWithin(?::geography, ?::geography, ?)",
            field(ws, :location),
            ^point,
            ^radius_meters
          ),
        select: %{
          callsign: field(ws, :sender),
          base_callsign: field(ws, :base_callsign),
          lat: fragment("ST_Y(?)", field(ws, :location)),
          lon: fragment("ST_X(?)", field(ws, :location)),
          distance_miles:
            fragment(
              "ST_Distance(?::geography, ?::geography) / 1609.34",
              field(ws, :location),
              ^point
            ),
          temperature: field(ws, :temperature),
          humidity: field(ws, :humidity),
          pressure: field(ws, :pressure),
          wind_speed: field(ws, :wind_speed),
          wind_direction: field(ws, :wind_direction),
          wind_gust: field(ws, :wind_gust),
          rain_1h: field(ws, :rain_1h),
          rain_24h: field(ws, :rain_24h),
          rain_since_midnight: field(ws, :rain_since_midnight),
          symbol_table_id: field(ws, :symbol_table_id),
          symbol_code: field(ws, :symbol_code),
          comment: field(ws, :comment),
          received_at: type(field(ws, :received_at), :utc_datetime)
        }
      )

    final_query =
      from(station in subquery(query),
        order_by: [asc: station.distance_miles],
        limit: ^limit,
        select: %{
          callsign: station.callsign,
          base_callsign: station.base_callsign,
          lat: station.lat,
          lon: station.lon,
          distance_miles: station.distance_miles,
          temperature: station.temperature,
          humidity: station.humidity,
          pressure: station.pressure,
          wind_speed: station.wind_speed,
          wind_direction: station.wind_direction,
          wind_gust: station.wind_gust,
          rain_1h: station.rain_1h,
          rain_24h: station.rain_24h,
          rain_since_midnight: station.rain_since_midnight,
          symbol_table_id: station.symbol_table_id,
          symbol_code: station.symbol_code,
          comment: station.comment,
          received_at: station.received_at
        }
      )

    Repo.all(final_query)
  end
end
