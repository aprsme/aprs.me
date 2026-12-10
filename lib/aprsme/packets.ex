defmodule Aprsme.Packets do
  @moduledoc """
  The Packets context.
  """

  import Ecto.Query, warn: false

  alias Aprsme.BadPacket
  alias Aprsme.Callsign
  alias Aprsme.EncodingUtils
  alias Aprsme.GeoUtils
  alias Aprsme.Packet
  alias Aprsme.Packets.PreparedQueries
  alias Aprsme.Packets.QueryBuilder
  alias Aprsme.RateLimiter
  alias Aprsme.Repo

  require Logger

  @doc """
  Stores a bad packet in the database.

  ## Parameters
    * `packet_data` - The original packet data that failed to parse
    * `error` - The error that occurred during parsing
  """
  @spec store_bad_packet(map() | String.t(), any()) ::
          {:ok, struct()} | {:error, Ecto.Changeset.t()}
  def store_bad_packet(packet_data, error) do
    result =
      %BadPacket{}
      |> BadPacket.changeset(%{
        raw_packet: raw_packet_string(packet_data),
        error_message: extract_error_message(error),
        error_type: extract_error_type(error),
        attempted_at: DateTime.utc_now()
      })
      |> Repo.insert()

    # The Bad Packets page refreshes off this broadcast. It used to arrive via
    # a LISTEN/NOTIFY trigger, but the app connects through PgBouncer in
    # transaction pooling mode, where the LISTEN dies with the transaction.
    with {:ok, _bad_packet} <- result do
      _ =
        Phoenix.PubSub.broadcast(
          Aprsme.PubSub,
          "postgres:aprsme_events",
          {:postgres_notify, "bad_packet"}
        )
    end

    result
  end

  # Parse failures from the APRS-IS feed would otherwise start one unbounded
  # task plus one BadPacket insert per malformed line, letting a hostile feed
  # exhaust BEAM processes, the database pool, and storage. `admit_bad_packet/1`
  # gates persistence behind a fixed-window budget in the ETS-backed
  # Aprsme.RateLimiter: identical evidence is deduplicated and a global budget
  # bounds the insert rate. Exhausted budgets shed the evidence (dropped and
  # counted via telemetry) instead of storing it.
  @bad_packet_window to_timeout(minute: 1)

  # Distinct malformed lines stored globally per window.
  @default_bad_packet_global_limit 60

  # Identical evidence stored per window; 1 records a given line only once.
  @bad_packet_dedup_limit 1

  @doc """
  Admission control for malformed-packet evidence.

  Returns `:ok` when the evidence may be persisted, or `:shed` when it must be
  dropped. A shed result has already been counted via the
  `[:aprsme, :bad_packet, :shed]` telemetry event.
  """
  @spec admit_bad_packet(map() | String.t()) :: :ok | :shed
  def admit_bad_packet(packet_data) do
    raw = raw_packet_string(packet_data)

    case RateLimiter.hit(line_key(raw), @bad_packet_window, @bad_packet_dedup_limit) do
      {:allow, _} ->
        case RateLimiter.hit(global_key(), @bad_packet_window, global_limit()) do
          {:allow, _} ->
            :ok

          {:deny, _} ->
            shed_bad_packet(:global_budget)
            :shed
        end

      {:deny, _} ->
        shed_bad_packet(:duplicate)
        :shed
    end
  end

  defp line_key(raw), do: "badpacket:line:" <> evidence_hash(raw)

  defp global_key, do: Application.get_env(:aprsme, :bad_packet_global_key, "badpacket:global")

  defp global_limit do
    Application.get_env(:aprsme, :bad_packet_global_limit, @default_bad_packet_global_limit)
  end

  defp evidence_hash(raw) do
    :sha256
    |> :crypto.hash(raw)
    |> Base.url_encode64(padding: false)
    |> binary_part(0, 16)
  end

  defp shed_bad_packet(reason) do
    :telemetry.execute([:aprsme, :bad_packet, :shed], %{count: 1}, %{reason: reason})
  end

  defp raw_packet_string(data) when is_binary(data), do: EncodingUtils.sanitize_string(data)
  defp raw_packet_string(%{raw_packet: rp}), do: rp
  defp raw_packet_string(%{"raw_packet" => rp}), do: rp
  defp raw_packet_string(data), do: inspect(data)

  defp extract_error_type(%{type: type}), do: type
  defp extract_error_type(%{__struct__: struct}), do: struct |> to_string() |> String.replace("Elixir.", "")
  defp extract_error_type(_), do: "UnknownError"

  defp extract_error_message(%{message: message}), do: message
  defp extract_error_message(%{__struct__: _} = error), do: Exception.message(error)
  defp extract_error_message(error), do: inspect(error)

  # Map queries follow the tracked name, so objects and items match by name
  # as well as by sender. Only for the unordered count: ordered, limited
  # queries go through QueryBuilder.recent_for_tracked_name/3.
  defp maybe_filter_by_callsign(query, %{callsign: callsign}) when not is_nil(callsign) do
    QueryBuilder.for_tracked_name(query, callsign)
  end

  defp maybe_filter_by_callsign(query, _), do: query

  defp maybe_filter_by_bounds(query, [_, _, _, _] = bounds) do
    QueryBuilder.within_bounds(query, bounds)
  end

  defp maybe_filter_by_bounds(query, _), do: query

  @doc """
  Gets historical packet count for a map area.
  """
  @spec get_historical_packet_count(map()) :: non_neg_integer()
  def get_historical_packet_count(opts \\ %{}) do
    bounds = Map.get(opts, :bounds)

    query =
      from(p in Packet)
      |> QueryBuilder.with_position()
      |> QueryBuilder.with_time_range(opts)
      |> maybe_filter_by_callsign(opts)
      |> maybe_filter_by_bounds(bounds)
      |> select(count())

    case Repo.one(query) do
      nil -> 0
      count -> count
    end
  rescue
    _ -> 0
  end

  @doc """
  Gets recent packets for initial map load.
  This uses an efficient query pattern for the most common use case.

  Ordering is `received_at DESC, id DESC`. Pagination is keyset/cursor-based:

    * `:cursor` - Optional `%{received_at: DateTime.t(), id: Ecto.UUID.t()}` marking
      the last row from the previous page. When present, only rows strictly older
      than the cursor are returned. When absent, the first page is returned.
    * `:limit` - Maximum number of packets to return (default 200, clamped to 1..5000).
    * `:start_time` - Optional `DateTime` lower bound on `received_at`. Takes
      precedence over `:hours_back` when present.
    * `:end_time` - Optional `DateTime` upper bound on `received_at`.
    * `:hours_back` - Alternative to `:start_time`; packets from this many hours
      ago onward (default 24).

  Offset-based pagination is no longer supported; callers doing deep paging must
  thread `{received_at, id}` from the last returned packet back in as `:cursor`.
  Passing `offset: 0` (or omitting it) is still accepted and behaves as "first page".
  """
  @spec get_recent_packets(map()) :: [struct()]
  def get_recent_packets(opts \\ %{}) do
    opts
    |> build_recent_packets_query()
    |> QueryBuilder.with_coordinates()
    |> Repo.all()
  end

  @doc """
  Gets recent packets for map display with only the columns needed for rendering.
  Returns maps (not full Packet structs) to avoid loading all 73 columns.

  Pagination is cursor/keyset-based — see `get_recent_packets/1`.
  """
  @spec get_recent_packets_for_map(map()) :: [map()]
  def get_recent_packets_for_map(opts \\ %{}) do
    opts
    |> build_recent_packets_query()
    |> QueryBuilder.select_map_fields()
    |> Repo.all()
  end

  # Shared query construction for get_recent_packets/1 and get_recent_packets_for_map/1.
  # Applies time filter, position/callsign/bounds/region filters, cursor keyset,
  # and ordering/limit. The two public functions differ only in their select shape.
  #
  # Time window: an explicit `:start_time`/`%DateTime{}` takes precedence over
  # `:hours_back` (which defaults to 24); `:end_time` bounds the window on top.
  defp build_recent_packets_query(opts) do
    start_time =
      case Map.get(opts, :start_time) do
        %DateTime{} = start_time -> start_time
        _ -> DateTime.shift(DateTime.utc_now(), hour: -clamp_hours_back(Map.get(opts, :hours_back, 24)))
      end

    limit = clamp_limit(Map.get(opts, :limit, 200))

    callsign = opts[:callsign]
    normalized_callsign = if is_binary(callsign), do: String.trim(callsign), else: ""

    base_query =
      if normalized_callsign == "" do
        # For general map view, only show packets with positions.
        # Exclude known no-GPS-fix default positions (see
        # GeoUtils.bogus_positions/0) — hundreds of stations stack on them
        # and overwhelm marker spiderfying.
        exclude_bogus_positions(from(p in Packet, where: p.has_position == true, where: p.received_at >= ^start_time))
      else
        # When tracking a callsign, show all their packets regardless of position
        from(p in Packet,
          where: p.received_at >= ^start_time
        )
      end

    bounds = Map.get(opts, :bounds)

    filtered =
      base_query
      |> where([p], p.is_killed == false)
      |> maybe_filter_end_time(Map.get(opts, :end_time))
      |> maybe_filter_by_bounds(bounds)
      |> maybe_apply_cursor(Map.get(opts, :cursor))

    if normalized_callsign == "" do
      filtered
      |> order_by([p], desc: p.received_at, desc: p.id)
      |> limit(^limit)
    else
      # A plain OR across the name columns would force a scan of every
      # partition under ORDER BY ... LIMIT; see QueryBuilder.for_tracked_name/2.
      QueryBuilder.recent_for_tracked_name(filtered, normalized_callsign, limit)
    end
  end

  defp maybe_filter_end_time(query, %DateTime{} = end_time) do
    from p in query, where: p.received_at <= ^end_time
  end

  defp maybe_filter_end_time(query, _), do: query

  # Client-supplied row limits are clamped to a sane positive range at the
  # context boundary: a non-positive or non-integer limit would otherwise reach
  # Ecto as `LIMIT -1`/`LIMIT 0` and either crash the query or silently return
  # nothing.
  @max_query_limit 5000

  defp clamp_limit(limit) when is_integer(limit), do: limit |> max(1) |> min(@max_query_limit)
  defp clamp_limit(_limit), do: 200

  # Negative hours_back would shift the window start into the future; clamp to
  # 0 (empty result) rather than letting a nonsensical window through.
  defp clamp_hours_back(hours_back) when is_integer(hours_back), do: max(hours_back, 0)
  defp clamp_hours_back(_hours_back), do: 24

  # Exclude every configured no-GPS-fix default position from map queries.
  defp exclude_bogus_positions(query) do
    Enum.reduce(GeoUtils.bogus_positions(), query, fn {lat, lon}, q ->
      from p in q, where: not (p.lat == ^lat and p.lon == ^lon)
    end)
  end

  # Keyset pagination: only rows strictly older than the cursor in the
  # (received_at DESC, id DESC) ordering.
  defp maybe_apply_cursor(query, %{received_at: %DateTime{} = cursor_received_at, id: cursor_id})
       when is_binary(cursor_id) do
    from p in query,
      where:
        p.received_at < ^cursor_received_at or
          (p.received_at == ^cursor_received_at and p.id < ^cursor_id)
  end

  defp maybe_apply_cursor(query, _), do: query

  @doc """
  Gets the closest stations to a given point.
  Uses PostGIS spatial indexes for efficient querying.
  Returns only the most recent packet per callsign, ordered by distance.
  """
  @spec get_nearby_stations(float(), float(), String.t() | nil, map()) :: [struct()]
  def get_nearby_stations(lat, lon, exclude_callsign \\ nil, opts \\ %{}) do
    # PreparedQueries returns plain maps from a select clause; wrap each in a
    # minimal Packet struct so callers get the shape they expect.
    lat
    |> PreparedQueries.get_nearby_stations_knn(lon, exclude_callsign, opts)
    |> Enum.map(fn result ->
      %Packet{
        sender: result.callsign,
        base_callsign: result.base_callsign,
        lat: result.lat,
        lon: result.lon,
        received_at: result.received_at,
        symbol_table_id: result.symbol_table_id,
        symbol_code: result.symbol_code,
        comment: result.comment
      }
    end)
  end

  @doc """
  Gets weather packets for a specific callsign within a time range.
  This is optimized for weather queries by filtering at the database level.
  """
  @spec get_weather_packets(String.t(), DateTime.t(), DateTime.t(), map()) :: [struct()]
  def get_weather_packets(callsign, start_time, end_time, opts \\ %{}) do
    opts =
      Map.merge(opts, %{
        callsign: callsign,
        start_time: start_time,
        end_time: end_time,
        limit: Map.get(opts, :limit, 500)
      })

    opts
    |> QueryBuilder.weather_packets()
    |> QueryBuilder.with_coordinates()
    |> Repo.all()
  end

  @doc """
  Gets the total count of stored packets in the database.
  Uses the exact retained packet counter maintained by packet DML and partition cleanup.
  """
  @spec get_total_packet_count() :: non_neg_integer()
  def get_total_packet_count do
    # Use the PostgreSQL function for instant count retrieval
    case Repo.query("SELECT get_packet_count()", []) do
      {:ok, %{rows: [[count]]}} when is_integer(count) ->
        count

      {:ok, %{rows: [[nil]]}} ->
        0

      {:error, reason} ->
        Logger.warning("Unable to read packet count: #{inspect(reason)}")
        0
    end
  rescue
    DBConnection.ConnectionError ->
      Logger.warning("Database connection error in get_total_packet_count, returning 0")
      0

    error ->
      Logger.error("Error getting total packet count: #{inspect(error)}")
      0
  end

  @doc """
  Gets the timestamp of the oldest stored packet in the database.
  Returns nil if no packets exist.
  """
  @spec get_oldest_packet_timestamp() :: DateTime.t() | nil
  def get_oldest_packet_timestamp do
    Repo.one(
      from p in Packet,
        select: min(p.received_at)
    )
  rescue
    _ -> nil
  end

  # Minimum literal prefix required for a callsign search. Anything shorter —
  # including an empty query or a bare wildcard — matches most of the retained
  # history, turning an anonymous search into a full-partition scan.
  @min_search_prefix 2
  @max_search_prefix 20
  # `packets_preserved` mirrors the `packets` column layout (kept in lockstep
  # by migration), so the {source, schema} tuple loads Packet structs straight
  # from the archive of protected-callsign packets copied out of expired
  # partitions.
  @preserved_source {"packets_preserved", Packet}

  # Callsign searches only consider recently heard stations. This predicate is
  # what lets Postgres prune the daily `packets` partitions rather than scanning
  # the whole retained history.
  @search_window_hours 24

  @doc """
  Searches recently heard callsigns by sender.

  Without a wildcard the query matches the exact station plus its SSIDs:
  `W5ISP` finds W5ISP and W5ISP-9, and `W5ISP-1` finds only W5ISP-1 (not
  W5ISP-10 through W5ISP-15). A trailing hyphen is ignored, so `W5ISP-`
  behaves like `W5ISP`. A query ending in `*` is a plain prefix match:
  `W5ISP*` also finds W5ISPX.

  The query must be a callsign prefix of at least #{@min_search_prefix}
  characters, optionally followed by a single trailing `*`. Empty, bare-wildcard
  and leading-wildcard queries are rejected — they would match every retained
  packet. Only stations heard within the last #{@search_window_hours} hours are
  considered.

  Returns `{:ok, results}` where each result is shaped
  `%{callsign, base_callsign, last_seen, lat, lon}`, or `{:error, reason}`.
  `last_seen` is the station's newest packet of any type. `lat`/`lon` come
  from its newest positioned packet in the window, excluding known no-GPS-fix
  defaults, and are `nil` when it reported no usable position.
  """
  @spec search_callsigns(String.t(), pos_integer()) ::
          {:ok, [map()]}
          | {:error, :prefix_too_short | :prefix_too_long | :invalid_prefix | :invalid_wildcard}
  def search_callsigns(query, limit) when is_binary(query) and is_integer(limit) do
    with {:ok, prefix, wildcard?} <- validate_search_prefix(query) do
      {:ok, run_callsign_search(prefix, wildcard?, clamp_limit(limit))}
    end
  end

  defp validate_search_prefix(query) do
    normalized = Callsign.normalize(query)
    wildcard? = String.ends_with?(normalized, "*")

    # A trailing hyphen without a wildcard is a station query mid-type
    # (`W5ISP-`): no real sender ends in one, so treat it as the bare station
    # rather than building an exact match that can never succeed.
    prefix = String.trim_trailing(normalized, "*")
    prefix = if wildcard?, do: prefix, else: String.trim_trailing(prefix, "-")

    cond do
      String.contains?(prefix, "*") -> {:error, :invalid_wildcard}
      byte_size(prefix) < @min_search_prefix -> {:error, :prefix_too_short}
      byte_size(prefix) > @max_search_prefix -> {:error, :prefix_too_long}
      not Callsign.valid_prefix?(prefix) -> {:error, :invalid_prefix}
      true -> {:ok, prefix, wildcard?}
    end
  end

  # Gate for replacing the stored position: the incoming one exists and is at
  # least as new as what is stored.
  @newer_position "EXCLUDED.position_seen_at IS NOT NULL AND " <>
                    "(stations.position_seen_at IS NULL OR EXCLUDED.position_seen_at >= stations.position_seen_at)"

  @doc """
  Upserts one row per station into `stations` from packet insert attrs.

  Each field is picked from the packets that carry it, so a chunk ending on a
  status packet does not erase the position or weather it also held:

    * `last_seen` and `base_callsign` come from the newest packet;
    * `lat`, `lon` and `position_seen_at` come from the newest positioned
      packet, and only replace the stored position when they are newer than
      it, so chunks committed out of order cannot move a position backwards;
    * `weather_seen_at` is the newest weather packet's time.

  Reads bound `position_seen_at` and `weather_seen_at` by the packet
  retention window, and `Aprsme.PartitionManager` prunes rows whose
  `last_seen` has aged out, so `stations` answers what `packets` would.

  Upserting a row that hit a packet-insert conflict (a replay) is still
  correct since every field only moves forward. A failure is logged and
  skipped: a stale station row is cheap, a crashed writer is not.
  """
  @spec upsert_stations([map()]) :: :ok
  def upsert_stations(attrs_list) when is_list(attrs_list) do
    stations =
      attrs_list
      |> Enum.filter(&(is_binary(&1[:sender]) and match?(%DateTime{}, &1[:received_at])))
      |> Enum.group_by(fn attrs -> String.upcase(attrs[:sender]) end)
      |> Enum.map(fn {sender, list} -> station_row(sender, list) end)

    if stations != [] do
      run_station_upsert(stations)
    end

    :ok
  rescue
    error ->
      Logger.warning("Station upsert failed: #{inspect(error)}")
      :ok
  end

  @doc """
  Upserts the newest positioned weather packet for each base callsign.

  `weather_stations` is the read model for nearby-weather lookups: one narrow
  row per base callsign instead of a `DISTINCT ON` scan over every weather
  packet in the radius. Updates only move `received_at` forward, so replayed
  or out-of-order batches cannot replace a newer observation with an older
  one. Rows without usable coordinates never qualify for the packet query this
  table serves and are skipped.
  """
  @spec upsert_weather_stations([map()]) :: :ok
  def upsert_weather_stations(attrs_list) when is_list(attrs_list) do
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
      run_weather_station_upsert(weather_stations)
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
          temperature: to_float(attrs[:temperature]),
          humidity: to_float(attrs[:humidity]),
          pressure: to_float(attrs[:pressure]),
          wind_speed: to_float(attrs[:wind_speed]),
          wind_direction: to_integer(attrs[:wind_direction]),
          wind_gust: to_float(attrs[:wind_gust]),
          rain_1h: to_float(attrs[:rain_1h]),
          rain_24h: to_float(attrs[:rain_24h]),
          rain_since_midnight: to_float(attrs[:rain_since_midnight]),
          symbol_table_id: attrs[:symbol_table_id],
          symbol_code: attrs[:symbol_code],
          comment: attrs[:comment]
        }

      nil ->
        nil
    end
  end

  defp position_coordinates(attrs) do
    lat = to_float(attrs[:lat])
    lon = to_float(attrs[:lon])

    if is_number(lat) and is_number(lon) do
      {lat, lon}
    else
      geometry_coordinates(attrs[:location])
    end
  end

  defp geometry_coordinates(%Geo.Point{coordinates: {point_lon, point_lat}, srid: 4326}) do
    lat = to_float(point_lat)
    lon = to_float(point_lon)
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
  defp run_weather_station_upsert(rows) do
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

  defp station_row(sender, list) do
    newest = Enum.max_by(list, & &1[:received_at], DateTime)

    positioned = list |> Enum.filter(&station_position?/1) |> max_by_received_at()

    weather = list |> Enum.filter(&(&1[:has_weather] == true)) |> max_by_received_at()

    %{
      sender: sender,
      base_callsign: newest[:base_callsign],
      last_seen: newest[:received_at],
      lat: positioned && to_float(positioned[:lat]),
      lon: positioned && to_float(positioned[:lon]),
      position_seen_at: positioned && positioned[:received_at],
      weather_seen_at: weather && weather[:received_at]
    }
  end

  # Only the station's own fix counts as its position: object and item
  # packets carry the object's coordinates, and no-GPS-fix defaults are never
  # plotted, so neither may move the station.
  defp station_position?(attrs) do
    lat = to_float(attrs[:lat])
    lon = to_float(attrs[:lon])

    is_number(lat) and is_number(lon) and attrs[:is_object] != true and attrs[:is_item] != true and
      not GeoUtils.bogus_position?(lat, lon)
  end

  defp max_by_received_at([]), do: nil
  defp max_by_received_at(list), do: Enum.max_by(list, & &1[:received_at], DateTime)

  # Repo.query/2 answers {:error, _} for SQL failures rather than raising, so
  # match on the result; the rescue above only covers raised exceptions.
  #
  # ORDER BY 1 writes the batch in sender order. Two pods upsert overlapping
  # batches, and without one shared order each takes the same row locks in a
  # different sequence: Postgres then breaks the cycle with a deadlock after
  # a 1 second deadlock_timeout.
  defp run_station_upsert(stations) do
    sql = """
    INSERT INTO stations (sender, base_callsign, last_seen, lat, lon, position_seen_at, weather_seen_at)
    SELECT * FROM unnest($1::text[], $2::text[], $3::timestamptz[], $4::float8[], $5::float8[],
                         $6::timestamptz[], $7::timestamptz[])
    ORDER BY 1
    ON CONFLICT (sender) DO UPDATE SET
      last_seen = GREATEST(stations.last_seen, EXCLUDED.last_seen),
      base_callsign = CASE WHEN EXCLUDED.last_seen >= stations.last_seen
                           THEN EXCLUDED.base_callsign ELSE stations.base_callsign END,
      lat = CASE WHEN #{@newer_position} THEN EXCLUDED.lat ELSE stations.lat END,
      lon = CASE WHEN #{@newer_position} THEN EXCLUDED.lon ELSE stations.lon END,
      position_seen_at = CASE WHEN #{@newer_position}
                              THEN EXCLUDED.position_seen_at ELSE stations.position_seen_at END,
      weather_seen_at = GREATEST(stations.weather_seen_at, EXCLUDED.weather_seen_at)
    """

    params = [
      Enum.map(stations, & &1.sender),
      Enum.map(stations, & &1.base_callsign),
      Enum.map(stations, & &1.last_seen),
      Enum.map(stations, & &1.lat),
      Enum.map(stations, & &1.lon),
      Enum.map(stations, & &1.position_seen_at),
      Enum.map(stations, & &1.weather_seen_at)
    ]

    case Repo.query(sql, params) do
      {:ok, _} -> :ok
      {:error, error} -> Logger.warning("Station upsert failed: #{inspect(error)}")
    end
  end

  defp to_float(nil), do: nil
  defp to_float(%Decimal{} = value), do: Decimal.to_float(value)
  defp to_float(value) when is_number(value), do: value * 1.0
  defp to_float(_value), do: nil

  # One row per station, so a 2-character prefix only scans matching rows in
  # `stations` (via its sender text_pattern_ops index) rather than every
  # matching packet in the window. Stations are upserted at ingest; the
  # @search_window_hours filter keeps the result semantics from before.
  defp run_callsign_search(prefix, wildcard?, limit) do
    since = DateTime.shift(DateTime.utc_now(), hour: -@search_window_hours)

    # lat/lon are each station's newest usable position (objects, items and
    # no-GPS-fix defaults never set it, see station_position?/1); both are nil
    # when the station reported none. They come back as floats, not Decimal,
    # so the JSON reply carries numbers rather than quoted strings.
    query =
      from s in "stations",
        where: field(s, :last_seen) >= ^since,
        where: ^station_search_match(prefix, wildcard?),
        order_by: [desc: field(s, :last_seen)],
        limit: ^limit,
        select: %{
          callsign: field(s, :sender),
          base_callsign: field(s, :base_callsign),
          last_seen: field(s, :last_seen),
          lat: field(s, :lat),
          lon: field(s, :lon)
        }

    query
    |> Repo.all()
    |> Enum.map(fn row ->
      %{
        row
        | lat: EncodingUtils.to_float(row.lat),
          lon: EncodingUtils.to_float(row.lon),
          # The schemaless read comes back with microsecond precision;
          # packets store whole seconds, so keep the reply format unchanged.
          last_seen: DateTime.truncate(row.last_seen, :second)
      }
    end)
  end

  # `Callsign.valid_prefix?/1` already guarantees the prefix carries no LIKE
  # metacharacter, so it goes into the pattern verbatim. Without a wildcard the
  # query matches the exact station plus its SSIDs, the same rule
  # `restrict_to_station/3` applies to callsign history; a trailing `*` keeps
  # the prefix match. `stations.sender` is stored upper-cased, so the column is
  # compared directly and its text_pattern_ops index still applies.
  defp station_search_match(prefix, true), do: dynamic([s], fragment("? LIKE ?", field(s, :sender), ^"#{prefix}%"))

  defp station_search_match(prefix, false) do
    dynamic(
      [s],
      field(s, :sender) == ^prefix or fragment("? LIKE ?", field(s, :sender), ^"#{prefix}-%")
    )
  end

  @doc """
  Gets historical packets for a callsign or wildcard callsign pattern.

  The query must start with a meaningful literal prefix (see
  `validate_search_prefix/1`): empty, bare-wildcard, leading-wildcard and
  interior-wildcard patterns are rejected with an empty result, so a
  match-all query can never scan the entire retained history.

  A trailing `*` makes the query a prefix search. Without it the result covers
  the station and its SSIDs only (`"W5ISP"` matches `W5ISP` and `W5ISP-1` but
  not `W5ISPX`), matching the live mobile matcher.

  Results are raw `Packet` structs ordered ascending by `received_at`.
  """
  @spec get_callsign_history(String.t(), integer(), pos_integer()) :: [Packet.t()]
  def get_callsign_history(callsign, hours_back, limit \\ 1000)
      when is_binary(callsign) and is_integer(hours_back) and is_integer(limit) do
    case validate_search_prefix(callsign) do
      {:ok, prefix, _wildcard?} ->
        since = DateTime.shift(DateTime.utc_now(), hour: -clamp_hours_back(hours_back))

        clamped = clamp_limit(limit)

        query = fn source ->
          from(p in source,
            where: p.received_at >= ^since,
            where: fragment("upper(?::text) LIKE ?", p.sender, ^(prefix <> "%")),
            # DESC + LIMIT returns the newest rows: with asc, a station emitting
            # more packets than the limit in the window would lose its most
            # recent history exactly where the live stream resumes.
            order_by: [desc: p.received_at],
            limit: ^clamped
          )
          |> restrict_to_station(callsign, prefix)
          |> Repo.all()
        end

        Packet
        |> query.()
        |> merge_live_and_preserved(query.(@preserved_source), clamped)
        # Documented ascending order, restored after the newest-first limit.
        |> Enum.reverse()

      {:error, reason} ->
        Logger.warning("Rejecting callsign history query #{inspect(callsign)}: #{inspect(reason)}")

        []
    end
  end

  @doc """
  Gets the latest raw packets for a single callsign.

  A callsign carrying an SSID matches the sender exactly after trimming and
  uppercasing. A bare base callsign (no hyphen) matches every SSID of the station, since a
  station's packets rarely all arrive under the unsuffixed sender.
  """
  @spec get_packets_for_callsign(String.t(), pos_integer()) :: [Packet.t()]
  def get_packets_for_callsign(callsign, limit) when is_binary(callsign) and is_integer(limit) do
    normalized_callsign = String.upcase(String.trim(callsign))
    clamped = clamp_limit(limit)

    # Only a hyphen-free callsign names a station family; a non-numeric
    # suffix such as `N4FOX-R` is a full sender and matches exactly.
    family? = not String.contains?(normalized_callsign, "-")

    query = fn source ->
      source
      |> packets_for_callsign_query(family?, normalized_callsign, clamped)
      |> Repo.all()
    end

    merge_live_and_preserved(query.(Packet), query.(@preserved_source), clamped)
  end

  defp packets_for_callsign_query(source, true, base, limit) do
    from p in source,
      where:
        fragment("upper(?)", p.sender) == ^base or
          fragment("upper(?::text) LIKE ?", p.sender, ^(base <> "-%")),
      order_by: [desc: p.received_at],
      limit: ^limit
  end

  defp packets_for_callsign_query(source, false, callsign, limit) do
    from p in source,
      where: fragment("upper(?)", p.sender) == ^callsign,
      order_by: [desc: p.received_at],
      limit: ^limit
  end

  # `Callsign.valid_prefix?/1` already guarantees the prefix carries no LIKE
  # metacharacter, so it goes into the pattern verbatim. The prefix LIKE in
  # `get_callsign_history/3` is the part `idx_packets_upper_sender_pattern`
  # serves; this clause only narrows its output back to the station itself
  # plus its SSIDs, which is what the dropped `base_callsign` branch did.
  defp restrict_to_station(query, callsign, prefix) do
    if String.contains?(callsign, "*") do
      query
    else
      from p in query,
        where:
          fragment("upper(?::text)", p.sender) == ^prefix or
            fragment("upper(?::text) LIKE ?", p.sender, ^(prefix <> "-%"))
    end
  end

  # Live and preserved results are each newest-first and capped at `limit`.
  # A packet is never visible in both tables at once (the archive copy and
  # the partition drop are one transaction), so concatenating, re-sorting
  # and re-limiting is exact.
  defp merge_live_and_preserved(live, preserved, limit) do
    (live ++ preserved)
    |> Enum.sort_by(& &1.received_at, {:desc, DateTime})
    |> Enum.take(limit)
  end

  @doc """
  Gets the most recent packet for a callsign regardless of type or age.
  This is used for API endpoints that need the latest packet from a source.
  """
  @spec get_latest_packet_for_callsign(String.t()) :: struct() | nil
  def get_latest_packet_for_callsign(callsign) when is_binary(callsign) do
    # Use prepared statement for better performance
    PreparedQueries.get_latest_packet_for_callsign(callsign)
  end

  @doc """
  Gets the most recent *positioned* packet for a callsign. Used by
  map-centering paths, which need coordinates even when the station's
  newest packet is a status/object/item packet.
  """
  @spec get_latest_positioned_packet_for_callsign(String.t()) :: struct() | nil
  def get_latest_positioned_packet_for_callsign(callsign) when is_binary(callsign) do
    PreparedQueries.get_latest_positioned_packet_for_callsign(callsign)
  end

  @doc """
  Gets latest positions for multiple callsigns in a single batch query.
  Returns a list of `%{callsign: String.t(), lat: float(), lng: float()}` maps.
  """
  @spec get_latest_positions_for_callsigns(list(String.t())) :: [map()]
  def get_latest_positions_for_callsigns(callsigns) when is_list(callsigns) do
    PreparedQueries.get_latest_positions_for_callsigns(callsigns)
  end

  @doc """
  Gets the latest full packet for each callsign in a single batch query.
  Returns a list of `Packet` structs with lat/lon populated.
  """
  @spec get_latest_packets_for_callsigns(list(String.t())) :: [Packet.t()]
  def get_latest_packets_for_callsigns(callsigns) when is_list(callsigns) do
    PreparedQueries.get_latest_packets_for_callsigns(callsigns)
  end

  @doc """
  Gets the most recent weather packet for a callsign.

  Matches the sender case-insensitively so `idx_packets_upper_sender` serves
  the lookup; the `has_weather` flag is a residual filter on the few rows the
  index returns.
  """
  @spec get_latest_weather_packet(String.t()) :: struct() | nil
  def get_latest_weather_packet(callsign) when is_binary(callsign) do
    query =
      from p in Packet,
        where: fragment("upper(?::text)", p.sender) == ^Callsign.normalize(callsign),
        where: p.has_weather == true,
        order_by: [desc: p.received_at],
        limit: 1

    Repo.one(query)
  end

  @doc """
  Check which callsigns from a list have weather packets.
  Returns a MapSet of uppercased callsigns with weather data.
  """
  @spec weather_callsigns(list(String.t())) :: MapSet.t(String.t())
  def weather_callsigns(callsigns) when is_list(callsigns) do
    PreparedQueries.weather_callsigns(callsigns)
  end

  @doc """
  Gets other SSIDs for a given callsign's base callsign.
  Returns a list of maps with callsign, ssid, received_at, and packet info.
  Only returns SSIDs active within the last hour.
  """
  @spec get_other_ssids(String.t()) :: list(map())
  def get_other_ssids(callsign) when is_binary(callsign) do
    base_callsign = Callsign.extract_base(callsign)
    one_hour_ago = DateTime.shift(DateTime.utc_now(), hour: -1)

    # DISTINCT ON forces `ORDER BY sender` first, so applying `limit` there keeps
    # the first ten senders alphabetically, not the ten heard most recently.
    # Pick each sender's latest packet in the subquery, then rank by recency.
    latest =
      from p in Packet,
        where: p.base_callsign == ^base_callsign,
        where: p.received_at >= ^one_hour_ago,
        where: p.sender != ^callsign,
        distinct: [asc: p.sender],
        order_by: [desc: p.received_at],
        select: %{
          sender: p.sender,
          ssid: p.ssid,
          received_at: p.received_at,
          id: p.id,
          symbol_table_id: p.symbol_table_id,
          symbol_code: p.symbol_code
        }

    # The latest packet is often a status or telemetry frame with no position,
    # so distance needs coordinates from each sender's newest *positioned*
    # packet instead. No-GPS-fix default coordinates are skipped so the table
    # agrees with the map, which never plots them. Object and item packets
    # carry the object's position, not the beaconing station's, so they are
    # skipped too (as in PreparedQueries.get_nearby_stations/4).
    positions =
      exclude_bogus_positions(
        from(p in Packet,
          where: p.base_callsign == ^base_callsign,
          where: p.is_object == false,
          where: p.is_item == false,
          where: p.received_at >= ^one_hour_ago,
          where: p.sender != ^callsign,
          where: not is_nil(p.lat) and not is_nil(p.lon),
          distinct: [asc: p.sender],
          order_by: [desc: p.received_at],
          select: %{sender: p.sender, lat: p.lat, lon: p.lon}
        )
      )

    query =
      from l in subquery(latest),
        left_join: pos in subquery(positions),
        on: pos.sender == l.sender,
        order_by: [desc: l.received_at, asc: l.sender],
        limit: 10,
        select: %{latest: l, lat: pos.lat, lon: pos.lon}

    query
    |> Repo.all()
    |> Enum.map(fn row ->
      packet = %Packet{
        id: row.latest.id,
        sender: row.latest.sender,
        ssid: row.latest.ssid,
        received_at: row.latest.received_at,
        symbol_table_id: row.latest.symbol_table_id,
        symbol_code: row.latest.symbol_code,
        lat: row.lat,
        lon: row.lon
      }

      %{
        callsign: row.latest.sender,
        ssid: row.latest.ssid,
        received_at: row.latest.received_at,
        packet: packet
      }
    end)
  end
end
