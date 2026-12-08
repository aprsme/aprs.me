defmodule Aprsme.Packets.QueryBuilder do
  @moduledoc """
  Query builder functions for composing Packet queries.
  Provides reusable, composable functions for common query patterns.
  """

  import Ecto.Query

  alias Aprsme.Packet

  # Normalize string keys to atoms for consistent access at the API boundary
  defp normalize_opts_keys(opts) when is_map(opts) do
    Map.new(opts, fn
      {key, value} when is_atom(key) -> {key, value}
      {key, value} when is_binary(key) -> {String.to_existing_atom(key), value}
    end)
  end

  defp normalize_opts_keys(opts), do: opts

  @doc """
  Filters query by time range. Supports start_time, end_time, and hours_back options.

  ## Options
    * `:start_time` - DateTime to filter packets after
    * `:end_time` - DateTime to filter packets before
    * `:hours_back` - Alternative to start_time, filters packets from X hours ago
  """
  @spec with_time_range(Ecto.Query.t(), map() | keyword()) :: Ecto.Query.t()
  def with_time_range(query, opts) when is_list(opts) do
    with_time_range(query, Map.new(opts))
  end

  def with_time_range(query, opts) when is_map(opts) do
    opts = normalize_opts_keys(opts)

    query
    |> maybe_filter_start_time(opts[:start_time])
    |> maybe_filter_end_time(opts[:end_time])
    |> maybe_filter_hours_back(opts[:hours_back])
  end

  @doc """
  Filters query to only include packets with position data.
  """
  @spec with_position(Ecto.Query.t()) :: Ecto.Query.t()
  def with_position(query) do
    from p in query, where: p.has_position == true
  end

  @doc """
  Filters query by exact callsign match (case-insensitive).
  Uses the functional index on upper(sender) for performance.

  Sender-only on purpose: weather, API and packets-page lookups return what a
  station sent. Map tracking, which also follows objects and items by name,
  uses `for_tracked_name/2`.
  """
  @spec for_callsign(Ecto.Query.t(), String.t()) :: Ecto.Query.t()
  def for_callsign(query, callsign) when is_binary(callsign) do
    normalized = String.upcase(String.trim(callsign))
    from p in query, where: fragment("upper(?)", p.sender) == ^normalized
  end

  @doc """
  Filters query to packets tracked under a name on the map (case-insensitive):
  the sender, or the object or item name. Objects and items report under the
  sender's callsign but are tracked by name.

  This is a single `OR`, which Postgres serves with a bitmap OR of the
  `upper(sender)`, `upper(object_name)` and `upper(item_name)` expression
  indexes. That is fine for an unordered `count(*)`, but a bitmap cannot return
  rows in index order, so an `ORDER BY received_at ... LIMIT` query built on it
  scans every partition in the window. Ordered, limited queries must use
  `recent_for_tracked_name/3` instead.
  """
  @spec for_tracked_name(Ecto.Query.t(), String.t()) :: Ecto.Query.t()
  def for_tracked_name(query, name) when is_binary(name) do
    normalized = normalize_name(name)

    from p in query,
      where:
        fragment("upper(?)", p.sender) == ^normalized or
          fragment("upper(?)", p.object_name) == ^normalized or
          fragment("upper(?)", p.item_name) == ^normalized
  end

  @doc """
  The newest `limit` packets tracked under a name (see `for_tracked_name/2`),
  ordered `received_at DESC, id DESC`.

  Each of the sender, object name and item name arms runs as its own scan of
  its `upper(column)` expression index, and the arms are merged with
  `UNION ALL`. A row can match more than one arm (a station named X beaconing
  an object named X), so the merge keeps one row per id.

  The sender arm is an ordered, limited scan. The object and item arms first
  collect every match behind `OFFSET 0`, then sort and limit. Their indexes
  are partial (`WHERE object_name IS NOT NULL`), and Postgres ignores the
  statistics of a partial index's expression, so it assumes 0.5% of the table
  matches any name. With a small `LIMIT` in reach it then walks the
  `received_at` index and filters, which reads every row in the window when
  the name matches nothing (22 s on 15.7 million rows, 2026-12-08). A subquery
  with `OFFSET` is never flattened, so the limit cannot reach the scan and the
  name index is the cheapest path left. The busiest object name had 8,946 rows
  in the retention window that day, which bounds what the sort reads.

  `query` must be an unordered, unlimited `Packet` query carrying every other
  filter; its bindings are not available on the result.
  """
  @spec recent_for_tracked_name(Ecto.Query.t(), String.t(), pos_integer()) :: Ecto.Query.t()
  def recent_for_tracked_name(query, name, limit) when is_binary(name) and is_integer(limit) and limit > 0 do
    normalized = normalize_name(name)

    sender_arm = from(p in query, where: fragment("upper(?)", p.sender) == ^normalized)

    name_arms =
      for column <- [:object_name, :item_name] do
        matches = from(p in query, where: fragment("upper(?)", field(p, ^column)) == ^normalized, offset: 0)
        from(m in subquery(matches))
      end

    [first | rest] =
      for arm <- [sender_arm | name_arms] do
        # Wrapped in a subquery so each arm keeps its own ORDER BY and LIMIT:
        # on a bare union member Ecto would apply them to the whole union.
        from(s in (arm |> order_by([p], desc: p.received_at, desc: p.id) |> limit(^limit) |> subquery()))
      end

    union = Enum.reduce(rest, first, fn arm, acc -> union_all(acc, ^arm) end)

    from s in subquery(union),
      distinct: [desc: s.received_at, desc: s.id],
      order_by: [desc: s.received_at, desc: s.id],
      limit: ^limit
  end

  defp normalize_name(name), do: name |> String.trim() |> String.upcase()

  # Orders query by received_at descending (most recent first).
  @spec recent_first(Ecto.Query.t()) :: Ecto.Query.t()
  defp recent_first(query) do
    from p in query, order_by: [desc: p.received_at]
  end

  # Filters query to only weather packets.
  # Uses the indexed `has_weather` boolean column.
  @spec weather_only(Ecto.Query.t()) :: Ecto.Query.t()
  defp weather_only(query) do
    from p in query, where: p.has_weather == true
  end

  # Applies a row limit.
  @spec paginate(Ecto.Query.t(), integer()) :: Ecto.Query.t()
  defp paginate(query, limit) when is_integer(limit) do
    from p in query, limit: ^limit
  end

  @doc """
  Adds PostGIS coordinate extraction to select clause.
  """
  @spec with_coordinates(Ecto.Query.t()) :: Ecto.Query.t()
  def with_coordinates(query) do
    from p in query,
      select: %{p | lat: fragment("ST_Y(?)", p.location), lon: fragment("ST_X(?)", p.location)}
  end

  @doc """
  Selects only the fields needed for map display as a plain map.
  Returns ~22 columns instead of all 73, reducing I/O significantly.
  """
  @spec select_map_fields(Ecto.Query.t()) :: Ecto.Query.t()
  def select_map_fields(query) do
    from p in query,
      select: %{
        id: p.id,
        sender: p.sender,
        object_name: p.object_name,
        item_name: p.item_name,
        lat: fragment("?::float8", p.lat),
        lon: fragment("?::float8", p.lon),
        received_at: p.received_at,
        symbol_table_id: p.symbol_table_id,
        symbol_code: p.symbol_code,
        comment: p.comment,
        path: p.path,
        temperature: p.temperature,
        humidity: p.humidity,
        wind_direction: p.wind_direction,
        wind_speed: p.wind_speed,
        wind_gust: p.wind_gust,
        pressure: p.pressure,
        rain_1h: p.rain_1h,
        rain_24h: p.rain_24h,
        rain_since_midnight: p.rain_since_midnight,
        snow: p.snow,
        luminosity: fragment("(?->>'luminosity')::integer", p.data)
      }
  end

  @doc """
  Filters by map bounds using bounding box coordinates.

  ## Example
      
      within_bounds(query, [-74.0, 40.0, -73.0, 41.0])
      # [west, south, east, north]
  """
  @spec within_bounds(Ecto.Query.t(), list(number())) :: Ecto.Query.t()
  def within_bounds(query, [west, south, east, north])
      when is_number(west) and is_number(south) and is_number(east) and is_number(north) do
    # Use ST_MakeEnvelope with && operator to leverage GiST spatial index on location column
    if west > east do
      # Handle antimeridian crossing with two envelopes: [west, 180] and [-180, east]
      from p in query,
        where: p.has_position == true,
        where:
          fragment("? && ST_MakeEnvelope(?, ?, 180, ?, 4326)", p.location, ^west, ^south, ^north) or
            fragment("? && ST_MakeEnvelope(-180, ?, ?, ?, 4326)", p.location, ^south, ^east, ^north)
    else
      from p in query,
        where: p.has_position == true,
        where: fragment("? && ST_MakeEnvelope(?, ?, ?, ?, 4326)", p.location, ^west, ^south, ^east, ^north)
    end
  end

  def within_bounds(query, _), do: query

  @doc """
  Common query composition for weather packets.

  ## Options
    * `:callsign` - Filter by specific callsign
    * `:limit` - Number of packets to return (default: 100)
    * `:start_time` - Filter packets after this time
    * `:end_time` - Filter packets before this time
    * `:sample_seconds` - Keep at most one packet per bucket of this many
      seconds, newest first. Lets a dense station cover the full time range
      under a bounded row count instead of truncating the window.
  """
  @spec weather_packets(map() | keyword()) :: Ecto.Query.t()
  def weather_packets(opts \\ %{}) do
    opts = normalize_opts_keys(opts)
    limit = opts[:limit] || 100
    callsign = opts[:callsign]

    query =
      from(p in Packet)
      |> weather_only()
      |> with_time_range(opts)
      |> sample_by_seconds(opts[:sample_seconds])
      |> recent_first()
      |> paginate(limit)

    if callsign do
      for_callsign(query, callsign)
    else
      query
    end
  end

  # Private helper functions

  # DISTINCT ON one row per bucket. Ecto orders by the bucket expression first
  # (a DISTINCT ON requirement), then received_at, so each bucket keeps its
  # newest packet.
  defp sample_by_seconds(query, nil), do: query

  defp sample_by_seconds(query, seconds) when is_integer(seconds) and seconds > 0 do
    from p in query,
      distinct: [desc: fragment("floor(extract(epoch from ?::timestamp) / ?)", p.received_at, ^seconds)],
      order_by: [desc: p.received_at]
  end

  defp sample_by_seconds(query, _), do: query

  defp maybe_filter_start_time(query, nil), do: query

  defp maybe_filter_start_time(query, start_time) do
    from p in query, where: p.received_at >= ^start_time
  end

  defp maybe_filter_end_time(query, nil), do: query

  defp maybe_filter_end_time(query, end_time) do
    from p in query, where: p.received_at <= ^end_time
  end

  defp maybe_filter_hours_back(query, nil), do: query

  defp maybe_filter_hours_back(query, hours) when is_number(hours) do
    start_time = DateTime.shift(DateTime.utc_now(), hour: -hours)
    from p in query, where: p.received_at >= ^start_time
  end
end
