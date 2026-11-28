defmodule AprsmeWeb.InfoLive.Show do
  @moduledoc false
  use AprsmeWeb, :live_view
  use Gettext, backend: AprsmeWeb.Gettext

  import AprsmeWeb.Components.InfoMapComponent
  import Ecto.Query
  import Phoenix.HTML, only: [raw: 1]

  alias Aprsme.Callsign
  alias Aprsme.Convert
  alias Aprsme.DeviceEnrichment
  alias Aprsme.EncodingUtils
  alias Aprsme.GeoUtils
  alias Aprsme.Packets
  alias Aprsme.Repo
  alias AprsmeWeb.AprsSymbol
  alias AprsmeWeb.Live.Shared.PacketBuffer
  alias AprsmeWeb.Live.Shared.PacketUtils, as: SharedPacketUtils
  alias AprsmeWeb.MapLive.WeatherQueries
  alias Phoenix.HTML

  require Logger

  @neighbor_limit 10

  # Pixel size the info page renders APRS symbols at.
  @symbol_display_size 32

  # Server-side statement timeout for the month-wide aggregation queries. A
  # single pathological request must not be able to hold a database connection
  # open indefinitely.
  @aggregation_statement_timeout_ms 15_000

  # Live packet broadcasts are debounced to one reload per window so a busy
  # callsign can't drive a DB read + neighbor query per packet.
  @flush_interval_ms 300

  # APRS Q-construct descriptions (APRS-IS codes)
  @q_constructs %{
    "qAC" => "qAC (APRS-IS connection)",
    "qAO" => "qAO (APRS-IS origin)",
    "qAR" => "qAR (APRS-IS relay)",
    "qAS" => "qAS (APRS-IS server)",
    "qAX" => "qAX (APRS-IS client)",
    "qAY" => "qAY (APRS-IS gateway)",
    "qAZ" => "qAZ (APRS-IS zone)",
    "qBU" => "qBU (APRS-IS user)",
    "qBV" => "qBV (APRS-IS vendor)",
    "qBW" => "qBW (APRS-IS web)",
    "qBX" => "qBX (APRS-IS experimental)",
    "qBY" => "qBY (APRS-IS Y2K)",
    "qBZ" => "qBZ (APRS-IS Zulu)",
    "qCA" => "qCA (APRS-IS client application)",
    "qCB" => "qCB (APRS-IS client browser)",
    "qCC" => "qCC (APRS-IS client console)",
    "qCD" => "qCD (APRS-IS client daemon)",
    "qCE" => "qCE (APRS-IS client editor)",
    "qCF" => "qCF (APRS-IS client filter)",
    "qCG" => "qCG (APRS-IS client gateway)",
    "qCH" => "qCH (APRS-IS client host)",
    "qCI" => "qCI (APRS-IS client interface)",
    "qCJ" => "qCJ (APRS-IS client java)",
    "qCK" => "qCK (APRS-IS client kernel)",
    "qCL" => "qCL (APRS-IS client library)",
    "qCM" => "qCM (APRS-IS client module)",
    "qCN" => "qCN (APRS-IS client network)",
    "qCO" => "qCO (APRS-IS client object)",
    "qCP" => "qCP (APRS-IS client protocol)",
    "qCQ" => "qCQ (APRS-IS client query)",
    "qCR" => "qCR (APRS-IS client router)",
    "qCS" => "qCS (APRS-IS client server)",
    "qCT" => "qCT (APRS-IS client terminal)",
    "qCU" => "qCU (APRS-IS client user)",
    "qCV" => "qCV (APRS-IS client vendor)",
    "qCW" => "qCW (APRS-IS client web)",
    "qCX" => "qCX (APRS-IS client experimental)",
    "qCY" => "qCY (APRS-IS client Y2K)",
    "qCZ" => "qCZ (APRS-IS client Zulu)"
  }

  @impl true
  def mount(%{"callsign" => callsign}, _session, socket) do
    normalized_callsign = Callsign.normalize(callsign)

    if Callsign.valid?(normalized_callsign) do
      mount_valid(normalized_callsign, socket)
    else
      mount_invalid(socket)
    end
  end

  defp mount_valid(normalized_callsign, socket) do
    # Subscribe to callsign-specific topic for live updates
    _ =
      if connected?(socket) do
        Phoenix.PubSub.subscribe(Aprsme.PubSub, "packets:#{normalized_callsign}")
      end

    packet = get_latest_packet(normalized_callsign)
    packet = if packet, do: DeviceEnrichment.enrich_with_device_info(packet)
    # Get locale from socket assigns (set by LocaleHook)
    locale = Map.get(socket.assigns, :locale, "en")
    neighbors = get_neighbors(packet, normalized_callsign, locale)
    has_weather_packets = WeatherQueries.has_weather_packets?(normalized_callsign)
    other_ssids = Packets.get_other_ssids(normalized_callsign)

    socket =
      socket
      |> PacketBuffer.init()
      |> assign(:callsign, normalized_callsign)
      |> assign(:packet, packet)
      |> assign(:neighbors, neighbors)
      |> assign(:heard_by_stations, [])
      |> assign(:stations_heard_by, [])
      |> assign(:page_title, "APRS station #{normalized_callsign}")
      |> assign(:has_weather_packets, has_weather_packets)
      |> assign(:other_ssids, other_ssids)

    # Only a connected LiveView process handles :load_aggregations. On the
    # dead render `self()` is the HTTP connection process, which has no
    # handler — the message would sit in its mailbox across keep-alive
    # requests. (The dead render omits both aggregation sections — they are
    # assigned empty above and only filled by the connected mount.)
    if connected?(socket) do
      send(self(), :load_aggregations)
    end

    {:ok, socket}
  end

  defp mount_invalid(socket) do
    # Reject malformed path segments before any subscription, database read, or
    # aggregation is scheduled. The page renders the same "no data" state as an
    # unknown-but-valid callsign so the response does not reveal whether the
    # input was invalid versus simply absent.
    socket =
      socket
      |> assign(:callsign, "")
      |> assign(:packet, nil)
      |> assign(:neighbors, [])
      |> assign(:heard_by_stations, [])
      |> assign(:stations_heard_by, [])
      |> assign(:has_weather_packets, false)
      |> assign(:other_ssids, [])
      |> assign(:page_title, "APRS station")

    {:ok, socket}
  end

  @impl true
  def handle_info({:postgres_packet, packet}, socket) do
    # Buffer rather than re-querying per packet: a busy callsign (digipeater)
    # would otherwise trigger a DB read + neighbor query for every broadcast.
    {:noreply, PacketBuffer.enqueue(socket, packet, @flush_interval_ms)}
  end

  @impl true
  def handle_info(:flush_packets, socket) do
    # The buffered packets are intentionally ignored: process_packet_update/2
    # re-queries the latest packet, so draining is just bookkeeping.
    {:noreply,
     PacketBuffer.flush(socket, fn socket, _packets ->
       {:noreply, updated} = process_packet_update(:latest, socket)
       updated
     end)}
  end

  @impl true
  def handle_info(:load_aggregations, socket) do
    locale = Map.get(socket.assigns, :locale, "en")
    heard_by_stations = get_heard_by_stations(socket.assigns.callsign, locale)
    stations_heard_by = get_stations_heard_by(socket.assigns.callsign, locale)

    {:noreply, assign(socket, heard_by_stations: heard_by_stations, stations_heard_by: stations_heard_by)}
  end

  def handle_info(_message, socket), do: {:noreply, socket}

  defp process_packet_update(_incoming_packet, socket) do
    new_packet = get_latest_packet(socket.assigns.callsign)
    new_packet = if new_packet, do: DeviceEnrichment.enrich_with_device_info(new_packet)

    current_packet = socket.assigns.packet

    # Check if this is a position update by comparing location and other key fields
    position_changed = position_changed?(current_packet, new_packet)

    if position_changed do
      # Only update position-related data if position changed
      # Get locale from socket assigns
      locale = Map.get(socket.assigns, :locale, "en")
      neighbors = get_neighbors(new_packet, socket.assigns.callsign, locale)

      socket =
        socket
        |> assign(:packet, new_packet)
        |> assign(:neighbors, neighbors)

      {:noreply, socket}
    else
      # Just update the packet data (for timestamp, comment, etc.) without affecting neighbors
      socket = assign(socket, :packet, new_packet)

      {:noreply, socket}
    end
  end

  @spec position_changed?(map() | nil, map() | nil) :: boolean()
  defp position_changed?(nil, _new_packet), do: true
  defp position_changed?(_current_packet, nil), do: false

  defp position_changed?(current_packet, new_packet) do
    coords_changed?({
      EncodingUtils.to_float(current_packet.lat),
      EncodingUtils.to_float(current_packet.lon),
      EncodingUtils.to_float(new_packet.lat),
      EncodingUtils.to_float(new_packet.lon)
    })
  end

  @spec coords_changed?({float() | nil, float() | nil, float() | nil, float() | nil}) :: boolean()
  defp coords_changed?({curr_lat, curr_lon, new_lat, new_lon})
       when is_number(curr_lat) and is_number(curr_lon) and is_number(new_lat) and is_number(new_lon) do
    threshold = Application.get_env(:aprsme, :position_tracking, [])[:change_threshold] || 0.001
    abs(curr_lat - new_lat) > threshold or abs(curr_lon - new_lon) > threshold
  end

  defp coords_changed?(_), do: true

  # Expose for testing
  if Mix.env() == :test do
    def position_changed_for_test(current, new), do: position_changed?(current, new)
  end

  defp get_latest_packet(callsign) do
    # Get the most recent packet for this callsign, regardless of type
    # This ensures we show the most recent activity, not just position packets
    packet = Packets.get_latest_packet_for_callsign(callsign)

    # If this packet doesn't have position data, try to get the latest position packet
    if packet && (is_nil(packet.lat) || is_nil(packet.lon)) do
      position_packet = get_latest_position_packet(callsign)

      if position_packet do
        # Merge position data from position packet into the latest packet
        %{packet | lat: position_packet.lat, lon: position_packet.lon, location: position_packet.location}
      else
        packet
      end
    else
      packet
    end
  end

  defp get_latest_position_packet(callsign) do
    Repo.one(
      from(p in Aprsme.Packet,
        where: fragment("upper(?)", p.sender) == ^String.upcase(String.trim(callsign)),
        where: not is_nil(p.lat) and not is_nil(p.lon),
        order_by: [desc: p.received_at],
        limit: 1,
        select: %{p | lat: fragment("ST_Y(?)", p.location), lon: fragment("ST_X(?)", p.location)}
      )
    )
  end

  defp get_neighbors(nil, _callsign, _locale), do: []

  defp get_neighbors(packet, callsign, locale) do
    lat = packet.lat
    lon = packet.lon

    if is_nil(lat) or is_nil(lon) do
      []
    else
      # Convert Decimal to float if needed
      lat_float = to_float(lat)
      lon_float = to_float(lon)

      # Use the spatial query to get the closest stations
      # The query already returns them sorted by distance
      nearby_packets =
        Packets.get_nearby_stations(
          lat_float,
          lon_float,
          callsign,
          %{limit: @neighbor_limit}
        )

      # Calculate distance and course for each neighbor
      # The packets are already sorted by distance from the database
      Enum.map(nearby_packets, fn p ->
        dist = haversine(lat, lon, p.lat, p.lon)
        course = calculate_course(lat, lon, p.lat, p.lon)

        %{
          callsign: p.sender,
          distance: format_distance(dist, locale),
          distance_km: dist,
          course: course,
          last_heard: format_timestamp_for_display(p),
          packet: p
        }
      end)
    end
  end

  @typep timestamp_display :: %{
           time_ago: String.t(),
           formatted: String.t(),
           timestamp: String.t() | nil
         }

  @spec haversine(any(), any(), any(), any()) :: float()
  defp haversine(lat1, lon1, lat2, lon2) do
    # Returns distance in km. Decimals are converted to float; nil/invalid inputs become 0.0.
    GeoUtils.haversine_distance(to_float(lat1), to_float(lon1), to_float(lat2), to_float(lon2)) / 1000
  end

  @spec to_float(any()) :: float()
  defp to_float(value), do: EncodingUtils.to_float(value) || 0.0

  @spec format_timestamp_for_display(map()) :: timestamp_display()
  defp format_timestamp_for_display(packet) do
    packet
    |> SharedPacketUtils.get_received_at()
    |> AprsmeWeb.TimeHelpers.to_datetime()
    |> build_timestamp_display()
  end

  @spec build_timestamp_display(DateTime.t() | nil) :: timestamp_display()
  defp build_timestamp_display(nil), do: %{time_ago: gettext("Unknown"), formatted: "", timestamp: nil}

  defp build_timestamp_display(%DateTime{} = dt) do
    %{
      time_ago: AprsmeWeb.TimeHelpers.time_ago_in_words(dt),
      formatted: Calendar.strftime(dt, "%Y-%m-%d %H:%M:%S UTC"),
      timestamp: DateTime.to_iso8601(dt)
    }
  end

  # English locale uses imperial (ft/mi), everything else uses metric (m/km).
  defp format_distance(km, "en") do
    miles = Convert.kph_to_mph(km)
    format_imperial_distance(miles)
  end

  defp format_distance(km, _locale), do: format_metric_distance(km)

  defp format_imperial_distance(miles) when miles < 1.0, do: "#{Float.round(miles * 5280, 0)} ft"

  defp format_imperial_distance(miles), do: "#{Float.round(miles, 2)} mi"

  defp format_metric_distance(km) when km < 1.0, do: "#{Float.round(km * 1000, 0)} m"
  defp format_metric_distance(km), do: "#{Float.round(km, 2)} km"

  # `Aprs.parse/1` reports speed in knots for every packet format.
  defp format_speed(knots, "en"), do: "#{Float.round(Convert.knots_to_mph(knots), 1)} mph"
  defp format_speed(knots, _locale), do: "#{Float.round(Convert.knots_to_kph(knots), 1)} km/h"

  defp calculate_course(lat1, lon1, lat2, lon2) do
    # Convert Decimal to float if needed.
    lat1 = to_float(lat1)
    lon1 = to_float(lon1)
    lat2 = to_float(lat2)
    lon2 = to_float(lon2)

    dlon = :math.pi() / 180 * (lon2 - lon1)
    lat1_rad = :math.pi() / 180 * lat1
    lat2_rad = :math.pi() / 180 * lat2

    y = :math.sin(dlon) * :math.cos(lat2_rad)
    x = :math.cos(lat1_rad) * :math.sin(lat2_rad) - :math.sin(lat1_rad) * :math.cos(lat2_rad) * :math.cos(dlon)

    normalize_bearing(:math.atan2(y, x) * 180 / :math.pi())
  end

  # Convert atan2 output from ±180 to 0-360.
  defp normalize_bearing(b) when b < 0, do: b + 360
  defp normalize_bearing(b), do: b

  defp query_with_statement_timeout(query, params) do
    timeout_s = div(@aggregation_statement_timeout_ms, 1000)

    result =
      Repo.transaction(fn ->
        # SET LOCAL is scoped to this transaction and reverts when it ends, so
        # the pooled connection is never left carrying a lingering timeout.
        _ = Repo.query!("SET LOCAL statement_timeout = '#{timeout_s}s'")
        Repo.query(query, params)
      end)

    case result do
      {:ok, query_result} -> query_result
      {:error, error} -> {:error, error}
    end
  end

  # SQL (a LATERAL subquery body over `p.path`) yielding exactly one row: the
  # station that heard the packet directly, or NULL when nobody did.
  #
  # `*` marks the last hop used, so the used part of the path is everything up
  # to the last `*`. Aliases and APRS-IS plumbing are not stations: WIDEn-N,
  # TRACEn-N, RELAY, ECHO, HOP, DMR, TCPIP, NOGATE, RFONLY and qAx. Taking the
  # first starred element instead credits `WIDE1` for `DIGI,WIDE1*,WIDE2-1`.
  # Keep the alias list in step with `AprsmeWeb.MapLive.RfPath`.
  #
  # When the used part holds no real digipeater, the packet may still have been
  # heard directly: the q-constructs qAR, qAr and qAo mark an RF-gated packet,
  # and the element after them is the igate that received it
  # (`WIDE1-1,WIDE2-1,qAR,N5XYZ-10` credits N5XYZ-10). q-constructs are case
  # sensitive, so they are matched exactly.
  #
  # qAO has two producers. Receive-only igates use it for everything they gate
  # from RF, but APRS-IS also stamps it on packets from a client-only port that
  # were never gated (`HGXFFW>APRS,qAO,AE5PL-WX`). The injector form carries no
  # RF path, so qAO credits the igate only when some element before it, other
  # than TCPIP, NOGATE, RFONLY or a q-construct, shows the packet travelled
  # over the air (`WIDE1-1,WIDE2-1,qAO,SK4EA-1`). qAC and qAS are server-side
  # constructs and credit nobody.
  #
  # Callers must also exclude `fh.hop = upper(p.sender)`, or a station's own
  # packets (`9Y4R-11>APDW15,qAR,9Y4R-11`) credit it as having heard itself.
  @first_used_hop """
  SELECT COALESCE(digi.hop, igate.hop) AS hop
  FROM (SELECT 1) AS one_row
    LEFT JOIN LATERAL (
      SELECT upper(replace(t.element, '*', '')) AS hop
      FROM regexp_split_to_table(substring(p.path from '^(.*\\*)'), ',')
             WITH ORDINALITY AS t(element, idx)
      WHERE upper(replace(t.element, '*', '')) ~ '^[A-Z0-9]+(-[0-9]{1,2})?$'
        AND upper(replace(t.element, '*', '')) !~ '^(WIDE|TRACE|RELAY|ECHO|HOP|DMR)[0-9]*(-[0-9]+)?$'
        AND upper(replace(t.element, '*', '')) !~ '^(TCPIP|NOGATE|RFONLY|Q[A-Z]{2})'
      ORDER BY t.idx
      LIMIT 1
    ) digi ON true
    LEFT JOIN LATERAL (
      SELECT upper(e.next_element) AS hop
      FROM (
        SELECT element, idx,
               lead(element) OVER (ORDER BY idx) AS next_element
        FROM regexp_split_to_table(p.path, ',')
               WITH ORDINALITY AS e(element, idx)
      ) e
      WHERE (e.element IN ('qAR', 'qAr', 'qAo')
             OR (e.element = 'qAO' AND EXISTS (
                   SELECT 1
                   FROM regexp_split_to_table(p.path, ',') WITH ORDINALITY AS rf(element, idx)
                   WHERE rf.idx < e.idx
                     AND rf.element != ''
                     AND upper(replace(rf.element, '*', '')) !~ '^(TCPIP|NOGATE|RFONLY|Q[A-Z]{2})')))
        AND upper(e.next_element) ~ '^[A-Z0-9]+(-[0-9]{1,2})?$'
      ORDER BY e.idx
      LIMIT 1
    ) igate ON true
  """

  # The aggregates promise "the last month" but the partitioned packets
  # table only retains packet_retention_days, so the window clamps to what
  # actually exists.
  defp history_cutoff do
    DateTime.shift(DateTime.utc_now(), day: -min(30, SharedPacketUtils.packet_retention_days()))
  end

  defp get_heard_by_stations(callsign, locale) do
    # Get packets from the last month where this callsign was heard on RF
    one_month_ago = history_cutoff()

    # Stations that heard this callsign directly: the first real digipeater that
    # relayed each packet. See @first_used_hop for how it is picked from the path.
    query = """
    WITH parsed_paths AS (
      SELECT
        p.id,
        p.sender,
        p.path,
        p.received_at,
        p.lat,
        p.lon,
        p.location,
        fh.hop as first_digipeater
      FROM packets p
      LEFT JOIN LATERAL (#{@first_used_hop}) fh ON true
      WHERE upper(p.sender::text) = $1
        AND fh.hop IS DISTINCT FROM upper(p.sender::text)
        AND p.received_at >= $2
        AND p.path IS NOT NULL
        AND p.path != ''
        AND p.path !~ '^TCPIP'
        AND p.path !~ ',TCPIP'
    ),
    digipeater_location AS (
      SELECT DISTINCT ON (sender)
        sender as digipeater,
        location::geography as dig_loc
      FROM packets
      WHERE upper(sender::text) IN (
        SELECT DISTINCT first_digipeater FROM parsed_paths WHERE first_digipeater IS NOT NULL
      )
        AND location IS NOT NULL
      ORDER BY sender, received_at DESC
    ),
    longest_paths AS (
      SELECT DISTINCT ON (pp.first_digipeater)
        pp.first_digipeater,
        pp.id as longest_path_packet_id,
        pp.received_at as longest_path_received_at
      FROM parsed_paths pp
      WHERE pp.first_digipeater IS NOT NULL
        AND pp.lat IS NOT NULL
        AND pp.lon IS NOT NULL
      ORDER BY pp.first_digipeater,
        ST_Distance(
          pp.location::geography,
          COALESCE(
            (SELECT dl.dig_loc FROM digipeater_location dl WHERE dl.digipeater = pp.first_digipeater),
            pp.location::geography
          )
        ) DESC NULLS LAST
    ),
    digipeater_stats AS (
      SELECT
        pp.first_digipeater as digipeater,
        MIN(pp.received_at) as first_heard,
        MAX(pp.received_at) as last_heard,
        COUNT(*) as packet_count,
        lp.longest_path_packet_id,
        lp.longest_path_received_at
      FROM parsed_paths pp
      LEFT JOIN longest_paths lp ON lp.first_digipeater = pp.first_digipeater
      WHERE pp.first_digipeater IS NOT NULL
      GROUP BY pp.first_digipeater, lp.longest_path_packet_id, lp.longest_path_received_at
    )
    SELECT
      ds.digipeater,
      ds.first_heard,
      ds.last_heard,
      ds.packet_count,
      p.received_at as longest_path_time,
      CASE
        WHEN p.location IS NOT NULL AND dl.dig_loc IS NOT NULL THEN
          ST_Distance(p.location::geography, dl.dig_loc) / 1000.0
        ELSE NULL
      END as longest_distance_km
    FROM digipeater_stats ds
    -- Both key columns: packets is keyed (received_at, id), so naming
    -- received_at lets the join use the unique index and prune partitions.
    LEFT JOIN packets p
      ON p.id = ds.longest_path_packet_id
      AND p.received_at = ds.longest_path_received_at
    LEFT JOIN digipeater_location dl ON dl.digipeater = ds.digipeater
    ORDER BY ds.last_heard DESC
    LIMIT 50
    """

    case query_with_statement_timeout(query, [callsign, one_month_ago]) do
      {:ok, result} ->
        result.rows
        |> Enum.map(fn row -> map_digipeater_row(row, locale) end)
        |> Enum.reject(&is_nil/1)

      {:error, error} ->
        Logger.error("Error in get_heard_by_stations: #{inspect(error)}")
        []
    end
  end

  defp get_stations_heard_by(callsign, locale) do
    # Get packets from the last month where this callsign heard other stations on RF
    one_month_ago = history_cutoff()

    # Stations this callsign heard directly: packets whose first real digipeater
    # (see @first_used_hop) is this callsign.
    query = """
    WITH digipeater_location AS (
      -- Get the most recent location for the digipeater (cached once)
      SELECT location::geography as dig_loc
      FROM packets
      WHERE upper(sender::text) = $1
        AND location IS NOT NULL
      ORDER BY received_at DESC
      LIMIT 1
    ),
    parsed_paths AS (
      SELECT
        p.id,
        p.sender,
        p.path,
        p.received_at,
        p.lat,
        p.lon,
        p.location,
        fh.hop as first_digipeater
      FROM packets p
      CROSS JOIN LATERAL (#{@first_used_hop}) fh
      -- position() is a cheap literal prefilter that keeps the bound callsign
      -- out of any regex engine (a metacharacter payload can never broaden the
      -- month-wide path scan); the exact decision is fh.hop = $1 below, which
      -- also stops W5ABC matching inside KW5ABC.
      WHERE position($1 in upper(p.path)) > 0
        AND fh.hop = $1
        AND fh.hop IS DISTINCT FROM upper(p.sender::text)
        AND p.received_at >= $2
        AND p.path IS NOT NULL
        AND p.path != ''
        AND p.path !~ '^TCPIP'
        AND p.path !~ ',TCPIP'
        AND p.lat IS NOT NULL
        AND p.lon IS NOT NULL
    ),
    station_stats AS (
      SELECT
        sender as station,
        MIN(received_at) as first_heard,
        MAX(received_at) as last_heard,
        COUNT(*) as packet_count
      FROM parsed_paths
      WHERE first_digipeater = $1
      GROUP BY sender
    ),
    longest_paths AS (
      -- Find the longest path packet for each station in a single pass
      SELECT DISTINCT ON (pp.sender)
        pp.sender,
        pp.id as longest_path_packet_id,
        pp.received_at as longest_path_time,
        CASE
          WHEN pp.location IS NOT NULL AND dl.dig_loc IS NOT NULL THEN
            ST_Distance(pp.location::geography, dl.dig_loc) / 1000.0
          ELSE NULL
        END as longest_distance_km
      FROM parsed_paths pp
      CROSS JOIN digipeater_location dl
      WHERE pp.first_digipeater = $1
      ORDER BY pp.sender,
               ST_Distance(pp.location::geography, dl.dig_loc) DESC NULLS LAST,
               pp.received_at DESC
    )
    SELECT
      ss.station,
      ss.first_heard,
      ss.last_heard,
      ss.packet_count,
      lp.longest_path_time,
      lp.longest_distance_km
    FROM station_stats ss
    LEFT JOIN longest_paths lp ON lp.sender = ss.station
    ORDER BY ss.last_heard DESC
    LIMIT 50
    """

    case query_with_statement_timeout(query, [callsign, one_month_ago]) do
      {:ok, result} ->
        result.rows
        |> Enum.map(fn row -> map_station_heard_row(row, locale) end)
        |> Enum.reject(&is_nil/1)

      {:error, error} ->
        Logger.error("Error in get_stations_heard_by: #{inspect(error)}")
        []
    end
  end

  # Renders an APRS symbol as HTML, stacking the overlay character sprite on top
  # of the symbol sprite for alphanumeric overlay tables.
  defp render_symbol_html(packet) do
    if packet do
      {symbol_table_id, symbol_code} = AprsSymbol.extract_from_packet(packet)

      if symbol_table_id && String.match?(symbol_table_id, ~r/^[A-Z0-9]$/) do
        sprite_info = AprsSymbol.get_sprite_info(symbol_table_id, symbol_code)
        overlay_sprite_info = AprsSymbol.get_overlay_character_sprite_info(symbol_table_id)

        style =
          "position: relative; width: #{@symbol_display_size}px; height: #{@symbol_display_size}px; background-image: url(#{overlay_sprite_info.sprite_file}), url(#{sprite_info.sprite_file}); background-position: #{overlay_sprite_info.background_position}, #{sprite_info.background_position}; background-size: #{overlay_sprite_info.background_size}, #{sprite_info.background_size}; background-repeat: no-repeat, no-repeat; image-rendering: pixelated; display: inline-block; vertical-align: middle; margin-bottom: -6px;"

        escaped_style = style |> HTML.html_escape() |> HTML.safe_to_string()

        raw("<div style=\"#{escaped_style}\"></div>")
      else
        style = AprsSymbol.render_style(symbol_table_id, symbol_code, @symbol_display_size)
        escaped_style = style |> HTML.html_escape() |> HTML.safe_to_string()

        raw("<div style=\"#{escaped_style}\"></div>")
      end
    else
      raw("")
    end
  end

  defp decode_aprs_path(path) when is_binary(path) and path != "" do
    path_elements = String.split(path, ",")

    decoded_elements = Enum.map(path_elements, &decode_path_element/1)

    # Filter out nil results and join with explanations
    decoded_elements
    |> Enum.reject(&is_nil/1)
    |> Enum.join(" → ")
  end

  defp decode_aprs_path(_), do: nil

  # Parses the APRS path and creates linked callsigns where appropriate.
  # Returns a list of {:text, element, element} or {:link, callsign, display_text} tuples.
  defp parse_path_with_links(path) when is_binary(path) and path != "" do
    path
    |> String.split(",")
    |> Enum.map(&parse_path_element_with_link/1)
  end

  defp parse_path_with_links(_), do: []

  defp parse_path_element_with_link(element) do
    element = String.trim(element)
    classify_path_element(linkable_callsign?(element), element)
  end

  # Only real callsigns (not digipeater aliases or q-constructs) become links.
  defp linkable_callsign?(element) do
    Regex.match?(~r/^[A-Z0-9]{1,6}(-\d{1,2})?(\*)?$/, element) and
      not path_alias?(element)
  end

  defp path_alias?(element) do
    String.starts_with?(element, "WIDE") or
      String.starts_with?(element, "TRACE") or
      String.starts_with?(element, "RELAY") or
      String.starts_with?(element, "TCPIP") or
      String.starts_with?(element, "q")
  end

  # Strip the trailing `*` from the canonical callsign while preserving it
  # in the display string so the UI still shows "was-heard-via" markers.
  defp classify_path_element(true, element) do
    callsign = String.replace(element, "*", "")
    {:link, callsign, display_for_element(String.ends_with?(element, "*"), callsign)}
  end

  defp classify_path_element(false, element), do: {:text, element, element}

  defp display_for_element(true, callsign), do: "#{callsign}*"
  defp display_for_element(false, callsign), do: callsign

  defp decode_path_element(element) do
    element = String.trim(element)

    cond do
      # Check Q-constructs map first (most common)
      Map.has_key?(@q_constructs, element) ->
        @q_constructs[element]

      # WIDE digipeaters
      String.starts_with?(element, "WIDE") ->
        decode_wide_element(element)

      # TRACE digipeaters
      String.starts_with?(element, "TRACE") ->
        decode_trace_element(element)

      # RELAY digipeaters
      String.starts_with?(element, "RELAY") ->
        decode_relay_element(element)

      # TCPIP digipeaters
      String.starts_with?(element, "TCPIP") ->
        decode_tcpip_element(element)

      # Generic callsign with SSID (likely a digipeater)
      Regex.match?(~r/^[A-Z0-9]+-\d+$/, element) ->
        gettext("%{element} (Digipeater)", element: element)

      # Generic callsign without SSID
      Regex.match?(~r/^[A-Z0-9]+$/, element) ->
        gettext("%{element} (Station)", element: element)

      # Default case
      true ->
        gettext("%{element} (Unknown)", element: element)
    end
  end

  defp decode_wide_element("WIDE1-1"), do: gettext("WIDE1-1 (Wide area digipeater, 1 hop)")
  defp decode_wide_element("WIDE2-1"), do: gettext("WIDE2-1 (Wide area digipeater, 2 hops)")
  defp decode_wide_element("WIDE3-1"), do: gettext("WIDE3-1 (Wide area digipeater, 3 hops)")
  defp decode_wide_element("WIDE4-1"), do: gettext("WIDE4-1 (Wide area digipeater, 4 hops)")
  defp decode_wide_element("WIDE5-1"), do: gettext("WIDE5-1 (Wide area digipeater, 5 hops)")
  defp decode_wide_element("WIDE6-1"), do: gettext("WIDE6-1 (Wide area digipeater, 6 hops)")
  defp decode_wide_element("WIDE7-1"), do: gettext("WIDE7-1 (WIDE area digipeater, 7 hops)")
  defp decode_wide_element("WIDE1-2"), do: gettext("WIDE1-2 (Wide area digipeater, 1 hop, 2nd attempt)")
  defp decode_wide_element("WIDE2-2"), do: gettext("WIDE2-2 (Wide area digipeater, 2 hops, 2nd attempt)")
  defp decode_wide_element(element), do: gettext("WIDE digipeater (%{element})", element: element)

  defp decode_trace_element("TRACE1-1"), do: gettext("TRACE1-1 (Trace digipeater, 1 hop)")
  defp decode_trace_element("TRACE2-1"), do: gettext("TRACE2-1 (Trace digipeater, 2 hops)")
  defp decode_trace_element("TRACE3-1"), do: gettext("TRACE3-1 (Trace digipeater, 3 hops)")
  defp decode_trace_element("TRACE4-1"), do: gettext("TRACE4-1 (Trace digipeater, 4 hops)")
  defp decode_trace_element("TRACE5-1"), do: gettext("TRACE5-1 (Trace digipeater, 5 hops)")
  defp decode_trace_element("TRACE6-1"), do: gettext("TRACE6-1 (Trace digipeater, 6 hops)")
  defp decode_trace_element("TRACE7-1"), do: gettext("TRACE7-1 (Trace digipeater, 7 hops)")
  defp decode_trace_element(element), do: gettext("TRACE digipeater (%{element})", element: element)

  defp decode_relay_element("RELAY"), do: gettext("RELAY (Relay digipeater)")
  defp decode_relay_element("RELAY-1"), do: gettext("RELAY-1 (Relay digipeater, 1 hop)")
  defp decode_relay_element("RELAY-2"), do: gettext("RELAY-2 (Relay digipeater, 2 hops)")
  defp decode_relay_element(element), do: gettext("RELAY digipeater (%{element})", element: element)

  defp decode_tcpip_element("TCPIP"), do: gettext("TCPIP (Internet gateway)")
  defp decode_tcpip_element("TCPIP*"), do: gettext("TCPIP* (Internet gateway, no forward)")
  defp decode_tcpip_element(element), do: gettext("TCPIP gateway (%{element})", element: element)

  defp map_digipeater_row(row, locale) do
    case row do
      [digipeater, first_heard, last_heard, packet_count, longest_path_time, longest_distance_km] ->
        %{
          digipeater: digipeater || "",
          first_heard: first_heard,
          last_heard: last_heard,
          packet_count: packet_count || 0,
          longest_distance_km: longest_distance_km,
          longest_distance: if(longest_distance_km, do: format_distance(longest_distance_km, locale)),
          longest_path_time: longest_path_time
        }

      _ ->
        nil
    end
  end

  defp map_station_heard_row(row, locale) do
    case row do
      [station, first_heard, last_heard, packet_count, longest_path_time, longest_distance_km] ->
        %{
          station: station || "",
          first_heard: first_heard,
          last_heard: last_heard,
          packet_count: packet_count || 0,
          longest_distance_km: longest_distance_km,
          longest_distance: if(longest_distance_km, do: format_distance(longest_distance_km, locale)),
          longest_path_time: longest_path_time
        }

      _ ->
        nil
    end
  end
end
