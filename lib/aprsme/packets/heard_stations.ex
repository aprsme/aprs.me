defmodule Aprsme.Packets.HeardStations do
  @moduledoc """
  Maintains `digipeater_heard`, the read model behind "stations heard directly
  by <callsign>" on the info page: one row per digipeater (or igate), station
  and UTC day.

  The counts are additive, so `upsert/1` must only be given packets that were
  actually inserted, never replays.

  The longest distance is measured at ingest against the digipeater's position
  in `stations`. A digipeater that has not reported a position yet records no
  distance.
  """

  alias Aprsme.EncodingUtils
  alias Aprsme.Repo

  require Logger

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

  @doc "LATERAL subquery body picking the station that heard `p.path` directly."
  @spec first_used_hop_sql() :: String.t()
  def first_used_hop_sql, do: @first_used_hop

  @doc """
  The rows of `attrs_list` that can credit a station, reduced to the fields
  `upsert/1` needs: positioned packets with an RF path.
  """
  @spec entries([map()]) :: [map()]
  def entries(attrs_list) do
    for %{sender: sender, path: path, received_at: %DateTime{} = received_at} = attrs <- attrs_list,
        is_binary(sender) and is_binary(path) and path != "",
        lat = EncodingUtils.to_float(attrs[:lat]),
        lon = EncodingUtils.to_float(attrs[:lon]),
        is_number(lat) and is_number(lon) do
      %{sender: sender, path: path, received_at: received_at, lat: lat, lon: lon}
    end
  end

  @doc """
  Adds the packets to their digipeaters' daily rows. A failure is logged and
  skipped: a short count is cheap, a crashed writer is not.
  """
  @spec upsert([map()]) :: :ok
  def upsert(attrs_list) do
    case entries(attrs_list) do
      [] -> :ok
      entries -> run_upsert(entries)
    end
  rescue
    error ->
      Logger.warning("Heard-station upsert failed: #{inspect(error)}")
      :ok
  end

  @doc "Rebuilds the rows from every retained packet. Only valid on an empty table."
  @spec backfill(module()) :: :ok
  def backfill(repo) do
    _ = repo.query!(insert_sql("packets"), [], timeout: :infinity)
    :ok
  end

  defp run_upsert(entries) do
    source = "unnest($1::text[], $2::text[], $3::timestamp[], $4::float8[], $5::float8[])"

    params = [
      Enum.map(entries, & &1.sender),
      Enum.map(entries, & &1.path),
      Enum.map(entries, &DateTime.to_naive(&1.received_at)),
      Enum.map(entries, & &1.lat),
      Enum.map(entries, & &1.lon)
    ]

    case Repo.query(insert_sql(source), params) do
      {:ok, _} -> :ok
      {:error, error} -> Logger.warning("Heard-station upsert failed: #{inspect(error)}")
    end
  end

  # ORDER BY 1, 2, 3 so that two pods writing overlapping batches take the row
  # locks in one order and cannot deadlock.
  defp insert_sql(source) do
    columns = if source == "packets", do: "", else: "(sender, path, received_at, lat, lon)"

    """
    INSERT INTO digipeater_heard AS h
      (digipeater, station, day, first_heard, last_heard, packet_count, longest_km, longest_path_at)
    SELECT digipeater, station, received_at::date,
           min(received_at), max(received_at), count(*), max(km),
           (array_agg(received_at ORDER BY km DESC, received_at DESC) FILTER (WHERE km IS NOT NULL))[1]
    FROM (
      SELECT fh.hop AS digipeater, p.sender AS station, p.received_at,
             ST_Distance(
               ST_MakePoint(p.lon::float8, p.lat::float8)::geography,
               ST_MakePoint(s.lon, s.lat)::geography
             ) / 1000.0 AS km
      FROM #{source} AS p#{columns}
      CROSS JOIN LATERAL (#{@first_used_hop}) fh
      LEFT JOIN stations s ON s.sender = fh.hop
      WHERE fh.hop IS NOT NULL
        AND fh.hop IS DISTINCT FROM upper(p.sender::text)
        AND p.path !~ '^TCPIP'
        AND p.path !~ ',TCPIP'
        AND p.lat IS NOT NULL
        AND p.lon IS NOT NULL
    ) heard
    GROUP BY 1, 2, 3
    ORDER BY 1, 2, 3
    ON CONFLICT (digipeater, station, day) DO UPDATE SET
      first_heard = LEAST(h.first_heard, EXCLUDED.first_heard),
      last_heard = GREATEST(h.last_heard, EXCLUDED.last_heard),
      packet_count = h.packet_count + EXCLUDED.packet_count,
      longest_km = GREATEST(h.longest_km, EXCLUDED.longest_km),
      longest_path_at = CASE WHEN h.longest_km IS NULL OR EXCLUDED.longest_km >= h.longest_km
                             THEN COALESCE(EXCLUDED.longest_path_at, h.longest_path_at)
                             ELSE h.longest_path_at END
    """
  end
end
