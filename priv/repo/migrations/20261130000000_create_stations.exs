defmodule Aprsme.Repo.Migrations.CreateStations do
  use Ecto.Migration

  @moduledoc """
  One row per station, upserted at ingest. Callsign search, the weather
  badge and latest-position lookups read this table instead of scanning
  packet rows per sender.

  `sender` is stored uppercased: search normalizes input to uppercase and
  prefix lookups use the `sender text_pattern_ops` index directly.
  """

  def up do
    execute("SET LOCAL statement_timeout = '0'")

    execute("""
    CREATE TABLE stations (
      sender text PRIMARY KEY,
      base_callsign text,
      last_seen timestamptz NOT NULL,
      lat double precision,
      lon double precision,
      position_seen_at timestamptz,
      weather_seen_at timestamptz
    )
    """)

    # Backfill: latest row per sender for identity/recency, the station's own
    # positioned rows for location (mirroring Packets.upsert_stations/1), the newest weather row for weather recency.
    execute("""
    INSERT INTO stations (sender, base_callsign, last_seen, weather_seen_at)
    SELECT upper(sender::text),
           (array_agg(base_callsign ORDER BY received_at DESC))[1],
           max(received_at),
           max(received_at) FILTER (WHERE has_weather)
    FROM packets
    WHERE sender IS NOT NULL
    GROUP BY 1
    """)

    execute("""
    UPDATE stations s
    SET lat = p.lat, lon = p.lon, position_seen_at = p.received_at
    FROM (
      SELECT DISTINCT ON (upper(sender::text))
             upper(sender::text) AS usender, lat, lon, received_at
      FROM packets
      WHERE lat IS NOT NULL AND lon IS NOT NULL
        -- An object or item carries the object's position, not the
        -- station's, and no-GPS-fix defaults are never plotted.
        AND is_object IS NOT TRUE AND is_item IS NOT TRUE
        AND NOT (lat = 50 AND lon = -3) AND NOT (lat = 0 AND lon = 0)
      ORDER BY usender, received_at DESC
    ) p
    WHERE s.sender = p.usender
    """)

    execute("CREATE INDEX stations_sender_pattern_idx ON stations (sender text_pattern_ops)")
    # Serves the search window filter and the retention prune.
    execute("CREATE INDEX stations_last_seen_idx ON stations (last_seen)")
  end

  def down do
    execute("DROP TABLE IF EXISTS stations")
  end
end
