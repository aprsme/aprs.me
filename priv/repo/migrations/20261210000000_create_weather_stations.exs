defmodule Aprsme.Repo.Migrations.CreateWeatherStations do
  use Ecto.Migration

  @moduledoc """
  One row per base callsign carrying that callsign's newest positioned weather
  packet. `PreparedQueries.get_nearby_weather_stations/4` reads this table
  instead of re-deduplicating every weather packet inside the search radius.

  Production measurements on 2026-12-10 (Dallas, six-hour window): the packet
  scan took 184 ms at a 100 mile radius and 492 ms at 1000 miles, with most of
  the time split between the append-only `received_at` bitmap and a wide
  `DISTINCT ON` sort. A 3,710-row snapshot copy returned the identical 46-row
  100-mile result in 0.3 ms.

  `received_at` is deliberately not indexed: it changes on every weather
  upsert, and the whole table is only a few thousand rows. `base_callsign` is
  immutable for a row and fixed weather stations usually update without
  changing `location`, so fillfactor 70 leaves room for HOT updates.

  `idx_packets_weather_location` existed only for the old packet scan. It is
  dropped separately so this long backfill never shares a transaction with the
  ACCESS EXCLUSIVE lock that dropping a partitioned index requires.
  """

  def up do
    execute("SET LOCAL statement_timeout = '0'")

    execute("""
    CREATE TABLE weather_stations (
      base_callsign varchar PRIMARY KEY,
      sender varchar,
      received_at timestamp NOT NULL,
      location geometry NOT NULL,
      temperature float8,
      humidity float8,
      pressure float8,
      wind_speed float8,
      wind_direction integer,
      wind_gust float8,
      rain_1h float8,
      rain_24h float8,
      rain_since_midnight float8,
      symbol_table_id varchar,
      symbol_code varchar,
      comment text
    ) WITH (fillfactor = 70)
    """)

    # Backfill the newest positioned weather packet for each base callsign. A
    # full scan is deliberately boring here: it does not depend on `stations`,
    # whose live upserts are allowed to fail soft.
    execute("""
    INSERT INTO weather_stations (
      base_callsign, sender, received_at, location,
      temperature, humidity, pressure, wind_speed, wind_direction, wind_gust,
      rain_1h, rain_24h, rain_since_midnight, symbol_table_id, symbol_code, comment
    )
    SELECT DISTINCT ON (base_callsign)
      base_callsign, sender, received_at, location,
      temperature, humidity, pressure, wind_speed, wind_direction, wind_gust,
      rain_1h, rain_24h, rain_since_midnight, symbol_table_id, symbol_code, comment
    FROM packets
    WHERE has_weather = true
      AND has_position = true
      AND base_callsign IS NOT NULL
      AND location IS NOT NULL
    ORDER BY base_callsign, received_at DESC
    """)

    execute(
      "CREATE INDEX weather_stations_location_idx ON weather_stations USING gist (location)"
    )

    execute("ANALYZE weather_stations")
  end

  def down do
    execute("DROP TABLE IF EXISTS weather_stations")
  end
end
