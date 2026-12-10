defmodule Aprsme.Repo.Migrations.DropWeatherPacketScanIndex do
  use Ecto.Migration

  @moduledoc """
  Drops the partial packet GiST index used only by the pre-snapshot
  nearby-weather scan.

  PostgreSQL cannot drop a partitioned index concurrently. This statement is
  catalog-only once granted, but it needs ACCESS EXCLUSIVE on `packets` and
  every partition and can otherwise queue hot ingest behind an unrelated slow
  reader. `lock_timeout` makes the migration fail and retry instead of
  stalling writes; keeping the drop outside the backfill migration means the
  retry never repeats the table scan.
  """

  def up do
    execute("SET LOCAL lock_timeout = '5s'")
    execute("DROP INDEX IF EXISTS idx_packets_weather_location")
  end

  def down do
    execute("""
    CREATE INDEX IF NOT EXISTS idx_packets_weather_location
    ON packets USING gist (location)
    WHERE has_weather = true
    """)
  end
end
