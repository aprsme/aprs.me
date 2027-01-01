defmodule Aprsme.Repo.Migrations.CreateDigipeaterHeard do
  use Ecto.Migration

  @moduledoc """
  One row per digipeater, station and day, maintained at ingest by
  `Aprsme.Packets.HeardStations`. The info page's "stations heard directly by"
  section reads it instead of scanning every retained packet's path, which took
  up to 11.8 seconds on d.

  Backfilled from the retained packets. Distances use each digipeater's current
  position in `stations`.
  """

  def up do
    execute("SET LOCAL statement_timeout = '0'")

    execute("""
    CREATE TABLE digipeater_heard (
      digipeater text NOT NULL,
      station text NOT NULL,
      day date NOT NULL,
      first_heard timestamp NOT NULL,
      last_heard timestamp NOT NULL,
      packet_count bigint NOT NULL,
      longest_km double precision,
      longest_path_at timestamp,
      PRIMARY KEY (digipeater, station, day)
    ) WITH (fillfactor = 70)
    """)

    flush()
    Aprsme.Packets.HeardStations.backfill(repo())
    execute("ANALYZE digipeater_heard")
  end

  def down do
    execute("DROP TABLE IF EXISTS digipeater_heard")
  end
end
