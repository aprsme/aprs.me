defmodule Aprsme.Repo.Migrations.StationsHotUpdates do
  use Ecto.Migration

  @moduledoc """
  Lets `Aprsme.Packets.upsert_stations/1` update rows in place (HOT).

  Every ingest batch changes `last_seen`. With `stations_last_seen_idx` on
  that column each update had to add an index entry, and the default
  fillfactor of 100 left no room on the page for the new row version. On d,
  2026-12-08: 75.3 million updates of a 66,444-row, 8 MB table were 8.3% HOT,
  the index had grown to 78 MB with 956 scans, and the statement had written
  38 GB of WAL.

  The two readers of `last_seen` (the callsign search window in
  `Packets.search_callsigns/2` and the retention prune in
  `PartitionManager`) scan the 8 MB heap instead.

  `VACUUM FULL` rewrites the table so existing pages get the new fillfactor.
  It holds an exclusive lock for the rewrite, under 1 second at 8 MB.
  """

  # VACUUM cannot run inside a transaction block.
  @disable_ddl_transaction true
  @disable_migration_lock true

  def up do
    execute("DROP INDEX IF EXISTS stations_last_seen_idx")
    execute("ALTER TABLE stations SET (fillfactor = 70)")

    # The test Sandbox wraps every statement in a transaction, and the test
    # table is empty, so there is nothing to rewrite there.
    if Aprsme.Repo.config()[:pool] != Ecto.Adapters.SQL.Sandbox do
      execute("VACUUM FULL stations")
    end
  end

  def down do
    execute("ALTER TABLE stations RESET (fillfactor)")
    execute("CREATE INDEX IF NOT EXISTS stations_last_seen_idx ON stations (last_seen)")
  end
end
