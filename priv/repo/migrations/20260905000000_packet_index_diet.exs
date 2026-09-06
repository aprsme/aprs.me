defmodule Aprsme.Repo.Migrations.PacketIndexDiet do
  use Ecto.Migration

  @moduledoc """
  Cuts the `packets` index set from 36 to 8 and makes every remaining B-tree
  append-only.

  Two problems are fixed here.

  1. **The primary key had a random leading column.** `id` is the first 16
     bytes of SHA-256(raw_packet), so every insert landed on a random leaf of
     an 800 MB B-tree, dirtying pages spread across the whole index and
     producing most of the ~160 GB/day of WAL (407 M full-page images in 11
     days). The same unique key ordered as `(received_at, id)` is append-only.
     `ON CONFLICT (id, received_at)` still infers it — arbiter inference
     matches on the column set, not its order — and
     `ORDER BY received_at DESC, id DESC` (the map pagination cursor) becomes
     an index-ordered scan. `ADD CONSTRAINT ... USING INDEX` does not exist
     for partitioned tables, so the table ends up with a unique index rather
     than a formal primary key. Ecto does not need the constraint;
     `packets_preserved` keeps its own unique index on `id`.

  2. **25 of the 36 indexes were never scanned** (0-8 scans over two days of
     production traffic) while holding ~10.1 GB of the 14.2 GB of index space
     and being maintained on every one of the ~8 M daily inserts. They are
     dropped. `Aprsme.Packets.PreparedQueries`, `Aprsme.Packets`,
     `AprsmeWeb.MapLive.PacketUtils` and `AprsmeWeb.InfoLive.Show` were
     retargeted at the survivors first.

  Kept: `idx_packets_upper_sender`, `idx_packets_upper_sender_pattern`,
  `idx_packets_base_callsign_time`, `idx_packets_location` (partial GiST),
  `idx_packets_upper_object_name_received_at`,
  `idx_packets_upper_item_name_received_at`. Added:
  `packets_received_at_id_uidx` and `idx_packets_weather_location` (partial
  GiST for the nearby-weather query, which previously read ~100 k tuples per
  call through `idx_packets_has_weather_time`).

  Partitions created later by `Aprsme.PartitionManager` inherit the parent's
  index set automatically.

  This migration is re-runnable. It holds no migration lock and runs for hours,
  so an interrupted attempt (statement timeout, evicted pod) leaves no
  `schema_migrations` row and Ecto starts `up/0` again from the top. The index
  DDL is guarded with `IF NOT EXISTS`/`IF EXISTS`, and `Aprsme.PartitionedIndex`
  skips any partition that already has a child index attached to the parent —
  including the ones PostgreSQL attached itself for partitions
  `Aprsme.PartitionManager` created after the first attempt — and rebuilds
  invalid leftovers from a killed `CREATE INDEX CONCURRENTLY`.

  There is deliberately no `SET statement_timeout` here. `@disable_ddl_transaction`
  means `SET LOCAL` would have no transaction to scope it to, and a plain `SET`
  would leave `statement_timeout` altered on a connection that can go back to
  the pool. `Aprsme.Release.migrate/0` already raises the migration session's
  timeout to `MIGRATION_TIMEOUT` (2 h by default) before running migrations.

  ## Lock budget

  The two new indexes are built one partition at a time with
  `CREATE INDEX CONCURRENTLY` (`Aprsme.PartitionedIndex`), so the hours-long
  part of this migration never blocks ingest. The teardown does not have that
  property: `ALTER TABLE ... DROP CONSTRAINT` plus 29 `DROP INDEX` statements
  each take `ACCESS EXCLUSIVE` on `packets` and — since the indexes are
  partitioned — on every partition of the tree.

  Each statement is catalog-only (no heap or index rewrite), so it holds the
  lock for milliseconds once granted. The *wait* is unbounded: the request
  queues behind any transaction touching the table, and while it waits every
  arriving insert queues behind it, so the stall is as long as the slowest
  overlapping transaction and repeats for all 30 statements. `PacketProducer`
  buffers 1000 packets and then drops the oldest, so a long enough stall drops
  packets rather than applying backpressure to APRS-IS.

  Run the drop phase in a maintenance or low-traffic window, or with an
  explicitly accepted packet-drop budget. Do not treat the buffer as a
  guarantee.

  `DROP INDEX CONCURRENTLY` is not an alternative: PostgreSQL rejects it for
  partitioned indexes (`cannot drop partitioned index concurrently`) and refuses
  to drop an attached child index on its own (`cannot drop index ... because
  index ... requires it`), so the cascaded per-partition drops cannot be made
  concurrent.
  """

  @disable_ddl_transaction true
  @disable_migration_lock true

  alias Aprsme.PartitionedIndex

  @unique_index "packets_received_at_id_uidx"
  @weather_index "idx_packets_weather_location"

  @unique_child %{
    parent: @unique_index,
    suffix: "received_at_id_uidx",
    definition: "(received_at, id)",
    unique: true
  }

  @weather_child %{
    parent: @weather_index,
    suffix: "weather_location_gist_idx",
    definition: "USING gist (location) WHERE has_weather = true"
  }

  @dropped_indexes [
    "idx_packets_base_callsign_pattern",
    "idx_packets_base_callsign_trgm",
    "idx_packets_data_gin",
    "idx_packets_datatype_sender_time",
    "idx_packets_device_identifier",
    "idx_packets_device_received",
    "idx_packets_digipeater",
    "idx_packets_has_weather",
    "idx_packets_has_weather_time",
    "idx_packets_location_geography",
    "idx_packets_path_pattern",
    "idx_packets_path_trgm",
    "idx_packets_position_time",
    "idx_packets_positioned",
    "idx_packets_received_desc",
    "idx_packets_region",
    "idx_packets_region_data_type",
    "idx_packets_region_position",
    "idx_packets_region_position_time",
    "idx_packets_region_received",
    "idx_packets_sender_position",
    "idx_packets_sender_received",
    "idx_packets_sender_trgm",
    "idx_packets_sender_weather_lookup",
    "idx_packets_spatial_temporal",
    "idx_packets_stations_heard",
    "idx_packets_symbol_time",
    "idx_packets_upper_base_callsign",
    "idx_packets_weather"
  ]

  # Definitions as PostgreSQL rendered them before the drop, so `down/0`
  # restores the exact previous index set.
  @restored_indexes [
    {"idx_packets_base_callsign_pattern", ~S"USING btree (base_callsign text_pattern_ops)"},
    {"idx_packets_base_callsign_trgm",
     ~S"USING gin (base_callsign gin_trgm_ops) WHERE (base_callsign IS NOT NULL)"},
    {"idx_packets_data_gin",
     ~S"USING gin (data) WHERE ((data IS NOT NULL) AND (data <> '{}'::jsonb))"},
    {"idx_packets_datatype_sender_time", ~S"USING btree (data_type, sender, received_at DESC)"},
    {"idx_packets_device_identifier",
     ~S"USING btree (device_identifier) WHERE (device_identifier IS NOT NULL)"},
    {"idx_packets_device_received",
     ~S"USING btree (device_identifier, received_at) WHERE (device_identifier IS NOT NULL)"},
    {"idx_packets_digipeater",
     ~S"USING btree (sender, received_at DESC) WHERE (location IS NOT NULL)"},
    {"idx_packets_has_weather",
     ~S"USING btree (has_weather, sender, received_at DESC) WHERE (has_weather = true)"},
    {"idx_packets_has_weather_time",
     ~S"USING btree (has_weather, received_at DESC) WHERE (has_weather = true)"},
    {"idx_packets_location_geography", ~S"USING gist (((location)::geography))"},
    {"idx_packets_path_pattern",
     ~S"USING btree (path text_pattern_ops) WHERE ((path IS NOT NULL) AND (path <> ''::text))"},
    {"idx_packets_path_trgm",
     ~S"""
     USING gin (path gin_trgm_ops)
     WHERE ((path IS NOT NULL) AND (path <> ''::text) AND (path !~ '^TCPIP'::text) AND (path !~
     ',TCPIP'::text))
     """},
    {"idx_packets_position_time",
     ~S"USING btree (has_position, received_at DESC) WHERE (has_position = true)"},
    {"idx_packets_positioned",
     ~S"USING btree (received_at DESC, lat, lon, sender) WHERE (has_position = true)"},
    {"idx_packets_received_desc", ~S"USING btree (received_at DESC)"},
    {"idx_packets_region", ~S"USING btree (region)"},
    {"idx_packets_region_data_type", ~S"USING btree (region, data_type, received_at)"},
    {"idx_packets_region_position", ~S"USING btree (region, has_position, received_at)"},
    {"idx_packets_region_position_time",
     ~S"""
     USING btree (region, has_position, received_at DESC)
     WHERE ((has_position = true) AND (region IS NOT NULL))
     """},
    {"idx_packets_region_received", ~S"USING btree (region, received_at)"},
    {"idx_packets_sender_position",
     ~S"USING btree (sender, received_at DESC) WHERE ((lat IS NOT NULL) AND (lon IS NOT NULL))"},
    {"idx_packets_sender_received", ~S"USING btree (sender, received_at DESC)"},
    {"idx_packets_sender_trgm", ~S"USING gin (sender gin_trgm_ops) WHERE (sender IS NOT NULL)"},
    {"idx_packets_sender_weather_lookup",
     ~S"""
     USING btree (upper((sender)::text), received_at DESC) INCLUDE (data_type, symbol_table_id, symbol_code)
     WHERE (((data_type)::text = 'weather'::text) OR (((symbol_table_id)::text = '/'::text) AND
     ((symbol_code)::text = '_'::text)) OR (((symbol_table_id)::text = '\'::text) AND
     ((symbol_code)::text = '_'::text)))
     """},
    {"idx_packets_spatial_temporal",
     ~S"USING btree (received_at DESC, base_callsign) WHERE (has_position = true)"},
    {"idx_packets_stations_heard",
     ~S"""
     USING btree (received_at DESC, sender, lat, lon)
     WHERE ((path IS NOT NULL) AND (path <> ''::text) AND (path !~ '^TCPIP'::text) AND (path !~
     ',TCPIP'::text) AND (lat IS NOT NULL) AND (lon IS NOT NULL))
     """},
    {"idx_packets_symbol_time", ~S"USING btree (symbol_table_id, symbol_code, received_at)"},
    {"idx_packets_upper_base_callsign", ~S"USING btree (upper((base_callsign)::text))"},
    {"idx_packets_weather",
     ~S"""
     USING btree (sender, received_at DESC)
     WHERE ((temperature IS NOT NULL) OR (humidity IS NOT NULL) OR (pressure IS NOT NULL) OR (wind_speed
     IS NOT NULL) OR (wind_direction IS NOT NULL) OR (rain_1h IS NOT NULL))
     """}
  ]

  def up do
    if sandbox?() do
      # CONCURRENTLY is not available inside the test sandbox transaction.
      # Building on the parent cascades to every existing partition.
      execute("CREATE UNIQUE INDEX IF NOT EXISTS #{@unique_index} ON packets (received_at, id)")

      execute(
        "CREATE INDEX IF NOT EXISTS #{@weather_index} ON packets USING gist (location) WHERE has_weather = true"
      )
    else
      execute(
        "CREATE UNIQUE INDEX IF NOT EXISTS #{@unique_index} ON ONLY packets (received_at, id)"
      )

      execute(
        "CREATE INDEX IF NOT EXISTS #{@weather_index} ON ONLY packets USING gist (location) WHERE has_weather = true"
      )

      # `execute/1` only queues DDL; `PartitionedIndex` runs its statements
      # immediately and reads the catalogs, so the parent indexes above have to
      # be in place first.
      flush()

      for partition <- PartitionedIndex.partitions(repo(), "packets") do
        PartitionedIndex.ensure_attached(repo(), partition, @unique_child)
        PartitionedIndex.ensure_attached(repo(), partition, @weather_child)
      end
    end

    # Only drop the old arbiter once its replacement is attached everywhere.
    execute("ALTER TABLE packets DROP CONSTRAINT IF EXISTS packets_pkey")

    for index <- @dropped_indexes do
      execute("DROP INDEX IF EXISTS #{index}")
    end
  end

  def down do
    for {name, definition} <- @restored_indexes do
      execute("CREATE INDEX IF NOT EXISTS #{name} ON packets #{definition}")
    end

    execute("ALTER TABLE packets ADD PRIMARY KEY (id, received_at)")
    execute("DROP INDEX IF EXISTS #{@weather_index}")
    execute("DROP INDEX IF EXISTS #{@unique_index}")
  end

  # Branches on the pool of the repo actually running the migration, so the
  # concurrent path can be exercised in CI: `Aprsme.PacketIndexDietMigrationTest`
  # runs `up/0` through `Aprsme.ScratchRepo` (normal pool, scratch `search_path`)
  # and `Aprsme.PartitionedIndexTest` covers the per-partition helper directly.
  # `Ecto.Repo.in_transaction?/0` cannot stand in for this check — it reports
  # false inside the sandbox transaction by design.
  defp sandbox?, do: repo().config()[:pool] == Ecto.Adapters.SQL.Sandbox
end
