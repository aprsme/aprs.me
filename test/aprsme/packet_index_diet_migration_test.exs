defmodule Aprsme.PacketIndexDietMigrationTest do
  @moduledoc """
  Runs the production branch of `20260905000000_packet_index_diet.exs` — `ON ONLY`
  parent indexes, per-partition `CREATE INDEX CONCURRENTLY`, `ATTACH PARTITION`,
  then the primary-key drop — against a scratch schema through
  `Aprsme.ScratchRepo`.

  Nothing else executes that branch: the migration picks it from the pool of the
  repo running it, and both `mix test`'s sandbox and the `mix ecto.migrate` that
  prepares the test database report `Ecto.Adapters.SQL.Sandbox`.

  The migration runs for hours in production with `@disable_migration_lock`, so
  an interrupted attempt leaves no `schema_migrations` row and Ecto starts it
  again from the top. That retry is asserted here, including the case where new
  partitions (which PostgreSQL attaches its own child indexes to) showed up in
  between.
  """
  # async: false — runs migration DDL against the shared schema and asserts on the
  # resulting index set.
  use ExUnit.Case, async: false

  alias Aprsme.ScratchRepo
  alias Ecto.Adapters.SQL.Sandbox

  @moduletag :migration

  @migration_file "priv/repo/migrations/20260905000000_packet_index_diet.exs"
  @migration Aprsme.Repo.Migrations.PacketIndexDiet
  @version 20_260_905_000_000

  @unique_index "packets_received_at_id_uidx"
  @weather_index "idx_packets_weather_location"

  setup do
    Code.require_file(@migration_file)

    drop_scratch_schema()
    start_supervised!(ScratchRepo)
    ScratchRepo.query!("CREATE SCHEMA #{ScratchRepo.schema()}")

    on_exit(&drop_scratch_schema/0)

    :ok
  end

  test "builds a child index per partition, attaches it, drops the primary key, and re-runs cleanly" do
    # `location` is a plain `point` rather than PostGIS `geometry`: the geometry
    # GiST operator class lives in `public`, which is kept out of the scratch
    # search path so the migration's `DROP INDEX` statements cannot reach the
    # real indexes.
    ScratchRepo.query!("""
    CREATE TABLE packets (
      id uuid NOT NULL,
      received_at timestamptz NOT NULL,
      has_weather boolean NOT NULL DEFAULT false,
      location point,
      CONSTRAINT packets_pkey PRIMARY KEY (id, received_at)
    ) PARTITION BY RANGE (received_at)
    """)

    add_partition("packets_probe_a", "2026-01-01", "2026-01-02")
    add_partition("packets_probe_b", "2026-01-02", "2026-01-03")

    assert :ok = migrate()

    assert child_indexes(@unique_index) == [
             "packets_probe_a_received_at_id_uidx",
             "packets_probe_b_received_at_id_uidx"
           ]

    assert child_indexes(@weather_index) == [
             "packets_probe_a_weather_location_gist_idx",
             "packets_probe_b_weather_location_gist_idx"
           ]

    # A parent index built `ON ONLY` stays invalid, and unused by the planner,
    # until the last child is attached.
    assert valid_index?(@unique_index)
    assert valid_index?(@weather_index)
    refute primary_key?()

    # An interrupted run records no version, so Ecto re-runs all of the above.
    assert :ok = retry_migration()

    assert length(child_indexes(@unique_index)) == 2
    assert length(child_indexes(@weather_index)) == 2

    # PartitionManager keeps creating partitions while the build runs, and
    # PostgreSQL attaches its own child indexes to those. A retry has to
    # tolerate them rather than attach a second index to the same partition.
    add_partition("packets_probe_c", "2026-01-03", "2026-01-04")

    assert :ok = retry_migration()

    assert length(child_indexes(@unique_index)) == 3
    assert length(child_indexes(@weather_index)) == 3
    assert valid_index?(@unique_index)
    assert valid_index?(@weather_index)
  end

  defp migrate, do: Ecto.Migrator.up(ScratchRepo, @version, @migration, log: false)

  # Simulates the crash: the migration ran (partly or fully) but no
  # `schema_migrations` row was written, so Ecto runs `up/0` again.
  defp retry_migration do
    ScratchRepo.query!("DELETE FROM schema_migrations WHERE version = $1", [@version])
    migrate()
  end

  defp add_partition(partition, from, to) do
    ScratchRepo.query!("""
    CREATE TABLE #{partition} PARTITION OF packets
    FOR VALUES FROM ('#{from}') TO ('#{to}')
    """)
  end

  defp child_indexes(parent) do
    %{rows: rows} =
      ScratchRepo.query!(
        """
        SELECT child.relname
        FROM pg_inherits
        JOIN pg_class AS child ON child.oid = pg_inherits.inhrelid
        WHERE pg_inherits.inhparent = to_regclass($1)
        ORDER BY child.relname
        """,
        [parent]
      )

    List.flatten(rows)
  end

  defp valid_index?(index) do
    %{rows: [[valid]]} =
      ScratchRepo.query!("SELECT indisvalid FROM pg_index WHERE indexrelid = to_regclass($1)", [index])

    valid
  end

  defp primary_key? do
    %{rows: rows} =
      ScratchRepo.query!("""
      SELECT conname
      FROM pg_constraint
      WHERE conrelid = to_regclass('packets')
        AND contype = 'p'
      """)

    rows != []
  end

  # The scratch schema outlives ScratchRepo's connections, so it is dropped
  # through the sandbox pool instead.
  defp drop_scratch_schema do
    Sandbox.unboxed_run(Aprsme.Repo, fn ->
      Aprsme.Repo.query!("DROP SCHEMA IF EXISTS #{ScratchRepo.schema()} CASCADE")
    end)
  end
end
