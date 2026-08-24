defmodule Aprsme.Repo.Migrations.AddUpperSenderPatternIndex do
  use Ecto.Migration

  @moduledoc """
  `Aprsme.Packets.search_callsigns/2` filters recently heard stations with
  `upper(sender::text) LIKE 'PREFIX%'`.

  The database collation is `en_US.UTF-8`, so the existing
  `idx_packets_upper_sender` (a default-opclass btree on
  `(upper(sender::text), received_at DESC)`) cannot serve a `LIKE` prefix
  predicate — Postgres only uses a btree for `LIKE 'prefix%'` when the index
  opclass is `text_pattern_ops` or the collation is `C`. Without this index the
  search degrades to a sequential scan of every non-pruned partition.

  The index expression matches the query expression exactly
  (`upper(sender::text)`), which is required for expression-index matching.
  """

  @disable_ddl_transaction true
  @disable_migration_lock true

  @idx "idx_packets_upper_sender_pattern"

  def up do
    if Aprsme.Repo.config()[:pool] == Ecto.Adapters.SQL.Sandbox do
      # Sandbox does not support CONCURRENTLY. Build directly on the parent so
      # tests exercising the search still hit an index.
      execute("""
      CREATE INDEX IF NOT EXISTS #{@idx}
      ON packets (upper(sender::text) text_pattern_ops)
      """)
    else
      execute("""
      CREATE INDEX IF NOT EXISTS #{@idx}
      ON ONLY packets (upper(sender::text) text_pattern_ops)
      """)

      "SELECT inhrelid::regclass::text FROM pg_inherits WHERE inhparent = 'packets'::regclass"
      |> Aprsme.Repo.query!()
      |> Map.fetch!(:rows)
      |> List.flatten()
      |> Enum.each(&build_and_attach/1)
    end
  end

  def down do
    execute("DROP INDEX IF EXISTS #{@idx}")
  end

  defp build_and_attach(partition) do
    safe =
      partition
      |> String.trim("\"")
      |> String.replace(~r/[^a-zA-Z0-9_]/, "_")

    partition_idx = "#{safe}_upper_sender_pattern_idx"

    execute("""
    CREATE INDEX CONCURRENTLY IF NOT EXISTS #{partition_idx}
    ON #{partition} (upper(sender::text) text_pattern_ops)
    """)

    execute("ALTER INDEX #{@idx} ATTACH PARTITION #{partition_idx}")
  end
end
