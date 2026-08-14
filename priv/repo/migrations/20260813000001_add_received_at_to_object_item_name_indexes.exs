defmodule Aprsme.Repo.Migrations.AddReceivedAtToObjectItemNameIndexes do
  use Ecto.Migration

  @moduledoc """
  `Aprsme.Packets.PreparedQueries.get_latest_packet_for_callsign/1` filters on
  `upper(sender) OR upper(object_name) OR upper(item_name)` and orders by a
  has-position CASE expression followed by `received_at DESC`, then takes
  `LIMIT 1`. The sender index (`idx_packets_upper_sender`) already carries a
  trailing `received_at DESC` column so that branch of the OR can be
  satisfied by a single ordered index scan; `idx_packets_upper_object_name`
  and `idx_packets_upper_item_name` (added in
  `20260512173957_add_object_name_and_item_name_indexes.exs`) only index
  `upper(object_name)`/`upper(item_name)`, so those branches still require a
  bitmap scan plus an in-memory sort. This migration brings them in line
  with the sender index shape.

  The old single-column partial indexes are dropped since the new composite
  indexes already satisfy any query whose only predicate is
  `upper(object_name) = ...` / `upper(item_name) = ...` (leading-column
  usage), so keeping both would just double write/maintenance overhead.
  """

  @disable_ddl_transaction true
  @disable_migration_lock true

  @old_object_idx "idx_packets_upper_object_name"
  @old_item_idx "idx_packets_upper_item_name"
  @new_object_idx "idx_packets_upper_object_name_received_at"
  @new_item_idx "idx_packets_upper_item_name_received_at"

  def up do
    if Aprsme.Repo.config()[:pool] == Ecto.Adapters.SQL.Sandbox do
      # Test env (Sandbox does not support CONCURRENTLY). Build directly on parent
      # so tests that exercise these queries still hit an index.
      execute("""
      CREATE INDEX IF NOT EXISTS #{@new_object_idx}
      ON packets (upper(object_name), received_at DESC)
      WHERE object_name IS NOT NULL
      """)

      execute("""
      CREATE INDEX IF NOT EXISTS #{@new_item_idx}
      ON packets (upper(item_name), received_at DESC)
      WHERE item_name IS NOT NULL
      """)
    else
      # Production path: build per-partition CONCURRENTLY, then ATTACH to parent.
      execute("""
      CREATE INDEX IF NOT EXISTS #{@new_object_idx}
      ON ONLY packets (upper(object_name), received_at DESC)
      WHERE object_name IS NOT NULL
      """)

      execute("""
      CREATE INDEX IF NOT EXISTS #{@new_item_idx}
      ON ONLY packets (upper(item_name), received_at DESC)
      WHERE item_name IS NOT NULL
      """)

      partitions =
        Aprsme.Repo.query!("""
        SELECT inhrelid::regclass::text
        FROM pg_inherits
        WHERE inhparent = 'packets'::regclass
        """).rows
        |> List.flatten()

      Enum.each(partitions, &build_and_attach/1)
    end

    execute("DROP INDEX IF EXISTS #{@old_object_idx}")
    execute("DROP INDEX IF EXISTS #{@old_item_idx}")
  end

  def down do
    execute("""
    CREATE INDEX CONCURRENTLY IF NOT EXISTS #{@old_object_idx}
    ON packets (upper(object_name))
    WHERE object_name IS NOT NULL
    """)

    execute("""
    CREATE INDEX CONCURRENTLY IF NOT EXISTS #{@old_item_idx}
    ON packets (upper(item_name))
    WHERE item_name IS NOT NULL
    """)

    execute("DROP INDEX IF EXISTS #{@new_object_idx}")
    execute("DROP INDEX IF EXISTS #{@new_item_idx}")
  end

  defp build_and_attach(partition) do
    partition_unquoted = String.trim(partition, "\"")
    safe = String.replace(partition_unquoted, ~r/[^a-zA-Z0-9_]/, "_")
    object_idx = "#{safe}_upper_object_name_received_at_idx"
    item_idx = "#{safe}_upper_item_name_received_at_idx"

    execute("""
    CREATE INDEX CONCURRENTLY IF NOT EXISTS #{object_idx}
    ON #{partition} (upper(object_name), received_at DESC)
    WHERE object_name IS NOT NULL
    """)

    execute("""
    CREATE INDEX CONCURRENTLY IF NOT EXISTS #{item_idx}
    ON #{partition} (upper(item_name), received_at DESC)
    WHERE item_name IS NOT NULL
    """)

    execute("ALTER INDEX #{@new_object_idx} ATTACH PARTITION #{object_idx}")
    execute("ALTER INDEX #{@new_item_idx} ATTACH PARTITION #{item_idx}")
  end
end
