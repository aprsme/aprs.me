defmodule Aprsme.Repo.Migrations.MergePacketSenderIndexes do
  use Ecto.Migration

  @moduledoc """
  Builds one `(upper(sender) text_pattern_ops, received_at DESC)` index to
  replace both sender indexes on `packets`. The pattern operator class serves
  `=` as well as `LIKE 'PREFIX%'`, and every index ordered by callsign costs a
  full-page write per touched page after each checkpoint.

  Built partition by partition with `CREATE INDEX CONCURRENTLY`, so ingest is
  never blocked, and re-runnable after an interrupted attempt (see
  `Aprsme.PartitionedIndex`). The replaced indexes are dropped by the next
  migration, so retrying that drop never repeats this build.
  """

  @disable_ddl_transaction true
  @disable_migration_lock true

  alias Aprsme.PartitionedIndex

  @index "idx_packets_upper_sender_pattern_time"
  @definition "(upper(sender::text) text_pattern_ops, received_at DESC)"

  def up do
    # CONCURRENTLY is not available inside the test sandbox transaction.
    if repo().config()[:pool] == Ecto.Adapters.SQL.Sandbox do
      execute("CREATE INDEX IF NOT EXISTS #{@index} ON packets #{@definition}")
    else
      execute("CREATE INDEX IF NOT EXISTS #{@index} ON ONLY packets #{@definition}")
      flush()

      child = %{parent: @index, suffix: "upper_sender_pattern_time_idx", definition: @definition}

      for partition <- PartitionedIndex.partitions(repo(), "packets") do
        PartitionedIndex.ensure_attached(repo(), partition, child)
      end
    end
  end

  def down do
    execute("DROP INDEX IF EXISTS #{@index}")
  end
end
