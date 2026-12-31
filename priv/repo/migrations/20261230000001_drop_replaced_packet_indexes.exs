defmodule Aprsme.Repo.Migrations.DropReplacedPacketIndexes do
  use Ecto.Migration

  @moduledoc """
  Drops the two sender indexes merged by the previous migration, and
  `idx_packets_base_callsign_time`, whose only reader
  (`Aprsme.Packets.get_other_ssids/1`) now matches on `upper(sender)`.

  PostgreSQL cannot drop a partitioned index concurrently. The drops are
  catalog-only once granted but need ACCESS EXCLUSIVE on `packets` and every
  partition, so `lock_timeout` makes the migration fail and retry instead of
  queueing ingest behind a slow reader.
  """

  def up do
    execute("SET LOCAL lock_timeout = '5s'")
    execute("DROP INDEX IF EXISTS idx_packets_upper_sender")
    execute("DROP INDEX IF EXISTS idx_packets_upper_sender_pattern")
    execute("DROP INDEX IF EXISTS idx_packets_base_callsign_time")
  end

  # Rollback only: building on the parent blocks writes while it runs.
  def down do
    execute(
      "CREATE INDEX IF NOT EXISTS idx_packets_upper_sender ON packets (upper(sender::text), received_at DESC)"
    )

    execute(
      "CREATE INDEX IF NOT EXISTS idx_packets_upper_sender_pattern ON packets (upper(sender::text) text_pattern_ops)"
    )

    execute(
      "CREATE INDEX IF NOT EXISTS idx_packets_base_callsign_time ON packets (base_callsign, received_at DESC)"
    )
  end
end
