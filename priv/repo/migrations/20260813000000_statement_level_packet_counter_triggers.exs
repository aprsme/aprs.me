defmodule Aprsme.Repo.Migrations.StatementLevelPacketCounterTriggers do
  use Ecto.Migration

  @moduledoc """
  Replaces the FOR EACH ROW packet_counters triggers with FOR EACH STATEMENT
  triggers driven by transition tables (`REFERENCING NEW/OLD TABLE`).

  The row-level triggers introduced in
  `20260726000002_replace_packet_count_sequence.exs` fire once per inserted
  or deleted row and each execution serializes on the single
  `packet_counters` row via `UPDATE ... WHERE counter_type = 'total_packets'`.
  With `Aprsme.PacketConsumer` batching many rows per `Repo.insert_all/3`
  call across a multi-consumer GenStage pool, this means N row-lock
  acquisitions on that one counter row per batch, across every concurrent
  consumer — a real contention/deadlock surface under sustained ingestion.

  Statement-level triggers with transition tables (supported on partitioned
  tables since PostgreSQL 13; this project runs PostgreSQL 17) fire exactly
  once per DML statement and can aggregate the affected-row count via
  `SELECT COUNT(*) FROM new_rows` / `old_rows`, so a single `insert_all`
  batch of any size now performs exactly one counter UPDATE instead of one
  per row. Exactness is preserved: `new_rows` only contains rows that were
  actually inserted (e.g. `ON CONFLICT DO NOTHING` skips are excluded, same
  as the row-level trigger's behavior).
  """

  def up do
    execute("DROP TRIGGER IF EXISTS packet_insert_counter ON packets")
    execute("DROP TRIGGER IF EXISTS packet_delete_counter ON packets")

    execute("""
    CREATE OR REPLACE FUNCTION increment_packet_counter_stmt()
    RETURNS TRIGGER AS $$
    BEGIN
      UPDATE packet_counters
      SET count = count + (SELECT COUNT(*) FROM new_rows),
          updated_at = NOW()
      WHERE counter_type = 'total_packets';
      RETURN NULL;
    END;
    $$ LANGUAGE plpgsql
    """)

    execute("""
    CREATE OR REPLACE FUNCTION decrement_packet_counter_stmt()
    RETURNS TRIGGER AS $$
    BEGIN
      UPDATE packet_counters
      SET count = GREATEST(0, count - (SELECT COUNT(*) FROM old_rows)),
          updated_at = NOW()
      WHERE counter_type = 'total_packets';
      RETURN NULL;
    END;
    $$ LANGUAGE plpgsql
    """)

    execute("""
    CREATE TRIGGER packet_insert_counter_stmt
    AFTER INSERT ON packets
    REFERENCING NEW TABLE AS new_rows
    FOR EACH STATEMENT
    EXECUTE FUNCTION increment_packet_counter_stmt()
    """)

    execute("""
    CREATE TRIGGER packet_delete_counter_stmt
    AFTER DELETE ON packets
    REFERENCING OLD TABLE AS old_rows
    FOR EACH STATEMENT
    EXECUTE FUNCTION decrement_packet_counter_stmt()
    """)

    execute("DROP FUNCTION IF EXISTS increment_packet_counter()")
    execute("DROP FUNCTION IF EXISTS decrement_packet_counter()")

    execute("""
    COMMENT ON TABLE packet_counters IS
    'Exact retained packet count. Updated once per DML statement (not per row) by statement-level packet_insert_counter_stmt/packet_delete_counter_stmt triggers, and adjusted transactionally by partition maintenance.'
    """)
  end

  def down do
    execute("DROP TRIGGER IF EXISTS packet_insert_counter_stmt ON packets")
    execute("DROP TRIGGER IF EXISTS packet_delete_counter_stmt ON packets")
    execute("DROP FUNCTION IF EXISTS increment_packet_counter_stmt()")
    execute("DROP FUNCTION IF EXISTS decrement_packet_counter_stmt()")

    execute("""
    CREATE OR REPLACE FUNCTION increment_packet_counter()
    RETURNS TRIGGER AS $$
    BEGIN
      UPDATE packet_counters
      SET count = count + 1,
          updated_at = NOW()
      WHERE counter_type = 'total_packets';
      RETURN NEW;
    END;
    $$ LANGUAGE plpgsql
    """)

    execute("""
    CREATE OR REPLACE FUNCTION decrement_packet_counter()
    RETURNS TRIGGER AS $$
    BEGIN
      UPDATE packet_counters
      SET count = GREATEST(0, count - 1),
          updated_at = NOW()
      WHERE counter_type = 'total_packets';
      RETURN OLD;
    END;
    $$ LANGUAGE plpgsql
    """)

    execute("""
    CREATE TRIGGER packet_insert_counter
    AFTER INSERT ON packets
    FOR EACH ROW
    EXECUTE FUNCTION increment_packet_counter()
    """)

    execute("""
    CREATE TRIGGER packet_delete_counter
    AFTER DELETE ON packets
    FOR EACH ROW
    EXECUTE FUNCTION decrement_packet_counter()
    """)

    execute("""
    COMMENT ON TABLE packet_counters IS
    'Exact retained packet count. Updated atomically by packet DML and partition maintenance.'
    """)
  end
end
