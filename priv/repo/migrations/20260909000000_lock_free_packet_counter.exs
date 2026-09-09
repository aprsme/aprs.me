defmodule Aprsme.Repo.Migrations.LockFreePacketCounter do
  @moduledoc """
  Replaces the single-row `packet_counters` UPDATE performed by the
  statement-level packet triggers with an append-only delta log.

  The previous design (20260813000000) reduced the counter UPDATE from
  once-per-row to once-per-statement, but every writing transaction still
  took a row-level exclusive lock on the one
  `packet_counters WHERE counter_type = 'total_packets'` tuple and held it
  until COMMIT. That fully serializes concurrent packet writers: the second
  transaction to insert blocks for the entire remaining lifetime of the
  first, regardless of batch size.

  This is worst in the test suite, where `Ecto.Adapters.SQL.Sandbox` keeps a
  transaction open for the whole test body — measured with 8 concurrent
  sandbox owners inserting one packet each, latencies staircased at the test
  hold time (5ms in isolation, 1425ms for the eighth) with zero row conflict
  between them. It also caps real ingestion throughput at one writing
  transaction at a time across the whole `PacketConsumerPool`.

  `packet_counter_deltas` is append-only, so concurrent writers never touch a
  common row and never block each other. `get_packet_count()` returns
  base + SUM(deltas), which stays exact. `rollup_packet_counters()` folds the
  log into the base row in one statement, so the rows it sums are exactly the
  rows it deletes (a concurrent uncommitted delta is invisible to both halves
  and is folded by the next rollup instead).
  """

  use Ecto.Migration

  def up do
    create table(:packet_counter_deltas, primary_key: false) do
      add :id, :bigserial, primary_key: true
      add :delta, :bigint, null: false
    end

    execute("""
    COMMENT ON TABLE packet_counter_deltas IS
    'Append-only adjustments to packet_counters. Written by the packet DML triggers and by partition maintenance so concurrent writers never contend on the single counter row; folded into packet_counters by rollup_packet_counters().'
    """)

    execute("""
    CREATE OR REPLACE FUNCTION increment_packet_counter_stmt()
    RETURNS TRIGGER AS $$
    DECLARE
      affected bigint;
    BEGIN
      SELECT COUNT(*) INTO affected FROM new_rows;

      IF affected > 0 THEN
        INSERT INTO packet_counter_deltas (delta) VALUES (affected);
      END IF;

      RETURN NULL;
    END;
    $$ LANGUAGE plpgsql
    """)

    execute("""
    CREATE OR REPLACE FUNCTION decrement_packet_counter_stmt()
    RETURNS TRIGGER AS $$
    DECLARE
      affected bigint;
    BEGIN
      SELECT COUNT(*) INTO affected FROM old_rows;

      IF affected > 0 THEN
        INSERT INTO packet_counter_deltas (delta) VALUES (-affected);
      END IF;

      RETURN NULL;
    END;
    $$ LANGUAGE plpgsql
    """)

    # Single statement: the DELETE's RETURNING feeds the UPDATE, so the summed
    # set and the deleted set are identical. Deltas from transactions that are
    # still in flight are invisible to both and survive for the next rollup.
    execute("""
    CREATE OR REPLACE FUNCTION rollup_packet_counters()
    RETURNS bigint AS $$
    DECLARE
      folded bigint;
    BEGIN
      WITH drained AS (
        DELETE FROM packet_counter_deltas RETURNING delta
      ),
      summed AS (
        SELECT COALESCE(SUM(delta), 0) AS total FROM drained
      )
      UPDATE packet_counters
      SET count = GREATEST(0, count + (SELECT total FROM summed)),
          updated_at = NOW()
      WHERE counter_type = 'total_packets'
      RETURNING (SELECT total FROM summed) INTO folded;

      RETURN COALESCE(folded, 0);
    END;
    $$ LANGUAGE plpgsql
    """)

    execute("""
    CREATE OR REPLACE FUNCTION get_packet_count()
    RETURNS bigint AS $$
    BEGIN
      RETURN GREATEST(
        0,
        COALESCE((SELECT count FROM packet_counters WHERE counter_type = 'total_packets'), 0) +
          COALESCE((SELECT SUM(delta) FROM packet_counter_deltas), 0)
      );
    END;
    $$ LANGUAGE plpgsql STABLE
    """)

    execute("""
    COMMENT ON TABLE packet_counters IS
    'Rolled-up base of the exact retained packet count. Live adjustments land in packet_counter_deltas; read the total via get_packet_count().'
    """)
  end

  def down do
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
    CREATE OR REPLACE FUNCTION get_packet_count()
    RETURNS bigint AS $$
    BEGIN
      RETURN COALESCE(
        (SELECT count FROM packet_counters WHERE counter_type = 'total_packets'),
        0
      );
    END;
    $$ LANGUAGE plpgsql STABLE
    """)

    # Fold the log into the base row *before* dropping either, otherwise every
    # delta written since the last rollup is lost and the restored
    # base-row-only get_packet_count() under-reports forever.
    #
    # The lock closes the migration window itself: other sessions still run the
    # committed (delta-writing) trigger until this transaction commits, so
    # without it an insert in flight during the fold would commit its delta
    # afterwards and the DROP would silently discard it. ACCESS EXCLUSIVE waits
    # for those writers, so everything they append is folded.
    execute("LOCK TABLE packet_counter_deltas IN ACCESS EXCLUSIVE MODE")
    execute("SELECT rollup_packet_counters()")
    execute("DROP FUNCTION IF EXISTS rollup_packet_counters()")

    drop table(:packet_counter_deltas)

    execute("""
    COMMENT ON TABLE packet_counters IS
    'Exact retained packet count. Updated once per DML statement (not per row) by statement-level packet_insert_counter_stmt/packet_delete_counter_stmt triggers, and adjusted transactionally by partition maintenance.'
    """)
  end
end
