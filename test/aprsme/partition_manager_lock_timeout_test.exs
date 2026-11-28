defmodule Aprsme.PartitionManagerLockTimeoutTest do
  # async: false: commits a real partition and holds a lock on the shared
  # packets table from a second connection, which must not overlap other tests.
  #
  # Kept out of partition_manager_test.exs on purpose: that module's setup runs
  # DDL on packets inside the sandbox transaction, which holds ACCESS EXCLUSIVE
  # on packets for the whole test, so a reader on another connection could
  # never take the ACCESS SHARE lock these tests depend on.
  use Aprsme.DataCase, async: false

  alias Aprsme.PartitionManager

  # Far enough from today that no other test or the migration touches it.
  @committed_date ~D[2001-01-01]
  @committed_name "packets_20010101"

  describe "while a long read holds ACCESS SHARE on packets" do
    test "creating a partition aborts on lock_timeout and logs a warning, not an error" do
      date = Date.add(Date.utc_today(), 30)
      name = "packets_#{Calendar.strftime(date, "%Y%m%d")}"
      refute partition_exists?(name)

      reader = hold_packets_reader()

      {elapsed_us, {result, log}} =
        :timer.tc(fn -> ExUnit.CaptureLog.with_log(fn -> PartitionManager.create_partition_safely(date) end) end)

      release(reader)

      assert result == :error
      # Bounded by the 2s lock_timeout rather than waiting for the reader.
      assert elapsed_us < 4_000_000
      assert log =~ "could not acquire a lock on packets"
      assert log =~ "[warning]"
      refute log =~ "Failed to create partition"
      refute partition_exists?(name)

      # With the reader gone the next attempt succeeds.
      assert PartitionManager.create_partition_safely(date) == :ok
      assert partition_exists?(name)
    end

    test "dropping a partition aborts on lock_timeout and the partition survives" do
      commit_partition!()
      reader = hold_packets_reader()

      {elapsed_us, {error, _log}} =
        :timer.tc(fn ->
          ExUnit.CaptureLog.with_log(fn ->
            assert_raise Postgrex.Error, fn -> PartitionManager.drop_partition(@committed_name) end
          end)
        end)

      release(reader)

      assert error.postgres.code == :lock_not_available
      assert elapsed_us < 4_000_000
      # The drop was aborted; the partition survives for the next tick to
      # retry. (Not retried here: a successful drop inside the sandbox would
      # hold ACCESS EXCLUSIVE on packets until after the on_exit cleanup runs.)
      assert partition_exists?(@committed_name)
    end
  end

  defp connect! do
    {:ok, conn} = Postgrex.start_link(Keyword.take(Repo.config(), [:username, :password, :hostname, :port, :database]))
    conn
  end

  # Creates @committed_name outside the sandbox so a second connection can
  # lock it, and drops it again when the test exits.
  defp commit_partition! do
    conn = connect!()

    Postgrex.query!(
      conn,
      "CREATE TABLE IF NOT EXISTS #{@committed_name} PARTITION OF packets " <>
        "FOR VALUES FROM ('#{@committed_date}T00:00:00Z') TO ('#{Date.add(@committed_date, 1)}T00:00:00Z')",
      []
    )

    on_exit(fn ->
      cleanup = connect!()
      Postgrex.query!(cleanup, "DROP TABLE IF EXISTS #{@committed_name}", [])
      GenServer.stop(cleanup)
    end)

    GenServer.stop(conn)
  end

  # Opens a transaction on a second connection that reads packets and keeps
  # its ACCESS SHARE lock until release/1, like a long-running query would.
  defp hold_packets_reader do
    parent = self()
    conn = connect!()

    task =
      Task.async(fn ->
        Postgrex.transaction(
          conn,
          fn c ->
            Postgrex.query!(c, "SELECT count(*) FROM packets", [])
            send(parent, :reader_locked)

            receive do
              :release -> :ok
            end
          end,
          timeout: 30_000
        )
      end)

    assert_receive :reader_locked, 10_000
    task
  end

  defp release(task) do
    send(task.pid, :release)
    Task.await(task, 10_000)
  end

  defp partition_exists?(name) do
    {:ok, %{num_rows: num_rows}} =
      Repo.query("SELECT 1 FROM pg_tables WHERE tablename = $1 AND schemaname = 'public'", [name])

    num_rows == 1
  end
end
