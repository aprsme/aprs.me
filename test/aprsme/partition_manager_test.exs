defmodule Aprsme.PartitionManagerTest do
  # async: false — creates and drops real packets partitions and mutates the global
  # :packet_retention_days application env.
  use Aprsme.DataCase, async: false

  alias Aprsme.Packet
  alias Aprsme.PartitionManager

  setup do
    # Defensive: any rows in packets_default block ATTACH PARTITION on
    # overlapping ranges with a check_violation. Wipe the parent table
    # so partition tests can freely create/drop partitions.
    Repo.delete_all(Packet)

    # Drop partitions that the migration pre-creates for today..today+2
    # so the manage_partitions handler has actual work to do in tests.
    today = Date.utc_today()

    for offset <- 0..2 do
      Repo.query!("DROP TABLE IF EXISTS #{name_for(Date.add(today, offset))}")
    end

    :ok
  end

  describe "handle_info(:manage_partitions, state)" do
    test "creates partitions for today and the next 2 days" do
      today = Date.utc_today()

      manage_partitions!()

      for offset <- 0..2 do
        name = name_for(Date.add(today, offset))
        assert partition_exists?(name), "expected #{name} to exist"
      end
    end

    test "is idempotent - running twice leaves the partitions in place" do
      manage_partitions!()
      manage_partitions!()

      assert partition_exists?(name_for(Date.utc_today()))
    end

    test "drops partitions older than the configured retention" do
      old_name = create_partition!(Date.add(Date.utc_today(), -30))
      assert partition_exists?(old_name)

      with_retention_days(7, &manage_partitions!/0)

      refute partition_exists?(old_name)
    end

    test "prunes stations not heard within retention" do
      stale = DateTime.shift(DateTime.utc_now(), day: -30)
      fresh = DateTime.truncate(DateTime.utc_now(), :second)

      :ok =
        Aprsme.Packets.upsert_stations([
          %{sender: "PRUNE-OLD", received_at: stale},
          %{sender: "PRUNE-NEW", received_at: fresh}
        ])

      with_retention_days(7, &manage_partitions!/0)

      %{rows: rows} =
        Repo.query!("SELECT sender FROM stations WHERE sender LIKE 'PRUNE-%' ORDER BY sender")

      assert rows == [["PRUNE-NEW"]]
    end

    test "does not drop recent partitions" do
      with_retention_days(7, &manage_partitions!/0)

      assert partition_exists?(name_for(Date.utc_today()))
    end

    test "keeps a cutoff-day partition whose upper bound has not passed the cutoff" do
      name = create_partition!(Date.add(Date.utc_today(), -7))

      with_retention_days(7, &manage_partitions!/0)

      assert partition_exists?(name)
    end

    test "drops a partition once its upper bound passes the rolling cutoff" do
      name = create_partition!(Date.add(Date.utc_today(), -8))

      with_retention_days(7, &manage_partitions!/0)

      refute partition_exists?(name)
    end

    test "preserves protected-callsign packets before dropping an old partition" do
      old_date = Date.add(Date.utc_today(), -30)
      name = create_partition!(old_date)
      received_at = DateTime.new!(old_date, ~T[12:00:00], "Etc/UTC")

      {:ok, _protected} =
        Repo.insert(%Packet{
          sender: "W5ISP-7",
          base_callsign: "W5ISP",
          ssid: "7",
          data_type: "position",
          destination: "APRS",
          received_at: received_at
        })

      {:ok, _unprotected} =
        Repo.insert(%Packet{
          sender: "K5GVL-10",
          base_callsign: "K5GVL",
          ssid: "10",
          data_type: "position",
          destination: "APRS",
          received_at: received_at
        })

      with_retention_days(7, &manage_partitions!/0)

      refute partition_exists?(name)

      # Protected packet survives in the archive table.
      assert {:ok, %{rows: [["W5ISP-7"]]}} =
               Repo.query("SELECT sender FROM packets_preserved WHERE base_callsign = 'W5ISP'")

      # ...and remains reachable through the callsign queries.
      assert [%{sender: "W5ISP-7"} | _] = Aprsme.Packets.get_packets_for_callsign("W5ISP-7", 10)

      # Unprotected packet is gone with its dropped partition.
      assert {:ok, %{rows: []}} =
               Repo.query("SELECT sender FROM packets_preserved WHERE base_callsign = 'K5GVL'")

      assert Aprsme.Packets.get_packets_for_callsign("K5GVL-10", 10) == []
    end
  end

  describe "drop_partition/1" do
    test "dropping a partition that no longer exists is a no-op, not a failure" do
      # What the second of two nodes sees: the first dropped the table while this
      # one waited for the advisory lock. The steps after the lock read the table
      # and would raise undefined_table without the recheck.
      assert PartitionManager.drop_partition("packets_19990101") == "packets_19990101"
    end

    test "drops an existing partition" do
      name = create_partition!(Date.add(Date.utc_today(), -40))
      assert partition_exists?(name)

      PartitionManager.drop_partition(name)

      refute partition_exists?(name)
    end

    test "aborts the drop on lock_timeout instead of waiting out the statement timeout" do
      name = create_partition!(Date.add(Date.utc_today(), -40))
      assert partition_exists?(name)

      # A dedicated session holds the same advisory lock drop_partition/1
      # takes, so the drop blocks on it. The SET LOCAL lock_timeout aborts the
      # wait in ~2s rather than letting it run to the 30s statement timeout.
      {:ok, holder} =
        Postgrex.start_link(Keyword.take(Repo.config(), [:username, :password, :hostname, :database]))

      lock_key = :erlang.phash2("drop:#{name}")
      Postgrex.query!(holder, "SELECT pg_advisory_lock($1)", [lock_key])

      {elapsed_us, error} =
        :timer.tc(fn ->
          ExUnit.CaptureLog.with_log(fn ->
            assert_raise Postgrex.Error, fn -> PartitionManager.drop_partition(name) end
          end)
        end)

      {error, _log} = error
      assert error.postgres.code == :lock_not_available

      # Bounded by the 2s lock_timeout, nowhere near the 30s statement timeout.
      assert elapsed_us < 4_000_000

      # The drop was aborted; the partition survives for the next tick to retry.
      assert partition_exists?(name)

      Postgrex.query!(holder, "SELECT pg_advisory_unlock($1)", [lock_key])
      PartitionManager.drop_partition(name)
      refute partition_exists?(name)
    end
  end

  describe "when one expired partition's drop hits lock_timeout" do
    test "the other expired partitions are still dropped and no error is logged" do
      locked = create_partition!(Date.add(Date.utc_today(), -40))
      other = create_partition!(Date.add(Date.utc_today(), -41))

      {:ok, holder} =
        Postgrex.start_link(Keyword.take(Repo.config(), [:username, :password, :hostname, :database]))

      lock_key = :erlang.phash2("drop:#{locked}")
      Postgrex.query!(holder, "SELECT pg_advisory_lock($1)", [lock_key])

      log = ExUnit.CaptureLog.capture_log(fn -> with_retention_days(7, &manage_partitions!/0) end)

      Postgrex.query!(holder, "SELECT pg_advisory_unlock($1)", [lock_key])
      GenServer.stop(holder)

      assert log =~ "could not acquire a lock on packets"
      refute log =~ "Partition drop failed"
      refute log =~ "[error]"
      assert partition_exists?(locked)
      refute partition_exists?(other)
    end
  end

  describe "invalid packet_retention_days" do
    test "refuses to drop partitions when retention is below 1" do
      old = create_partition!(Date.add(Date.utc_today(), -40))
      assert partition_exists?(old)

      for days <- [0, -1] do
        with_retention_days(days, &manage_partitions!/0)
        assert partition_exists?(old), "partition was dropped with retention #{days}"
      end
    end
  end

  describe "when a partition cannot be created" do
    setup do
      # A row sitting in packets_default inside today's range makes Postgres
      # refuse to create today's partition (default partition conflict).
      today = Date.utc_today()

      Repo.insert!(%Packet{
        sender: "STRAY-1",
        base_callsign: "STRAY",
        ssid: "1",
        data_type: "position",
        destination: "APRS",
        received_at: DateTime.new!(today, ~T[12:00:00], "Etc/UTC")
      })

      :ok
    end

    test "later dates are still created" do
      ExUnit.CaptureLog.capture_log(&manage_partitions!/0)

      refute partition_exists?(name_for(Date.utc_today()))
      assert partition_exists?(name_for(Date.add(Date.utc_today(), 1)))
      assert partition_exists?(name_for(Date.add(Date.utc_today(), 2)))
    end

    test "expired partitions are still dropped and the default partition is still trimmed" do
      old_name = create_partition!(Date.add(Date.utc_today(), -30))
      expired = DateTime.new!(Date.add(Date.utc_today(), -30), ~T[12:00:00], "Etc/UTC")

      # The old partition owns its day, so an expired stray can only sit in the
      # default partition if it belongs to a day that has no partition.
      expired_stray = DateTime.shift(expired, day: -5)

      Repo.insert!(%Packet{
        sender: "EXPIRED-1",
        base_callsign: "EXPIRED",
        ssid: "1",
        data_type: "position",
        destination: "APRS",
        received_at: expired_stray
      })

      log = ExUnit.CaptureLog.capture_log(fn -> with_retention_days(7, &manage_partitions!/0) end)

      assert log =~ "Failed to create partition"
      refute partition_exists?(old_name)

      assert %{rows: [[0]]} =
               Repo.query!("SELECT count(*) FROM packets_default WHERE sender = 'EXPIRED-1'")
    end
  end

  describe "init/1" do
    test "returns :ok state without scheduling in :test env" do
      original = Application.get_env(:aprsme, :env)
      Application.put_env(:aprsme, :env, :test)

      try do
        assert {:ok, %{}} = PartitionManager.init([])
        # The :manage_partitions message should NOT arrive since we're in :test.
        refute_receive :manage_partitions, 100
      after
        Application.put_env(:aprsme, :env, original)
      end
    end

    test "schedules :manage_partitions in non-test envs" do
      original = Application.get_env(:aprsme, :env)
      Application.put_env(:aprsme, :env, :prod)

      try do
        assert {:ok, %{}} = PartitionManager.init([])
        # send/2 is synchronous to self() — should be in the mailbox already.
        assert_receive :manage_partitions, 1000
      after
        Application.put_env(:aprsme, :env, original)
      end
    end
  end

  describe "start_link/1" do
    test "starts the GenServer process with the module name" do
      # If a previous test left one running, just confirm start_link works.
      case Process.whereis(PartitionManager) do
        nil ->
          {:ok, pid} = PartitionManager.start_link([])
          assert Process.alive?(pid)
          GenServer.stop(pid)

        pid ->
          assert Process.alive?(pid)
      end
    end
  end

  # PartitionManager's naming and range helpers are private. Mirror the
  # convention documented in its @moduledoc (packets_YYYYMMDD covering
  # [date 00:00, date+1 00:00) UTC) so the tests assert against SQL facts.
  defp name_for(date), do: "packets_#{Calendar.strftime(date, "%Y%m%d")}"

  defp create_partition!(date) do
    name = name_for(date)
    {:ok, from_dt} = DateTime.new(date, ~T[00:00:00], "Etc/UTC")
    {:ok, to_dt} = DateTime.new(Date.add(date, 1), ~T[00:00:00], "Etc/UTC")

    Repo.query!(
      "CREATE TABLE IF NOT EXISTS #{name} PARTITION OF packets FOR VALUES FROM ('#{DateTime.to_iso8601(from_dt)}') TO ('#{DateTime.to_iso8601(to_dt)}')"
    )

    name
  end

  defp partition_exists?(name) do
    {:ok, %{num_rows: num_rows}} =
      Repo.query("SELECT 1 FROM pg_tables WHERE tablename = $1 AND schemaname = 'public'", [name])

    num_rows == 1
  end

  defp manage_partitions! do
    assert {:noreply, %{}} = PartitionManager.handle_info(:manage_partitions, %{})
    :ok
  end

  defp with_retention_days(days, fun) do
    original = Application.get_env(:aprsme, :packet_retention_days)
    Application.put_env(:aprsme, :packet_retention_days, days)

    try do
      fun.()
    after
      if is_nil(original) do
        Application.delete_env(:aprsme, :packet_retention_days)
      else
        Application.put_env(:aprsme, :packet_retention_days, original)
      end
    end
  end
end
