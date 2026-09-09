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

      # Unprotected packet is gone with its dropped partition.
      assert {:ok, %{rows: []}} =
               Repo.query("SELECT sender FROM packets_preserved WHERE base_callsign = 'K5GVL'")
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
