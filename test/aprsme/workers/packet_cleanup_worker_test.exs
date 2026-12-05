defmodule Aprsme.Workers.PacketCleanupWorkerTest do
  # async: false: tests here write the global :packet_retention_days app env,
  # which async modules (e.g. PreparedQueriesTest) read concurrently.
  use Aprsme.DataCase, async: false

  import ExUnit.CaptureLog

  alias Aprsme.BadPacket
  alias Aprsme.Workers.PacketCleanupWorker

  describe "perform/1 without cleanup_days" do
    test "cleans up expired bad packets" do
      retention_days = Application.get_env(:aprsme, :packet_retention_days, 7)

      old_time =
        DateTime.utc_now()
        |> DateTime.shift(day: -(retention_days + 10))
        |> DateTime.truncate(:microsecond)

      Repo.insert!(%BadPacket{raw_packet: "bad", error_message: "test", attempted_at: old_time})

      recent_time =
        DateTime.utc_now()
        |> DateTime.shift(hour: -1)
        |> DateTime.truncate(:microsecond)

      Repo.insert!(%BadPacket{raw_packet: "recent_bad", error_message: "test", attempted_at: recent_time})

      assert :ok = PacketCleanupWorker.perform(%{})

      # Only recent bad packet should remain
      assert Repo.aggregate(BadPacket, :count) == 1
    end
  end

  describe "perform/1 with retention below 1" do
    test "keeps bad packets instead of deleting everything" do
      old_time =
        DateTime.utc_now()
        |> DateTime.shift(day: -30)
        |> DateTime.truncate(:microsecond)

      Repo.insert!(%BadPacket{raw_packet: "bad", error_message: "test", attempted_at: old_time})

      original = Application.get_env(:aprsme, :packet_retention_days)

      try do
        for days <- [0, -1] do
          Application.put_env(:aprsme, :packet_retention_days, days)
          assert :ok = PacketCleanupWorker.perform(%{})
          assert Repo.aggregate(BadPacket, :count) == 1
        end
      after
        if is_nil(original) do
          Application.delete_env(:aprsme, :packet_retention_days)
        else
          Application.put_env(:aprsme, :packet_retention_days, original)
        end
      end
    end
  end

  describe "perform/1 with retention of exactly 1 day" do
    test "deletes bad packets older than a day and keeps newer ones" do
      old_time = DateTime.utc_now() |> DateTime.shift(day: -2) |> DateTime.truncate(:microsecond)
      recent_time = DateTime.utc_now() |> DateTime.shift(hour: -1) |> DateTime.truncate(:microsecond)

      Repo.insert!(%BadPacket{raw_packet: "old_bad", error_message: "test", attempted_at: old_time})
      Repo.insert!(%BadPacket{raw_packet: "recent_bad", error_message: "test", attempted_at: recent_time})

      with_retention_days(1, fn -> assert :ok = PacketCleanupWorker.perform(%{}) end)

      assert Repo.all(from(b in BadPacket, select: b.raw_packet)) == ["recent_bad"]
    end
  end

  describe "perform/1 when the cleanup query cannot be built" do
    test "logs the failure, deletes nothing and still returns :ok" do
      old_time = DateTime.utc_now() |> DateTime.shift(day: -30) |> DateTime.truncate(:microsecond)
      Repo.insert!(%BadPacket{raw_packet: "bad", error_message: "test", attempted_at: old_time})

      log =
        capture_log(fn ->
          # A retention this large overflows the cutoff date computation.
          with_retention_days(1_000_000_000_000, fn -> assert :ok = PacketCleanupWorker.perform(%{}) end)
        end)

      assert log =~ "Failed to clean up bad packets"
      assert Repo.aggregate(BadPacket, :count) == 1
    end
  end

  describe "perform/1 with negative cleanup_days" do
    test "falls through to default perform and succeeds" do
      assert :ok = PacketCleanupWorker.perform(%{"cleanup_days" => -1})
    end
  end

  describe "perform/1 with extra fields that the guard ignores" do
    test "accepts a map with cleanup_days plus unrelated keys" do
      assert :ok =
               PacketCleanupWorker.perform(%{
                 "cleanup_days" => 30,
                 "random_field" => "ignored"
               })
    end

    test "handles zero cleanup_days by falling through to default" do
      assert :ok = PacketCleanupWorker.perform(%{"cleanup_days" => 0})
    end

    test "handles non-integer cleanup_days by falling through to default" do
      assert :ok = PacketCleanupWorker.perform(%{"cleanup_days" => "string"})
    end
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
