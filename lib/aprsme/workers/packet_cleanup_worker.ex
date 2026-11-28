defmodule Aprsme.Workers.PacketCleanupWorker do
  @moduledoc """
  Worker for cleaning up old APRS packet data.

  Cleans up old `bad_packets` records via standard DELETE. Packet partition
  retention is owned exclusively by `Aprsme.PartitionManager`.

  Retention here is age-based only and is deliberately not the growth bound for
  `badpackets`: the insert rate is bounded at admission by
  `Aprsme.Packets.admit_bad_packet/1`, which deduplicates and rate-limits
  malformed evidence before it is ever written. This worker only reclaims space
  from evidence that was admitted and has since aged out.
  """

  import Ecto.Query

  alias Aprsme.BadPacket
  alias Aprsme.Repo

  require Logger

  @spec perform(map()) :: :ok | {:error, String.t()}
  def perform(_args) do
    Logger.info("Starting scheduled bad-packet cleanup")
    bad_packet_count = cleanup_old_bad_packets()

    Logger.info("Bad-packet cleanup complete: removed #{bad_packet_count} expired records")

    :ok
  rescue
    error ->
      Logger.error("Packet cleanup failed: #{inspect(error)}\n#{inspect(__STACKTRACE__)}")
      {:error, "Cleanup failed: #{inspect(error)}"}
  end

  defp cleanup_old_bad_packets do
    retention_days = Application.get_env(:aprsme, :packet_retention_days, 7)

    if is_integer(retention_days) and retention_days >= 1 do
      cutoff_time = DateTime.shift(DateTime.utc_now(), day: -retention_days)

      {deleted_count, _} =
        Repo.delete_all(from(b in BadPacket, where: b.attempted_at < ^cutoff_time))

      deleted_count
    else
      Logger.error(
        "Skipping bad-packet cleanup: packet_retention_days must be a positive integer, got #{inspect(retention_days)}"
      )

      0
    end
  rescue
    error ->
      Logger.error("Failed to clean up bad packets: #{inspect(error)}")
      0
  end
end
