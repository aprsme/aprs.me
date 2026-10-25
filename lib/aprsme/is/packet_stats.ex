defmodule Aprsme.Is.PacketStats do
  @moduledoc """
  Packet counters for the APRS-IS connection.

  `packets_per_second` is the count of the last *completed* second — never a
  second still in progress, which would read low and jump around — and drops
  to zero when the feed has been quiet for a full second. Callers pass the
  clock (whole seconds) so the arithmetic is deterministic.
  """

  defstruct total_packets: 0,
            last_packet_at: nil,
            packets_per_second: 0,
            last_second_count: 0,
            last_second_timestamp: 0

  @type t :: %__MODULE__{
          total_packets: non_neg_integer(),
          last_packet_at: DateTime.t() | nil,
          packets_per_second: non_neg_integer(),
          last_second_count: non_neg_integer(),
          last_second_timestamp: integer()
        }

  @doc """
  Record `count` packets (not server comment lines) received at `now` seconds.
  A call with `count` 0 changes nothing.
  """
  @spec record(t(), integer(), non_neg_integer()) :: t()
  def record(stats, _now, 0), do: stats

  def record(stats, now, count) do
    stats = %{stats | total_packets: stats.total_packets + count, last_packet_at: DateTime.utc_now()}

    if now - stats.last_second_timestamp >= 1 do
      # A new second began: close the previous one. If more than a second went
      # by with nothing received, the second just completed was an empty one.
      %{
        stats
        | packets_per_second: completed_count(stats, now),
          last_second_count: count,
          last_second_timestamp: now
      }
    else
      %{stats | last_second_count: stats.last_second_count + count}
    end
  end

  @doc """
  The packets-per-second figure to display at `now`: the last completed second,
  or zero if no packets have arrived since.
  """
  @spec per_second(t(), integer()) :: non_neg_integer()
  def per_second(stats, now) do
    if now == stats.last_second_timestamp, do: stats.packets_per_second, else: completed_count(stats, now)
  end

  defp completed_count(stats, now), do: if(now - stats.last_second_timestamp == 1, do: stats.last_second_count, else: 0)
end
