defmodule Aprsme.Is.PacketStatsTest do
  use ExUnit.Case, async: true

  alias Aprsme.Is.PacketStats

  @t 1_000

  defp stats(attrs \\ []), do: struct(%PacketStats{last_second_timestamp: @t}, attrs)

  describe "record/3 and per_second/2" do
    test "reports the count of the last completed second, not the one in progress" do
      # 7 packets arrive in second @t, spread over two TCP chunks.
      s = stats() |> PacketStats.record(@t, 3) |> PacketStats.record(@t, 4)

      # While second @t is still running there is no completed second to report.
      assert PacketStats.per_second(s, @t) == 0

      # The next second begins with a small chunk: the figure is the *full* 7,
      # not the 2 seen so far in the new second.
      s = PacketStats.record(s, @t + 1, 2)
      assert s.packets_per_second == 7
      assert PacketStats.per_second(s, @t + 1) == 7
    end

    test "a second with no packets reports zero once a later second starts" do
      s = stats() |> PacketStats.record(@t, 5) |> PacketStats.record(@t + 3, 1)

      # Seconds @t+1 and @t+2 were empty; the last completed one is @t+2.
      assert s.packets_per_second == 0
    end

    test "the displayed rate falls to zero when the feed goes quiet" do
      s = stats() |> PacketStats.record(@t, 9) |> PacketStats.record(@t + 1, 4)

      assert PacketStats.per_second(s, @t + 1) == 9
      # Second @t+1 completes with 4 packets...
      assert PacketStats.per_second(s, @t + 2) == 4
      # ...and then nothing arrives.
      assert PacketStats.per_second(s, @t + 3) == 0
      assert PacketStats.per_second(s, @t + 60) == 0
    end

    test "total_packets and last_packet_at advance; zero-packet calls change nothing" do
      s = PacketStats.record(stats(), @t, 3)
      assert s.total_packets == 3
      assert %DateTime{} = s.last_packet_at

      assert PacketStats.record(s, @t + 5, 0) == s
    end
  end
end
