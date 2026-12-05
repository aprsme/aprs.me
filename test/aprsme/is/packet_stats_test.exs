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

  describe "per_minute/2" do
    test "a low rate feed reports its real rate, not a quiet second zero" do
      # 20 packets in one second: per_second reads 0 a few seconds later,
      # but the per-minute figure covers the whole trailing window.
      s = PacketStats.record(stats(), @t, 20)

      assert PacketStats.per_second(s, @t + 3) == 0
      assert PacketStats.per_minute(s, @t + 3) == 20
    end

    test "chunks recorded in the same second add up" do
      s = stats() |> PacketStats.record(@t, 3) |> PacketStats.record(@t, 4)

      assert PacketStats.per_minute(s, @t) == 7
    end

    test "a quiet second does not zero the figure" do
      s =
        stats()
        |> PacketStats.record(@t, 5)
        |> PacketStats.record(@t + 20, 7)

      assert PacketStats.per_minute(s, @t + 30) == 12
    end

    test "counts older than the window drop out" do
      s =
        stats()
        |> PacketStats.record(@t, 5)
        |> PacketStats.record(@t + 59, 7)

      # Second @t+59 is inside the window at @t+59, @t falls out at @t+60.
      assert PacketStats.per_minute(s, @t + 59) == 12
      assert PacketStats.per_minute(s, @t + 60) == 7
    end

    test "a quiet feed reaches zero a minute after its last packet" do
      s = PacketStats.record(stats(), @t, 9)
      assert PacketStats.per_minute(s, @t + 59) == 9
      assert PacketStats.per_minute(s, @t + 60) == 0
    end
  end
end
