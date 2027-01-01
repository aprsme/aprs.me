defmodule Aprsme.PacketPipeline.StationBufferTest do
  # async: false — the buffer process writes through the shared sandbox connection.
  use Aprsme.DataCase, async: false

  alias Aprsme.PacketPipeline.StationBuffer

  defp ago(seconds), do: DateTime.utc_now() |> DateTime.shift(second: -seconds) |> DateTime.truncate(:second)

  defp packet(sender, seconds_ago, extra) do
    Map.merge(%{sender: sender, base_callsign: sender, received_at: ago(seconds_ago)}, extra)
  end

  defp start_buffer do
    start_supervised!({StationBuffer, name: :station_buffer_test, flush_interval_ms: to_timeout(hour: 1)})
  end

  defp stations do
    Repo.query!("SELECT sender, lat, lon, weather_seen_at IS NOT NULL, last_seen FROM stations ORDER BY 1").rows
  end

  defp heard do
    Repo.query!("""
    SELECT digipeater, station, packet_count, round(longest_km)::int, longest_path_at
    FROM digipeater_heard ORDER BY 1, 2
    """).rows
  end

  test "batches are merged per station and written once, on shutdown at the latest" do
    buffer = start_buffer()

    positioned = packet("BUF-1", 30, %{lat: 33.0, lon: -97.0, has_weather: true})
    status = packet("BUF-1", 10, %{})
    stale = packet("BUF-1", 60, %{lat: 10.0, lon: 10.0})

    :ok = StationBuffer.record([positioned], [], buffer)
    :ok = StationBuffer.record([status], [], buffer)
    :ok = StationBuffer.record([stale], [], buffer)
    _ = :sys.get_state(buffer)
    assert stations() == []

    stop_supervised!(StationBuffer)

    assert [["BUF-1", 33.0, -97.0, true, last_seen]] = stations()
    assert DateTime.compare(last_seen, status.received_at) == :eq
  end

  test "the flush timer writes heard stations, measured from the digipeater" do
    buffer = start_buffer()

    digi = packet("DIGI-1", 30, %{lat: 33.0, lon: -97.0, path: "APRS"})
    near = packet("SRC-1", 20, %{lat: 33.1, lon: -97.0, path: "DIGI-1*,WIDE2-1"})
    far = packet("SRC-1", 10, %{lat: 34.0, lon: -97.0, path: "DIGI-1*,WIDE2-1"})

    # The digipeater and the first packet it heard arrive in the same window.
    :ok = StationBuffer.record([digi, near], [digi, near], buffer)
    send(buffer, :flush)
    _ = :sys.get_state(buffer)
    :ok = StationBuffer.record([far], [far], buffer)
    send(buffer, :flush)
    _ = :sys.get_state(buffer)

    assert [["DIGI-1", "SRC-1", 2, 111, longest_at]] = heard()
    assert NaiveDateTime.compare(longest_at, DateTime.to_naive(far.received_at)) == :eq
  end

  test "a replayed packet advances the station but is not counted as heard again" do
    replay = packet("SRC-2", 10, %{lat: 33.0, lon: -97.0, path: "DIGI-2*"})

    :ok = StationBuffer.record([replay], [replay], :no_buffer)
    :ok = StationBuffer.record([replay], [], :no_buffer)

    assert [["DIGI-2", "SRC-2", 1, nil, nil]] = heard()
  end
end
