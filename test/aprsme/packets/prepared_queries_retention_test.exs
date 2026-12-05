defmodule Aprsme.Packets.PreparedQueriesRetentionTest do
  # async: false because these tests mutate the global :packet_retention_days
  # application env, which other async suites read at query time.
  use Aprsme.DataCase, async: false

  alias Aprsme.Packet
  alias Aprsme.Packets.PreparedQueries
  alias Aprsme.Repo

  setup do
    original = Application.get_env(:aprsme, :packet_retention_days)

    on_exit(fn ->
      if is_nil(original) do
        Application.delete_env(:aprsme, :packet_retention_days)
      else
        Application.put_env(:aprsme, :packet_retention_days, original)
      end
    end)

    Repo.insert!(%Packet{
      sender: "RETAIN-1",
      base_callsign: "RETAIN",
      ssid: "1",
      destination: "APRS",
      data_type: "position",
      lat: Decimal.new("33.0000"),
      lon: Decimal.new("-96.0000"),
      location: %Geo.Point{coordinates: {-96.0, 33.0}, srid: 4326},
      has_position: true,
      received_at: DateTime.truncate(DateTime.utc_now(), :second)
    })

    :ok
  end

  test "a retention below 1 or a non-integer does not hide stored packets from reads" do
    for days <- [0, -1, "7"] do
      Application.put_env(:aprsme, :packet_retention_days, days)

      assert %Packet{sender: "RETAIN-1"} = PreparedQueries.get_latest_packet_for_callsign("RETAIN-1")
      assert %Packet{sender: "RETAIN-1"} = PreparedQueries.get_latest_positioned_packet_for_callsign("RETAIN-1")
    end
  end

  describe "retention_cutoff/0" do
    test "a retention of exactly 1 day is honored" do
      Application.put_env(:aprsme, :packet_retention_days, 1)

      assert PreparedQueries.retention_cutoff() == utc_midnight(-1)
    end

    test "falls back to 7 days when retention is below 1 or not an integer" do
      for days <- [0, -3, "1"] do
        Application.put_env(:aprsme, :packet_retention_days, days)

        assert PreparedQueries.retention_cutoff() == utc_midnight(-7), "retention #{inspect(days)}"
      end
    end

    test "uses the configured number of days" do
      Application.put_env(:aprsme, :packet_retention_days, 3)

      assert PreparedQueries.retention_cutoff() == utc_midnight(-3)
    end
  end

  describe "weather_callsigns/1 retention edge" do
    test "a station with weather exactly at the cutoff is reported, one second earlier is not" do
      cutoff = PreparedQueries.retention_cutoff()
      now = DateTime.truncate(DateTime.utc_now(), :second)

      for {sender, weather_seen_at} <- [{"WXEDGE-1", cutoff}, {"WXEDGE-2", DateTime.shift(cutoff, second: -1)}] do
        Repo.query!(
          "INSERT INTO stations (sender, base_callsign, last_seen, weather_seen_at) VALUES ($1, 'WXEDGE', $2, $3)",
          [sender, now, weather_seen_at]
        )
      end

      assert PreparedQueries.weather_callsigns(["WXEDGE-1", "WXEDGE-2"]) == MapSet.new(["WXEDGE-1"])
    end

    test "an empty callsign list issues no database query" do
      test_pid = self()
      ref = make_ref()
      handler_id = {__MODULE__, ref}

      :ok =
        :telemetry.attach(
          handler_id,
          [:aprsme, :repo, :query],
          fn event, _measurements, _metadata, _config ->
            if self() == test_pid, do: send(test_pid, {ref, event})
          end,
          nil
        )

      try do
        assert PreparedQueries.weather_callsigns([]) == MapSet.new()
      after
        :telemetry.detach(handler_id)
      end

      refute_received {^ref, [:aprsme, :repo, :query]}
    end
  end

  defp utc_midnight(day_offset) do
    Date.utc_today() |> Date.add(day_offset) |> DateTime.new!(~T[00:00:00], "Etc/UTC")
  end
end
