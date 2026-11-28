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
end
