defmodule Aprsme.PacketPipeline.PacketInsertTest do
  use Aprsme.DataCase, async: true

  alias Aprsme.Packet
  alias Aprsme.PacketPipeline.PacketInsert
  alias Aprsme.PacketPipeline.Writer

  defp now, do: DateTime.truncate(DateTime.utc_now(), :second)

  test "missing keys take the column default while an explicit nil stays NULL" do
    at = now()

    assert {2, [_, _]} =
             PacketInsert.insert(
               [
                 %{sender: "DFLT-1", received_at: at},
                 %{sender: "DFLT-2", received_at: at, has_position: nil, data: nil}
               ],
               5_000
             )

    %{rows: rows} =
      Repo.query!(
        "SELECT has_position, is_item, is_object, aprs_messaging, has_weather, is_killed, data, lat " <>
          "FROM packets WHERE sender LIKE 'DFLT-%' ORDER BY sender"
      )

    assert rows == [
             [false, false, false, false, false, false, %{}, nil],
             [nil, false, false, false, false, false, nil, nil]
           ]
  end

  test "a column default the schema does not mirror would be lost" do
    %{rows: rows} =
      Repo.query!(
        "SELECT column_name FROM information_schema.columns " <>
          "WHERE table_name = 'packets' AND table_schema = 'public' AND column_default IS NOT NULL"
      )

    for [column] <- rows do
      refute is_nil(Map.fetch!(%Packet{}, String.to_existing_atom(column))), column
    end
  end

  test "stores geometry, decimals and maps, and skips a replay" do
    row = %{
      id: Ecto.UUID.generate(),
      sender: "GEO-1",
      received_at: now(),
      lat: 35.5,
      lon: Decimal.new("-75.25"),
      location: %Geo.Point{coordinates: {-75.25, 35.5}, srid: 4326},
      data: %{"telemetry_vals" => [1, 2]}
    }

    assert {1, [%{id: id}]} = PacketInsert.insert([row], 5_000)
    assert id == row.id
    assert PacketInsert.insert([row], 5_000) == {0, []}

    stored = Repo.one!(from p in Packet, where: p.sender == "GEO-1")
    assert stored.location == row.location
    assert Decimal.equal?(stored.lat, Decimal.new("35.5"))
    assert stored.data == row.data
  end

  test "every batch size and field subset sends the same statement" do
    test_pid = self()
    handler = {__MODULE__, make_ref()}

    :telemetry.attach(
      handler,
      [:aprsme, :repo, :query],
      fn _event, _measurements, %{query: query}, pid -> if self() == pid, do: send(pid, {:query, query}) end,
      test_pid
    )

    on_exit(fn -> :telemetry.detach(handler) end)

    full = %{sender: "SQL-1", received_at: now(), comment: "c", course: 1, data: %{"a" => 1}}
    PacketInsert.insert([full], 5_000)
    PacketInsert.insert([%{received_at: now(), sender: "SQL-2"}, %{sender: "SQL-3", received_at: now(), lat: 1}], 5_000)

    assert_received {:query, first}
    assert_received {:query, second}
    assert first == second
  end

  test "a value that does not fit its column raises a row error" do
    for bad <- [%{temperature: "warm"}, %{course: 3_000_000_000}] do
      error =
        try do
          PacketInsert.insert([Map.merge(%{sender: "BAD-1", received_at: now()}, bad)], 5_000)
        rescue
          error -> error
        end

      assert Writer.row_error?(error)
    end
  end
end
