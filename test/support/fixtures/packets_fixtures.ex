defmodule Aprsme.PacketsFixtures do
  @moduledoc """
  Test helpers for creating packet entities via the `Aprsme.Packets` context.
  """

  alias Aprsme.Callsign
  alias Aprsme.Packet
  alias Aprsme.PacketIngest
  alias Aprsme.Packets.HeardStations
  alias Aprsme.Packets.WeatherStations
  alias Aprsme.Repo

  @doc """
  Generate a packet.
  """
  def packet_fixture(attrs \\ %{}) do
    base_attrs = %{
      sender: "TEST-1",
      base_callsign: "TEST",
      ssid: "1",
      destination: "APRS",
      received_at: DateTime.utc_now(),
      lat: Decimal.new("40.7128"),
      lon: Decimal.new("-74.0060"),
      has_position: true,
      raw_packet: "TEST-1>APRS:=4042.77N/07400.36W>Test packet",
      data_type: "position",
      path: "APRS",
      data_extended: %{
        symbol_table_id: "/",
        symbol_code: ">",
        comment: "Test packet"
      }
    }

    # Extract base_callsign and ssid from sender if provided
    final_attrs =
      case Map.get(attrs, :sender) do
        nil ->
          base_attrs

        sender ->
          {base, ssid} = Callsign.extract_parts(sender)

          Map.merge(base_attrs, %{base_callsign: base, ssid: ssid})
      end

    merged = Enum.into(attrs, final_attrs)

    packet =
      merged
      |> truncate_received_at()
      |> PacketIngest.normalize_numeric_types()
      |> PacketIngest.put_location()
      |> Map.put(:has_weather, PacketIngest.has_weather?(merged))
      |> put_default_symbols()
      |> Aprsme.PacketFieldWhitelist.filter_fields()
      |> then(&struct(Packet, &1))

    {:ok, packet} = Repo.insert(packet)

    # The ingest writer maintains `stations`, `weather_stations` and
    # `digipeater_heard`; fixtures bypass it, so keep the per-station tables in
    # sync for queries that read them.
    Aprsme.Packets.upsert_stations([
      %{
        sender: packet.sender,
        base_callsign: packet.base_callsign,
        received_at: packet.received_at,
        lat: packet.lat,
        lon: packet.lon,
        has_weather: packet.has_weather,
        is_object: packet.is_object,
        is_item: packet.is_item
      }
    ])

    WeatherStations.upsert([Map.from_struct(packet)])
    HeardStations.upsert([Map.from_struct(packet)])
    packet
  end

  # The schema's :utc_datetime field (timestamp(0) column) rejects
  # microseconds; the removed changeset's cast truncated them away.
  defp truncate_received_at(attrs) do
    case attrs[:received_at] do
      %DateTime{} = dt -> Map.put(attrs, :received_at, DateTime.truncate(dt, :second))
      _ -> attrs
    end
  end

  defp put_default_symbols(attrs) do
    attrs
    |> default_symbol(:symbol_code, ">")
    |> default_symbol(:symbol_table_id, "/")
  end

  defp default_symbol(attrs, key, default) do
    case Map.get(attrs, key) do
      value when is_binary(value) and byte_size(value) == 1 -> attrs
      _ -> Map.put(attrs, key, default)
    end
  end

  @doc """
  Batch-insert multiple packet fixtures in a single Repo.insert_all call.
  Useful for tests that need many packets without the overhead of individual
  changeset + insert round trips.
  """
  def batch_packet_fixtures(count, base_attrs \\ %{}) do
    base_attrs = Map.new(base_attrs)
    now = DateTime.truncate(DateTime.utc_now(), :second)

    lat_num = base_attrs[:lat] || 40.7
    lon_num = base_attrs[:lon] || -74.0

    lat_str = "#{lat_num}"
    lon_str = "#{lon_num}"

    location = %Geo.Point{
      coordinates: {lon_num, lat_num},
      srid: 4326
    }

    attrs_list =
      for i <- 1..count do
        sender = Map.get(base_attrs, :sender, "TEST#{i}")
        {base, ssid} = Callsign.extract_parts(sender)

        received_at =
          DateTime.truncate(
            Map.get(base_attrs, :received_at) || DateTime.shift(now, second: -(rem(i, 60) * 60)),
            :second
          )

        %{
          sender: sender,
          base_callsign: base,
          ssid: ssid,
          destination: Map.get(base_attrs, :destination, "APRS"),
          received_at: received_at,
          lat: Decimal.new(lat_str),
          lon: Decimal.new(lon_str),
          location: location,
          has_position: true,
          raw_packet: Map.get(base_attrs, :raw_packet, "#{sender}>APRS:=4042.77N/07400.36W>Test packet"),
          data_type: Map.get(base_attrs, :data_type, "position"),
          path: Map.get(base_attrs, :path, "APRS"),
          comment: Map.get(base_attrs, :comment, "Test station #{i}"),
          symbol_code: ">",
          symbol_table_id: "/"
        }
      end

    Repo.insert_all(Packet, attrs_list)
    Aprsme.Packets.upsert_stations(attrs_list)
    WeatherStations.upsert(attrs_list)
    HeardStations.upsert(attrs_list)
    count
  end
end
