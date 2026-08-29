defmodule Aprsme.PacketsFixtures do
  @moduledoc """
  Test helpers for creating packet entities via the `Aprsme.Packets` context.
  """

  alias Aprsme.Callsign
  alias Aprsme.Packet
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
      |> coerce_numeric_types()
      |> put_location()
      |> Map.put(:has_weather, has_weather?(merged))
      |> put_default_symbols()
      |> Aprsme.PacketFieldWhitelist.filter_fields()
      |> then(&struct(Packet, &1))

    {:ok, packet} = Repo.insert(packet)
    packet
  end

  # Mirrors the removed changeset's geometry derivation: a Geo.Point is built
  # from the merged lat/lon and has_position is forced true (the changeset did
  # this for the fixture because base lat/lon are never nil).
  defp put_location(attrs) do
    case {attrs[:lat], attrs[:lon]} do
      {lat, lon} when not is_nil(lat) and not is_nil(lon) ->
        attrs
        |> Map.put(:location, %Geo.Point{coordinates: {to_float(lon), to_float(lat)}, srid: 4326})
        |> Map.put(:has_position, true)

      _ ->
        attrs
    end
  end

  defp to_float(%Decimal{} = decimal), do: Decimal.to_float(decimal)
  defp to_float(number) when is_number(number), do: number * 1.0

  # The schema's :utc_datetime field (timestamp(0) column) rejects
  # microseconds; the removed changeset's cast truncated them away.
  defp truncate_received_at(attrs) do
    case attrs[:received_at] do
      %DateTime{} = dt -> Map.put(attrs, :received_at, DateTime.truncate(dt, :second))
      _ -> attrs
    end
  end

  # The changeset's cast coerced integer weather values to floats for the
  # schema's :float fields; struct/2 does not, so mirror it here.
  @float_fields ~w[temperature humidity wind_speed wind_gust pressure rain_1h rain_24h rain_since_midnight snow speed altitude]a

  defp coerce_numeric_types(attrs) do
    Enum.reduce(@float_fields, attrs, fn field, acc ->
      case Map.get(acc, field) do
        value when is_integer(value) -> Map.put(acc, field, value * 1.0)
        _ -> acc
      end
    end)
  end

  # Mirrors the removed changeset's maybe_set_has_weather: true when any
  # weather field carries a value.
  defp has_weather?(attrs) do
    Enum.any?(Aprsme.EncodingUtils.weather_fields(), fn field ->
      not is_nil(Map.get(attrs, field))
    end)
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
          symbol_table_id: "/",
          inserted_at: now,
          updated_at: now
        }
      end

    Repo.insert_all(Packet, attrs_list)
    count
  end
end
