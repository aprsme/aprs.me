defmodule AprsmeWeb.TestHelpers do
  @moduledoc """
  Common test helper functions to reduce duplication across test files.
  """

  alias Aprsme.Packet
  alias Aprsme.Repo

  @doc """
  Creates a test packet with default values that can be overridden.
  """
  def create_test_packet(attrs \\ %{}) do
    default_attrs = %{
      sender: "TEST-1",
      base_callsign: "TEST",
      ssid: "1",
      lat: Decimal.new("33.0000"),
      lon: Decimal.new("-96.0000"),
      has_position: true,
      received_at: DateTime.truncate(DateTime.utc_now(), :second),
      data_type: "position"
    }

    attrs = Map.merge(default_attrs, attrs)

    %Packet{
      sender: attrs.sender,
      base_callsign: attrs.base_callsign,
      ssid: attrs.ssid,
      lat: attrs.lat,
      lon: attrs.lon,
      has_position: attrs.has_position,
      received_at: attrs.received_at,
      data_type: attrs.data_type,
      symbol_table_id: Map.get(attrs, :symbol_table_id),
      symbol_code: Map.get(attrs, :symbol_code),
      temperature: Map.get(attrs, :temperature),
      humidity: Map.get(attrs, :humidity),
      wind_speed: Map.get(attrs, :wind_speed)
    }
    |> Repo.insert()
    |> case do
      {:ok, packet} ->
        # Fixtures bypass the ingest writer, which maintains `stations`.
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

        {:ok, packet}

      other ->
        other
    end
  end

  @doc """
  Creates common test bounds for Texas area.
  """
  def texas_bounds do
    %{
      "north" => "33.0",
      "south" => "32.0",
      "east" => "-96.0",
      "west" => "-97.0"
    }
  end

  @doc """
  Creates common test bounds for a restrictive area.
  """
  def restrictive_bounds do
    %{
      "north" => "31.0",
      "south" => "30.0",
      "east" => "-95.0",
      "west" => "-96.0"
    }
  end

  @doc """
  Blocks until `fun` returns a truthy value, then returns it.

  Use this instead of `Process.sleep/1` whenever a test is waiting on work it
  cannot synchronise on with a `GenServer.call`-style barrier (`render/1`,
  `:sys.get_state/1`) — for example a `Process.send_after/3` timer inside the
  process under test.

  A fixed sleep is wrong in both directions: it wastes the difference between
  the sleep and the real settling time on every run, and it still fails when a
  loaded machine takes longer than the guess. A bounded poll returns as soon as
  the condition holds and only spends the full `timeout` when the test is
  genuinely about to fail.
  """
  def wait_until(fun, timeout \\ 2_000) do
    deadline = System.monotonic_time(:millisecond) + timeout
    do_wait_until(fun, deadline)
  end

  defp do_wait_until(fun, deadline) do
    case fun.() do
      result when result not in [nil, false] ->
        result

      _falsy ->
        if System.monotonic_time(:millisecond) >= deadline do
          ExUnit.Assertions.flunk("wait_until/2 timed out before its condition held")
        else
          Process.sleep(5)
          do_wait_until(fun, deadline)
        end
    end
  end
end
