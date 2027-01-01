defmodule Aprsme.PacketPipeline.StationBuffer do
  @moduledoc """
  Coalesces the per-station writes of many packet batches into one flush every
  10 seconds: the newest state per sender for `stations`, then the packets that
  credit a digipeater for `digipeater_heard`.

  Buffered data is flushed on shutdown. A crash loses at most one window: the
  next packet from a station repairs its `stations` row, and the heard-station
  counts stay short by the lost packets.

  Without a running buffer (tests do not start the pipeline) `record/2` writes
  straight through.
  """
  use GenServer

  alias Aprsme.Packets
  alias Aprsme.Packets.HeardStations

  @flush_interval_ms 10_000

  @spec start_link(keyword()) :: GenServer.on_start()
  def start_link(opts \\ []) do
    GenServer.start_link(__MODULE__, opts, name: Keyword.get(opts, :name, __MODULE__))
  end

  @doc """
  Records one chunk: `stored` are the packet attrs now in `packets`, `inserted`
  the subset that was not already there.
  """
  @spec record([map()], [map()], GenServer.server()) :: :ok
  def record(stored, inserted, server \\ __MODULE__) do
    case GenServer.whereis(server) do
      nil -> write(Packets.station_rows(stored), HeardStations.entries(inserted))
      pid -> GenServer.cast(pid, {:record, Packets.station_rows(stored), HeardStations.entries(inserted)})
    end
  end

  @impl true
  def init(opts) do
    # Trap exits so a supervisor stop runs terminate/2 and flushes.
    Process.flag(:trap_exit, true)
    interval = Keyword.get(opts, :flush_interval_ms, @flush_interval_ms)
    _ = Process.send_after(self(), :flush, interval)
    {:ok, %{interval: interval, stations: %{}, heard: []}}
  end

  @impl true
  def handle_cast({:record, stations, heard}, state) do
    {:noreply, %{state | stations: Packets.merge_station_rows(state.stations, stations), heard: [heard | state.heard]}}
  end

  @impl true
  def handle_info(:flush, state) do
    _ = Process.send_after(self(), :flush, state.interval)
    {:noreply, flush(state)}
  end

  def handle_info({:EXIT, _pid, _reason}, state), do: {:noreply, state}

  @impl true
  def terminate(_reason, state) do
    _ = flush(state)
    :ok
  end

  defp flush(state) do
    write(state.stations, Enum.concat(state.heard))
    %{state | stations: %{}, heard: []}
  end

  # Stations first: the heard-station distance reads the digipeater's position.
  defp write(stations, heard) do
    :ok = Packets.write_station_rows(stations)
    HeardStations.upsert(heard)
  end
end
