defmodule AprsmeWeb.MapLive.PacketBatcher do
  @moduledoc """
  Batches incoming packets for efficient processing and rendering.
  Reduces the number of updates sent to the client by grouping packets.
  """

  use GenServer

  alias AprsmeWeb.Live.Shared.PacketUtils

  @batch_size 10
  # milliseconds
  @batch_timeout 100
  # Dedupe keeps one entry per sender for the whole LiveView lifetime; cap it
  # so a long-lived wide-view tab cannot grow without bound.
  @max_dedupe_senders 5_000

  # Margin past the cap before the (O(n log n)) prune actually runs.
  @dedupe_prune_margin 500

  defstruct [:parent_pid, :buffer, :timer_ref, :buffer_size, latest_by_sender: %{}]

  @type t :: %__MODULE__{
          parent_pid: pid(),
          buffer: [map()],
          buffer_size: non_neg_integer(),
          timer_ref: reference() | nil
        }

  @doc """
  Start the packet batcher for a LiveView process, linked to the caller.

  A linked batcher that crashes takes its caller down with it. The map
  LiveView needs to survive and restart its batcher, so it uses `start/1`.
  """
  def start_link(parent_pid) do
    GenServer.start_link(__MODULE__, parent_pid)
  end

  @doc """
  Start the packet batcher for a LiveView process without linking it.

  The batcher monitors `parent_pid` and stops when it exits, so it cannot
  outlive the LiveView; in the other direction the LiveView monitors the
  returned pid and restarts the batcher on `:DOWN` instead of crashing.
  """
  @spec start(pid()) :: GenServer.on_start()
  def start(parent_pid) do
    GenServer.start(__MODULE__, parent_pid)
  end

  @doc """
  Add a packet to the batch queue.
  """
  def add_packet(batcher_pid, packet) do
    GenServer.cast(batcher_pid, {:add_packet, packet})
  end

  # GenServer callbacks

  @impl true
  def init(parent_pid) do
    # Monitor parent LiveView process
    Process.monitor(parent_pid)

    {:ok,
     %__MODULE__{
       parent_pid: parent_pid,
       buffer: [],
       buffer_size: 0,
       timer_ref: nil
     }}
  end

  @impl true
  def handle_cast({:add_packet, packet}, state) do
    case accept_packet(state, packet) do
      {:reject, state} ->
        {:noreply, state}

      {:accept, state} ->
        new_buffer = [packet | state.buffer]
        new_size = state.buffer_size + 1

        if new_size >= @batch_size do
          # Flushing cancels the pending timer so a stale timeout cannot fire
          # against the next batch.
          state = cancel_timer(state)
          process_batch(new_buffer, state.parent_pid)
          {:noreply, %{state | buffer: [], buffer_size: 0, timer_ref: nil}}
        else
          state = maybe_start_timer(state)
          {:noreply, %{state | buffer: new_buffer, buffer_size: new_size}}
        end
    end
  end

  # Start the window timer only when the buffer transitions from empty.
  # Re-arming it on every append lets a steady trickle reset the window
  # indefinitely and buffer packets without ever flushing.
  defp maybe_start_timer(%{buffer_size: 0} = state) do
    %{state | timer_ref: :erlang.start_timer(@batch_timeout, self(), :batch_timeout)}
  end

  defp maybe_start_timer(state), do: state

  @impl true
  def handle_info({:timeout, timer_ref, :batch_timeout}, %{timer_ref: timer_ref} = state) do
    if state.buffer_size > 0 do
      process_batch(state.buffer, state.parent_pid)
    end

    {:noreply, %{state | buffer: [], buffer_size: 0, timer_ref: nil}}
  end

  # Timeout from a timer that was cancelled after its message already reached the
  # mailbox. Flushing here would coalesce nothing and shorten the batching window
  # for the batch that is currently filling up.
  def handle_info({:timeout, _stale_ref, :batch_timeout}, state) do
    {:noreply, state}
  end

  @impl true
  def handle_info({:DOWN, _ref, :process, pid, _reason}, state) when pid == state.parent_pid do
    # Parent LiveView process died, stop the batcher
    {:stop, :normal, state}
  end

  # Private functions

  defp cancel_timer(%{timer_ref: nil} = state), do: state

  defp cancel_timer(%{timer_ref: ref} = state) do
    _ = Process.cancel_timer(ref)
    %{state | timer_ref: nil}
  end

  defp process_batch(packets, parent_pid) do
    # Reverse to maintain chronological order
    packets = Enum.reverse(packets)

    # Send batch to parent LiveView
    send(parent_pid, {:packet_batch, packets})
  end

  defp accept_packet(state, packet) do
    sender = PacketUtils.get_packet_field(packet, :sender)
    received_at = PacketUtils.get_packet_field(packet, :received_at)

    with true <- is_binary(sender),
         false <- is_nil(received_at),
         latest = Map.get(state.latest_by_sender, sender),
         true <- newer_or_distinct?(packet, received_at, latest) do
      latest_by_sender =
        state.latest_by_sender
        |> Map.put(sender, packet)
        |> maybe_prune_dedupe()

      {:accept, %{state | latest_by_sender: latest_by_sender}}
    else
      false when is_binary(sender) and not is_nil(received_at) -> {:reject, state}
      _other -> {:accept, state}
    end
  end

  # Bound the dedupe map: it lives for the whole LiveView, so prune only once
  # it has passed the cap by a wide margin (sorting is O(n log n) per prune,
  # not per packet). Packets still dedupe against recent senders; only very
  # old or excess entries lose tracking.

  defp maybe_prune_dedupe(latest_by_sender)
       when map_size(latest_by_sender) <= @max_dedupe_senders + @dedupe_prune_margin, do: latest_by_sender

  defp maybe_prune_dedupe(latest_by_sender) do
    latest_by_sender
    |> Enum.sort_by(fn {_sender, latest} -> timestamp_sort_key(latest_timestamp(latest)) end, :desc)
    |> Enum.take(@max_dedupe_senders)
    |> Map.new()
  end

  defp timestamp_sort_key(%DateTime{} = ts), do: DateTime.to_unix(ts, :microsecond)
  defp timestamp_sort_key(%NaiveDateTime{} = ts), do: NaiveDateTime.diff(ts, ~N[1970-01-01 00:00:00], :microsecond)
  defp timestamp_sort_key(_), do: 0

  # Accept packets that are not strictly older than the sender's latest.
  # received_at is stamped at second precision, so distinct packets can share a
  # timestamp; when timestamps tie, fall back to packet identity so the same
  # packet redelivered is still rejected while a different packet is accepted.
  defp newer_or_distinct?(_packet, _incoming, nil), do: true

  defp newer_or_distinct?(packet, incoming, latest) do
    case {incoming, latest_timestamp(latest)} do
      {%DateTime{} = incoming_dt, %DateTime{} = latest_dt} ->
        timestamp_order(DateTime.compare(incoming_dt, latest_dt), packet, latest)

      {%NaiveDateTime{} = incoming_dt, %NaiveDateTime{} = latest_dt} ->
        timestamp_order(NaiveDateTime.compare(incoming_dt, latest_dt), packet, latest)

      _ ->
        true
    end
  end

  defp timestamp_order(:gt, _packet, _latest), do: true
  defp timestamp_order(:lt, _packet, _latest), do: false
  defp timestamp_order(:eq, packet, latest), do: distinct_packet?(packet, latest)

  defp latest_timestamp(latest) when is_map(latest), do: PacketUtils.get_packet_field(latest, :received_at)
  defp latest_timestamp(latest), do: latest

  defp distinct_packet?(packet, latest) do
    case {PacketUtils.get_packet_field(packet, :id), PacketUtils.get_packet_field(latest, :id)} do
      {id, id} when not is_nil(id) -> false
      {nil, nil} -> packet != latest
      _ -> true
    end
  end
end
