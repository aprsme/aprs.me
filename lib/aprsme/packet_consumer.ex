defmodule Aprsme.PacketConsumer do
  @moduledoc """
  GenStage consumer that batches APRS packets and inserts them into the database
  efficiently to reduce database load.

  The consumer owns only the GenStage lifecycle and timer mechanics. Batching
  policy lives in `Aprsme.PacketPipeline.BatchBuffer`, the parser-map →
  storage-row transform in `Aprsme.PacketIngest`, and persistence + broadcast
  fan-out in `Aprsme.PacketPipeline.Writer`.
  """
  use GenStage

  alias Aprsme.PacketPipeline.BatchBuffer
  alias Aprsme.PacketPipeline.Config
  alias Aprsme.PacketPipeline.Writer

  require Logger

  defstruct batch: nil,
            batch_size: 100,
            batch_timeout: 1000,
            max_batch_size: 1000,
            timer: nil

  @type t :: %__MODULE__{
          batch: BatchBuffer.t() | nil,
          batch_size: pos_integer(),
          batch_timeout: pos_integer(),
          max_batch_size: pos_integer(),
          timer: reference() | nil
        }

  @spec start_link(keyword()) :: GenServer.on_start()
  def start_link(opts \\ []) do
    # Allow unnamed consumers for pool usage
    name = opts[:name]

    if name do
      GenStage.start_link(__MODULE__, opts, name: name)
    else
      GenStage.start_link(__MODULE__, opts)
    end
  end

  @impl true
  def init(opts) do
    # Trap exits so a supervisor stop (`:shutdown`) runs terminate/2, which
    # flushes the pending batch instead of killing the process outright.
    Process.flag(:trap_exit, true)

    config = Config.resolve(opts)

    batch_size = Keyword.get(opts, :batch_size, Config.get(config, :batch_size))
    batch_timeout = Keyword.get(opts, :batch_timeout, Config.get(config, :batch_timeout))
    max_batch_size = Keyword.get(opts, :max_batch_size, Config.get(config, :max_batch_size))

    buffer =
      BatchBuffer.new(
        batch_size: batch_size,
        batch_timeout: batch_timeout,
        max_batch_size: max_batch_size
      )

    # Start a timer for batch processing. `:erlang.start_timer/3` tags the
    # timeout message with the timer reference so a message that was already in
    # the mailbox when the timer was cancelled can be recognized and ignored.
    timer = BatchBuffer.new_timer(batch_timeout)

    # Extract subscription options if provided
    subscribe_to = opts[:subscribe_to] || [{Aprsme.PacketProducer, max_demand: opts[:max_demand] || 250}]

    {:consumer,
     %__MODULE__{
       batch: buffer,
       batch_size: batch_size,
       batch_timeout: batch_timeout,
       max_batch_size: max_batch_size,
       timer: timer
     }, subscribe_to: subscribe_to}
  end

  @impl true
  def handle_events(events, _from, state) do
    case BatchBuffer.push(state.batch, events) do
      {:hold, buffer} ->
        {:noreply, [], %{state | batch: buffer}}

      {:process, packets, buffer} ->
        _ = Writer.process_batch(packets)
        {:noreply, [], restart_batch_timer(%{state | batch: buffer})}

      {:process_carry, packets, buffer} ->
        _ = Writer.process_batch(packets)
        {:noreply, [], restart_batch_timer(%{state | batch: buffer})}
    end
  end

  @impl true
  # Pattern matching for empty batch
  def handle_info({:timeout, timer, :process_batch}, %{timer: timer, batch: %{batch_length: 0}} = state) do
    # Just restart the timer for empty batch
    new_state = start_batch_timer(state)
    {:noreply, [], new_state}
  end

  # Pattern matching for non-empty batch
  def handle_info({:timeout, timer, :process_batch}, %{timer: timer, batch: buffer} = state)
      when is_struct(buffer, BatchBuffer) do
    BatchBuffer.check_utilization(buffer.batch_length, buffer.max_batch_size)
    {packets, drained} = BatchBuffer.drain(buffer)
    _ = Writer.process_batch(packets)

    new_state = start_batch_timer(%{state | batch: drained})
    {:noreply, [], new_state}
  end

  # Timeout from a timer that has already been cancelled and replaced.
  # Process.cancel_timer/1 cannot retract a message that already reached the
  # mailbox, and flushing the current batch here would defeat the batching
  # window entirely.
  def handle_info({:timeout, _stale_timer, :process_batch}, state) do
    {:noreply, [], state}
  end

  # Trapping exits turns exit signals from linked processes other than the
  # parent supervisor into messages; ignore them rather than crash.
  def handle_info({:EXIT, _pid, _reason}, state) do
    {:noreply, [], state}
  end

  @impl true
  # A consumer stopped during shutdown still holds a partial batch; without a
  # flush here every deploy would silently drop it.
  def terminate(_reason, %{batch: %BatchBuffer{} = buffer}) do
    {packets, _drained} = BatchBuffer.drain(buffer)

    if packets != [] do
      {written, dropped} = Writer.process_batch(packets)
      Logger.info("Shutdown flush wrote #{written} packets (#{dropped} dropped)")
    end

    :ok
  end

  def terminate(_reason, _state), do: :ok

  # Cancel the in-flight batch timer, if any, and schedule a fresh one. A stale
  # timeout already sitting in the mailbox is identified by its timer reference
  # and ignored by handle_info/2.
  defp restart_batch_timer(%{timer: nil} = state), do: start_batch_timer(state)

  defp restart_batch_timer(%{timer: timer} = state) do
    _ = Process.cancel_timer(timer)
    start_batch_timer(state)
  end

  # Helper to start batch timer
  @spec start_batch_timer(t()) :: t()
  defp start_batch_timer(%{batch_timeout: timeout} = state) do
    timer = BatchBuffer.new_timer(timeout)
    %{state | timer: timer}
  end
end
