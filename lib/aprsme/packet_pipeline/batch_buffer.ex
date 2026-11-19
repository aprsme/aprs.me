defmodule Aprsme.PacketPipeline.BatchBuffer do
  @moduledoc """
  Batching policy for the packet consumer.

  Owns the pending-batch state and decides what a burst of GenStage events
  means: accumulate (`:hold`), flush now (`:process`), or process the oldest
  `max_batch_size` packets and carry the remainder (`:process_carry`).

  The internal `batch` list is stored reversed — newest event at the head —
  so appending a burst is a single `Enum.reverse(events, batch)` with no
  per-packet copying. Returned packet lists are always in arrival order.

  This module is pure: it never touches timers, the Repo, or PubSub. The
  consumer interprets the returned action and performs the side effects.
  """

  alias Aprsme.LogSanitizer

  require Logger

  defstruct batch: [],
            batch_length: 0,
            batch_size: 100,
            batch_timeout: 1000,
            max_batch_size: 1000

  @type t :: %__MODULE__{
          batch: [map()],
          batch_length: non_neg_integer(),
          batch_size: pos_integer(),
          batch_timeout: pos_integer(),
          max_batch_size: pos_integer()
        }

  @type action ::
          {:hold, t()}
          | {:process, list(map()), t()}
          | {:process_carry, list(map()), t()}

  @doc """
  Builds an empty buffer from resolved pipeline config values.
  """
  @spec new(keyword()) :: t()
  def new(opts) do
    %__MODULE__{
      batch_size: Keyword.get(opts, :batch_size, 100),
      batch_timeout: Keyword.get(opts, :batch_timeout, 1000),
      max_batch_size: Keyword.get(opts, :max_batch_size, 1000)
    }
  end

  @doc """
  Folds a burst of events into the buffer and returns `{action, buffer}`:

    * `{:hold, buffer}` — batch still filling; store `buffer`.
    * `{:process, packets, buffer}` — batch reached `batch_size`; `packets`
      is the whole pending batch in arrival order and `buffer` is empty.
    * `{:process_carry, packets, buffer}` — batch reached `max_batch_size`;
      `packets` is the oldest `max_batch_size` events in arrival order and
      `buffer` already holds the carryover remainder.

  The caller restarts the batch timer for `:process` and `:process_carry`,
  and processes `packets` through the writer.
  """
  @spec push(t(), list(map())) :: action()
  def push(%__MODULE__{} = buffer, events) do
    # Keep batch in reverse order for O(1) prepending.
    # Only reverse when processing.
    new_batch = Enum.reverse(events, buffer.batch)
    new_batch_length = buffer.batch_length + length(events)

    cond do
      new_batch_length >= buffer.max_batch_size ->
        oversized(buffer, new_batch, new_batch_length)

      new_batch_length >= buffer.batch_size ->
        {:process, Enum.reverse(new_batch), empty(buffer)}

      true ->
        {:hold, %{buffer | batch: new_batch, batch_length: new_batch_length}}
    end
  end

  @doc """
  Drains the pending batch into arrival order — used by the batch-timeout
  path, which flushes whatever accumulated regardless of size.
  """
  @spec drain(t()) :: {list(map()), t()}
  def drain(%__MODULE__{} = buffer) do
    {Enum.reverse(buffer.batch), empty(buffer)}
  end

  @doc """
  Returns a fresh `:process_batch` timer reference for `timeout` ms.
  The consumer owns cancelling the previous timer; this only creates.
  """
  @spec new_timer(pos_integer()) :: reference()
  def new_timer(timeout), do: :erlang.start_timer(timeout, self(), :process_batch)

  @doc """
  Batch utilization check using pre-computed length to avoid O(n) traversals.
  """
  @spec check_utilization(non_neg_integer(), integer()) :: :ok
  def check_utilization(batch_length, max_size) when batch_length > max_size * 0.8 do
    Logger.warning("Batch size approaching limit",
      batch_status:
        LogSanitizer.log_data(
          current_size: batch_length,
          max_size: max_size,
          utilization_percent: trunc(batch_length / max_size * 100)
        )
    )
  end

  def check_utilization(_batch_length, _max_size), do: :ok

  defp empty(buffer), do: %{buffer | batch: [], batch_length: 0}

  # Handle oversized batch.
  # Process the oldest `max_size` packets now and keep the rest for the next
  # batch cycle — dropping them here would silently lose packets that the
  # producer has already acknowledged.
  defp oversized(buffer, batch, _length) do
    # Reverse once to process in arrival order
    reversed_batch = Enum.reverse(batch)
    {process_now, remainder} = Enum.split(reversed_batch, buffer.max_batch_size)

    # Keep the remainder queued. Internal batch is stored reversed
    # (newest-at-head) so re-reverse the leftover arrival-order slice.
    carryover_batch = Enum.reverse(remainder)
    carryover_length = length(remainder)

    if carryover_length > 0 do
      Logger.info("Carrying over #{carryover_length} packets past batch-size limit to next cycle",
        batch_info:
          LogSanitizer.log_data(
            carryover_count: carryover_length,
            processed_count: length(process_now)
          )
      )
    end

    carry_buffer = %{buffer | batch: carryover_batch, batch_length: carryover_length}
    {:process_carry, process_now, carry_buffer}
  end
end
