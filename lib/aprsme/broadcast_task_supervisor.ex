defmodule Aprsme.BroadcastTaskSupervisor do
  @moduledoc """
  A dedicated Task.Supervisor for handling broadcast operations efficiently.

  This supervisor manages a pool of tasks for broadcasting packets to multiple
  clients concurrently, preventing the main GenServer processes from blocking
  on I/O operations.

  `pool_size` is an enforced concurrency ceiling for `async_execute/1`, the
  entrypoint for arbitrary background work: once that many `async_execute/1`
  tasks are in flight, further calls are shed. The `broadcast_*` functions are
  bounded upstream by the packet consumer pool that drives them and are
  deliberately never shed, so a saturated ceiling cannot drop packet
  broadcasts to subscribed clients.
  """

  use Supervisor

  @pool_name :broadcast_task_pool

  def start_link(init_arg) do
    Supervisor.start_link(__MODULE__, init_arg, name: __MODULE__)
  end

  @impl true
  def init(_init_arg) do
    # Calculate optimal pool size based on schedulers
    pool_size = System.schedulers_online() * 2

    children = [
      {Task.Supervisor, name: @pool_name}
    ]

    # Store pool configuration in persistent_term for fast access
    :persistent_term.put({__MODULE__, :pool_size}, pool_size)
    :persistent_term.put({__MODULE__, :pool_name}, @pool_name)
    :persistent_term.put({__MODULE__, :in_flight}, :atomics.new(1, []))

    Supervisor.init(children, strategy: :one_for_one)
  end

  @doc """
  Broadcasts a message to multiple topics asynchronously using the task pool.

  Uses `Task.Supervisor.start_child/2` for fire-and-forget execution.
  The spawned task is not linked to the caller and does not send reply
  messages back, avoiding orphaned `{ref, result}` and `:DOWN` messages
  in the calling process mailbox.

  ## Parameters
    - topics: List of PubSub topics to broadcast to
    - message: The message to broadcast
    - pubsub: The PubSub server (defaults to Aprsme.PubSub)

  ## Returns
    - {:ok, pid} of the spawned task
  """
  def broadcast_async(topics, message, pubsub \\ Aprsme.PubSub) do
    Task.Supervisor.start_child(@pool_name, fn ->
      # Use Stream for memory efficiency with large topic lists
      topics
      # Process in chunks to balance load
      |> Stream.chunk_every(10)
      |> Enum.each(fn topic_chunk ->
        broadcast_to_topics(topic_chunk, message, pubsub)
      end)
    end)
  end

  @doc """
  Broadcasts a single message to a topic asynchronously.
  """
  def broadcast_one_async(topic, message, pubsub \\ Aprsme.PubSub) do
    Task.Supervisor.start_child(@pool_name, fn ->
      Phoenix.PubSub.broadcast(pubsub, topic, message)
    end)
  end

  @doc """
  Executes a function asynchronously in the broadcast pool.

  The pool has a hard concurrency ceiling (`pool_size`). When it is at capacity
  the call is shed — the function is not run and `:dropped` is returned rather
  than queueing unboundedly or blocking the caller.

  Returns `{:ok, pid}` when the task started, `{:error, reason}` when the
  supervisor refused the child, or `:dropped` when the pool was full.
  """
  def async_execute(fun) when is_function(fun, 0) do
    case admit_task() do
      :ok -> start_admitted_task(fun)
      :dropped -> :dropped
    end
  end

  # Runs `fun` in the pool with its slot released once the task finishes, by
  # normal return or by raise. A supervisor refusal releases the slot too, so a
  # failed start can never leak capacity.
  defp start_admitted_task(fun) do
    wrapped = fn ->
      try do
        fun.()
      after
        release_task()
      end
    end

    case Task.Supervisor.start_child(@pool_name, wrapped) do
      {:ok, _pid} = ok ->
        ok

      {:error, _reason} = error ->
        release_task()
        error
    end
  end

  @doc """
  Gets statistics about the broadcast pool.

  `in_flight` counts the `async_execute/1` tasks currently holding a slot
  against `pool_size`; `active_tasks` counts every child, broadcasts included.
  """
  def get_stats do
    children = Task.Supervisor.children(@pool_name)

    %{
      active_tasks: length(children),
      in_flight: :atomics.get(in_flight(), 1),
      pool_size: :persistent_term.get({__MODULE__, :pool_size}, 0),
      scheduler_usage: scheduler_usage()
    }
  end

  # Calculate approximate scheduler usage
  defp scheduler_usage do
    # In test env, skip expensive sampling and return dummy value
    if Application.get_env(:aprsme, :env) == :test do
      0.0
    else
      sample_seconds = Application.get_env(:aprsme, :scheduler_sample_seconds, 1)
      compute_scheduler_usage(sample_seconds)
    end
  rescue
    _ -> 0.0
  end

  # When sample_seconds is 0, use sample-pair API to avoid blocking.
  defp compute_scheduler_usage(0) do
    sample = :scheduler.sample_all()

    sample
    |> :scheduler.utilization()
    |> Enum.map(fn {_, usage, _} -> usage end)
    |> Enum.sum()
    |> Kernel./(System.schedulers_online())
    |> Float.round(2)
  end

  defp compute_scheduler_usage(seconds) when is_integer(seconds) and seconds > 0 do
    seconds
    |> :scheduler.utilization()
    |> Enum.map(fn {_, usage, _} -> usage end)
    |> Enum.sum()
    |> Kernel./(System.schedulers_online())
    |> Float.round(2)
  end

  # Private helper to broadcast to multiple topics
  defp broadcast_to_topics(topics, message, pubsub) do
    Enum.each(topics, fn topic ->
      Phoenix.PubSub.broadcast(pubsub, topic, message)
    end)
  end

  # Atomically reserve a pool slot. Returns :ok when admitted, :dropped when the
  # pool is already at its concurrency ceiling. A rejected reservation undoes
  # its own increment so the counter never drifts above `pool_size`.
  defp admit_task do
    if :atomics.add_get(in_flight(), 1, 1) > pool_size() do
      :atomics.sub(in_flight(), 1, 1)
      :dropped
    else
      :ok
    end
  end

  defp release_task do
    :atomics.sub(in_flight(), 1, 1)
    :ok
  end

  defp pool_size do
    :persistent_term.get({__MODULE__, :pool_size}, System.schedulers_online() * 2)
  end

  defp in_flight do
    :persistent_term.get({__MODULE__, :in_flight})
  end
end
