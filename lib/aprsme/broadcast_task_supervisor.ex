defmodule Aprsme.BroadcastTaskSupervisor do
  @moduledoc """
  A dedicated Task.Supervisor for running background work off the calling
  process, preventing the main GenServer processes from blocking on I/O
  operations.

  `pool_size` is an enforced concurrency ceiling for `async_execute/1`, the
  entrypoint for arbitrary background work: once that many `async_execute/1`
  tasks are in flight, further calls are shed rather than queued.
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

    try do
      case Task.Supervisor.start_child(@pool_name, wrapped) do
        {:ok, _pid} = ok ->
          ok

        {:error, _reason} = error ->
          release_task()
          error
      end
    catch
      # start_child exits (e.g. :noproc while the supervisor restarts) rather
      # than returning {:error, _}. Release the admitted slot and report an
      # error tuple so the exit neither leaks capacity nor propagates into
      # callers that would misread it as an insert failure.
      :exit, reason ->
        release_task()
        {:error, reason}
    end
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
