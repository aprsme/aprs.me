defmodule Aprsme.ConnectionMonitor do
  @moduledoc """
  Monitors system load and LiveView connections to implement connection draining
  when load is imbalanced across cluster nodes.
  """
  use GenServer

  require Logger

  @check_interval to_timeout(second: 30)
  # Start draining if CPU usage > 70%
  @cpu_threshold 0.7
  # Drain if this node has 2x more connections than average
  @connection_imbalance_ratio 2.0
  # Drain 10% of connections when triggered
  @drain_percentage 0.1

  defstruct [
    :node_stats,
    :local_connections,
    :draining,
    :last_check,
    :monitors,
    :cpu_sample,
    cpu_usage: 0.0
  ]

  @type t :: %__MODULE__{
          node_stats: %{optional(node()) => map()},
          local_connections: non_neg_integer(),
          draining: boolean(),
          last_check: integer(),
          monitors: %{optional(pid()) => {reference(), non_neg_integer()}},
          cpu_sample: term(),
          cpu_usage: float()
        }

  def start_link(opts) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @impl true
  def init(_opts) do
    # Only start if clustering is enabled
    if cluster_enabled?() do
      # Enable scheduler wall time so sample_cpu/1 has data to measure. The
      # flag stays on for as long as this (long-lived) process is alive.
      _ = :erlang.system_flag(:scheduler_wall_time, true)

      schedule_check()

      {:ok,
       %__MODULE__{
         node_stats: %{},
         local_connections: 0,
         draining: false,
         last_check: System.monotonic_time(:second),
         monitors: %{},
         # Baseline sample so the first check measures a real interval rather
         # than the whole window since the flag was enabled.
         cpu_sample: take_cpu_sample(),
         cpu_usage: 0.0
       }}
    else
      :ignore
    end
  end

  @doc """
  Register a new LiveView connection
  """
  def register_connection do
    if cluster_enabled?() do
      GenServer.cast(__MODULE__, {:register_connection, self()})
    end
  end

  @doc """
  Unregister a LiveView connection
  """
  def unregister_connection do
    if cluster_enabled?() do
      GenServer.cast(__MODULE__, {:unregister_connection, self()})
    end
  end

  @doc """
  Check if this node should accept new connections
  """
  def accepting_connections? do
    if cluster_enabled?() and Process.whereis(__MODULE__) != nil do
      GenServer.call(__MODULE__, :accepting_connections?)
    else
      true
    end
  end

  @doc """
  Get current node statistics
  """
  def get_stats do
    if cluster_enabled?() and Process.whereis(__MODULE__) != nil do
      GenServer.call(__MODULE__, :get_stats)
    else
      %{connections: 0, cpu: 0.0, memory: 0.0}
    end
  end

  @impl true
  def handle_cast({:register_connection, pid}, state) do
    monitors =
      case Map.get(state.monitors, pid) do
        nil -> Map.put(state.monitors, pid, {Process.monitor(pid), 1})
        {ref, count} -> Map.put(state.monitors, pid, {ref, count + 1})
      end

    {:noreply, %{state | local_connections: state.local_connections + 1, monitors: monitors}}
  end

  @impl true
  def handle_cast({:unregister_connection, pid}, state) do
    monitors =
      case Map.get(state.monitors, pid) do
        nil ->
          state.monitors

        {ref, 1} ->
          _ = Process.demonitor(ref, [:flush])
          Map.delete(state.monitors, pid)

        {ref, count} ->
          Map.put(state.monitors, pid, {ref, count - 1})
      end

    {:noreply, %{state | local_connections: max(0, state.local_connections - 1), monitors: monitors}}
  end

  @impl true
  def handle_cast({:load_check_complete, node_stats}, state) do
    new_state =
      %{state | node_stats: node_stats}
      |> analyze_load()
      |> maybe_trigger_draining()

    {:noreply, new_state}
  end

  @impl true
  def handle_call(:accepting_connections?, _from, state) do
    {:reply, not state.draining, state}
  end

  @impl true
  def handle_call(:get_stats, _from, state) do
    stats = %{
      connections: state.local_connections,
      # The value measured at the last :check_load. Sampling here would be
      # wrong: this call arrives via :rpc.call from a peer, and a fresh sample
      # needs a previous one to diff against.
      cpu: state.cpu_usage,
      memory: get_memory_usage(),
      draining: state.draining
    }

    {:reply, stats, state}
  end

  @impl true
  def handle_info(:check_load, state) do
    # Measure CPU over the interval since the previous check by diffing the
    # stored scheduler sample against a fresh one. Memory has no such state.
    state = sample_cpu(state)
    local_cpu = state.cpu_usage

    # Run the cluster stats gather in a separate task so slow/unreachable
    # nodes don't block this GenServer (callers use 5s GenServer.call timeouts
    # while the RPC fan-out can take longer).
    local_connections = state.local_connections
    draining = state.draining

    _ =
      Task.start(fn ->
        node_stats = gather_cluster_stats(local_connections, draining, local_cpu)
        GenServer.cast(__MODULE__, {:load_check_complete, node_stats})
      end)

    schedule_check()
    {:noreply, state}
  end

  @impl true
  def handle_info({:DOWN, ref, :process, pid, _reason}, state) do
    case Map.get(state.monitors, pid) do
      {^ref, count} ->
        {:noreply,
         %{
           state
           | local_connections: max(0, state.local_connections - count),
             monitors: Map.delete(state.monitors, pid)
         }}

      _ ->
        {:noreply, state}
    end
  end

  defp gather_cluster_stats(local_connections, draining, local_cpu) do
    # Compute local stats directly rather than via GenServer.call so the check
    # doesn't depend on this GenServer's message queue.
    local_stats = %{
      connections: local_connections,
      cpu: local_cpu,
      memory: get_memory_usage(),
      draining: draining
    }

    # Get stats from remote nodes via RPC, in parallel so a single slow/unreachable
    # node can't serialize the whole cluster check behind `5000ms * length(Node.list())`.
    remote_stats =
      Node.list()
      |> Task.async_stream(
        fn remote_node -> {remote_node, :rpc.call(remote_node, __MODULE__, :get_stats, [], 5000)} end,
        timeout: 5500,
        on_timeout: :kill_task
      )
      |> Enum.reduce(%{}, fn
        {:ok, {_remote_node, {:badrpc, _}}}, acc -> acc
        {:ok, {remote_node, stats}}, acc -> Map.put(acc, remote_node, stats)
        {:exit, _reason}, acc -> acc
      end)

    Map.put(remote_stats, Node.self(), local_stats)
  end

  defp analyze_load(state) do
    local_stats = Map.get(state.node_stats, Node.self(), %{})
    cpu_usage = Map.get(local_stats, :cpu, 0.0)

    # Draining only helps when a peer can absorb the shed viewers: one that is
    # below the CPU threshold and not already draining. With no absorbing peer
    # (single replica, or every peer saturated) a drain reconnects viewers to
    # this same busy node and adds load, so never drain.
    absorbing_connections =
      for {node, stats} <- state.node_stats,
          node != Node.self(),
          Map.get(stats, :cpu, 0.0) <= @cpu_threshold,
          Map.get(stats, :draining, false) != true do
        Map.get(stats, :connections, 0)
      end

    should_drain =
      cond do
        absorbing_connections == [] ->
          false

        # High CPU usage: shed connections toward the lighter peer.
        cpu_usage > @cpu_threshold ->
          Logger.info("Node #{Node.self()} CPU usage high: #{Float.round(cpu_usage * 100, 1)}%")
          true

        # This node holds far more connections than its peers. Comparing to
        # the peer average lets the rule fire: the old cluster average
        # included local, so with two nodes `local > local + peer` was never
        # true.
        state.local_connections > avg(absorbing_connections) * @connection_imbalance_ratio ->
          Logger.info(
            "Node #{Node.self()} has #{state.local_connections} connections, peer avg: #{Float.round(avg(absorbing_connections), 1)}"
          )

          true

        # Otherwise, stop draining if we were
        true ->
          false
      end

    %{state | draining: should_drain}
  end

  defp avg(list), do: Enum.sum(list) / length(list)

  defp maybe_trigger_draining(%{draining: true, local_connections: connections} = state) when connections > 0 do
    # Broadcast the percentage of connections each LiveView should drop.
    # Consumers treat this as a probability: :rand.uniform(100) <= percent.
    percent = max(1, min(round(@drain_percentage * 100), 100))

    Logger.info("Draining #{percent}% of #{connections} connections from node #{Node.self()}")

    # Broadcast drain event to LiveViews
    _ =
      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "connection:drain:#{Node.self()}",
        {:drain_connections, percent}
      )

    state
  end

  defp maybe_trigger_draining(state), do: state

  # Updates `cpu_usage` with BEAM scheduler utilization over the interval since
  # the stored `cpu_sample`, and stores a fresh sample for the next interval.
  #
  # Deliberately not :cpu_sup.util/0, which reports host-wide CPU; the database
  # runs on the same host, so Postgres load would drain web viewers that have
  # nowhere else to go anyway. Deliberately not a raw
  # :erlang.statistics(:scheduler_wall_time_all) ratio either: that includes
  # dirty I/O schedulers (which stay idle and cap the ratio well below the
  # threshold) and is a lifetime average since the flag was enabled, so a real
  # spike barely moves it.
  @spec sample_cpu(t()) :: t()
  defp sample_cpu(state) do
    current = take_cpu_sample()
    %{state | cpu_sample: current, cpu_usage: cpu_utilization(state.cpu_sample, current)}
  end

  defp take_cpu_sample do
    :scheduler.get_sample()
  rescue
    _ -> :undefined
  end

  defp cpu_utilization(:undefined, _current), do: 0.0
  defp cpu_utilization(_previous, :undefined), do: 0.0
  defp cpu_utilization(nil, _current), do: 0.0

  defp cpu_utilization(previous, current) do
    # :weighted covers normal and dirty CPU schedulers, weighted against the
    # CPU time actually available, and excludes dirty I/O schedulers.
    case List.keyfind(:scheduler.utilization(previous, current), :weighted, 0) do
      {:weighted, util, _percent} when is_number(util) -> util / 1
      _ -> 0.0
    end
  rescue
    _ -> 0.0
  end

  defp get_memory_usage do
    mem_data = :erlang.memory()
    total = Keyword.get(mem_data, :total, 0)
    # processes + system = total; report process memory as fraction of total
    processes = Keyword.get(mem_data, :processes, 0)

    if total > 0 do
      processes / total
    else
      0.0
    end
  rescue
    _ -> 0.0
  end

  defp schedule_check do
    Process.send_after(self(), :check_load, @check_interval)
  end

  defp cluster_enabled? do
    Application.get_env(:aprsme, :cluster_enabled, false)
  end
end
