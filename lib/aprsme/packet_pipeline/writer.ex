defmodule Aprsme.PacketPipeline.Writer do
  @moduledoc """
  Persists classified packet rows and fans the inserted ones out to
  subscribers.
  The interface is deliberately small: `process_batch/1` takes raw parser
  packets, runs them through `Aprsme.PacketIngest`, chunks by the configured
  batch size, and for each chunk does `Repo.insert_all` + broadcast. Batch
  insert failure falls back to per-row inserts so one bad row cannot sink the
  chunk; broadcasts go through the supervised task pool unless the pool sheds
  them, in which case they run inline.

  Only rows PostgreSQL actually inserted are broadcast — `on_conflict:
  :nothing` makes replays indistinguishable from inserts unless the returned
  primary keys are consulted.
  """

  alias Aprsme.Cluster.PacketDistributor
  alias Aprsme.LogSanitizer
  alias Aprsme.PacketIngest
  alias Aprsme.PacketPipeline.Config
  alias Aprsme.Repo
  alias Phoenix.PubSub

  require Logger

  # PostgreSQL insert options tuned for synchronous_commit=off.
  # `returning` yields the composite primary key of the rows that were actually
  # inserted. `on_conflict: :nothing` silently skips replays, so this is the only
  # way to broadcast exactly the packets that became new database rows.
  @insert_opts [
    returning: [:id, :received_at],
    on_conflict: :nothing,
    conflict_target: [:id, :received_at],
    timeout: 60_000
  ]

  # Per-row fallback options: the returned count alone distinguishes a real
  # insert from a conflict that was skipped.
  @individual_insert_opts [
    returning: false,
    on_conflict: :nothing,
    conflict_target: [:id, :received_at],
    timeout: 60_000
  ]

  @doc """
  Processes a batch of parser packet maps: prepares, classifies, chunks and
  inserts them, broadcasting whatever PostgreSQL accepted. Returns
  {inserted_count, error_count} so shutdown drains can log the outcome.

  The chunk size comes from `Aprsme.PacketPipeline.Config`; clustering and
  test-env routing are read live so a mid-flight env change is honored.
  """
  @spec process_batch(list(map())) :: {non_neg_integer(), non_neg_integer()}
  def process_batch(packets) do
    chunk_size = Config.get(Config.resolve([]), :batch_size)
    cluster_active = Aprsme.Cluster.active?()
    test_env = Application.get_env(:aprsme, :env) == :test

    # Monitor memory usage before processing (only this process)
    {:memory, memory_before} = Process.info(self(), :memory)
    start_time = System.monotonic_time(:millisecond)

    # Use Stream for memory-efficient processing
    {success_count, error_count} =
      packets
      |> Stream.chunk_every(chunk_size)
      |> Stream.map(&process_chunk(&1, cluster_active, test_env))
      |> Enum.reduce({0, 0}, fn {success, error}, {total_success, total_error} ->
        {total_success + success, total_error + error}
      end)

    end_time = System.monotonic_time(:millisecond)
    duration = end_time - start_time

    # Monitor memory usage after processing (only this process)
    {:memory, memory_after} = Process.info(self(), :memory)
    memory_diff = memory_after - memory_before

    # Get current process memory info
    process_info = Process.info(self(), [:memory, :heap_size, :total_heap_size])

    # Force garbage collection if memory usage is high
    # 50MB threshold for memory diff (per process)
    # 100MB threshold for process memory
    if memory_diff > 52_428_800 or process_info[:memory] > 104_857_600 do
      :erlang.garbage_collect()

      Logger.warning("High memory usage detected, forced garbage collection",
        memory_info:
          LogSanitizer.log_data(
            memory_diff_bytes: memory_diff,
            process_memory: process_info[:memory],
            heap_size: process_info[:heap_size],
            total_heap_size: process_info[:total_heap_size],
            batch_size: length(packets),
            gc_forced: true
          )
      )
    end

    :telemetry.execute(
      [
        :aprsme,
        :packet_pipeline,
        :batch
      ],
      %{
        count: length(packets),
        success: success_count,
        error: error_count,
        duration_ms: duration,
        memory_diff: memory_diff
      },
      %{}
    )

    {success_count, error_count}
  end

  @spec process_chunk(list(map()), boolean(), boolean()) :: {non_neg_integer(), non_neg_integer()}
  defp process_chunk(packets, cluster_active, test_env) do
    {rows, invalid_count} = PacketIngest.classify(packets)
    insert_and_broadcast(rows, invalid_count, cluster_active, test_env)
  end

  @spec insert_and_broadcast(list({tuple(), map(), map()}), non_neg_integer(), boolean(), boolean()) ::
          {non_neg_integer(), non_neg_integer()}
  defp insert_and_broadcast([], invalid_count, _cluster_active, _test_env), do: {0, invalid_count}

  defp insert_and_broadcast(rows, invalid_count, cluster_active, test_env) do
    insert_attrs = Enum.map(rows, fn {_key, attrs, _bcast} -> attrs end)

    try do
      {inserted_count, inserted_rows} = Repo.insert_all(Aprsme.Packet, insert_attrs, @insert_opts)

      _ = broadcast_inserted(rows, inserted_rows, cluster_active, test_env)

      {inserted_count, invalid_count}
    rescue
      error ->
        if row_error?(error) do
          Logger.error("Batch insert failed: #{inspect(error)}, falling back to individual inserts")

          # One bad row sank the statement; insert the rest one at a time so
          # partial success is possible.
          {fallback_inserted, conflicts, fallback_bcasts} = insert_individually(rows)

          # Broadcast whatever was actually inserted
          _ =
            if fallback_bcasts != [] do
              broadcast_packets_async(fallback_bcasts, cluster_active, test_env)
            end

          {fallback_inserted, invalid_count + length(rows) - fallback_inserted - conflicts}
        else
          # The database, not a row, is the problem (connection lost, pool
          # timeout, no partition for the day). Retrying row by row would send
          # N more statements into the same failure, each logging its own
          # error, so fail the chunk once.
          Logger.error("Batch insert of #{length(rows)} packets failed, not retrying row by row: #{inspect(error)}")

          {0, invalid_count + length(rows)}
        end
    end
  end

  @doc """
  True when `error` is caused by the data of one or more rows (a value that
  does not fit its column, a violated row constraint), so inserting the rows
  individually can salvage the good ones. Anything else — connection loss,
  queue timeouts, a missing partition, unknown failures — affects the whole
  batch and is not worth retrying per row.
  """
  @spec row_error?(Exception.t()) :: boolean()
  def row_error?(%Ecto.ChangeError{}), do: true
  def row_error?(%ArgumentError{}), do: true
  # A value Postgrex cannot encode for its parameter type (e.g. an integer out of range).
  def row_error?(%DBConnection.EncodeError{}), do: true

  def row_error?(%Postgrex.Error{postgres: %{pg_code: pg_code} = postgres}) when is_binary(pg_code) do
    cond do
      # "no partition of relation "packets" found for row" is reported as a
      # check violation but is about the table layout, not the row.
      pg_code == "23514" -> not (to_string(postgres[:message]) =~ "no partition")
      String.starts_with?(pg_code, "22") -> true
      pg_code in ["23502", "23503", "23505"] -> true
      true -> false
    end
  end

  def row_error?(_error), do: false

  # Broadcast only the rows PostgreSQL reported as inserted. Rows skipped by
  # `on_conflict: :nothing` are replays of an already stored packet and must not
  # be published as new packets.
  defp broadcast_inserted(rows, inserted_rows, cluster_active, test_env) do
    inserted_keys = MapSet.new(inserted_rows, &PacketIngest.packet_key/1)

    bcasts =
      for {key, _attrs, bcast} <- rows, MapSet.member?(inserted_keys, key) do
        bcast
      end

    if bcasts != [] do
      broadcast_packets_async(bcasts, cluster_active, test_env)
    end
  end

  # Fall back to inserting packets one at a time when the batch insert fails.
  # Per-row `insert_all` is used instead of `Repo.insert/2` because its returned
  # count distinguishes a real insert from a skipped conflict — `Repo.insert/2`
  # with `on_conflict: :nothing` answers `{:ok, struct}` either way.
  # Returns {inserted_count, conflict_count, broadcast_infos_for_inserted_rows}.
  @spec insert_individually(list({tuple(), map(), map()})) ::
          {non_neg_integer(), non_neg_integer(), list(map())}
  defp insert_individually(rows) do
    {inserted, conflicts, bcasts_rev} =
      Enum.reduce(rows, {0, 0, []}, fn {_key, insert_attrs, bcast}, {inserted, conflicts, bcasts} ->
        try do
          case Repo.insert_all(Aprsme.Packet, [insert_attrs], @individual_insert_opts) do
            {0, _} -> {inserted, conflicts + 1, bcasts}
            {_inserted_count, _} -> {inserted + 1, conflicts, [bcast | bcasts]}
          end
        rescue
          error ->
            Logger.error("Individual insert failed: #{inspect(error)}")
            {inserted, conflicts, bcasts}
        end
      end)

    {inserted, conflicts, Enum.reverse(bcasts_rev)}
  end

  # Broadcast packets asynchronously using supervised task pool.
  # Failures here were previously silent — the Task died, the broadcast never
  # reached subscribers, and there was no log trail. Rescue and log so
  # operational issues (PubSub down, serialization bugs) are observable.
  defp broadcast_packets_async(bcasts, cluster_active, test_env) do
    fun = fn ->
      Enum.each(bcasts, fn bcast ->
        try do
          broadcast_single_packet(bcast, cluster_active)
        rescue
          error ->
            Logger.error("Packet broadcast failed: #{inspect(error)}",
              broadcast_error:
                LogSanitizer.log_data(
                  error: Exception.message(error),
                  routing_callsign: Map.get(bcast, :routing_callsign)
                )
            )
        end
      end)
    end

    if test_env do
      fun.()
      {:ok, self()}
    else
      case Aprsme.BroadcastTaskSupervisor.async_execute(fun) do
        {:ok, _pid} ->
          {:ok, :dispatched}

        other ->
          # The shared pool sheds work at its ceiling; a shed broadcast means
          # these packets reach the DB but never map/mobile clients. Log so the
          # drop is observable, then broadcast inline — each PubSub broadcast
          # is a local send and stays cheap relative to the insert we just did.
          Logger.warning("Packet broadcast shed by task pool (#{inspect(other)}); broadcasting inline")
          fun.()
          other
      end
    end
  end

  defp broadcast_single_packet(
         %{payload: packet, routing_callsign: routing_callsign, has_weather: has_weather?},
         cluster_active
       ) do
    if cluster_active do
      PacketDistributor.distribute_packet(packet)
    else
      Aprsme.SpatialPubSub.broadcast_packet(packet)
    end

    broadcast_legacy_topics(packet, routing_callsign, has_weather?)
  end

  # Replaces the `aprs_packets` pg_notify path (removed as a DB trigger).
  defp broadcast_legacy_topics(packet, routing_callsign, has_weather?) do
    # Hot path: PubSub.broadcast failures tolerated (logged by PubSub itself).
    _ = PubSub.broadcast(Aprsme.PubSub, "postgres:aprsme_packets", {:postgres_packet, packet})

    _ =
      if is_binary(routing_callsign) and routing_callsign != "" do
        _ = PubSub.broadcast(Aprsme.PubSub, "packets:#{routing_callsign}", {:postgres_packet, packet})

        if has_weather? do
          PubSub.broadcast(Aprsme.PubSub, "weather:#{routing_callsign}", {:weather_packet, packet})
        end
      end

    :ok
  end
end
