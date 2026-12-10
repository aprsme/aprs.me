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
  alias Aprsme.Packets
  alias Aprsme.Packets.WeatherStations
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

  # A fast database-level failure (connection reset during a failover, pool
  # queue timeout) drops the whole chunk on the floor unless the same insert
  # is retried. The retry is deliberately small and bounded twice: at most
  # three attempts, and no new attempt once @insert_retry_deadline_ms of wall
  # clock has passed since the first one. A slow failure (an insert stuck
  # behind a lock until its 60s timeout fires) therefore is not retried at
  # all, so one chunk cannot hold the single consumer for minutes while the
  # producer buffer overflows. A missing partition is not retried either: it
  # recurs until the next PartitionManager tick, so a backoff cannot save it.
  @max_insert_attempts 3
  @insert_retry_base_ms 100
  @insert_retry_deadline_ms 1_500
  # A retry starts only if at least this much of the deadline is left once
  # its backoff ends, and its statement timeout is cut to what is left, so no
  # retry can outlive the deadline by more than this.
  @min_retry_timeout_ms 250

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
      {inserted_count, inserted_rows} = insert_chunk_with_retry(insert_attrs)

      _ = Packets.upsert_stations(insert_attrs)
      _ = WeatherStations.upsert(insert_attrs)
      _ = broadcast_inserted(rows, inserted_rows, cluster_active, test_env)

      {inserted_count, invalid_count}
    rescue
      error ->
        if row_error?(error) do
          Logger.error("Batch insert failed: #{inspect(error)}, falling back to individual inserts")

          # One bad row sank the statement; insert the rest one at a time so
          # partial success is possible.
          {fallback_inserted, conflicts, fallback_bcasts, stored_attrs} = insert_individually(rows)
          # Only rows now in `packets` (inserted, or already there as a
          # replay) may advance a station; a rejected row never landed.
          _ = Packets.upsert_stations(stored_attrs)
          _ = WeatherStations.upsert(stored_attrs)

          # Broadcast whatever was actually inserted
          _ =
            if fallback_bcasts != [] do
              broadcast_packets_async(fallback_bcasts, cluster_active, test_env)
            end

          {fallback_inserted, invalid_count + length(rows) - fallback_inserted - conflicts}
        else
          # The database, not a row, is the problem (connection lost, pool
          # timeout, no partition for the day). The bounded retry above
          # already ran where it could help; retrying row by row would send N more statements
          # into the same failure, each logging its own error, so the chunk
          # is dropped once and counted where an operator can see it.
          Logger.error(
            "Batch insert of #{length(rows)} packets failed after bounded retries, dropping: #{inspect(error)}"
          )

          # A missing partition drops every chunk until the next
          # PartitionManager tick, so name it apart from a database outage.
          reason = if missing_partition?(error), do: :missing_partition, else: :database_error
          emit_dropped(length(rows), reason)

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

  # Retries the chunk insert while the failure is a fast, transient one at
  # the database level. Row-level failures re-raise immediately so the caller
  # can take the per-row salvage path; a missing partition, the attempt cap or
  # a retry that would not fit before the wall-clock deadline re-raise the
  # last error and the caller drops the chunk once.
  defp insert_chunk_with_retry(insert_attrs) do
    deadline = System.monotonic_time(:millisecond) + retry_deadline_ms()
    insert_chunk_with_retry(insert_attrs, 1, deadline)
  end

  defp insert_chunk_with_retry(insert_attrs, attempt, deadline) do
    insert_all(insert_attrs, attempt_opts(attempt, deadline))
  rescue
    error ->
      backoff = @insert_retry_base_ms * attempt + :rand.uniform(@insert_retry_base_ms)

      # Checked before sleeping, not only after the failure: a retry that
      # would start too close to the deadline is not started at all.
      if not retryable?(error) or attempt >= @max_insert_attempts or
           System.monotonic_time(:millisecond) + backoff + @min_retry_timeout_ms > deadline do
        reraise error, __STACKTRACE__
      end

      Logger.warning(
        "Batch insert failed with a transient error (attempt #{attempt}/#{@max_insert_attempts}), retrying in #{backoff}ms: #{inspect(error)}"
      )

      Process.sleep(backoff)
      insert_chunk_with_retry(insert_attrs, attempt + 1, deadline)
  end

  # The first attempt keeps the normal statement timeout. A retry may only
  # use what is left of the deadline, so one stuck behind a lock cannot hold
  # the single consumer for the full 60s.
  defp attempt_opts(1, _deadline), do: @insert_opts

  defp attempt_opts(_attempt, deadline) do
    remaining = deadline - System.monotonic_time(:millisecond)
    Keyword.put(@insert_opts, :timeout, max(remaining, @min_retry_timeout_ms))
  end

  # Row errors go to the per-row salvage path, and a missing partition will
  # not appear within the retry window; everything else is worth one more try.
  defp retryable?(error), do: not row_error?(error) and not missing_partition?(error)

  defp missing_partition?(%Postgrex.Error{postgres: %{pg_code: "23514"} = postgres}),
    do: to_string(postgres[:message]) =~ "no partition"

  defp missing_partition?(_error), do: false

  # Test indirection like :packet_insert_fun below: lets a test shrink the
  # retry deadline without sleeping for the production value.
  defp retry_deadline_ms, do: Process.get(:packet_insert_retry_deadline_ms, @insert_retry_deadline_ms)

  # Indirection point for tests: :packet_insert_fun in the process dictionary
  # overrides the real insert so a test can raise a transient database error
  # without a real failover. Process-local, so async tests cannot leak it.
  defp insert_all(attrs, opts) do
    case Process.get(:packet_insert_fun) do
      nil -> Repo.insert_all(Aprsme.Packet, attrs, opts)
      fun when is_function(fun, 3) -> fun.(Aprsme.Packet, attrs, opts)
    end
  end

  # Dropped packets must be visible to an operator; the batch-level error
  # count alone cannot tell a rejected row from a lost database window.
  defp emit_dropped(count, reason) when count > 0 do
    :telemetry.execute(
      [:aprsme, :packet_pipeline, :dropped],
      %{count: count},
      %{reason: reason}
    )
  end

  defp emit_dropped(_count, _reason), do: :ok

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
  # Returns {inserted_count, conflict_count, broadcast_infos_for_inserted_rows,
  # insert_attrs_of_stored_rows}, where stored rows are the inserted ones plus
  # conflicts (already in `packets`); rows whose insert raised are excluded.
  @spec insert_individually(list({tuple(), map(), map()})) ::
          {non_neg_integer(), non_neg_integer(), list(map()), list(map())}
  defp insert_individually(rows) do
    {inserted, conflicts, bcasts_rev, stored_rev} =
      Enum.reduce(rows, {0, 0, [], []}, fn {_key, insert_attrs, bcast}, {inserted, conflicts, bcasts, stored} ->
        try do
          case insert_all([insert_attrs], @individual_insert_opts) do
            {0, _} -> {inserted, conflicts + 1, bcasts, [insert_attrs | stored]}
            {_inserted_count, _} -> {inserted + 1, conflicts, [bcast | bcasts], [insert_attrs | stored]}
          end
        rescue
          error ->
            Logger.error("Individual insert failed: #{inspect(error)}")
            emit_dropped(1, :row_error)
            {inserted, conflicts, bcasts, stored}
        end
      end)

    {inserted, conflicts, Enum.reverse(bcasts_rev), Enum.reverse(stored_rev)}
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
