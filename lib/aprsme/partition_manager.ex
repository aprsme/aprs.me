defmodule Aprsme.PartitionManager do
  @moduledoc """
  Manages daily partitions for the packets table.

  Creates future partitions and drops old ones past the retention period.
  Partition naming: packets_YYYYMMDD (e.g., packets_20260220).
  Each partition covers [YYYY-MM-DD 00:00:00, YYYY-MM-DD+1 00:00:00) UTC.
  """

  use GenServer

  alias Aprsme.Packets.PreparedQueries
  alias Aprsme.Repo

  require Logger

  @check_interval to_timeout(hour: 1)
  # Partition DDL takes an ACCESS EXCLUSIVE lock on the parent `packets`
  # table, and every insert and SELECT queues behind a waiting DDL
  # statement. A short lock_timeout bounds that stall; on timeout the DDL
  # aborts and the next hourly tick retries.
  @ddl_lock_timeout_ms 2_000
  @future_days 2

  def start_link(opts \\ []) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  # Returns the partition table name for a given date (see @moduledoc for the
  # naming convention).
  @spec partition_name(Date.t()) :: String.t()
  defp partition_name(%Date{} = date) do
    "packets_#{Calendar.strftime(date, "%Y%m%d")}"
  end

  # Returns the {start, end} UTC datetime range for a partition covering the given date.
  @spec partition_range(Date.t()) :: {DateTime.t(), DateTime.t()}
  defp partition_range(%Date{} = date) do
    {:ok, start_dt} = DateTime.new(date, ~T[00:00:00], "Etc/UTC")
    next_date = Date.add(date, 1)
    {:ok, end_dt} = DateTime.new(next_date, ~T[00:00:00], "Etc/UTC")
    {start_dt, end_dt}
  end

  # Ensures partitions exist for today through today + @future_days days.
  # Each date is attempted on its own: a date that cannot be created (for
  # instance when rows already sitting in packets_default overlap its range,
  # which Postgres refuses) is logged and skipped, so it cannot also keep the
  # later dates from being created.
  # Returns {:ok, list_of_created_partition_names}.
  @spec ensure_partitions_exist() :: {:ok, [String.t()]}
  defp ensure_partitions_exist do
    today = Date.utc_today()

    created =
      for offset <- 0..@future_days, reduce: [] do
        acc ->
          date = Date.add(today, offset)
          name = partition_name(date)

          if partition_exists?(name) or create_partition_safely(date) == :error, do: acc, else: [name | acc]
      end

    {:ok, Enum.reverse(created)}
  end

  # Creates the partition for `date` if it is missing. Returns :ok, or :error
  # when the creation failed (already logged). Public only so tests can drive
  # a single date's creation path; production calls go through
  # ensure_partitions_exist/0.
  @doc false
  @spec create_partition_safely(Date.t()) :: :ok | :error
  def create_partition_safely(%Date{} = date) do
    _ = create_partition_with_lock(date)
    :ok
  rescue
    error in Postgrex.Error ->
      if error.postgres.code == :lock_not_available do
        # Expected under load: a long read holds ACCESS SHARE on packets.
        # The DDL aborted so queued inserts and reads could proceed.
        Logger.warning(
          "Partition DDL could not acquire a lock on packets within #{@ddl_lock_timeout_ms}ms " <>
            "for #{partition_name(date)}; retrying on the next tick"
        )
      else
        Logger.error("Failed to create partition #{partition_name(date)}: #{inspect(error)}")
      end

      :error

    error ->
      Logger.error("Failed to create partition #{partition_name(date)}: #{inspect(error)}")
      :error
  end

  defp create_partition_with_lock(%Date{} = date) do
    name = partition_name(date)
    lock_key = :erlang.phash2(name)

    _ =
      Repo.transaction(fn ->
        _ = Repo.query!("SET LOCAL lock_timeout = '#{@ddl_lock_timeout_ms}'")
        _ = Repo.query!("SELECT pg_advisory_xact_lock($1)", [lock_key])

        if !partition_exists?(name) do
          create_partition(date)
        end
      end)

    name
  end

  # Drops partitions whose upper bound is at or before `retention_days` ago.
  # Returns {:ok, list_of_dropped_partition_names}.
  @spec drop_old_partitions(pos_integer()) :: {:ok, [String.t()]}
  defp drop_old_partitions(retention_days) do
    cutoff = DateTime.shift(DateTime.utc_now(), day: -retention_days)

    dropped =
      list_partitions()
      |> Enum.filter(fn name ->
        case partition_date(name) do
          {:ok, date} ->
            {_partition_start, partition_end} = partition_range(date)
            DateTime.compare(partition_end, cutoff) != :gt

          _ ->
            false
        end
      end)
      |> Enum.flat_map(&drop_expired_partition/1)

    {:ok, dropped}
  end

  # A lock timeout is expected under load and retry_with_backoff/2 has already
  # logged it as a warning, so skip this partition until the next tick instead
  # of letting guarded/2 report it as an error and abandon the remaining drops.
  defp drop_expired_partition(name) do
    [drop_partition(name)]
  rescue
    error in Postgrex.Error ->
      if match?(%{postgres: %{code: :lock_not_available}}, error) do
        []
      else
        reraise error, __STACKTRACE__
      end
  end

  # Lists all existing partition table names for the packets table.
  @spec list_partitions() :: [String.t()]
  defp list_partitions do
    case Repo.query(
           "SELECT inhrelid::regclass::text FROM pg_inherits WHERE inhparent = 'packets'::regclass ORDER BY inhrelid::regclass::text"
         ) do
      {:ok, %{rows: rows}} ->
        Enum.map(rows, fn [name] ->
          String.replace(name, ~r/^public\./, "")
        end)

      {:error, _} ->
        []
    end
  end

  # GenServer callbacks

  @impl true
  def init(_opts) do
    if Application.get_env(:aprsme, :env) != :test do
      send(self(), :manage_partitions)
    end

    {:ok, %{}}
  end

  @impl true
  def handle_info(:manage_partitions, state) do
    manage_partitions()
    Process.send_after(self(), :manage_partitions, @check_interval)
    {:noreply, state}
  end

  # The three steps are independent. Retention (dropping expired partitions,
  # trimming packets_default) is what keeps the database from filling up, so a
  # failure creating tomorrow's partition must never be allowed to skip it.
  defp manage_partitions do
    retention_days = Application.get_env(:aprsme, :packet_retention_days, 7)

    guarded("Partition creation", fn ->
      case ensure_partitions_exist() do
        {:ok, []} ->
          :ok

        {:ok, created} ->
          Logger.info("Created #{length(created)} partition(s): #{Enum.join(created, ", ")}")
      end
    end)

    run_retention_steps(retention_days)

    # Separately guarded rather than folded into the steps above: the fold
    # keeps the delta log small (and get_packet_count() cheap), so it must run
    # even when partition creation/dropping failed — but it must not escape
    # either. Connection-level failures come back as {:error, _} from non-bang
    # Repo.query/1, but a repo that is not registered (mid-restart) raises from
    # Ecto.Adapter.lookup_meta/1, and an escaping raise skips the
    # Process.send_after/3 reschedule in handle_info/2, so the GenServer would
    # restart, tick immediately from init/1, and crash-loop through the
    # supervisor's max_restarts.
    guarded("Packet counter rollup", &roll_up_packet_counter/0)
  end

  # A retention of 0 or less means "keep everything" to an operator but
  # "drop everything before tomorrow" to the cutoff below; refuse to run
  # any retention step rather than destroy current partitions. Partition
  # creation still runs so ingest is not blocked on the config fix.
  defp run_retention_steps(retention_days) when is_integer(retention_days) and retention_days >= 1 do
    guarded("Partition drop", fn ->
      case drop_old_partitions(retention_days) do
        {:ok, []} ->
          :ok

        {:ok, dropped} ->
          Logger.info("Dropped #{length(dropped)} old partition(s): #{Enum.join(dropped, ", ")}")
      end
    end)

    guarded("Default partition cleanup", fn -> clean_default_partition(retention_days) end)
    guarded("Station prune", fn -> prune_stations() end)
  end

  defp run_retention_steps(retention_days) do
    Logger.error(
      "Skipping retention cleanup: packet_retention_days must be a positive integer, got #{inspect(retention_days)}"
    )
  end

  # `stations` holds one row per sender ever heard, `weather_stations` one row
  # per base callsign's newest positioned weather packet and `digipeater_heard`
  # one per digipeater, station and day; drop the rows whose packets have all
  # aged out so the tables stay bounded by retention, as the per-packet queries
  # they replaced were.
  defp prune_stations do
    cutoff = PreparedQueries.retention_cutoff()

    case Repo.query("DELETE FROM stations WHERE last_seen < $1", [cutoff]) do
      {:ok, %{num_rows: 0}} -> :ok
      {:ok, %{num_rows: n}} -> Logger.info("Pruned #{n} station(s) not heard since #{cutoff}")
      {:error, error} -> Logger.error("Station prune failed: #{inspect(error)}")
    end

    case Repo.query("DELETE FROM weather_stations WHERE received_at < $1", [cutoff]) do
      {:ok, %{num_rows: 0}} -> :ok
      {:ok, %{num_rows: n}} -> Logger.info("Pruned #{n} weather station(s) not heard since #{cutoff}")
      {:error, error} -> Logger.error("Weather station prune failed: #{inspect(error)}")
    end

    case Repo.query("DELETE FROM digipeater_heard WHERE day < $1", [DateTime.to_date(cutoff)]) do
      {:ok, _} -> :ok
      {:error, error} -> Logger.error("Heard-station prune failed: #{inspect(error)}")
    end
  end

  defp guarded(step, fun) do
    fun.()
  rescue
    error ->
      Logger.error("#{step} failed: #{inspect(error)}")
  end

  defp partition_exists?(name) do
    case Repo.query(
           "SELECT 1 FROM pg_tables WHERE tablename = $1 AND schemaname = 'public'",
           [name]
         ) do
      {:ok, %{num_rows: n}} when n > 0 -> true
      _ -> false
    end
  end

  defp create_partition(%Date{} = date) do
    name = partition_name(date)
    {from_dt, to_dt} = partition_range(date)

    from_str = DateTime.to_iso8601(from_dt)
    to_str = DateTime.to_iso8601(to_dt)

    validate_partition_name!(name)

    _ =
      Repo.query!(
        "CREATE TABLE IF NOT EXISTS #{quote_identifier(name)} PARTITION OF packets FOR VALUES FROM ('#{from_str}') TO ('#{to_str}')"
      )

    Logger.debug("Created partition #{name} [#{from_str}, #{to_str})")
    name
  end

  @doc """
  Drops the daily partition `name` (`packets_YYYYMMDD`) under a per-partition
  advisory lock, after copying protected-callsign packets to the archive and
  adjusting the packet counter. Returns `name`.

  Idempotent: a partition that does not exist — typically because another node
  dropped it while this one waited for the lock — is skipped, not an error.
  """
  @spec drop_partition(String.t()) :: String.t()
  def drop_partition(name) do
    # Validate partition name to prevent SQL injection
    validate_partition_name!(name)

    quoted_name = quote_identifier(name)
    lock_key = :erlang.phash2("drop:#{name}")

    retry_with_backoff(fn ->
      Repo.transaction(fn -> drop_partition_locked(name, quoted_name, lock_key) end)
    end)

    Logger.debug("Dropped partition #{name}")
    name
  end

  defp drop_partition_locked(name, quoted_name, lock_key) do
    _ = Repo.query!("SET LOCAL lock_timeout = '#{@ddl_lock_timeout_ms}'")
    _ = Repo.query!("SELECT pg_advisory_xact_lock($1)", [lock_key])

    # Another node may have dropped it while we waited for the lock. The steps
    # below read the table, so on a missing relation they would raise and be
    # reported as a maintenance failure for a drop that succeeded.
    if partition_exists?(name), do: drop_partition_rows(name, quoted_name)
  end

  defp drop_partition_rows(name, quoted_name) do
    preserve_protected_packets(name)
    partition_count = exact_partition_row_count(name)

    # Append-only adjustment: a DROP TABLE of a partition removes rows
    # without firing the row/statement DELETE triggers, so the count is
    # corrected explicitly. Writing a delta instead of updating the
    # single counter row keeps this transaction from blocking concurrent
    # packet writers for its whole (retry-wrapped) duration.
    _ = Repo.query!("INSERT INTO packet_counter_deltas (delta) VALUES ($1)", [-partition_count])

    _ = Repo.query!("DROP TABLE #{quoted_name}")
  end

  # The default partition catches rows whose received_at falls outside every
  # dated partition (e.g. a missing daily partition). It has no date in its
  # name, so drop_old_partitions/1 can never retire it; delete its expired
  # rows directly instead. A DELETE on the partition does not fire the
  # parent's statement-level counter trigger, so the delta is written
  # explicitly, mirroring drop_partition/1.
  defp clean_default_partition(retention_days) do
    if partition_exists?("packets_default") do
      cutoff =
        DateTime.utc_now()
        |> DateTime.shift(day: -retention_days)
        |> DateTime.to_naive()

      {:ok, deleted} = retry_with_backoff(fn -> delete_expired_default_rows(cutoff) end)

      if deleted > 0 do
        Logger.info("Deleted #{deleted} expired row(s) from packets_default")
      end
    end

    :ok
  end

  # Deletes expired rows from the default partition inside an advisory-locked
  # transaction. Protected callsigns are archived first; the counter delta is
  # written explicitly because a DELETE on a partition does not fire the
  # parent's statement-level counter trigger.
  defp delete_expired_default_rows(cutoff) do
    Repo.transaction(fn ->
      _ = Repo.query!("SELECT pg_advisory_xact_lock($1)", [:erlang.phash2("clean:packets_default")])
      preserve_protected_packets("packets_default")

      %{num_rows: deleted} =
        Repo.query!("DELETE FROM packets_default WHERE received_at < $1", [cutoff])

      _ =
        if deleted > 0 do
          Repo.query!("INSERT INTO packet_counter_deltas (delta) VALUES ($1)", [-deleted])
        end

      deleted
    end)
  end

  # Folds packet_counter_deltas into the packet_counters base row so the
  # append-only log stays small and get_packet_count() keeps summing a
  # handful of rows rather than one row per ingestion batch since boot.
  defp roll_up_packet_counter do
    case Repo.query("SELECT rollup_packet_counters()") do
      {:ok, %{rows: [[folded]]}} when is_integer(folded) and folded != 0 ->
        Logger.debug("Rolled up #{folded} into the packet counter base")

      _ ->
        :ok
    end
  end

  # Copies packets matching a protected callsign into the unpartitioned
  # `packets_preserved` archive table before their daily partition is dropped.
  # Live packet identity is the composite (id, received_at) — id is derived
  # from raw packet content, so the same packet re-received at another
  # timestamp is a distinct observation. `ON CONFLICT (id, received_at)
  # DO NOTHING` keeps retries of this transaction idempotent without
  # discarding repeat observations. Requires a unique index on
  # packets_preserved(id, received_at).
  defp preserve_protected_packets(name) do
    case protected_callsigns() do
      [] ->
        :ok

      callsigns ->
        {where_clause, params} = protected_where_clause(callsigns)

        %{num_rows: preserved} =
          Repo.query!(
            "INSERT INTO packets_preserved SELECT * FROM #{quote_identifier(name)} WHERE #{where_clause} ON CONFLICT (id, received_at) DO NOTHING",
            params
          )

        if preserved > 0 do
          Logger.info("Preserved #{preserved} protected packet(s) from #{name}")
        end

        :ok
    end
  end

  # Configured list of callsign prefixes whose packets must never be pruned.
  defp protected_callsigns do
    :aprsme
    |> Application.get_env(:protected_callsigns, ["W5ISP"])
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 == ""))
    |> Enum.map(&String.upcase/1)
    |> Enum.uniq()
  end

  # Builds `upper(sender::text) LIKE $1 OR ...` with the matching
  # `W5ISP%`-style parameters, in order. The base callsign is always a prefix
  # of the sender (sender minus the -SSID suffix), so a sender prefix match
  # covers it, and the predicate is served by the
  # `idx_packets_upper_sender_pattern_time` index instead of seq-scanning the
  # expiring partition as ILIKE did.
  defp protected_where_clause(callsigns) do
    {clauses, params} =
      callsigns
      |> Enum.with_index(1)
      |> Enum.reduce({[], []}, fn {callsign, idx}, {clauses, params} ->
        pattern = "#{callsign}%"
        {["upper(sender::text) LIKE $#{idx}" | clauses], [pattern | params]}
      end)

    {Enum.join(Enum.reverse(clauses), " OR "), Enum.reverse(params)}
  end

  defp exact_partition_row_count(name) do
    validate_partition_name!(name)
    %{rows: [[count]]} = Repo.query!("SELECT COUNT(*) FROM #{quote_identifier(name)}")
    count
  end

  @max_retries 3
  @retry_base_ms 100

  defp retry_with_backoff(fun, attempt \\ 1) do
    fun.()
  rescue
    e in Postgrex.Error ->
      cond do
        e.postgres.code == :deadlock_detected and attempt < @max_retries ->
          backoff = round(@retry_base_ms * :math.pow(2, attempt - 1))

          Logger.warning(
            "Deadlock detected in drop_partition, retrying in #{backoff}ms (attempt #{attempt}/#{@max_retries})"
          )

          Process.sleep(backoff)
          retry_with_backoff(fun, attempt + 1)

        e.postgres.code == :lock_not_available ->
          Logger.warning(
            "Partition DDL could not acquire a lock on packets within #{@ddl_lock_timeout_ms}ms; " <>
              "aborted so queued inserts and reads can proceed, retrying on the next tick"
          )

          reraise e, __STACKTRACE__

        true ->
          reraise e, __STACKTRACE__
      end

    e in DBConnection.ConnectionError ->
      if attempt < @max_retries do
        backoff = round(@retry_base_ms * :math.pow(2, attempt - 1))

        Logger.warning(
          "Connection error in drop_partition, retrying in #{backoff}ms (attempt #{attempt}/#{@max_retries})"
        )

        Process.sleep(backoff)
        retry_with_backoff(fun, attempt + 1)
      else
        reraise e, __STACKTRACE__
      end
  end

  # Validates that partition name matches expected format: packets_YYYYMMDD
  # Raises if name is invalid to prevent SQL injection
  defp validate_partition_name!(name) do
    if !String.match?(name, ~r/^packets_\d{8}$/) do
      raise ArgumentError, "Invalid partition name: #{inspect(name)}"
    end
  end

  # Quotes SQL identifier to prevent injection
  defp quote_identifier(name) do
    ~s("#{String.replace(name, ~s("), ~s(""))}")
  end

  defp partition_date("packets_" <> date_str) do
    case Date.from_iso8601(
           String.slice(date_str, 0, 4) <>
             "-" <> String.slice(date_str, 4, 2) <> "-" <> String.slice(date_str, 6, 2)
         ) do
      {:ok, date} -> {:ok, date}
      _ -> nil
    end
  end

  defp partition_date(_), do: nil
end
