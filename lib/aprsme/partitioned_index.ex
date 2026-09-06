defmodule Aprsme.PartitionedIndex do
  @moduledoc """
  Adds an index to a partitioned table without holding `ACCESS EXCLUSIVE` on the
  whole tree for the length of the build.

  `CREATE INDEX` on a partitioned parent recurses into every partition inside one
  transaction; on `packets` (~8 M rows/day, one partition per day) that locks out
  ingest for the entire build. PostgreSQL's alternative is to create the parent
  index `ON ONLY` the partitioned table, build each child index with
  `CREATE INDEX CONCURRENTLY`, and attach them one at a time. The parent index
  stays invalid — and unused by the planner — until the last child is attached.

  `ensure_attached/3` is the per-partition half of that dance, and it is written
  to be re-runnable. These builds take hours against production, and the
  migrations driving them set `@disable_ddl_transaction` and
  `@disable_migration_lock`, so an interrupted run (statement timeout, evicted
  pod) leaves no `schema_migrations` row and Ecto re-runs the migration from the
  top. A naive retry hits two states:

    * **The partition already has a child index under the parent.** Either an
      earlier attempt attached ours, or `CREATE TABLE ... PARTITION OF` created
      and attached one automatically — which is what happens to every partition
      `Aprsme.PartitionManager` adds after the parent index exists, under
      PostgreSQL's own generated name. A second `ALTER INDEX ... ATTACH
      PARTITION` then fails with `Another index is already attached for
      partition`.
    * **An invalid child index is left over.** A `CREATE INDEX CONCURRENTLY`
      killed mid-build leaves an invalid index behind.
      `CREATE INDEX CONCURRENTLY IF NOT EXISTS` keeps it, and attaching an
      invalid child leaves the parent index invalid for good.

  Both are read out of the catalogs before anything is built.

  `priv/repo/migrations/20260905000000_packet_index_diet.exs` calls this module
  by name, so it cannot be renamed or deleted without rewriting that migration.
  """

  @typedoc """
  Child index to build for one partition.

    * `:parent` — name of the partitioned index to attach to
    * `:suffix` — appended to the partition name to name the child index
    * `:definition` — everything after `ON <partition>`, e.g. `"(received_at, id)"`
    * `:unique` — build a `UNIQUE` index (default `false`)
  """
  @type spec :: %{
          required(:parent) => String.t(),
          required(:suffix) => String.t(),
          required(:definition) => String.t(),
          optional(:unique) => boolean()
        }

  @doc """
  Builds `partition`'s child index with `CREATE INDEX CONCURRENTLY` and attaches
  it to `spec.parent`.

  Returns `:already_attached` when the partition already has a child index under
  the parent and `:attached` when one was built and attached.

  Must run outside a transaction — `CREATE INDEX CONCURRENTLY` is rejected inside
  one.
  """
  @spec ensure_attached(module(), String.t(), spec()) :: :attached | :already_attached
  def ensure_attached(repo, partition, %{parent: parent, definition: definition} = spec) do
    if attached_child(repo, parent, partition) do
      :already_attached
    else
      child = child_index(partition, spec.suffix)
      drop_invalid_leftover(repo, child)

      unique = if spec[:unique], do: "UNIQUE ", else: ""

      ddl(repo, "CREATE #{unique}INDEX CONCURRENTLY IF NOT EXISTS #{child} ON #{partition} #{definition}")
      ddl(repo, "ALTER INDEX #{parent} ATTACH PARTITION #{child}")

      :attached
    end
  end

  @doc """
  Partitions of `table`, in name order.
  """
  @spec partitions(module(), String.t()) :: [String.t()]
  def partitions(repo, table) do
    %{rows: rows} =
      repo.query!(
        """
        SELECT child.oid::regclass::text
        FROM pg_inherits
        JOIN pg_class AS child ON child.oid = pg_inherits.inhrelid
        WHERE pg_inherits.inhparent = to_regclass($1)
        ORDER BY child.relname
        """,
        [table]
      )

    List.flatten(rows)
  end

  @doc """
  Name `ensure_attached/3` gives the child index of `partition`.
  """
  @spec child_index(String.t(), String.t()) :: String.t()
  def child_index(partition, suffix) do
    sanitized =
      partition
      |> String.trim("\"")
      |> String.replace(~r/[^a-zA-Z0-9_]/, "_")

    "#{sanitized}_#{suffix}"
  end

  # Name of the child index `partition` already has under `parent`, or nil.
  @spec attached_child(module(), String.t(), String.t()) :: String.t() | nil
  defp attached_child(repo, parent, partition) do
    %{rows: rows} =
      repo.query!(
        """
        SELECT child.relname
        FROM pg_inherits
        JOIN pg_class AS child ON child.oid = pg_inherits.inhrelid
        JOIN pg_index ON pg_index.indexrelid = pg_inherits.inhrelid
        WHERE pg_inherits.inhparent = to_regclass($1)
          AND pg_index.indrelid = to_regclass($2)
        """,
        [parent, partition]
      )

    case rows do
      [[name] | _] -> name
      [] -> nil
    end
  end

  # An invalid index left behind by an interrupted concurrent build would be
  # kept by `IF NOT EXISTS` and then attached, which is unrecoverable for the
  # parent. Attached children cannot be dropped at all, so this only ever fires
  # for the unattached leftovers a retry can actually clean up.
  @spec drop_invalid_leftover(module(), String.t()) :: :ok
  defp drop_invalid_leftover(repo, child) do
    %{rows: rows} =
      repo.query!(
        """
        SELECT 1
        FROM pg_index
        WHERE indexrelid = to_regclass($1)
          AND NOT (indisvalid AND indisready)
          AND NOT EXISTS (
            SELECT 1 FROM pg_inherits WHERE inhrelid = pg_index.indexrelid
          )
        """,
        [child]
      )

    if rows != [] do
      ddl(repo, "DROP INDEX CONCURRENTLY IF EXISTS #{child}")
    end

    :ok
  end

  # `Ecto.Migration.execute/1` runs DDL with `timeout: :infinity`; concurrent
  # builds on a day partition run for minutes to hours and would otherwise trip
  # the repo's 30 s query timeout.
  @spec ddl(module(), String.t()) :: :ok
  defp ddl(repo, sql) do
    repo.query!(sql, [], timeout: :infinity)
    :ok
  end
end
