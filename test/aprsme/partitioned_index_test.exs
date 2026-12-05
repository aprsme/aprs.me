defmodule Aprsme.PartitionedIndexTest do
  @moduledoc """
  Exercises the concurrent per-partition index build that migrations run against
  production. The sandbox wraps every statement in a transaction, which
  `CREATE INDEX CONCURRENTLY` refuses, so these run through
  `Sandbox.unboxed_run/2` against a scratch partitioned table.

  This covers the helper in isolation, including the retry states.
  `Aprsme.PacketIndexDietMigrationTest` covers the migration branch that calls
  it.
  """
  # async: false — creates partitions and inspects the shared schema's inherited indexes.
  use ExUnit.Case, async: false

  alias Aprsme.PartitionedIndex
  alias Aprsme.Repo
  alias Ecto.Adapters.SQL.Sandbox

  @moduletag :migration

  @table "partitioned_index_probe"
  @parent "partitioned_index_probe_uidx"
  @suffix "uidx"
  @child_spec %{parent: @parent, suffix: @suffix, definition: "(ts, id)", unique: true}

  setup do
    unboxed(fn ->
      Repo.query!("DROP TABLE IF EXISTS #{@table} CASCADE")

      Repo.query!("""
      CREATE TABLE #{@table} (id integer NOT NULL, ts timestamptz NOT NULL)
      PARTITION BY RANGE (ts)
      """)

      add_partition("a", "2026-01-01", "2026-01-02")

      # `ON ONLY` leaves the parent index invalid until every partition has a
      # child index attached, which is what makes the concurrent build possible.
      Repo.query!("CREATE UNIQUE INDEX #{@parent} ON ONLY #{@table} (ts, id)")
    end)

    on_exit(fn ->
      unboxed(fn -> Repo.query!("DROP TABLE IF EXISTS #{@table} CASCADE") end)
    end)
  end

  describe "ensure_attached/3" do
    test "builds the child index concurrently and attaches it to the parent" do
      unboxed(fn ->
        assert :attached = PartitionedIndex.ensure_attached(Repo, partition("a"), @child_spec)

        assert attached_children() == [child("a")]
        # The parent index only becomes usable once the last child is attached.
        assert valid_index?(@parent)
      end)
    end

    test "a re-run after an interrupted migration attaches nothing new" do
      unboxed(fn ->
        assert :attached = PartitionedIndex.ensure_attached(Repo, partition("a"), @child_spec)
        assert :already_attached = PartitionedIndex.ensure_attached(Repo, partition("a"), @child_spec)

        assert attached_children() == [child("a")]
      end)
    end

    test "skips a partition PostgreSQL already attached its own child index to" do
      unboxed(fn ->
        # PartitionManager keeps creating partitions while a multi-hour build
        # runs; a partition created after the parent index exists gets a child
        # index built and attached automatically, under a generated name. A
        # retry that tried to attach its own index there would fail with
        # "Another index is already attached for partition".
        add_partition("b", "2026-01-02", "2026-01-03")
        assert [partition("a"), partition("b")] == PartitionedIndex.partitions(Repo, @table)

        auto_attached = attached_children()
        assert length(auto_attached) == 1

        assert :already_attached = PartitionedIndex.ensure_attached(Repo, partition("b"), @child_spec)

        assert attached_children() == auto_attached
        refute index_exists?(child("b"))
      end)
    end

    test "replaces an invalid index left behind by an interrupted concurrent build" do
      unboxed(fn ->
        # Same end state a killed `CREATE INDEX CONCURRENTLY` leaves: an
        # invalid, unattached index under the name the retry wants to use.
        # `CREATE INDEX ... IF NOT EXISTS` would keep it, and attaching an
        # invalid child leaves the parent index permanently invalid.
        Repo.query!("INSERT INTO #{partition("a")} VALUES (1, '2026-01-01'), (1, '2026-01-01')")

        assert_raise Postgrex.Error, fn ->
          Repo.query!("CREATE UNIQUE INDEX CONCURRENTLY #{child("a")} ON #{partition("a")} (ts, id)")
        end

        refute valid_index?(child("a"))
        Repo.query!("DELETE FROM #{@table}")

        assert :attached = PartitionedIndex.ensure_attached(Repo, partition("a"), @child_spec)

        assert attached_children() == [child("a")]
        assert valid_index?(child("a"))
        assert valid_index?(@parent)
      end)
    end

    test "keeps a valid unattached index of the right name instead of rebuilding it" do
      unboxed(fn ->
        # An interrupted run can die after the build finished but before the
        # attach. The valid index is reusable, and rebuilding it costs hours
        # on a production partition.
        Repo.query!("CREATE UNIQUE INDEX CONCURRENTLY #{child("a")} ON #{partition("a")} (ts, id)")
        oid_before = index_oid(child("a"))

        assert :attached = PartitionedIndex.ensure_attached(Repo, partition("a"), @child_spec)

        assert attached_children() == [child("a")]
        assert index_oid(child("a")) == oid_before
      end)
    end
  end

  defp unboxed(fun), do: Sandbox.unboxed_run(Repo, fun)

  defp partition(name), do: "#{@table}_#{name}"

  defp child(name), do: PartitionedIndex.child_index(partition(name), @suffix)

  defp add_partition(name, from, to) do
    Repo.query!("""
    CREATE TABLE #{partition(name)} PARTITION OF #{@table}
    FOR VALUES FROM ('#{from}') TO ('#{to}')
    """)
  end

  defp attached_children do
    %{rows: rows} =
      Repo.query!("""
      SELECT child.relname
      FROM pg_inherits
      JOIN pg_class AS child ON child.oid = pg_inherits.inhrelid
      WHERE pg_inherits.inhparent = '#{@parent}'::regclass
      ORDER BY child.relname
      """)

    List.flatten(rows)
  end

  defp valid_index?(index) do
    %{rows: [[valid]]} =
      Repo.query!("SELECT indisvalid FROM pg_index WHERE indexrelid = to_regclass($1)", [index])

    valid
  end

  defp index_oid(index) do
    %{rows: [[oid]]} = Repo.query!("SELECT to_regclass($1)::oid::bigint", [index])
    oid
  end

  defp index_exists?(index) do
    %{rows: [[oid]]} = Repo.query!("SELECT to_regclass($1)::text", [index])
    oid != nil
  end
end
