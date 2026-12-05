defmodule Aprsme.MigrationLockTest do
  use ExUnit.Case, async: false

  alias Aprsme.MigrationLock
  alias Aprsme.Repo
  alias Ecto.Adapters.SQL.Sandbox

  @lock_id 8_764_293_847_291

  test "serializes migration functions on separate database sessions" do
    parent = self()

    first =
      Task.async(fn ->
        Sandbox.unboxed_run(Repo, fn ->
          MigrationLock.with_lock(Repo, 5_000, fn ->
            send(parent, :first_locked)

            receive do
              :release_first -> :first_result
            end
          end)
        end)
      end)

    assert_receive :first_locked

    second =
      Task.async(fn ->
        send(parent, :second_waiting)

        Sandbox.unboxed_run(Repo, fn ->
          MigrationLock.with_lock(Repo, 5_000, fn ->
            send(parent, :second_locked)
            :second_result
          end)
        end)
      end)

    assert_receive :second_waiting
    refute_receive :second_locked, 100

    send(first.pid, :release_first)

    assert Task.await(first) == :first_result
    assert_receive :second_locked
    assert Task.await(second) == :second_result
  end

  test "releases the lock and propagates an exception" do
    Sandbox.unboxed_run(Repo, fn ->
      assert_raise RuntimeError, "boom", fn ->
        MigrationLock.with_lock(Repo, 5_000, fn -> raise "boom" end)
      end

      # Hold this session's connection so the checker below cannot reuse it:
      # the rollback released a session-scoped lock, which only a *second*
      # session can observe.
      checker =
        Task.async(fn ->
          Sandbox.unboxed_run(Repo, fn ->
            assert %{rows: [[true]]} = Repo.query!("SELECT pg_try_advisory_lock($1)", [@lock_id])
            Repo.query!("SELECT pg_advisory_unlock($1)", [@lock_id])
            :ok
          end)
        end)

      assert Task.await(checker) == :ok
    end)
  end

  test "applies the timeout as the transaction statement_timeout" do
    Sandbox.unboxed_run(Repo, fn ->
      assert %{rows: [["5s"]]} =
               MigrationLock.with_lock(Repo, 5_000, fn -> Repo.query!("SHOW statement_timeout") end)
    end)
  end
end
