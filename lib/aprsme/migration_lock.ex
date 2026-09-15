defmodule Aprsme.MigrationLock do
  @moduledoc """
  Serializes database migrations with a transaction-scoped PostgreSQL advisory lock.

  The transaction pins PgBouncer's backend connection until the migrations finish.
  PostgreSQL releases the lock automatically if the transaction exits or fails.
  """

  require Logger

  @migration_lock_id 8_764_293_847_291

  @doc """
  Waits up to `timeout` milliseconds for the migration lock, runs `fun`, and
  returns its result.

  `fun` must run migrations through a separate repository pool. Reusing `repo`
  would make Ecto's migration bookkeeping part of this still-open transaction,
  preventing migration tasks on other connections from seeing its changes.

  Failures propagate so deployment cannot continue without running migrations.
  """
  def with_lock(repo, timeout, fun) do
    case repo.transaction(
           fn ->
             timeout = "#{timeout}ms"
             repo.query!("SELECT set_config('statement_timeout', $1, true)", [timeout], timeout: :infinity)
             repo.query!("SELECT pg_advisory_xact_lock($1)", [@migration_lock_id], timeout: :infinity)
             Logger.info("Acquired migration lock, running migrations...")

             result = fun.()
             Logger.info("Migrations completed successfully")
             result
           end,
           timeout: :infinity
         ) do
      {:ok, result} ->
        result

      {:error, reason} ->
        raise "Migration lock transaction rolled back: #{inspect(reason)}"
    end
  end
end
