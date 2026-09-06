defmodule Aprsme.ScratchRepo do
  @moduledoc """
  Second repo over the test database with a normal connection pool, used to run
  migrations through their production (non-sandbox) branch.

  Migrations that build indexes on `packets` one partition at a time branch on
  `repo().config()[:pool]`, because `CREATE INDEX CONCURRENTLY` cannot run inside
  the sandbox's transaction. Pointing a normal-pool repo at the same database is
  what lets that branch execute under `mix test`.

  Every connection sets `search_path` to `@schema` so unqualified DDL — including
  the `DROP INDEX IF EXISTS` statements the migrations issue — resolves inside a
  throwaway schema and can never touch the real `public.packets`. `public` is
  deliberately absent from the path.
  """
  use Ecto.Repo, otp_app: :aprsme, adapter: Ecto.Adapters.Postgres

  @schema "migration_branch_probe"

  @doc """
  Schema every connection of this repo resolves unqualified names in.
  """
  @spec schema() :: String.t()
  def schema, do: @schema

  @impl Ecto.Repo
  def init(_context, _config) do
    config =
      Aprsme.Repo.config()
      |> Keyword.merge(
        pool: DBConnection.ConnectionPool,
        pool_size: 2,
        after_connect: {Postgrex, :query!, ["SET search_path TO #{@schema}, pg_catalog", []]}
      )
      |> Keyword.drop([:ownership_timeout, :name])

    {:ok, config}
  end
end
