defmodule Aprsme.PurgeSensitiveErrorTrackerContextsMigrationTest do
  use ExUnit.Case, async: false

  alias Aprsme.ScratchRepo
  alias Ecto.Adapters.SQL.Sandbox

  @moduletag :migration

  @migration_file "priv/repo/migrations/20261128000000_purge_sensitive_error_tracker_contexts.exs"
  @migration Aprsme.Repo.Migrations.PurgeSensitiveErrorTrackerContexts
  @version 20_261_128_000_000

  setup do
    Code.require_file(@migration_file)

    drop_scratch_schema()
    start_supervised!(ScratchRepo)
    ScratchRepo.query!("CREATE SCHEMA #{ScratchRepo.schema()}")

    ScratchRepo.query!("""
    CREATE TABLE error_tracker_errors (
      id bigserial PRIMARY KEY
    )
    """)

    ScratchRepo.query!("""
    CREATE TABLE error_tracker_occurrences (
      id bigserial PRIMARY KEY,
      error_id bigint NOT NULL REFERENCES error_tracker_errors(id) ON DELETE CASCADE,
      context jsonb NOT NULL
    )
    """)

    on_exit(&drop_scratch_schema/0)

    :ok
  end

  test "deletes emptied error parents while preserving parents with clean occurrences" do
    insert_error_with_occurrences(1, [
      %{context: %{"request.params" => %{"password" => "secret"}}}
    ])

    insert_error_with_occurrences(2, [
      %{context: %{"request.params" => %{"password" => "secret"}}},
      %{context: %{"request.params" => %{"email" => "user@example.com"}}}
    ])

    insert_error_with_occurrences(3, [
      %{context: %{"request.params" => %{"email" => "user@example.com"}}}
    ])

    insert_error_with_occurrences(4, [
      %{context: %{"live_view.event_params" => %{"_csrf_token" => "csrf"}}}
    ])

    insert_error_with_occurrences(5, [
      %{context: %{"live_view.uri" => "https://aprs.me/users/reset_password/raw-token"}}
    ])

    assert :ok = Ecto.Migrator.up(ScratchRepo, @version, @migration, log: false)

    assert error_ids() == [2, 3]
    assert contexts_for_error(2) == [%{"request.params" => %{"email" => "user@example.com"}}]
    assert contexts_for_error(3) == [%{"request.params" => %{"email" => "user@example.com"}}]
  end

  defp insert_error_with_occurrences(error_id, occurrences) do
    ScratchRepo.query!("INSERT INTO error_tracker_errors (id) VALUES ($1)", [error_id])

    for %{context: context} <- occurrences do
      json = context |> Jason.encode!() |> String.replace("'", "''")

      ScratchRepo.query!(
        "INSERT INTO error_tracker_occurrences (error_id, context) VALUES ($1, '#{json}'::jsonb)",
        [error_id]
      )
    end
  end

  defp error_ids do
    %{rows: rows} = ScratchRepo.query!("SELECT id FROM error_tracker_errors ORDER BY id")
    List.flatten(rows)
  end

  defp contexts_for_error(error_id) do
    %{rows: rows} =
      ScratchRepo.query!(
        "SELECT context FROM error_tracker_occurrences WHERE error_id = $1 ORDER BY id",
        [error_id]
      )

    Enum.map(rows, fn [context] -> context end)
  end

  defp drop_scratch_schema do
    Sandbox.unboxed_run(Aprsme.Repo, fn ->
      Aprsme.Repo.query!("DROP SCHEMA IF EXISTS #{ScratchRepo.schema()} CASCADE")
    end)
  end
end
