defmodule Aprsme.Repo.Migrations.CreateConnectionEvents do
  use Ecto.Migration

  @moduledoc """
  Records APRS-IS feed connect/disconnect transitions. The feed GenServer
  keeps only the current connection state in memory, so a restart (or a
  page visit after the fact) cannot answer "was the feed down overnight".
  This small append-only table is the durable record; a day of events is a
  handful of rows, so it needs no partitioning or retention job yet.
  """

  def change do
    create table(:connection_events) do
      add :event, :string, null: false
      add :reason, :string
      add :inserted_at, :utc_datetime_usec, null: false
    end

    create index(:connection_events, [:inserted_at])
  end
end
