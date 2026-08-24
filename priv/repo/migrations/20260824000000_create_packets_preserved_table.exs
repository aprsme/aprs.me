defmodule Aprsme.Repo.Migrations.CreatePacketsPreservedTable do
  use Ecto.Migration

  @moduledoc """
  Creates an unpartitioned archive table for packets that must survive
  partition pruning.

  `Aprsme.PartitionManager` copies protected-callsign packets into this table
  before dropping an expired daily partition. The table mirrors the `packets`
  column layout (same names and order) so the copy can use `INSERT ... SELECT *`.
  Any future migration that changes the `packets` column list must update this
  table and the copy query in lockstep.
  """

  def up do
    execute("SET LOCAL statement_timeout = '0'")

    # Mirrors packets columns (same names + order) and NOT NULL/defaults.
    execute("CREATE TABLE packets_preserved (LIKE packets INCLUDING DEFAULTS)")

    # Idempotency key: retries of partition-drop must not duplicate rows.
    create unique_index(:packets_preserved, [:id])

    # Lookups when browsing a protected station's preserved history.
    create index(:packets_preserved, [:base_callsign])
    create index(:packets_preserved, [:received_at])
  end

  def down do
    execute("DROP TABLE IF EXISTS packets_preserved")
  end
end
