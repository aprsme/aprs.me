defmodule Aprsme.Repo.Migrations.AddPreservedUpperSenderIndex do
  use Ecto.Migration

  @moduledoc """
  Callsign history queries read `packets_preserved` with
  `upper(sender::text)` predicates; without this index every lookup
  sequential-scans the archive as it grows.
  """

  def change do
    execute(
      "CREATE INDEX IF NOT EXISTS packets_preserved_upper_sender_idx ON packets_preserved (upper(sender::text), received_at DESC)",
      "DROP INDEX IF EXISTS packets_preserved_upper_sender_idx"
    )
  end
end
