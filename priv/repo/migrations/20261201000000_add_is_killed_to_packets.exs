defmodule Aprsme.Repo.Migrations.AddIsKilledToPackets do
  use Ecto.Migration

  @moduledoc """
  Records whether an APRS object/item packet is a kill (`;NAME      _` /
  `)NAME_`), so killed objects can be removed from maps and excluded from
  position queries. `packets_preserved` mirrors the packets column list, so
  it gets the column too (appended at the same position to keep
  `INSERT ... SELECT *` aligned).
  """

  def change do
    alter table(:packets) do
      add :is_killed, :boolean, null: false, default: false
    end

    alter table(:packets_preserved) do
      add :is_killed, :boolean, null: false, default: false
    end
  end
end
