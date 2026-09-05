defmodule Aprsme.Repo.Migrations.DropDeadPacketColumns do
  use Ecto.Migration

  @moduledoc """
  Drops seven columns that are written on every packet and read by nothing.

  Production `pg_stats` on the largest daily partition:

  * `region`, `data_extended`, `manufacturer`, `equipment_type` - 100 % NULL.
    `data_extended` is a parser attr that the consumer drops before insert;
    equipment identification comes from the device cache keyed on
    `device_identifier`; nothing ever populated `region`.
  * `dao` - 99.9 % NULL and never read.
  * `inserted_at`, `updated_at` - always equal to `received_at` (16 B/row).
    The JSON API keeps emitting both keys, sourced from `received_at`.

  `packets_preserved` is copied with `INSERT ... SELECT *`, so it must lose the
  same columns in the same statement or the archive copy breaks. `DROP COLUMN`
  does not renumber the surviving columns, and `down/0` re-adds the seven to
  both tables in the same order, so the two column lists stay aligned either
  way.

  `inserted_at`/`updated_at` were `NOT NULL` without a default. They cannot be
  re-added `NOT NULL` to a non-empty table without one, so `down/0` gives them
  `DEFAULT now()`; the packets table is ephemeral and refills from the feed.
  """

  @tables ["packets", "packets_preserved"]

  @dropped_columns [
    {:region, "varchar"},
    {:data_extended, "jsonb"},
    {:dao, "jsonb"},
    {:manufacturer, "text"},
    {:equipment_type, "text"},
    {:inserted_at, "timestamp NOT NULL DEFAULT now()"},
    {:updated_at, "timestamp NOT NULL DEFAULT now()"}
  ]

  def up do
    for table <- @tables, {column, _type} <- @dropped_columns do
      execute("ALTER TABLE #{table} DROP COLUMN IF EXISTS #{column}")
    end
  end

  def down do
    for table <- @tables, {column, type} <- @dropped_columns do
      execute("ALTER TABLE #{table} ADD COLUMN IF NOT EXISTS #{column} #{type}")
    end
  end
end
