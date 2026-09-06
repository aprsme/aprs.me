defmodule Aprsme.Repo.Migrations.BackfillWeatherFlag do
  @moduledoc """
  Sets `has_weather` on stored rows that have weather columns populated but the
  flag unset.

  The flag-gated weather reads and the partial GiST index on
  `has_weather = true` landed in the same release as
  `Aprsme.Packet.put_has_weather/1`, which only fixes rows ingested from here
  on. Without this, every station whose weather arrives as plain parser keys
  loses its entire stored weather history at deploy time and gets it back only
  as it re-transmits.

  Runs one `UPDATE` per partition (see `Aprsme.WeatherFlagBackfill` for why not
  batched, and for the two `data`-map keys it deliberately does not flag). Each
  statement takes row locks only on the rows it repairs, so it is far cheaper
  than the index-diet migration's drop phase; historical partitions take no
  concurrent writes at all. Re-running is a no-op once the rows are flagged.
  """
  use Ecto.Migration

  @disable_ddl_transaction true
  @disable_migration_lock true

  def up do
    Aprsme.WeatherFlagBackfill.run(repo())
  end

  def down do
    # Not reversible: the original per-row flag values are not recoverable, and
    # restoring them would re-hide the rows from the weather reads.
    :ok
  end
end
