defmodule Aprsme.WeatherFlagBackfill do
  @moduledoc """
  Repairs `packets.has_weather` for rows stored before the flag was derived from
  the weather columns.

  The weather read paths (map badge probe, `Packets.get_latest_weather_packet/1`,
  weather history, the `weather:<callsign>` broadcast) filter on `has_weather`,
  and the partial GiST index only contains rows where it is true. Ingest used to
  set the flag only when the parser emitted a `:wx`/`:weather` sub-map, so rows
  whose weather arrived as plain keys were stored with the columns populated and
  the flag false — invisible to every one of those reads.
  `Aprsme.Packet.put_has_weather/1` fixes new rows; this fixes the history,
  which would otherwise only recover as each station re-transmits or as
  partitions age out.

  One `UPDATE` per partition, not one for the whole table and not batched by
  `ctid`: there is no index on the weather columns, so every batch would cost
  another sequential scan of an 8 M-row partition, while a single table-wide
  statement would hold one transaction open across all of them. Per partition is
  one scan each, and row locks only on the rows actually updated — of which
  historical partitions, being append-only and no longer written, have none
  competing.

  `priv/repo/migrations/20260906000000_backfill_weather_flag.exs` calls this
  module by name.
  """
  require Logger

  # The columns `Aprsme.EncodingUtils.weather_fields/0` writes, which are exactly
  # what the read paths render. Two keys the pre-flag probe also matched,
  # `data->>'luminosity'` and `data->>'rain_midnight'`, are deliberately left
  # out: they live in the `data` map with no column of their own, so flagging
  # them would put rows with no weather column into the weather index and break
  # the flag's "true iff a weather column is populated" invariant.
  @weather_columns Aprsme.EncodingUtils.weather_fields()

  @doc """
  Sets `has_weather` on every row that has a weather column populated but the
  flag unset, one partition at a time.

  Returns the number of rows repaired.
  """
  @spec run(module()) :: non_neg_integer()
  def run(repo) do
    repo
    |> Aprsme.PartitionedIndex.partitions("packets")
    |> Enum.reduce(0, fn partition, repaired ->
      repaired + repair_partition(repo, partition)
    end)
  end

  @spec repair_partition(module(), String.t()) :: non_neg_integer()
  defp repair_partition(repo, partition) do
    %{num_rows: num_rows} =
      repo.query!(
        """
        UPDATE #{partition}
        SET has_weather = true
        WHERE has_weather IS NOT TRUE
          AND (#{populated_predicate()})
        """,
        [],
        timeout: :infinity
      )

    if num_rows > 0 do
      Logger.info("weather flag backfill: repaired #{num_rows} rows in #{partition}")
    end

    num_rows
  end

  @spec populated_predicate() :: String.t()
  defp populated_predicate do
    Enum.map_join(@weather_columns, " OR ", fn column -> "#{column} IS NOT NULL" end)
  end
end
