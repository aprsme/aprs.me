defmodule Aprsme.PacketPipeline.PacketInsert do
  @moduledoc """
  The `packets` insert, as one constant SQL statement.

  `Repo.insert_all/3` writes a different statement for every row count, key set
  and key order, and each one is a new `pg_stat_statements` entry. Here every
  column is always listed and is bound as one array parameter, so the text never
  changes.

  Values are handled as `insert_all` handles them: dumped through their schema
  types (a value that does not fit raises), `nil` stored as NULL, a missing
  `:id` generated, and any other missing key given the column default, which the
  schema defaults mirror.
  """

  alias Aprsme.Packet
  alias Aprsme.Repo

  @pg_types %{
    Geo.PostGIS.Geometry => "geometry",
    binary_id: "uuid",
    boolean: "boolean",
    decimal: "numeric",
    float: "float8",
    integer: "integer",
    map: "jsonb",
    string: "text",
    utc_datetime: "timestamp"
  }

  @defaults Packet.__struct__()

  @columns Enum.map(Packet.__schema__(:fields), fn field ->
             {field, Packet.__schema__(:type, field), Map.fetch!(@defaults, field)}
           end)

  @column_names Enum.map_join(@columns, ", ", fn {field, _, _} -> ~s("#{field}") end)

  @arrays @columns
          |> Enum.with_index(1)
          |> Enum.map_join(", ", fn {{_, type, _}, index} -> "$#{index}::#{Map.fetch!(@pg_types, type)}[]" end)

  @sql """
  INSERT INTO packets (#{@column_names})
  SELECT * FROM unnest(#{@arrays})
  ON CONFLICT (received_at, id) DO NOTHING
  RETURNING id, received_at
  """

  @doc """
  Inserts the rows, skipping any whose `(received_at, id)` is already stored.

  Returns the number of rows inserted and their primary keys. Raises on any
  failure, in which case no row of the statement was stored.
  """
  @spec insert([map()], timeout()) :: {non_neg_integer(), [%{id: Ecto.UUID.t(), received_at: NaiveDateTime.t()}]}
  def insert(attrs_list, timeout) do
    params = Enum.map(@columns, &column_values(&1, attrs_list))
    %{num_rows: count, rows: rows} = Repo.query!(@sql, params, timeout: timeout)

    {count, Enum.map(rows, fn [id, received_at] -> %{id: Ecto.UUID.load!(id), received_at: received_at} end)}
  end

  defp column_values({:id = field, type, _default}, attrs_list) do
    Enum.map(attrs_list, fn
      %{id: id} -> dump!(field, type, id)
      _no_id -> Ecto.UUID.bingenerate()
    end)
  end

  defp column_values({field, type, default}, attrs_list) do
    Enum.map(attrs_list, &dump!(field, type, Map.get(&1, field, default)))
  end

  defp dump!(field, type, value) do
    case Ecto.Type.adapter_dump(Ecto.Adapters.Postgres, type, value) do
      {:ok, dumped} ->
        dumped

      :error ->
        raise Ecto.ChangeError,
              "value `#{inspect(value)}` for `#{inspect(Packet)}.#{field}` " <>
                "does not match type #{Ecto.Type.format(type)}"
    end
  end
end
