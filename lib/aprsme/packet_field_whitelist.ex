defmodule Aprsme.PacketFieldWhitelist do
  @moduledoc """
  Maintains a whitelist of allowed fields for APRS packets based on the database schema.
  This ensures only valid fields are passed to database operations.
  """

  # Derived from the Packet schema so the whitelist cannot drift from it.
  # `data_extended`/`information_field` and other parser-only attrs are never
  # schema fields, so they are excluded automatically; `id` and `received_at`
  # are real columns and stay whitelisted for the insert path.
  @allowed_fields Enum.map(Aprsme.Packet.__schema__(:fields), &Atom.to_string/1)

  @allowed_set MapSet.new(@allowed_fields)
  @allowed_atom_fields MapSet.new(Aprsme.Packet.__schema__(:fields))

  @doc """
  Filters a map to only include allowed fields.
  Handles both atom and string keys. Real pipeline attrs maps use atom keys
  almost exclusively, so atoms are checked against a pre-built atom MapSet
  first, avoiding a `to_string/1` allocation per key on the hot path.
  """
  def filter_fields(attrs) when is_map(attrs) do
    Map.new(Enum.filter(attrs, fn {key, _value} -> field_allowed_key?(key) end))
  end

  defp field_allowed_key?(key) when is_atom(key), do: MapSet.member?(@allowed_atom_fields, key)
  defp field_allowed_key?(key), do: MapSet.member?(@allowed_set, to_string(key))
end
