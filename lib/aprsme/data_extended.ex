defmodule Aprsme.DataExtended do
  @moduledoc false
  use Ecto.Schema

  embedded_schema do
    field :aprs_messaging, :boolean, default: false
    field :comment, :string
    field :data_type, :string
    field :latitude, :decimal
    field :longitude, :decimal
    field :symbol_code, :string
    field :symbol_table_id, :string
    field :timestamp, :string
    field :speed, :float
    field :course, :integer
    field :has_position, :boolean, default: false
    field :compressed, :boolean, default: false
    field :dao, :string
    field :position_ambiguity, :integer, default: 0
  end

  @type t :: %__MODULE__{}
end
