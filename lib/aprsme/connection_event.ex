defmodule Aprsme.ConnectionEvent do
  @moduledoc """
  A single APRS-IS feed transition (connect or disconnect). Written by
  `Aprsme.Is` on every socket transition so outages survive process restarts.
  """
  use Ecto.Schema

  import Ecto.Changeset

  schema "connection_events" do
    field :event, Ecto.Enum, values: [:connected, :disconnected]
    field :reason, :string
    field :inserted_at, :utc_datetime_usec
  end

  @spec changeset(%__MODULE__{}, map()) :: Ecto.Changeset.t()
  def changeset(%__MODULE__{} = event, attrs) do
    event
    |> cast(attrs, [:event, :reason, :inserted_at])
    |> validate_required([:event, :inserted_at])
  end
end
