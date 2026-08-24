defmodule Aprsme.BadPacket do
  @moduledoc false
  use Ecto.Schema

  import Ecto.Changeset
  import Ecto.Query

  schema "badpackets" do
    field :raw_packet, :string
    field :error_message, :string
    field :error_type, :string
    field :attempted_at, :utc_datetime_usec

    timestamps(type: :utc_datetime_usec)
  end

  @type t :: %__MODULE__{}

  # Cap stored raw evidence so a single oversized malformed line cannot bloat a
  # row. An APRS-IS frame is at most 512 bytes, so anything longer is already
  # malformed framing; truncating in the changeset bounds every caller.
  @max_raw_packet_length 512

  @doc false
  @spec changeset(Aprsme.BadPacket.t(), map()) :: Ecto.Changeset.t()
  def changeset(bad_packet, attrs) do
    bad_packet
    |> cast(attrs, [:raw_packet, :error_message, :error_type, :attempted_at])
    |> update_change(:raw_packet, &truncate_raw_packet/1)
    |> validate_required([:raw_packet])
  end

  defp truncate_raw_packet(raw) when is_binary(raw), do: String.slice(raw, 0, @max_raw_packet_length)
  defp truncate_raw_packet(raw), do: raw

  @doc """
  Returns recent bad packets, ordered by attempted_at descending
  """
  @spec recent(Ecto.Queryable.t(), pos_integer()) :: Ecto.Query.t()
  def recent(query \\ __MODULE__, limit \\ 100) do
    from(b in query,
      order_by: [desc: b.attempted_at],
      limit: ^limit
    )
  end

  @doc """
  Returns bad packets by error type
  """
  @spec by_error_type(Ecto.Queryable.t(), String.t()) :: Ecto.Query.t()
  def by_error_type(query \\ __MODULE__, error_type) do
    from(b in query,
      where: b.error_type == ^error_type
    )
  end

  @doc """
  Returns count of bad packets in the last N hours
  """
  @spec count_recent(pos_integer()) :: Ecto.Query.t()
  def count_recent(hours \\ 24) do
    cutoff = DateTime.shift(DateTime.utc_now(), hour: -hours)

    from(b in __MODULE__,
      where: b.attempted_at > ^cutoff,
      select: count(b.id)
    )
  end
end
