defmodule Aprsme.Repo.Migrations.PacketsPreservedCompositeIdentity do
  use Ecto.Migration

  @moduledoc """
  Widens the `packets_preserved` idempotency key from `id` alone to the
  composite `(id, received_at)`.

  Packet `id` is derived from raw packet content
  (`Aprsme.PacketConsumer.derive_packet_id/1`), so the same raw packet
  re-received at another timestamp is a distinct observation — live packet
  identity is the composite primary key `(id, received_at)` on `packets`.
  The old `id`-only unique index made `INSERT ... ON CONFLICT (id) DO NOTHING`
  silently discard repeat observations before their source partition dropped.

  `Aprsme.PartitionManager.preserve_protected_packets/1` now conflicts on
  `(id, received_at)`; this index is the arbiter for that clause. The `id`-only
  unique index is dropped — keeping it would still reject repeat observations
  with a unique_violation.
  """

  def up do
    # Build the composite index first: if it fails, the old id-only index is
    # still in place and the transaction rolls back cleanly.
    create unique_index(:packets_preserved, [:id, :received_at])

    drop_if_exists unique_index(:packets_preserved, [:id])
  end

  def down do
    # Repeat observations (same id, different received_at) are legal under the
    # composite key but violate the id-only index being restored. Keep the
    # newest observation per id so the rollback can proceed; this is explicit
    # data loss limited to the archive table.
    execute("""
    DELETE FROM packets_preserved a
    USING packets_preserved b
    WHERE a.id = b.id AND a.received_at < b.received_at
    """)

    create unique_index(:packets_preserved, [:id])

    drop_if_exists unique_index(:packets_preserved, [:id, :received_at])
  end
end
