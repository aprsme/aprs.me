defmodule Aprsme.Repo.Migrations.DropBadpacketsNotifyTrigger do
  use Ecto.Migration

  # The Bad Packets page now refreshes off a Phoenix.PubSub broadcast from
  # Packets.store_bad_packet/2. The trigger-backed LISTEN/NOTIFY path could
  # not survive PgBouncer transaction pooling, and nothing listens on
  # aprs_events anymore.
  def up do
    execute "DROP TRIGGER IF EXISTS badpackets_notify_insert ON badpackets;"
    execute "DROP FUNCTION IF EXISTS notify_badpackets_insert();"
  end

  def down do
    execute """
    CREATE OR REPLACE FUNCTION notify_badpackets_insert() RETURNS trigger AS $$
    BEGIN
      PERFORM pg_notify('aprs_events', 'bad_packet');
      RETURN NEW;
    END;
    $$ LANGUAGE plpgsql;
    """

    execute """
    CREATE TRIGGER badpackets_notify_insert
    AFTER INSERT ON badpackets
    FOR EACH ROW EXECUTE FUNCTION notify_badpackets_insert();
    """
  end
end
