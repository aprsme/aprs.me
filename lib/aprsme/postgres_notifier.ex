defmodule Aprsme.PostgresNotifier do
  @moduledoc """
  Listens to PostgreSQL NOTIFY events on the "aprs_events" channel (used by
  bad_packets) and broadcasts them via Phoenix.PubSub.

  Packet notifications previously came through here via the "aprs_packets"
  channel + `packets_notify_insert` trigger. That path was removed to avoid
  per-row trigger overhead and double-broadcasting — packets are now
  broadcast directly from `Aprsme.PacketConsumer` to the same topics.
  """
  use GenServer

  @event_channel "aprs_events"
  @event_topic "postgres:aprsme_events"

  def start_link(_opts) do
    GenServer.start_link(__MODULE__, nil, name: __MODULE__)
  end

  @impl true
  def init(_) do
    # sync_connect: false + auto_reconnect: true keep a database outage from
    # killing this GenServer (and, through the supervisor restart budget, the
    # node). Listeners are re-registered automatically on reconnect.
    opts = Keyword.merge(Aprsme.Repo.config(), sync_connect: false, auto_reconnect: true)
    {:ok, conn} = Postgrex.Notifications.start_link(opts)
    # With sync_connect: false the connection isn't up yet, so listen/2
    # returns :eventually; the listen is registered once connected.
    {result, _ref} = Postgrex.Notifications.listen(conn, @event_channel)
    true = result in [:ok, :eventually]
    {:ok, %{conn: conn}}
  end

  @impl true
  def handle_info({:notification, _conn, _pid, @event_channel, payload}, state) do
    _ = Phoenix.PubSub.broadcast(Aprsme.PubSub, @event_topic, {:postgres_notify, payload})
    {:noreply, state}
  end

  def handle_info(_msg, state), do: {:noreply, state}
end
