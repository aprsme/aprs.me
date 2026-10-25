defmodule AprsmeWeb.MapLive.SubscriptionsTest do
  # async: false — flips the global :cluster_enabled flag and starts the named
  # ConnectionMonitor.
  use AprsmeWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias Aprsme.ConnectionMonitor
  alias Aprsme.SpatialPubSub
  alias AprsmeWeb.MapLive.Subscriptions
  alias Phoenix.LiveView.Socket

  @bounds %{north: 34.0, south: 32.0, east: -95.0, west: -97.0}

  setup do
    Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)
    :ok
  end

  defp subscribers(topic), do: Registry.lookup(Aprsme.PubSub, topic)

  describe "update_viewport/2 for a view whose registration failed" do
    test "registers the view and subscribes it to its topic" do
      client_id = "liveview_retry_#{System.unique_integer([:positive])}"
      socket = %Socket{assigns: %{spatial_client_id: client_id, __changed__: %{}}}
      topic = "spatial:subscriber:#{client_id}"

      # The state after a failed initial registration: id assigned, nothing
      # registered, nothing subscribed.
      refute :sys.get_state(SpatialPubSub).clients[client_id]
      assert subscribers(topic) == []

      Subscriptions.update_viewport(socket, @bounds)

      assert :sys.get_state(SpatialPubSub).clients[client_id]
      assert [{pid, _}] = subscribers(topic)
      assert pid == self()

      # A live packet inside the viewport now reaches the view.
      SpatialPubSub.broadcast_packet(%{lat: 33.0, lon: -96.0, sender: "RETRY-1"})
      assert_receive {:spatial_packet, %{sender: "RETRY-1"}}, 1_000

      SpatialPubSub.unregister_client(client_id)
    end

    test "re-registering an already subscribed view does not duplicate delivery" do
      client_id = "liveview_resub_#{System.unique_integer([:positive])}"
      socket = %Socket{assigns: %{spatial_client_id: client_id, __changed__: %{}}}
      topic = "spatial:subscriber:#{client_id}"

      Subscriptions.update_viewport(socket, @bounds)

      # SpatialPubSub restarting forgets every client; the view's next viewport
      # update registers it again while its subscription is still in place.
      SpatialPubSub.unregister_client(client_id)
      _ = :sys.get_state(SpatialPubSub)
      Subscriptions.update_viewport(socket, @bounds)

      assert length(subscribers(topic)) == 1

      SpatialPubSub.broadcast_packet(%{lat: 33.0, lon: -96.0, sender: "ONCE-1"})
      assert_receive {:spatial_packet, %{sender: "ONCE-1"}}, 1_000
      refute_receive {:spatial_packet, %{sender: "ONCE-1"}}, 100

      SpatialPubSub.unregister_client(client_id)
    end
  end

  describe "mounting on a node that is draining" do
    setup do
      Application.put_env(:aprsme, :cluster_enabled, true)
      {:ok, pid} = ConnectionMonitor.start_link([])
      :sys.replace_state(pid, fn state -> %{state | draining: true} end)

      on_exit(fn ->
        if Process.alive?(pid), do: GenServer.stop(pid)
        Application.put_env(:aprsme, :cluster_enabled, false)
      end)

      :ok
    end

    test "shows the capacity notice and still registers the view for live packets", %{conn: conn} do
      {:ok, view, html} = live(conn, "/", on_error: :warn)

      assert html =~ "currently at capacity"

      assigns = :sys.get_state(view.pid).socket.assigns
      assert assigns.connection_draining

      assert %{pid: pid} = :sys.get_state(SpatialPubSub).clients[assigns.spatial_client_id]
      assert pid == view.pid

      # Draining views are not counted against the node.
      assert ConnectionMonitor.get_stats().connections == 0
    end
  end
end
