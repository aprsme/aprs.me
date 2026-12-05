defmodule AprsmeWeb.Live.Shared.ViewportSubscriptionTest do
  # async: false: SpatialPubSub is a VM-wide singleton that other test files
  # stop and restart.
  use ExUnit.Case, async: false

  alias Aprsme.SpatialPubSub
  alias AprsmeWeb.Live.Shared.ViewportSubscription
  alias Phoenix.PubSub

  @bounds %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}

  defp socket(assigns \\ %{}), do: %{assigns: assigns}

  defp client_id, do: ViewportSubscription.mint_client_id("vs_test_")

  # Whether the test process is subscribed to the client's subscriber topic.
  defp subscribed?(client_id) do
    topic = ViewportSubscription.subscriber_topic(client_id)
    ref = make_ref()
    :ok = PubSub.broadcast(Aprsme.PubSub, topic, {:probe, ref})

    receive do
      {:probe, ^ref} -> true
    after
      0 -> false
    end
  end

  describe "subscriber_topic/1 and mint_client_id/1" do
    test "builds the spatial subscriber topic" do
      assert ViewportSubscription.subscriber_topic("abc") == "spatial:subscriber:abc"
    end

    test "mints distinct ids that start with the prefix" do
      first = ViewportSubscription.mint_client_id("map_")
      second = ViewportSubscription.mint_client_id("map_")

      assert String.starts_with?(first, "map_")
      refute first == second
    end
  end

  describe "subscribe_viewport/4" do
    test "registers the client, assigns the id and delivers packets inside the bounds" do
      id = client_id()
      on_exit(fn -> SpatialPubSub.unregister_client(id) end)

      assert {:ok, socket} = ViewportSubscription.subscribe_viewport(socket(), id, @bounds, :spatial_client_id)

      assert socket.assigns.spatial_client_id == id
      assert SpatialPubSub.registered?(id)
      assert subscribed?(id)
    end

    test "returns the error and leaves the socket untouched when bounds are invalid" do
      id = client_id()
      original = socket(%{kept: true})

      assert {:error, :invalid_bounds, ^original} =
               ViewportSubscription.subscribe_viewport(original, id, %{north: 1}, :spatial_client_id)

      refute subscribed?(id)
    end
  end

  describe "subscribe_unbounded/4" do
    test "registers the client and assigns both the id and the active flag" do
      id = client_id()
      on_exit(fn -> SpatialPubSub.unregister_client(id) end)

      assert {:ok, socket} = ViewportSubscription.subscribe_unbounded(socket(), id, :client_id, :callsign_active)

      assert socket.assigns == %{client_id: id, callsign_active: true}
      assert SpatialPubSub.registered?(id)
      assert subscribed?(id)
    end
  end

  describe "update_viewport/3" do
    test "updates a registered client's bounds" do
      id = client_id()
      on_exit(fn -> SpatialPubSub.unregister_client(id) end)
      {:ok, _socket} = ViewportSubscription.subscribe_viewport(socket(), id, @bounds, :spatial_client_id)

      assert ViewportSubscription.update_viewport(id, %{north: 12.0, south: 11.0, east: 2.0, west: 1.0}) == :ok
    end

    test "re-registers a forgotten client without subscribing by default" do
      id = client_id()
      on_exit(fn -> SpatialPubSub.unregister_client(id) end)

      assert ViewportSubscription.update_viewport(id, @bounds) == :ok

      assert SpatialPubSub.registered?(id)
      refute subscribed?(id)
    end

    test "re-registers a forgotten client and subscribes when resubscribe is true" do
      id = client_id()
      on_exit(fn -> SpatialPubSub.unregister_client(id) end)

      assert ViewportSubscription.update_viewport(id, @bounds, resubscribe: true) == :ok

      assert SpatialPubSub.registered?(id)
      assert subscribed?(id)
    end

    test "returns the registration error for invalid bounds" do
      id = client_id()

      assert ViewportSubscription.update_viewport(id, %{north: 1}) == {:error, :invalid_bounds}
    end
  end

  describe "re_register_viewport/3" do
    test "does not subscribe unless asked to" do
      id = client_id()
      on_exit(fn -> SpatialPubSub.unregister_client(id) end)

      assert ViewportSubscription.re_register_viewport(id, @bounds) == :ok

      refute subscribed?(id)
    end

    test "does not subscribe when resubscribe is false" do
      id = client_id()
      on_exit(fn -> SpatialPubSub.unregister_client(id) end)

      assert ViewportSubscription.re_register_viewport(id, @bounds, resubscribe: false) == :ok

      refute subscribed?(id)
    end

    test "subscribes when resubscribe is true" do
      id = client_id()
      on_exit(fn -> SpatialPubSub.unregister_client(id) end)

      assert ViewportSubscription.re_register_viewport(id, @bounds, resubscribe: true) == :ok

      assert subscribed?(id)
    end

    test "returns the error for invalid bounds" do
      assert ViewportSubscription.re_register_viewport(client_id(), %{north: 1}) == {:error, :invalid_bounds}
    end
  end

  describe "release_viewport/3" do
    setup do
      id = client_id()
      {:ok, socket} = ViewportSubscription.subscribe_viewport(socket(%{other: 1}), id, @bounds, :spatial_client_id)
      on_exit(fn -> SpatialPubSub.unregister_client(id) end)

      %{id: id, socket: socket}
    end

    test "unregisters the client, unsubscribes the topic and clears the named assign", %{id: id, socket: socket} do
      released = ViewportSubscription.release_viewport(socket, id, :spatial_client_id)

      assert released.assigns == %{other: 1, spatial_client_id: nil}
      refute SpatialPubSub.registered?(id)
      refute subscribed?(id)
    end

    test "leaves assigns alone when no assign name is given", %{id: id, socket: socket} do
      released = ViewportSubscription.release_viewport(socket, id)

      assert released.assigns == socket.assigns
      refute SpatialPubSub.registered?(id)
      refute subscribed?(id)
    end

    test "is a no-op for a nil client id", %{id: id, socket: socket} do
      assert ViewportSubscription.release_viewport(socket, nil, :spatial_client_id) == socket
      assert SpatialPubSub.registered?(id)
      assert subscribed?(id)
    end
  end

  describe "release_unbounded/5" do
    setup do
      id = client_id()

      {:ok, socket} =
        ViewportSubscription.subscribe_unbounded(socket(%{other: 1}), id, :client_id, :callsign_active)

      on_exit(fn -> SpatialPubSub.unregister_client(id) end)

      %{id: id, socket: socket}
    end

    test "unregisters, unsubscribes and clears the id and the active flag", %{id: id, socket: socket} do
      released = ViewportSubscription.release_unbounded(socket, true, id, :client_id, :callsign_active)

      assert released.assigns == %{other: 1, client_id: nil, callsign_active: false}
      refute SpatialPubSub.registered?(id)
      refute subscribed?(id)
    end

    test "leaves assigns alone when no assign names are given", %{id: id, socket: socket} do
      released = ViewportSubscription.release_unbounded(socket, true, id)

      assert released.assigns == socket.assigns
      refute SpatialPubSub.registered?(id)
      refute subscribed?(id)
    end

    test "clears only the id when no active flag name is given", %{id: id, socket: socket} do
      released = ViewportSubscription.release_unbounded(socket, true, id, :client_id)

      assert released.assigns == %{other: 1, client_id: nil, callsign_active: true}
    end

    test "clears only the active flag when no id name is given", %{id: id, socket: socket} do
      released = ViewportSubscription.release_unbounded(socket, true, id, nil, :callsign_active)

      assert released.assigns == %{other: 1, client_id: id, callsign_active: false}
    end

    test "does nothing when the subscription is not active", %{id: id, socket: socket} do
      assert ViewportSubscription.release_unbounded(socket, false, id, :client_id, :callsign_active) == socket
      assert SpatialPubSub.registered?(id)
      assert subscribed?(id)
    end
  end
end
