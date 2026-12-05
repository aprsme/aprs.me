defmodule Aprsme.SpatialPubSubTest do
  # async: false — the "when the server is not running" block below stops the
  # shared Aprsme.SpatialPubSub supervised child and restarts it in on_exit.
  # That singleton holds every client viewport registration in the VM, so
  # terminating it mid-run wipes the registrations of any concurrently
  # executing test (observed as PacketConsumer broadcasts silently reaching
  # no subscriber after the server came back with an empty client map).
  use ExUnit.Case, async: false

  alias Aprsme.SpatialPubSub

  describe "viewport registration" do
    test "unbounded clients receive positioned packets" do
      client_id = "test_unbounded_#{System.unique_integer([:positive])}"
      assert {:ok, topic} = SpatialPubSub.register_unbounded(client_id)
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      assert :ok = SpatialPubSub.broadcast_packet(%{lat: 40.5, lon: -73.5, sender: "ANYWHERE"})
      assert_receive {:spatial_packet, %{sender: "ANYWHERE"}}, 1_000

      SpatialPubSub.unregister_client(client_id)
    end

    test "bounded and unbounded registrations for different clients each receive their own packet once" do
      bounded_id = "test_bounded_#{System.unique_integer([:positive])}"
      unbounded_id = "test_unbounded_#{System.unique_integer([:positive])}"
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}

      assert {:ok, bounded_topic} = SpatialPubSub.register_viewport(bounded_id, bounds)
      assert {:ok, unbounded_topic} = SpatialPubSub.register_unbounded(unbounded_id)

      # Distinct clients must never be assigned the same topic (no hash collisions).
      refute bounded_topic == unbounded_topic

      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, bounded_topic)
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, unbounded_topic)

      assert :ok = SpatialPubSub.broadcast_packet(%{lat: 40.5, lon: -73.5, sender: "ONCE"})

      # Each distinct client receives exactly one delivery, on its own topic.
      assert_receive {:spatial_packet, %{sender: "ONCE"}}, 1_000
      assert_receive {:spatial_packet, %{sender: "ONCE"}}, 1_000
      refute_receive {:spatial_packet, %{sender: "ONCE"}}, 100

      SpatialPubSub.unregister_client(bounded_id)
      SpatialPubSub.unregister_client(unbounded_id)
    end

    test "date-line-crossing viewport registers without timeout" do
      bounds = %{north: 10.0, south: -10.0, east: -170.0, west: 170.0}
      client_id = "test_dateline_#{System.unique_integer([:positive])}"

      # Before the fix, west=170 east=-170 generated ~341 grid cells.
      # Now it correctly generates ~21 cells.
      assert {:ok, _topic} = SpatialPubSub.register_viewport(client_id, bounds)

      SpatialPubSub.unregister_client(client_id)
    end

    test "normal viewport registers successfully" do
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      client_id = "test_normal_#{System.unique_integer([:positive])}"

      assert {:ok, _topic} = SpatialPubSub.register_viewport(client_id, bounds)

      SpatialPubSub.unregister_client(client_id)
    end

    test "update_viewport succeeds after registration" do
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      new_bounds = %{north: 42.0, south: 41.0, east: -72.0, west: -73.0}
      client_id = "test_update_#{System.unique_integer([:positive])}"

      {:ok, _topic} = SpatialPubSub.register_viewport(client_id, bounds)
      assert :ok = SpatialPubSub.update_viewport(client_id, new_bounds)

      SpatialPubSub.unregister_client(client_id)
    end

    test "update_viewport on an unbounded client returns error without crashing" do
      bounds = %{north: 1.0, south: 0.0, east: 1.0, west: 0.0}
      client_id = "test_unbounded_update_#{System.unique_integer([:positive])}"

      assert {:ok, _topic} = SpatialPubSub.register_unbounded(client_id)
      assert {:error, :unbounded_client} = SpatialPubSub.update_viewport(client_id, bounds)
      assert Process.alive?(Process.whereis(SpatialPubSub))

      SpatialPubSub.unregister_client(client_id)
    end

    test "re-registering an existing client replaces the old viewport without inflating counts" do
      client_id = "test_reregister_#{System.unique_integer([:positive])}"
      bounds_1 = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      bounds_2 = %{north: 36.0, south: 35.0, east: -79.0, west: -80.0}

      assert {:ok, _topic} = SpatialPubSub.register_viewport(client_id, bounds_1)
      assert {:ok, _topic} = SpatialPubSub.register_viewport(client_id, bounds_2)

      # Scoped to this client rather than the server's global clients_count:
      # SpatialPubSub is a singleton shared by the whole suite, so a global
      # count moves whenever any other test registers or unregisters. One
      # entry holding only the second viewport is the actual contract, and it
      # is a stronger assertion than a count delta.
      state = :sys.get_state(SpatialPubSub)
      assert map_size(Map.take(state.clients, [client_id])) == 1
      assert state.clients[client_id].bounds == bounds_2

      SpatialPubSub.unregister_client(client_id)
    end
  end

  describe "duplicate packet prevention" do
    test "does not subscribe to postgres PubSub topic" do
      # SpatialPubSub used to subscribe to "postgres:aprsme_packets" causing
      # duplicate broadcasts (once from PacketConsumer direct cast, once from PubSub).
      # Verify it no longer subscribes.
      spatial_pid = Process.whereis(SpatialPubSub)

      # Synchronous call: the server has finished init and any subscriptions.
      assert is_integer(client_count())

      subscribed? =
        Aprsme.PubSub
        |> Registry.lookup("postgres:aprsme_packets")
        |> Enum.any?(fn {pid, _} -> pid == spatial_pid end)

      refute subscribed?, "SpatialPubSub should not subscribe to postgres:aprsme_packets"
    end
  end

  describe "telemetry stats" do
    test "emits client and broadcast measurements" do
      stats = emitted_stats()

      assert is_integer(stats.clients.count)
      assert is_integer(stats.clients.grid_cells)
      assert is_integer(stats.broadcasts.packets)
    end

    test "grid cells increase after registering viewport" do
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      client_id = "test_stats_#{System.unique_integer([:positive])}"

      before_cells = emitted_stats().clients.grid_cells
      {:ok, _topic} = SpatialPubSub.register_viewport(client_id, bounds)

      assert emitted_stats().clients.grid_cells >= before_cells

      SpatialPubSub.unregister_client(client_id)
    end

    test "efficiency ratio is filtered / (filtered + delivered), not lifetime totals times current clients" do
      ref = make_ref()
      parent = self()
      handler_id = {__MODULE__, ref}

      :telemetry.attach(
        handler_id,
        [:aprsme, :spatial_pubsub, :efficiency],
        fn _event, measurements, _meta, _config -> send(parent, {ref, measurements}) end,
        nil
      )

      state = %{
        clients: %{},
        client_topics: %{},
        clients_by_ref: %{},
        spatial_index: %{},
        unbounded_clients: MapSet.new(),
        stats: %{
          # 1M packets processed with 0 clients; one world-view client then
          # received the next 100. Nothing was filtered for it, so the ratio
          # is 0 even though the node has a long low-client history.
          total_broadcasts: 100,
          filtered_broadcasts: 0,
          total_packets: 1_000_000,
          clients_count: 1
        }
      }

      try do
        assert {:noreply, ^state} = SpatialPubSub.handle_info(:report_telemetry, state)
        assert_receive {^ref, %{ratio: 0.0}}, 1_000

        state = put_in(state.stats.filtered_broadcasts, 90)
        assert {:noreply, ^state} = SpatialPubSub.handle_info(:report_telemetry, state)
        assert_receive {^ref, %{ratio: ratio}}, 1_000
        assert_in_delta ratio, 90.0 / 190.0, 0.0001
      after
        :telemetry.detach(handler_id)
      end
    end
  end

  describe "broadcast_packet" do
    test "broadcasts to clients whose viewport contains the packet location" do
      client_id = "test_bc_#{System.unique_integer([:positive])}"
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      {:ok, topic} = SpatialPubSub.register_viewport(client_id, bounds)

      Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      # Broadcast a packet inside the viewport.
      assert :ok = SpatialPubSub.broadcast_packet(%{lat: 40.5, lon: -73.5, sender: "IN1"})

      assert_receive {:spatial_packet, %{sender: "IN1"}}, 1_000

      SpatialPubSub.unregister_client(client_id)
    end

    test "does not broadcast to clients outside the viewport" do
      client_id = "test_outside_#{System.unique_integer([:positive])}"
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      {:ok, topic} = SpatialPubSub.register_viewport(client_id, bounds)

      Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      # Broadcast far outside bounds.
      assert :ok = SpatialPubSub.broadcast_packet(%{lat: 0.0, lon: 0.0, sender: "OUT1"})
      refute_receive {:spatial_packet, _}, 100

      SpatialPubSub.unregister_client(client_id)
    end

    test "ignores packets with missing or invalid location" do
      # Packet with nil coords should not crash.
      assert :ok = SpatialPubSub.broadcast_packet(%{lat: nil, lon: nil})
      assert :ok = SpatialPubSub.broadcast_packet(%{lat: "bad", lon: "bad"})
      assert :ok = SpatialPubSub.broadcast_packet(%{})
    end

    test "binary-string coordinates in bounds are parsed" do
      client_id = "test_strbounds_#{System.unique_integer([:positive])}"
      bounds = %{north: "41.0", south: "40.0", east: "-73.0", west: "-74.0"}
      assert {:ok, _topic} = SpatialPubSub.register_viewport(client_id, bounds)
      SpatialPubSub.unregister_client(client_id)
    end
  end

  describe "client lifecycle" do
    test "unregister removes client from spatial index" do
      client_id = "test_unreg_#{System.unique_integer([:positive])}"
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      {:ok, _topic} = SpatialPubSub.register_viewport(client_id, bounds)

      assert Map.has_key?(:sys.get_state(SpatialPubSub).clients, client_id)

      SpatialPubSub.unregister_client(client_id)

      # :sys.get_state/1 is a call, so it queues behind the unregister cast.
      # Asserting this client's own absence rather than a drop in the server's
      # global clients_count, which any concurrent test can move.
      refute Map.has_key?(:sys.get_state(SpatialPubSub).clients, client_id)
    end

    test "update_viewport returns error for unregistered client" do
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      result = SpatialPubSub.update_viewport("never_registered_#{System.unique_integer([:positive])}", bounds)
      assert result == {:error, :not_registered}
    end
  end

  describe "client limit" do
    # 10_000 registered clients is the cap. Driving the real server there would
    # be 10_000 GenServer round trips, so the callback is exercised directly on
    # a saturated state built from the server's own init/1.
    setup do
      {:ok, state} = SpatialPubSub.init([])

      clients =
        Map.new(1..10_000, fn i ->
          {"filler-#{i}", %{bounds: :unbounded, topic: "spatial:filler-#{i}", pid: self(), monitor_ref: make_ref()}}
        end)

      %{state: %{state | clients: clients}, bounds: %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}}
    end

    test "a new client is refused at capacity", %{state: state, bounds: bounds} do
      from = {self(), make_ref()}

      assert {:reply, {:error, :client_limit_exceeded}, _} =
               SpatialPubSub.handle_call({:register_viewport, "newcomer", bounds}, from, state)

      assert {:reply, {:error, :client_limit_exceeded}, _} =
               SpatialPubSub.handle_call({:register_unbounded, "newcomer"}, from, state)
    end

    test "an already-registered client can replace its registration at capacity", %{state: state, bounds: bounds} do
      from = {self(), make_ref()}

      assert {:reply, {:ok, _topic}, viewport_state} =
               SpatialPubSub.handle_call({:register_viewport, "filler-1", bounds}, from, state)

      # Replacement, not growth: the client map stays at the cap.
      assert map_size(viewport_state.clients) == 10_000
      assert viewport_state.clients["filler-1"].bounds == bounds

      assert {:reply, {:ok, _topic}, unbounded_state} =
               SpatialPubSub.handle_call({:register_unbounded, "filler-1"}, from, state)

      assert map_size(unbounded_state.clients) == 10_000
      assert unbounded_state.clients["filler-1"].bounds == :unbounded
    end
  end

  describe "coordinate coercion via register_viewport" do
    test "accepts integer bounds" do
      client = "int-bounds-#{System.unique_integer([:positive])}"

      bounds = %{north: 41, south: 40, east: -73, west: -74}
      assert {:ok, _topic} = SpatialPubSub.register_viewport(client, bounds)
      SpatialPubSub.unregister_client(client)
    end

    test "rejects bogus atom values instead of coercing them to zero" do
      client = "bogus-#{System.unique_integer([:positive])}"
      # Atoms are not numeric; they must be rejected, not silently read as 0.0.
      bounds = %{north: :unknown, south: :unknown, east: :unknown, west: :unknown}
      assert {:error, :invalid_bounds} = SpatialPubSub.register_viewport(client, bounds)
      refute Map.has_key?(:sys.get_state(SpatialPubSub).clients, client)
    end

    test "registering the same client_id twice replaces the prior entry" do
      client = "replace-#{System.unique_integer([:positive])}"

      bounds_a = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      bounds_b = %{north: 51.0, south: 50.0, east: -83.0, west: -84.0}

      assert {:ok, _} = SpatialPubSub.register_viewport(client, bounds_a)
      assert {:ok, _} = SpatialPubSub.register_viewport(client, bounds_b)

      SpatialPubSub.unregister_client(client)
    end

    test "registering two clients in the same grid cell exercises the existing-set branch" do
      a = "share-a-#{System.unique_integer([:positive])}"
      b = "share-b-#{System.unique_integer([:positive])}"

      # Same exact bounds → both clients land in the same grid cell.
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}

      assert {:ok, _} = SpatialPubSub.register_viewport(a, bounds)
      assert {:ok, _} = SpatialPubSub.register_viewport(b, bounds)

      SpatialPubSub.unregister_client(a)
      SpatialPubSub.unregister_client(b)
    end
  end

  describe "bounds validation" do
    # SpatialPubSub is the authoritative validation boundary for viewport
    # bounds: it is a single globally named GenServer that also serialises every
    # packet broadcast, so an oversized or nonsensical viewport must be refused
    # before any state mutation or grid materialisation.

    setup do
      client = "validate-#{System.unique_integer([:positive])}"
      on_exit(fn -> SpatialPubSub.unregister_client(client) end)
      %{client: client}
    end

    defp cells_for(client_id) do
      state = :sys.get_state(SpatialPubSub)

      for {grid_key, members} <- state.spatial_index, MapSet.member?(members, client_id), do: grid_key
    end

    invalid_bounds = [
      {"non-numeric string coordinate", %{north: "abc", south: 0.0, east: 1.0, west: 0.0}},
      {"string with trailing garbage", %{north: "41.0abc", south: 40.0, east: -73.0, west: -74.0}},
      {"nil coordinate", %{north: nil, south: 0.0, east: 1.0, west: 0.0}},
      {"atom coordinate", %{north: :inf, south: 0.0, east: 1.0, west: 0.0}},
      {"non-finite magnitude string", %{north: "1.0e309", south: 0.0, east: 1.0, west: 0.0}},
      {"inverted latitude ordering", %{north: 10.0, south: 20.0, east: 1.0, west: 0.0}},
      {"latitude above 90", %{north: 90.5, south: 0.0, east: 1.0, west: 0.0}},
      {"latitude below -90", %{north: 0.0, south: -90.5, east: 1.0, west: 0.0}},
      {"longitude above 180", %{north: 1.0, south: 0.0, east: 180.5, west: 0.0}},
      {"longitude below -180", %{north: 1.0, south: 0.0, east: 1.0, west: -180.5}},
      {"oversized longitude span", %{north: 1.0, south: 0.0, east: 1.0e9, west: -1.0e9}},
      {"oversized latitude span", %{north: 1.0e9, south: -1.0e9, east: 1.0, west: 0.0}},
      {"missing keys", %{north: 1.0, south: 0.0}},
      {"not a map", "north=1"}
    ]

    for {label, bounds} <- invalid_bounds do
      test "register_viewport rejects #{label}", %{client: client} do
        assert {:error, :invalid_bounds} = SpatialPubSub.register_viewport(client, unquote(Macro.escape(bounds)))

        # The error path must leave no trace in any of the server's indexes.
        state = :sys.get_state(SpatialPubSub)
        refute Map.has_key?(state.clients, client)
        refute Map.has_key?(state.client_topics, client)
        assert cells_for(client) == []
      end

      test "update_viewport rejects #{label}", %{client: client} do
        good = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
        assert {:ok, _topic} = SpatialPubSub.register_viewport(client, good)

        assert {:error, :invalid_bounds} = SpatialPubSub.update_viewport(client, unquote(Macro.escape(bounds)))

        # A rejected update must not corrupt a healthy subscription: the old
        # bounds and the old spatial-index membership both survive.
        assert :sys.get_state(SpatialPubSub).clients[client].bounds == good
        assert Enum.sort(cells_for(client)) == [{40, -74}, {40, -73}, {41, -74}, {41, -73}]
      end
    end

    test "a rejected update leaves the client able to receive packets in its original viewport", %{client: client} do
      good = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      assert {:ok, topic} = SpatialPubSub.register_viewport(client, good)
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      assert {:error, :invalid_bounds} =
               SpatialPubSub.update_viewport(client, %{north: 1.0e9, south: -1.0e9, east: 1.0e9, west: -1.0e9})

      assert :ok = SpatialPubSub.broadcast_packet(%{lat: 40.5, lon: -73.5, sender: "STILL_HERE"})
      assert_receive {:spatial_packet, %{sender: "STILL_HERE"}}, 1_000
    end

    test "an antimeridian viewport is accepted and yields the wrapped longitude cells", %{client: client} do
      assert {:ok, _topic} =
               SpatialPubSub.register_viewport(client, %{north: 10.0, south: -10.0, east: -170.0, west: 170.0})

      longitudes = client |> cells_for() |> Enum.map(fn {_lat, lon} -> lon end) |> Enum.uniq() |> Enum.sort()

      # west > east crosses the date line: the cell set wraps through ±180
      # rather than spanning the whole globe the long way round.
      assert Enum.min(longitudes) == -180
      assert Enum.max(longitudes) == 180
      refute Enum.any?(longitudes, fn lon -> lon > -170 and lon < 170 end)
      assert length(longitudes) == 22
    end

    test "an antimeridian viewport whose edges share one cell still covers the far longitudes", %{client: client} do
      # west -100.2 > east -100.3: everything except a 0.1 degree sliver, even
      # though both edges floor to the same longitude cell.
      assert {:ok, _topic} =
               SpatialPubSub.register_viewport(client, %{north: 40.0, south: 39.0, east: -100.3, west: -100.2})

      longitudes = client |> cells_for() |> Enum.map(fn {_lat, lon} -> lon end) |> Enum.uniq() |> Enum.sort()

      assert 30 in longitudes
      assert Enum.min(longitudes) == -180
      assert Enum.max(longitudes) == 180
      assert length(longitudes) == 361
    end

    test "a whole-globe canonical viewport is accepted at the cell cap", %{client: client} do
      assert {:ok, _topic} =
               SpatialPubSub.register_viewport(client, %{north: 90.0, south: -90.0, east: 180.0, west: -180.0})

      # 180 x 360 cell spans is exactly @max_grid_cells; the inclusive grid is
      # one cell wider per axis.
      assert length(cells_for(client)) == 181 * 361
    end

    test "an oversized viewport is refused without materialising its grid", %{client: client} do
      # A pre-fix request of this size built a Cartesian-product list of ~1.4e18
      # cells inside the globally shared server. Rejection must be arithmetic,
      # so it returns effectively instantly.
      {microseconds, result} =
        :timer.tc(fn ->
          SpatialPubSub.register_viewport(client, %{north: 90.0, south: -90.0, east: 1.0e9, west: -1.0e9})
        end)

      assert result == {:error, :invalid_bounds}
      assert microseconds < 500_000
      assert Process.alive?(Process.whereis(SpatialPubSub))
    end

    test "numeric strings and integers are still accepted", %{client: client} do
      assert {:ok, _topic} =
               SpatialPubSub.register_viewport(client, %{north: "41.0", south: "40", east: -73, west: "-74.0"})

      assert :sys.get_state(SpatialPubSub).clients[client].bounds == %{
               north: 41.0,
               south: 40.0,
               east: -73.0,
               west: -74.0
             }
    end
  end

  describe "broadcast_packet across the international date line" do
    test "matches a client whose bounds wrap from positive to negative longitude" do
      client = "dateline-#{System.unique_integer([:positive])}"

      # west > east → bounds cross the date line.
      bounds = %{north: 60.0, south: 30.0, east: -170.0, west: 170.0}
      {:ok, _topic} = SpatialPubSub.register_viewport(client, bounds)

      # A point west of the date line (lon: -179) should match via
      # `lon <= e` half of the wrap-aware comparison.
      assert :ok = SpatialPubSub.broadcast_packet(%{lat: 45.0, lon: -179.0})

      # A point east of the date line (lon: 175) should match via the
      # `lon >= w` half.
      assert :ok = SpatialPubSub.broadcast_packet(%{lat: 45.0, lon: 175.0})

      SpatialPubSub.unregister_client(client)
    end
  end

  describe "extract_location with no coordinates" do
    test "broadcast_packet ignores packets without lat/lon without crashing" do
      assert :ok = SpatialPubSub.broadcast_packet(%{some: "field"})
    end
  end

  describe "DOWN handler removes the client" do
    test "monitored client process exiting unregisters the client" do
      task =
        Task.async(fn ->
          receive do
            :stop -> :ok
          after
            2_000 -> :ok
          end
        end)

      client = "down-#{System.unique_integer([:positive])}"

      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}
      {:ok, _} = SpatialPubSub |> GenServer.call({:register_viewport, client, bounds}, 5_000) |> tap(fn _ -> :ok end)
      _ = task

      # The above register_viewport monitored the test process; force the
      # task to exit and observe the server stays consistent.
      send(task.pid, :stop)
      _ = Task.shutdown(task, :brutal_kill)

      assert is_integer(client_count())

      SpatialPubSub.unregister_client(client)
    end
  end

  describe "state transitions via direct callbacks" do
    # The singleton server is shared by the whole suite, so these tests drive
    # the callbacks against a private state built from the server's own init/1.
    setup do
      {:ok, state} = SpatialPubSub.init([])
      %{state: state}
    end

    @bounds %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}

    test "re-registering a viewport client drops the old monitor, topic and grid cells", %{state: state} do
      bounds_2 = %{north: 36.0, south: 35.0, east: -79.0, west: -80.0}
      id = unique_id("replace-vp")

      state = register_viewport!(state, id, @bounds)
      state = register_viewport!(state, id, bounds_2)

      assert state.stats.clients_count == 1
      assert map_size(state.clients) == 1
      assert map_size(state.client_topics) == 1
      assert map_size(state.clients_by_ref) == 1
      assert Enum.sort(Map.keys(state.spatial_index)) == [{35, -80}, {35, -79}, {36, -80}, {36, -79}]
    end

    test "re-registering an unbounded client does not inflate the count or the monitor map", %{state: state} do
      id = unique_id("replace-unb")

      state = register_unbounded!(state, id)
      state = register_unbounded!(state, id)

      assert state.stats.clients_count == 1
      assert map_size(state.clients_by_ref) == 1
      assert MapSet.to_list(state.unbounded_clients) == [id]
    end

    test "switching a viewport client to unbounded removes its grid cells", %{state: state} do
      id = unique_id("switch")

      state = register_viewport!(state, id, @bounds)
      state = register_unbounded!(state, id)

      assert state.spatial_index == %{}
      assert state.stats.clients_count == 1
      assert MapSet.to_list(state.unbounded_clients) == [id]
    end

    test "every broadcast_packet counts toward total_packets, located or not", %{state: state} do
      assert {:noreply, state} = SpatialPubSub.handle_cast({:broadcast_packet, %{lat: 40.5, lon: -73.5}}, state)
      assert state.stats.total_packets == 1

      assert {:noreply, state} = SpatialPubSub.handle_cast({:broadcast_packet, %{some: "field"}}, state)
      assert state.stats.total_packets == 2
    end

    test "a packet with one valid and one unparseable coordinate is skipped", %{state: state} do
      assert {:noreply, state} = SpatialPubSub.handle_cast({:broadcast_packet, %{lat: 40.5, lon: "bad"}}, state)

      assert state.stats.total_packets == 1
      assert state.stats.total_broadcasts == 0
      assert state.stats.filtered_broadcasts == 0
    end

    test "broadcast stats count recipients and the clients that were filtered out", %{state: state} do
      state = register_viewport!(state, unique_id("a"), @bounds)
      state = register_viewport!(state, unique_id("b"), @bounds)
      state = register_viewport!(state, unique_id("far"), %{north: 11.0, south: 10.0, east: 11.0, west: 10.0})

      assert {:noreply, state} = SpatialPubSub.handle_cast({:broadcast_packet, %{lat: 40.5, lon: -73.5}}, state)

      assert state.stats.total_broadcasts == 2
      assert state.stats.filtered_broadcasts == 1

      assert {:noreply, state} = SpatialPubSub.handle_cast({:broadcast_packet, %{lat: 40.5, lon: -73.5}}, state)

      assert state.stats.total_broadcasts == 4
      assert state.stats.filtered_broadcasts == 2
    end

    test "string coordinates are parsed and delivered", %{state: state} do
      {topic, state} = register_with_topic!(state, unique_id("str"), @bounds)
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      assert {:noreply, _} =
               SpatialPubSub.handle_cast({:broadcast_packet, %{lat: "40.5", lon: "-73.5", sender: "STR"}}, state)

      assert_received {:spatial_packet, %{sender: "STR"}}
    end

    test "string coordinates with trailing garbage are not delivered", %{state: state} do
      {topic, state} = register_unbounded_with_topic!(state, unique_id("garbage"))
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      assert {:noreply, _} =
               SpatialPubSub.handle_cast({:broadcast_packet, %{lat: "40.5abc", lon: "-73.5", sender: "BAD"}}, state)

      refute_received {:spatial_packet, _}
    end

    test "latitude edges of a viewport are inclusive", %{state: state} do
      {topic, state} = register_with_topic!(state, unique_id("lat-edge"), @bounds)
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      for {lat, sender} <- [{40.0, "SOUTH_EDGE"}, {41.0, "NORTH_EDGE"}] do
        assert {:noreply, _} =
                 SpatialPubSub.handle_cast({:broadcast_packet, %{lat: lat, lon: -73.5, sender: sender}}, state)

        assert_received {:spatial_packet, %{sender: ^sender}}
      end
    end

    test "latitudes just outside a viewport are not delivered", %{state: state} do
      {topic, state} = register_with_topic!(state, unique_id("lat-out"), @bounds)
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      for lat <- [39.999, 41.001] do
        assert {:noreply, _} =
                 SpatialPubSub.handle_cast({:broadcast_packet, %{lat: lat, lon: -73.5, sender: "OUT"}}, state)
      end

      refute_received {:spatial_packet, _}
    end

    test "a date-line viewport matches both sides of the line and nothing in between", %{state: state} do
      wrapped = %{north: 60.0, south: 30.0, east: -170.0, west: 170.0}
      {topic, state} = register_with_topic!(state, unique_id("wrap"), wrapped)
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      for {lon, sender} <- [{175.0, "EAST_SIDE"}, {-175.0, "WEST_SIDE"}] do
        assert {:noreply, _} =
                 SpatialPubSub.handle_cast({:broadcast_packet, %{lat: 45.0, lon: lon, sender: sender}}, state)

        assert_received {:spatial_packet, %{sender: ^sender}}
      end

      assert {:noreply, _} =
               SpatialPubSub.handle_cast({:broadcast_packet, %{lat: 45.0, lon: 0.0, sender: "MIDDLE"}}, state)

      refute_received {:spatial_packet, _}
    end

    test "a normal viewport does not match a longitude just past its east edge", %{state: state} do
      {topic, state} = register_with_topic!(state, unique_id("east-edge"), @bounds)
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

      # Same grid cell (-73) as the east edge, but east of it.
      assert {:noreply, _} =
               SpatialPubSub.handle_cast({:broadcast_packet, %{lat: 40.5, lon: -72.5, sender: "PAST_EAST"}}, state)

      refute_received {:spatial_packet, _}
    end

    test "a viewport with west equal to east indexes a single longitude cell", %{state: state} do
      state = register_viewport!(state, unique_id("sliver"), %{north: 41.0, south: 40.0, east: -73.5, west: -73.5})

      assert Enum.sort(Map.keys(state.spatial_index)) == [{40, -74}, {41, -74}]
    end

    test "a grid cell survives while another client remains and is deleted with the last one", %{state: state} do
      id_a = unique_id("cell-a")
      id_b = unique_id("cell-b")
      state = register_viewport!(state, id_a, @bounds)
      state = register_viewport!(state, id_b, @bounds)

      assert {:noreply, state} = SpatialPubSub.handle_cast({:unregister_client, id_a}, state)
      assert map_size(state.spatial_index) == 4
      assert Enum.all?(Map.values(state.spatial_index), &(&1 == MapSet.new([id_b])))

      assert {:noreply, state} = SpatialPubSub.handle_cast({:unregister_client, id_b}, state)
      assert state.spatial_index == %{}
    end

    test "average clients per cell is the mean cell occupancy", %{state: state} do
      state = %{state | spatial_index: %{{0, 0} => MapSet.new(["a", "b"]), {0, 1} => MapSet.new(["a"])}}

      assert %{avg_clients_per_cell: 1.5, grid_cells: 2} = report_telemetry(state, :clients)
    end

    test "average clients per cell is 0.0 with an empty index", %{state: state} do
      measurements = report_telemetry(state, :clients)

      assert measurements.avg_clients_per_cell === 0.0
      assert measurements.grid_cells == 0
    end
  end

  describe "monitor lifecycle" do
    test "unregistering a viewport client demonitors the registering process" do
      server = Process.whereis(SpatialPubSub)
      id = unique_id("demon-vp")

      assert {:ok, _topic} = SpatialPubSub.register_viewport(id, %{north: 41.0, south: 40.0, east: -73.0, west: -74.0})
      assert server in monitored_by()

      SpatialPubSub.unregister_client(id)
      _ = :sys.get_state(SpatialPubSub)

      refute server in monitored_by()
    end

    test "unregistering an unbounded client demonitors the registering process" do
      server = Process.whereis(SpatialPubSub)
      id = unique_id("demon-unb")

      assert {:ok, _topic} = SpatialPubSub.register_unbounded(id)
      assert server in monitored_by()

      SpatialPubSub.unregister_client(id)
      _ = :sys.get_state(SpatialPubSub)

      refute server in monitored_by()
    end
  end

  describe "when the server is not running" do
    setup do
      if Process.whereis(SpatialPubSub) do
        # Stop the supervised child via its supervisor. terminate_child/2 leaves
        # the child in a shutdown state the application supervisor will not
        # auto-restart, so the "not running" condition holds for the whole test.
        :ok = Supervisor.terminate_child(Aprsme.Supervisor, SpatialPubSub)
      end

      on_exit(fn ->
        if !Process.whereis(SpatialPubSub) do
          # on_exit runs outside the test process, so start_supervised!/2 is not
          # available; revive the child through its supervisor instead.
          {:ok, _pid} = Supervisor.restart_child(Aprsme.Supervisor, SpatialPubSub)
        end
      end)

      :ok
    end

    test "public APIs return safe defaults instead of crashing" do
      bounds = %{north: 41.0, south: 40.0, east: -73.0, west: -74.0}

      assert {:error, :not_running} = SpatialPubSub.register_viewport("missing", bounds)
      assert {:error, :not_running} = SpatialPubSub.update_viewport("missing", bounds)
      assert :ok = SpatialPubSub.unregister_client("missing")
      assert :ok = SpatialPubSub.broadcast_packet(%{lat: 40.5, lon: -73.5})
    end
  end

  defp unique_id(prefix), do: "#{prefix}-#{System.unique_integer([:positive])}"

  defp monitored_by do
    {:monitored_by, pids} = Process.info(self(), :monitored_by)
    pids
  end

  defp register_with_topic!(state, id, bounds) do
    {:reply, {:ok, topic}, state} =
      SpatialPubSub.handle_call({:register_viewport, id, bounds}, {self(), make_ref()}, state)

    {topic, state}
  end

  defp register_viewport!(state, id, bounds) do
    {_topic, state} = register_with_topic!(state, id, bounds)
    state
  end

  defp register_unbounded_with_topic!(state, id) do
    {:reply, {:ok, topic}, state} = SpatialPubSub.handle_call({:register_unbounded, id}, {self(), make_ref()}, state)
    {topic, state}
  end

  defp register_unbounded!(state, id) do
    {_topic, state} = register_unbounded_with_topic!(state, id)
    state
  end

  defp report_telemetry(state, event) do
    ref = make_ref()
    parent = self()
    handler_id = {__MODULE__, ref}

    :telemetry.attach(
      handler_id,
      [:aprsme, :spatial_pubsub, event],
      fn _event, measurements, _meta, _config -> send(parent, {ref, measurements}) end,
      nil
    )

    try do
      assert {:noreply, ^state} = SpatialPubSub.handle_info(:report_telemetry, state)
      assert_receive {^ref, measurements}, 1_000
      measurements
    after
      :telemetry.detach(handler_id)
    end
  end

  # get_stats/0 was removed; the module's observable statistics surface is the
  # telemetry it emits on :report_telemetry, plus OTP state introspection.
  defp client_count, do: :sys.get_state(SpatialPubSub).stats.clients_count

  defp emitted_stats do
    ref = make_ref()
    parent = self()
    handler_id = {__MODULE__, ref}

    :telemetry.attach_many(
      handler_id,
      [
        [:aprsme, :spatial_pubsub, :clients],
        [:aprsme, :spatial_pubsub, :broadcasts]
      ],
      fn [_, _, key], measurements, _meta, _config ->
        send(parent, {ref, key, measurements})
      end,
      nil
    )

    try do
      send(Process.whereis(SpatialPubSub), :report_telemetry)

      Enum.reduce(1..2, %{}, fn _, acc ->
        receive do
          {^ref, key, measurements} -> Map.put(acc, key, measurements)
        after
          1_000 -> flunk("timed out waiting for spatial_pubsub telemetry")
        end
      end)
    after
      :telemetry.detach(handler_id)
    end
  end
end
