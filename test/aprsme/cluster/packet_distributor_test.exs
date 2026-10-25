defmodule Aprsme.Cluster.PacketDistributorTest do
  # async: false — mutates the global :cluster_enabled application env and starts
  # Aprsme.Cluster.LeaderElection under its module name.
  use ExUnit.Case, async: false

  alias Aprsme.Cluster.LeaderElection
  alias Aprsme.Cluster.PacketDistributor

  @test_packet %{raw: "TEST>APRS:test packet", sender: "TEST"}

  setup do
    original_topologies = Application.get_env(:libcluster, :topologies)
    # Ensure cluster_enabled is false initially
    Application.put_env(:aprsme, :cluster_enabled, false)

    # Stop any running LeaderElection process
    if Process.whereis(LeaderElection) do
      try do
        GenServer.stop(LeaderElection, :normal, 100)
      catch
        :exit, _ -> :ok
      end
    end

    # Start LeaderElection in non-clustered mode
    {:ok, _} = LeaderElection.start_link([])
    # Sync with the GenServer so election (0ms in test config) has run.
    LeaderElection.leader?()

    on_exit(fn ->
      try do
        if Process.whereis(LeaderElection) do
          GenServer.stop(LeaderElection, :normal, 100)
        end
      catch
        :exit, _ -> :ok
      end

      # Reset cluster_enabled to false
      Application.put_env(:aprsme, :cluster_enabled, false)
      Application.put_env(:libcluster, :topologies, original_topologies)
    end)

    :ok
  end

  describe "distribute_packet/1" do
    test "does not distribute when cluster is disabled" do
      # cluster_enabled is false from setup
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "cluster:packets")

      PacketDistributor.distribute_packet(@test_packet)

      refute_receive {:distributed_packet, _}, 10
    end

    test "distributes packet when cluster is active and node is leader" do
      Application.put_env(:aprsme, :cluster_enabled, true)
      Application.put_env(:libcluster, :topologies, k8s: [strategy: Cluster.Strategy.Epmd, config: [hosts: []]])

      Phoenix.PubSub.subscribe(Aprsme.PubSub, "cluster:packets")

      PacketDistributor.distribute_packet(@test_packet)

      assert_receive {:distributed_packet, packet}, 1000
      assert packet.raw == "TEST>APRS:test packet"
      assert packet.sender == "TEST"
    end
  end

  describe "GenServer callbacks" do
    test "init/1 subscribes to the topic and returns empty state" do
      assert {:ok, %{}} = PacketDistributor.init([])
      # Callback subscribes the caller to cluster:packets.
      Phoenix.PubSub.broadcast(Aprsme.PubSub, "cluster:packets", :ping)
      assert_receive :ping, 1000
    end

    test "handle_info forwards distributed packets" do
      state = %{}

      assert {:noreply, ^state} =
               PacketDistributor.handle_info({:distributed_packet, @test_packet}, state)
    end

    test "terminate/2 unsubscribes from the topic and returns :ok" do
      # Subscribe first so we have something to unsubscribe.
      Phoenix.PubSub.subscribe(Aprsme.PubSub, "cluster:packets")
      assert :ok = PacketDistributor.terminate(:shutdown, %{})

      # After terminate, this process should no longer receive cluster:packets
      # broadcasts.
      Phoenix.PubSub.broadcast(Aprsme.PubSub, "cluster:packets", :should_not_arrive)
      refute_receive :should_not_arrive, 10
    end
  end
end
