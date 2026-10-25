defmodule Aprsme.ClusterTest do
  # async: false — mutates the global :cluster_enabled and :libcluster env.
  use ExUnit.Case, async: false

  alias Aprsme.Cluster

  setup do
    enabled = Application.get_env(:aprsme, :cluster_enabled)
    topologies = Application.get_env(:libcluster, :topologies)

    on_exit(fn ->
      Application.put_env(:aprsme, :cluster_enabled, enabled)

      if is_nil(topologies),
        do: Application.delete_env(:libcluster, :topologies),
        else: Application.put_env(:libcluster, :topologies, topologies)
    end)

    :ok
  end

  @topologies [k8s: [strategy: Cluster.Strategy.Epmd, config: [hosts: [:a@host]]]]

  test "is active only when enabled and topologies are configured" do
    for {enabled, topologies, expected} <- [
          {true, @topologies, true},
          {true, [], false},
          {false, @topologies, false},
          {false, [], false}
        ] do
      Application.put_env(:aprsme, :cluster_enabled, enabled)
      Application.put_env(:libcluster, :topologies, topologies)

      assert Cluster.active?() == expected,
             "enabled=#{enabled} topologies=#{inspect(topologies)} expected #{expected}"
    end
  end

  test "a missing topologies key counts as none" do
    Application.put_env(:aprsme, :cluster_enabled, true)
    Application.delete_env(:libcluster, :topologies)

    refute Cluster.active?()
  end
end
