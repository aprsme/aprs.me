defmodule Aprsme.Cluster do
  @moduledoc """
  The one definition of "this node runs as part of a cluster".

  `:cluster_enabled` is only the operator's intent. The cluster components
  (libcluster, leader election, the packet distributor) are started only when
  libcluster topologies are configured as well — see
  `Aprsme.Application.maybe_add_cluster_components/1`. Code deciding *how to
  deliver a packet* must key off what actually runs, otherwise a node with the
  flag set and no topologies hands every packet to a distributor that does not
  exist and silently drops it.
  """

  @doc """
  True when clustering is enabled and cluster topologies are configured.
  """
  @spec active?() :: boolean()
  def active? do
    Application.get_env(:aprsme, :cluster_enabled, false) == true and
      Application.get_env(:libcluster, :topologies, []) not in [nil, []]
  end
end
