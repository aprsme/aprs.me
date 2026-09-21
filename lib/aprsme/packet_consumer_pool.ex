defmodule Aprsme.PacketConsumerPool do
  @moduledoc """
  Manages a pool of packet consumers for parallel processing.
  Each consumer subscribes to the producer with its own demand.
  """
  use Supervisor

  def start_link(opts \\ []) do
    Supervisor.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @impl true
  def init(opts) do
    config = opts[:packet_pipeline] || Application.get_env(:aprsme, :packet_pipeline, [])

    # Number of parallel consumers (default to 3 for better throughput)
    num_consumers = opts[:num_consumers] || config[:num_consumers] || 3
    batch_size = config[:batch_size] || 100
    batch_timeout = config[:batch_timeout] || 1000

    cluster_enabled =
      Keyword.get(opts, :cluster_enabled, Application.get_env(:aprsme, :cluster_enabled, false))

    test_env = Keyword.get(opts, :test_env, Application.get_env(:aprsme, :env) == :test)

    # Each consumer gets a portion of the max demand. GenStage requires
    # max_demand >= 1, so clamp: when num_consumers exceeds the configured
    # max_demand the division would yield 0 and every subscription would fail.
    max_demand_per_consumer = max(1, div(config[:max_demand] || 250, num_consumers))

    children =
      for index <- 1..num_consumers do
        %{
          id: {Aprsme.PacketConsumer, index},
          start:
            {Aprsme.PacketConsumer, :start_link,
             [
               [
                 batch_size: batch_size,
                 batch_timeout: batch_timeout,
                 pipeline_batch_size: batch_size,
                 packet_pipeline: config,
                 cluster_enabled: cluster_enabled,
                 test_env: test_env,
                 max_demand: max_demand_per_consumer,
                 subscribe_to: [{Aprsme.PacketProducer, max_demand: max_demand_per_consumer}]
               ]
             ]}
        }
      end

    Supervisor.init(children, strategy: :one_for_one)
  end
end
