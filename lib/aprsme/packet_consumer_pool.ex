defmodule Aprsme.PacketConsumerPool do
  @moduledoc """
  Manages a pool of packet consumers for parallel processing.
  Each consumer subscribes to the producer with its own demand.
  """
  use Supervisor

  alias Aprsme.PacketPipeline.Config

  def start_link(opts \\ []) do
    Supervisor.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @impl true
  def init(opts) do
    config = Config.resolve(opts)

    # Number of parallel consumers (default to 3 for better throughput)
    num_consumers = Keyword.get(opts, :num_consumers, Config.get(config, :num_consumers))

    # Each consumer gets a portion of the max demand. GenStage requires
    # max_demand >= 1, so clamp: when num_consumers exceeds the configured
    # max_demand the division would yield 0 and every subscription would fail.
    max_demand_per_consumer = max(1, div(Config.get(config, :max_demand), num_consumers))

    children =
      for index <- 1..num_consumers do
        %{
          id: {Aprsme.PacketConsumer, index},
          start:
            {Aprsme.PacketConsumer, :start_link,
             [
               [
                 batch_size: Config.get(config, :batch_size),
                 batch_timeout: Config.get(config, :batch_timeout),
                 max_batch_size: Config.get(config, :max_batch_size),
                 max_demand: max_demand_per_consumer,
                 subscribe_to: [{Aprsme.PacketProducer, max_demand: max_demand_per_consumer}]
               ]
             ]},
          # Room for terminate/2 to flush the pending batch on shutdown.
          shutdown: 10_000
        }
      end

    Supervisor.init(children, strategy: :one_for_one)
  end
end
