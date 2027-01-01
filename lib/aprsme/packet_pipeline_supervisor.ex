defmodule Aprsme.PacketPipelineSupervisor do
  @moduledoc """
  Supervisor for the GenStage pipeline that handles packet processing.
  """
  use Supervisor

  alias Aprsme.PacketPipeline.Config
  alias Aprsme.PacketPipeline.StationBuffer

  def start_link(opts \\ []) do
    Supervisor.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @impl true
  def init(opts) do
    config = Config.resolve(opts)

    # Configure producer with correct buffer size from config
    producer_spec = {Aprsme.PacketProducer, max_buffer_size: Config.get(config, :max_buffer_size)}

    # Use consumer pool for better throughput
    consumer_pool_spec = {Aprsme.PacketConsumerPool, num_consumers: Config.get(config, :num_consumers)}

    # The buffer is first so it stops last, after the consumers' final flush.
    children = [StationBuffer, producer_spec, consumer_pool_spec]

    Supervisor.init(children, strategy: :rest_for_one)
  end
end
