defmodule AprsmeWeb.Telemetry do
  @moduledoc false
  use Supervisor

  import Telemetry.Metrics

  alias Aprsme.Telemetry.DatabaseMetrics

  def start_link(arg) do
    Supervisor.start_link(__MODULE__, arg, name: __MODULE__)
  end

  @impl true
  def init(_arg) do
    measurements = periodic_measurements()

    children =
      if measurements == [] do
        []
      else
        [{:telemetry_poller, measurements: measurements, period: poll_interval_ms()}]
      end

    Supervisor.init(children, strategy: :one_for_one)
  end

  def metrics do
    # Default buckets for all distribution metrics
    buckets = [0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1, 2.5, 5, 10, 25, 50, 100, 250, 500, 1000, 2500, 5000, 10_000]

    [
      # Phoenix Metrics - Use distribution for latency measurements
      distribution("phoenix.endpoint.start.system_time",
        unit: {:native, :millisecond},
        reporter_options: [buckets: buckets]
      ),
      distribution("phoenix.endpoint.stop.duration",
        unit: {:native, :millisecond},
        reporter_options: [buckets: buckets]
      ),
      distribution("phoenix.router_dispatch.start.system_time",
        tags: [:route],
        unit: {:native, :millisecond},
        reporter_options: [buckets: buckets]
      ),
      distribution("phoenix.router_dispatch.exception.duration",
        tags: [:route],
        unit: {:native, :millisecond},
        reporter_options: [buckets: buckets]
      ),
      distribution("phoenix.router_dispatch.stop.duration",
        tags: [:route],
        unit: {:native, :millisecond},
        reporter_options: [buckets: buckets]
      ),
      distribution("phoenix.socket_connected.duration",
        unit: {:native, :millisecond},
        reporter_options: [buckets: buckets]
      ),
      distribution("phoenix.channel_join.duration",
        unit: {:native, :millisecond},
        reporter_options: [buckets: buckets]
      ),
      distribution("phoenix.channel_handled_in.duration",
        tags: [:event],
        unit: {:native, :millisecond},
        reporter_options: [buckets: buckets]
      ),

      # Database Metrics - Use distribution for query times
      distribution("aprsme.repo.query.total_time",
        unit: {:native, :millisecond},
        description: "The sum of the other measurements",
        reporter_options: [buckets: buckets]
      ),
      distribution("aprsme.repo.query.decode_time",
        unit: {:native, :millisecond},
        description: "The time spent decoding the data received from the database",
        reporter_options: [buckets: buckets]
      ),
      distribution("aprsme.repo.query.query_time",
        unit: {:native, :millisecond},
        description: "The time spent executing the query",
        reporter_options: [buckets: buckets]
      ),
      distribution("aprsme.repo.query.queue_time",
        unit: {:native, :millisecond},
        description: "The time spent waiting for a database connection",
        reporter_options: [buckets: buckets]
      ),
      distribution("aprsme.repo.query.idle_time",
        unit: {:native, :millisecond},
        description: "The time the connection spent waiting before being checked out for the query",
        reporter_options: [buckets: buckets]
      ),

      # VM Metrics - Use last_value for current state
      last_value("vm.memory.total", unit: {:byte, :kilobyte}),
      last_value("vm.total_run_queue_lengths.total"),
      last_value("vm.total_run_queue_lengths.cpu"),
      last_value("vm.total_run_queue_lengths.io"),

      # GenStage Packet Pipeline Metrics - sum per-batch measurements, distribution for duration
      sum("aprsme.packet_pipeline.batch.count", unit: :event, description: "Total number of packets processed"),
      sum("aprsme.packet_pipeline.batch.success",
        unit: :event,
        description: "Total number of successful inserts"
      ),
      sum("aprsme.packet_pipeline.batch.error", unit: :event, description: "Total number of errors"),
      distribution("aprsme.packet_pipeline.batch.duration_ms",
        unit: :millisecond,
        description: "Batch insert duration (ms)",
        reporter_options: [buckets: buckets]
      ),

      # Backpressure Metrics
      counter("aprsme.packet_producer.backpressure.count",
        unit: :event,
        description: "Backpressure state changes"
      ),

      # Spatial PubSub Metrics
      last_value("aprsme.spatial_pubsub.clients.count", description: "Number of connected clients"),
      last_value("aprsme.spatial_pubsub.clients.grid_cells", description: "Number of active grid cells"),
      last_value("aprsme.spatial_pubsub.clients.avg_clients_per_cell", description: "Average clients per grid cell"),
      last_value("aprsme.spatial_pubsub.broadcasts.total", description: "Total spatial broadcasts sent"),
      last_value("aprsme.spatial_pubsub.broadcasts.filtered", description: "Broadcasts filtered by viewport"),
      last_value("aprsme.spatial_pubsub.broadcasts.packets", description: "Total packets processed"),
      last_value("aprsme.spatial_pubsub.efficiency.ratio", unit: :percent, description: "Broadcast efficiency ratio"),
      last_value("aprsme.spatial_pubsub.efficiency.saved_broadcasts",
        description: "Number of broadcasts saved by filtering"
      ),

      # Database Connection Pool Metrics
      last_value("aprsme.repo.pool.size", description: "Configured pool size"),

      # PostgreSQL Database Metrics
      last_value("aprsme.postgres.connections.total", description: "Total database connections"),
      last_value("aprsme.postgres.connections.active", description: "Active database connections"),
      last_value("aprsme.postgres.connections.idle", description: "Idle database connections"),
      last_value("aprsme.postgres.connections.idle_in_transaction", description: "Idle in transaction connections"),
      last_value("aprsme.postgres.connections.waiting", description: "Connections waiting on locks"),

      # Packets Table Metrics
      last_value("aprsme.postgres.packets_table.live_tuples", description: "Number of live rows in packets table"),
      last_value("aprsme.postgres.packets_table.dead_tuples", description: "Number of dead rows in packets table"),
      last_value("aprsme.postgres.packets_table.total_inserts", description: "Total inserts to packets table"),
      last_value("aprsme.postgres.packets_table.total_updates", description: "Total updates to packets table"),
      last_value("aprsme.postgres.packets_table.total_deletes", description: "Total deletes from packets table"),

      # Replication Metrics (if applicable)
      last_value("aprsme.postgres.replication.lag_seconds", unit: :second, description: "Replication lag in seconds")
    ]
  end

  defp periodic_measurements do
    Enum.reject(
      [
        enabled_measurement(:pool_metrics_enabled, {DatabaseMetrics, :collect_db_pool_metrics, []}),
        enabled_measurement(:postgres_metrics_enabled, {DatabaseMetrics, :collect_postgres_metrics, []}),
        enabled_measurement(:pgbouncer_metrics_enabled, {DatabaseMetrics, :collect_pgbouncer_metrics, []})
      ],
      &is_nil/1
    )
  end

  defp enabled_measurement(config_key, measurement) do
    if database_metrics_config(config_key), do: measurement
  end

  defp poll_interval_ms do
    database_metrics_config(:poll_interval_ms)
  end

  defp database_metrics_config(key) do
    :aprsme
    |> Application.get_env(:database_metrics, [])
    |> Keyword.fetch!(key)
  end
end
