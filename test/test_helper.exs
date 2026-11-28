# Sandbox mode must be pinned to :manual *before* any test starts. DBConnection
# applies a mode change by force-checking-in every connection currently held, so
# if the first ConnCase setup performed the :auto -> :manual transition it would
# kill the connections of every async test already running and produce a wave of
# unexplainable OwnershipErrors.
Ecto.Adapters.SQL.Sandbox.mode(Aprsme.Repo, :manual)

# async modules are the unit of parallelism, so the wall-time floor is the slowest
# single module. Coverage keeps a file handle per tracked module per process, so it
# runs narrower to stay under the descriptor limit. `Aprsme.Repo` pool_size is
# derived from this same value in config/runtime.exs to maintain pool_size >=
# max_cases — below that, concurrent tests starve waiting for a connection and die
# with ownership timeouts. Capped at 16 so a high-core box does not demand a pool
# past a stock Postgres `max_connections = 100`.
max_cases =
  if System.get_env("MIX_TEST_COVERAGE") do
    2
  else
    min(System.schedulers_online() * 2, 16)
  end

ExUnit.start(
  max_cases: max_cases,
  timeout: 30_000,
  capture_log: true,
  exclude: [:integration],
  # Only failing waits pay this timeout, and it also feeds render_async/2.
  # The 100ms default is too tight for a loaded, fully parallel suite, and 500ms
  # still timed out channel replies and history replays when several suites
  # shared one Postgres. Passing waits return as soon as the message lands.
  assert_receive_timeout: 2_000
)

# Configure Mox. `Aprsme.PacketsBehaviour` was removed with the pipeline
# refactor; the mocks keep a test-local behaviour carrying the same
# callbacks so Mox can still verify stub signatures.
defmodule Aprsme.PacketsMockBehaviour do
  @moduledoc false
  @callback get_historical_packet_count(map()) :: non_neg_integer()
  @callback get_latest_packet_for_callsign(String.t()) :: struct() | nil
  @callback get_recent_packets(map()) :: list()
  @callback get_nearby_stations(float(), float(), String.t() | nil, map()) :: list()
  @callback get_weather_packets(String.t(), DateTime.t(), DateTime.t(), map()) :: list()
end

Mox.defmock(Aprsme.PacketsMock, for: Aprsme.PacketsMockBehaviour)
Mox.defmock(PacketsMock, for: Aprsme.PacketsMockBehaviour)

# Set up default stubs for commonly used functions
Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)
Mox.stub(Aprsme.PacketsMock, :get_nearby_stations, fn _lat, _lon, _exclude, _opts -> [] end)

# Ensure no external APRS connections during tests
Application.put_env(:aprsme, :aprs_is_server, "mock.aprs.test")
Application.put_env(:aprsme, :packets_module, Aprsme.PacketsMock)

# AprsIsMock is automatically loaded from test/support via elixirc_paths
