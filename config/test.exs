import Config

# Configure your database
#
# The MIX_TEST_PARTITION environment variable can be used
# to provide built-in test partitioning in CI environment.
# Run `mix help test` for more information.
# NOTE: pool_size is set in config/runtime.exs so it tracks the machine actually
# running the suite instead of whatever machine produced the cached _build.

# In test we don't send emails.
config :aprsme, Aprsme.Mailer, adapter: Swoosh.Adapters.Test

# Disable PromEx in test environment
config :aprsme, Aprsme.PromEx, disabled: true

config :aprsme, Aprsme.Repo,
  username: "postgres",
  password: System.get_env("POSTGRES_PASSWORD", "postgres"),
  hostname: System.get_env("PGHOST", "localhost"),
  database: "aprsme_test#{System.get_env("MIX_TEST_PARTITION")}",
  pool: Ecto.Adapters.SQL.Sandbox,
  types: Aprsme.PostgresTypes,
  ownership_timeout: 60_000,
  timeout: 15_000,
  queue_target: 50,
  queue_interval: 100

# We don't run a server during test. If one is required,
# you can enable the server option below.
config :aprsme, AprsmeWeb.Endpoint,
  adapter: Bandit.PhoenixAdapter,
  url: [host: "localhost"],
  http: [ip: {127, 0, 0, 1}, port: 4002],
  live_view: [signing_salt: "test-signing-salt-local-only"],
  secret_key_base: "IV9+ENaw9i8xjReRk4sULRvRgsmFVTGQwQGGrf4G+Q/SFMeHBCNWRlPXQ2YvT36R",
  server: false

# RemoteIp plug: trust localhost so existing test behaviour is preserved.
# Tests that simulate untrusted peers override the trusted_proxies via init/1 opts.
config :aprsme, AprsmeWeb.Plugs.RemoteIp, trusted_proxies: ["127.0.0.0/8", "::1/128"]

# The map's bounds debounce is real elapsed time that no barrier can shortcut,
# so tests waiting for it pay it directly. 50 ms keeps the "a second event
# arrives before the window elapses" behaviour comfortably testable while
# cutting ~350 ms off every test that waits for the timer to fire.
config :aprsme, :bounds_update_debounce_ms, 50

# Disable cleanup scheduler in test environment
config :aprsme, :cleanup_scheduler, enabled: false

# Speed up ConnectionManager init in test environment
config :aprsme, :connection_manager_init_delay, 0

# Skip the progressive backoff on credential-verifying events so the auth tests
# stay fast. The delay computations are unit-tested directly instead.
config :aprsme, :login_delay_step_ms, 0
config :aprsme, :metrics_server, enabled: false

# PacketsLive buffers incoming packets and flushes them into the stream on a
# timer. Push that timer far out so it never splits a test's burst at a
# nondeterministic point; the tests send :flush_packets themselves and use
# render/1 as the barrier.
config :aprsme, :packets_live_flush_interval_ms, to_timeout(minute: 5)

# Configure the packets module to use the mock in tests
config :aprsme, :packets_module, Aprsme.PacketsMock
config :aprsme, :settings_delay_step_ms, 0

# Disable APRS-IS external connections and clustering in test environment
config :aprsme,
  aprs_is_server: "mock.aprs.test",
  aprs_is_port: 14_580,
  aprs_is_default_filter: "r/33/-96/100",
  aprs_is_login_id: "TEST",
  aprs_is_password: "-1",
  disable_aprs_connection: true,
  cluster_enabled: false

# Disable automatic migrations during tests
config :aprsme, auto_migrate: false
config :aprsme, device_cache_initial_load_delay_ms: 0

# Short Req timeouts so HTTP calls fail fast without real network access.
# retry: false prevents Req's default exponential backoff (1s+2s+4s=7s).
config :aprsme, device_id_req_opts: [connect_options: [timeout: 50], receive_timeout: 50, retry: false]

# Structural guarantee that no test reaches the real device-id feed. Any
# unstubbed call dies instantly with :econnrefused on the discard port instead
# of hitting aprs-deviceid.aprsfoundation.org (which reads as a slow test or a
# network flake rather than a missing stub).
config :aprsme, device_id_url: "http://127.0.0.1:9/tocalls.dense.json"
config :aprsme, election_initial_delay_ms: 0

# Speed up time-sensitive delays in test environment
config :aprsme, is_call_timeout_ms: 100
config :aprsme, is_init_delay_ms: 0

# Only in tests, remove the complexity from the password hashing algorithm
config :bcrypt_elixir, :log_rounds, 1

# Disable ErrorTracker in test environment to avoid database ownership issues
config :error_tracker, enabled: false

# Configure Hammer for test environment
config :hammer,
  backend: {Hammer.Backend.ETS, [expiry_ms: 60_000 * 60 * 4, cleanup_interval_ms: 60_000 * 10]}

# Disable logging during test for better performance
config :logger, level: :debug

# Initialize plugs at runtime for faster test compilation
config :phoenix, :plug_init_mode, :runtime

# Disable swoosh api client as it is only required for production adapters.
config :swoosh, :api_client, false
