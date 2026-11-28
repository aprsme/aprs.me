import Config

# config/runtime.exs is executed for all environments, including
# during releases. It is executed after compilation and before the
# system starts, so it is typically used to load production configuration
# and secrets from environment variables or elsewhere. Do not define
# any compile-time configuration in here, as it won't be applied.
# The block below contains prod specific runtime configuration.

# ## Using releases
#
# If you use `mix release`, you need to explicitly enable the server
# by passing the PHX_SERVER=true when you start it:
#
#     PHX_SERVER=true bin/aprsme start
#
# Alternatively, you can use `mix phx.gen.release` to generate a `bin/server`
# script that automatically sets the env var above.
# Always start the server in production/docker environments
if System.get_env("PHX_SERVER") || config_env() == :prod do
  config :aprsme, AprsmeWeb.Endpoint, server: true
end

if config_env() == :test do
  # Sized here rather than in config/test.exs because config/*.exs is evaluated
  # at compile time and baked into _build. A cached build produced on a
  # smaller/constrained machine would otherwise pin a pool far below
  # ExUnit's max_cases, and concurrent tests would starve waiting for a
  # connection and fail with ownership timeouts. Invariant: pool_size >= max_cases
  # (see test/test_helper.exs), with headroom for tests that check out a second
  # connection via Sandbox.allow/3.
  pool_size =
    if System.get_env("MIX_TEST_COVERAGE") do
      4
    else
      min(System.schedulers_online() * 2, 16) + 4
    end

  config :aprsme, Aprsme.Repo, pool_size: pool_size
end

if config_env() == :prod do
  # RemoteIp: trust the Cloudflare edge and the immediate Traefik proxy
  # peers so forwarded client headers are respected. Cloudflare ranges are
  # `cdn_proxies`: a request can originate from inside them (e.g. a Worker) with
  # arbitrary headers, so the client behind such a hop comes from
  # CF-Connecting-IP, never from further left in X-Forwarded-For.
  # TRUSTED_PROXY_CIDRS is a comma-separated list of additional CIDRs: set it
  # to the narrowly scoped Traefik address range (the app's immediate TCP
  # peer; Traefik runs hostNetwork on d and arrives from the node's
  # pod-network gateway). Without it, the shared ingress proxy IP would become
  # the rate-limit key for every client.
  cloudflare_cidrs = [
    "173.245.48.0/20",
    "103.21.244.0/22",
    "103.22.200.0/22",
    "103.31.4.0/22",
    "141.101.64.0/18",
    "108.162.192.0/18",
    "190.93.240.0/20",
    "188.114.96.0/20",
    "197.234.240.0/22",
    "198.41.128.0/17",
    "162.158.0.0/15",
    "104.16.0.0/13",
    "104.24.0.0/14",
    "172.64.0.0/13",
    "131.0.72.0/22",
    "2400:cb00::/32",
    "2606:4700::/32",
    "2803:f800::/32",
    "2405:b500::/32",
    "2405:8100::/32",
    "2a06:98c0::/29",
    "2c0f:f248::/32"
  ]

  ingress_cidrs =
    "TRUSTED_PROXY_CIDRS"
    |> System.get_env("")
    |> String.split(",")
    |> Enum.map(&String.trim/1)
    |> Enum.reject(&(&1 == ""))

  database_url =
    System.get_env("DATABASE_URL") ||
      raise """
      environment variable DATABASE_URL is missing.
      For example: ecto://USER:PASS@HOST/DATABASE
      """

  maybe_ipv6 = if System.get_env("ECTO_IPV6") in ~w(true 1), do: [:inet6], else: []

  # The secret key base is used to sign/encrypt cookies and other secrets.
  # A default value is used in config/dev.exs and config/test.exs but you
  # want to use a different value for prod and you most likely don't want
  # to check this value into version control, so we use an environment
  # variable instead.
  secret_key_base =
    System.get_env("SECRET_KEY_BASE") ||
      raise """
      environment variable SECRET_KEY_BASE is missing.
      You can generate one by calling: mix phx.gen.secret
      """

  live_view_signing_salt =
    System.get_env("LIVE_VIEW_SIGNING_SALT") ||
      raise """
      environment variable LIVE_VIEW_SIGNING_SALT is missing.
      You can generate one by calling: mix phx.gen.secret 32
      """

  host = System.get_env("PHX_HOST") || "example.com"
  port = String.to_integer(System.get_env("PORT") || "4000")

  # Configure clustering based on environment
  cluster_enabled = System.get_env("CLUSTER_ENABLED", "false") == "true"

  db_telemetry_truthy? = fn value ->
    String.downcase(value) in ~w(1 true yes on)
  end

  db_telemetry_bool = fn name, default ->
    case System.get_env(name) do
      nil -> default
      value -> db_telemetry_truthy?.(value)
    end
  end

  db_telemetry_interval = fn name, default ->
    case System.get_env(name) do
      nil ->
        default

      value ->
        case Integer.parse(value) do
          {interval, ""} when interval > 0 -> interval
          _ -> default
        end
    end
  end

  db_telemetry_enabled = db_telemetry_bool.("DB_TELEMETRY_ENABLED", false)

  # Database TLS. Production database traffic may traverse a shared network,
  # so TLS with peer verification is required by default. An operator who has
  # arranged an otherwise-protected path may opt out with DB_SSL=false, but
  # that must be an explicit, deliberate choice — the default stays secure.
  # When TLS is enabled, the server certificate must chain to a trusted CA
  # (DB_CA_CERT_FILE overrides the bundled castore public CA store) and match
  # the database hostname. Startup fails closed if no CA trust material is
  # available rather than silently downgrading to plaintext.
  db_ssl =
    if System.get_env("DB_SSL") == "false" do
      false
    else
      cacertfile =
        System.get_env("DB_CA_CERT_FILE") ||
          case :code.priv_dir(:castore) do
            {:error, _} -> nil
            dir -> Path.join(dir, "cacerts.pem")
          end

      if is_nil(cacertfile) || not File.exists?(cacertfile) do
        raise """
        Database TLS is required (set DB_SSL=false only after arranging an
        otherwise-protected network path) but no CA trust store is available.
        Set DB_CA_CERT_FILE to a PEM CA bundle that chains to the database
        server certificate.
        """
      end

      db_host = database_url |> URI.parse() |> Map.get(:host)

      if is_nil(db_host) do
        raise "DATABASE_URL has no host; cannot verify the database server certificate."
      end

      [
        verify: :verify_peer,
        cacertfile: cacertfile,
        server_name_indication: String.to_charlist(db_host),
        customize_hostname_check: [
          match_fun: :public_key.pkix_verify_hostname_match_fun(:https)
        ]
      ]
    end

  metrics_port =
    case Integer.parse(System.get_env("METRICS_PORT", "4001")) do
      {port, ""} -> port
      _invalid -> nil
    end

  # ## Configuring the mailer
  #
  config :aprsme, Aprsme.Mailer,
    adapter: Aprsme.Swoosh.ResendAdapter,
    api_key: System.get_env("RESEND_API_KEY")

  config :aprsme, Aprsme.Repo,
    url: database_url,
    ssl: db_ssl,
    # Increased pool size for better concurrency (was 25)
    pool_size: String.to_integer(System.get_env("POOL_SIZE") || "45"),
    # Increased timeout for ARM system under load
    pool_timeout: String.to_integer(System.get_env("POOL_TIMEOUT") || "10000"),
    # Match PostgreSQL statement timeout capabilities
    timeout: String.to_integer(System.get_env("DB_TIMEOUT") || "30000"),
    socket_options:
      maybe_ipv6 ++
        [
          # TCP optimizations for better connection handling
          keepalive: true,
          nodelay: true,
          recbuf: 8192,
          sndbuf: 8192
        ],
    types: Aprsme.PostgresTypes,
    # Reduced queue target for faster response
    queue_target: 100,
    # Check queue more frequently
    queue_interval: 1_000,
    # Optimize for unnamed prepared statements (better for dynamic queries)
    prepare: :unnamed,
    # Connection parameters to leverage PostgreSQL settings
    # Note: When using PgBouncer, only certain parameters are supported
    parameters: [
      # Application name for monitoring
      application_name: "aprsme"
    ]

  config :aprsme, AprsmeWeb.Endpoint,
    url: [host: host, port: 443, scheme: "https"],
    http: [
      # Bind on all IPv4 interfaces for better container compatibility
      # Use {0, 0, 0, 0} for IPv4 or {0, 0, 0, 0, 0, 0, 0, 0} for IPv6
      # See the documentation on https://hexdocs.pm/plug_cowboy/Plug.Cowboy.html
      # for details about using IPv6 vs IPv4 and loopback vs public addresses.
      ip: {0, 0, 0, 0},
      port: port
    ],
    secret_key_base: secret_key_base,
    live_view: [signing_salt: live_view_signing_salt],
    server: true,
    check_origin:
      Enum.uniq([
        "https://#{host}",
        "https://aprs.me",
        "https://www.aprs.me"
      ])

  config :aprsme, AprsmeWeb.Plugs.RemoteIp, trusted_proxies: ingress_cidrs, cdn_proxies: cloudflare_cidrs
  config :aprsme, :cluster_enabled, cluster_enabled

  config :aprsme, :database_metrics,
    pool_metrics_enabled: db_telemetry_bool.("DB_TELEMETRY_POOL_ENABLED", true),
    postgres_metrics_enabled: db_telemetry_bool.("DB_TELEMETRY_POSTGRES_ENABLED", db_telemetry_enabled),
    pgbouncer_metrics_enabled: db_telemetry_bool.("DB_TELEMETRY_PGBOUNCER_ENABLED", db_telemetry_enabled),
    poll_interval_ms: db_telemetry_interval.("DB_TELEMETRY_INTERVAL_MS", 300_000)

  # Serve metrics on a pod-only listener. The public Service and Ingress expose
  # only the Phoenix port, while NetworkPolicy admits this port from Prometheus.
  config :aprsme, :metrics_server,
    enabled: true,
    ip: {0, 0, 0, 0},
    port: metrics_port

  # Optional: Set the default "from" email address
  config :aprsme,
    default_from_email: "w5isp@aprs.me"

  config :aprsme,
    ecto_repos: [Aprsme.Repo],
    aprs_is_server: System.get_env("APRS_HOST") || System.get_env("APRS_SERVER", "dallas.aprs2.net"),
    aprs_is_port: String.to_integer(System.get_env("APRS_PORT") || "14580"),
    aprs_is_default_filter: System.get_env("APRS_FILTER"),
    aprs_is_login_id: System.get_env("APRS_CALLSIGN"),
    aprs_is_password: System.get_env("APRS_PASSWORD") || System.get_env("APRS_PASSCODE"),
    # Registrations per source IP per hour. Read from the environment so a
    # shared-egress false positive (CGNAT, office NAT) can be lifted without
    # a release.
    registration_ip_limit: String.to_integer(System.get_env("REGISTRATION_IP_LIMIT") || "20"),
    # Packet retention period in days (default: 7 days). Must be 1 or more:
    # 0 or negative would drop current partitions and all stored history.
    packet_retention_days:
      (case Integer.parse(System.get_env("PACKET_RETENTION_DAYS") || "7") do
         {days, ""} when days >= 1 ->
           days

         _ ->
           raise ArgumentError,
                 "PACKET_RETENTION_DAYS must be a positive integer, got: #{inspect(System.get_env("PACKET_RETENTION_DAYS"))}"
       end),
    # Callsigns whose packets are preserved indefinitely (never pruned)
    protected_callsigns:
      (System.get_env("PACKET_PROTECTED_CALLSIGNS") || "W5ISP")
      |> String.split(",")
      |> Enum.map(&String.trim/1)
      |> Enum.reject(&(&1 == "")),
    env: :prod

  # Configure libcluster topology based on environment
  if cluster_enabled do
    # Same record the libcluster topology polls: LeaderElection reads it to
    # count peer pods before electing solo, so a dist partition does not
    # produce two APRS-IS sessions.
    config :aprsme, :cluster_dns_service, "aprs-headless.aprs.svc.cluster.local"

    # Use DNS strategy with headless service for node discovery
    config :libcluster,
      topologies: [
        k8s: [
          strategy: Cluster.Strategy.Kubernetes.DNS,
          config: [
            service: "aprs-headless.aprs.svc.cluster.local",
            application_name: "aprsme",
            polling_interval: 5_000
          ]
        ]
      ]
  else
    config :libcluster,
      # Keep existing Dokku configuration for non-Kubernetes deployments
      topologies: [
        dokku: [
          strategy: Cluster.Strategy.Gossip,
          config: [
            port: 45_892,
            if_addr: "0.0.0.0",
            multicast_addr: "230.1.1.1",
            multicast_ttl: 1
          ]
        ]
      ]
  end

  #
  # For this example you need include a HTTP client required by Swoosh API client.
  # Swoosh supports Hackney, Finch, and Req out of the box:
  #
  #     config :swoosh, :api_client, Swoosh.ApiClient.Hackney
  #
  # See https://hexdocs.pm/swoosh/Swoosh.html#module-installation for details.
end
