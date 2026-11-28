defmodule AprsmeWeb.Router do
  use AprsmeWeb, :router
  use ErrorTracker.Web, :router

  import AprsmeWeb.UserAuth
  import Phoenix.LiveDashboard.Router

  alias AprsmeWeb.Plugs.ContentSecurityPolicy
  alias AprsmeWeb.Plugs.RateLimiter

  @doc """
  Extra LiveView session data for the public pages. `ip_geolocation` is read
  by the map's location resolution; it stays nil unless a plug seeds it.
  """
  def regular_pages_session(conn) do
    %{"ip_geolocation" => Plug.Conn.get_session(conn, :ip_geolocation)}
  end

  pipeline :browser do
    plug :accepts, ["html"]
    plug :fetch_session
    plug :fetch_live_flash
    plug :put_root_layout, {AprsmeWeb.Layouts, :root}
    plug :protect_from_forgery

    plug :put_secure_browser_headers
    plug ContentSecurityPolicy

    plug :fetch_current_user
    plug AprsmeWeb.Plugs.SetLocale
    # Own bucket: sharing "rate_limit" with the :api pipeline let HTML traffic
    # drain REST quota (and vice-versa), the cross-drain defect called out on
    # :status_limiter below.
    plug RateLimiter, scale: 60_000, limit: 200, prefix: "browser_rate_limit"
    plug AprsmeWeb.Plugs.AgentDiscoveryLinks
  end

  # Status.json gets its own limiter bucket so status pollers and v1 API
  # clients from the same address do not drain each other's allowance.
  pipeline :status_limiter do
    plug RateLimiter, scale: 60_000, limit: 100, prefix: "status_rate_limit"
  end

  pipeline :public_api do
    plug :accepts, ["json"]
    plug RateLimiter, scale: 60_000, limit: 100
  end

  pipeline :accepts_json do
    plug :accepts, ["json"]
  end

  pipeline :api do
    plug :accepts, ["json"]
    plug RateLimiter, scale: 60_000, limit: 100
    # ApiCSRF reads the session-stored CSRF state, and Plug.Session only
    # registers the fetch function at the endpoint — without this the token
    # comparison path raises and every mutating request 403s regardless of
    # token validity.
    plug :fetch_session
    plug AprsmeWeb.Plugs.ApiCSRF
  end

  # Stricter rate limiting for authentication-sensitive routes
  pipeline :auth do
    plug RateLimiter, scale: 60_000, limit: 20, prefix: "auth_rate_limit"
  end

  # Disable browser caching (including back-forward cache) for auth pages
  pipeline :no_store do
    plug AprsmeWeb.Plugs.NoStore
  end

  # Health checks hit the DB pool; without a limit a few hundred concurrent
  # anonymous requests drain it. Generous enough that K8s probe cadence
  # (every 5-10s) never trips it.
  pipeline :health_limiter do
    plug RateLimiter, scale: 60_000, limit: 30, prefix: "health_rate_limit"
  end

  # Exports scan up to a month of partitioned rows; a tighter bucket keeps a
  # scraper from queueing report-size queries back to back.
  pipeline :export_limiter do
    plug RateLimiter, scale: 60_000, limit: 20, prefix: "export_rate_limit"
  end

  scope "/", AprsmeWeb do
    pipe_through [:browser, :require_authenticated_user, :require_admin_user]
    # The HTTP pipeline only guards the first render. Every live (re)connection
    # runs on_mount again, so a logged-out or demoted admin loses the socket.
    # style-src is 'unsafe-inline' (no style nonce), so only scripts need one.
    live_dashboard "/dashboard",
      metrics: AprsmeWeb.Telemetry,
      csp_nonce_assign_key: %{script: :csp_nonce},
      on_mount: [{AprsmeWeb.UserAuth, :ensure_admin}]

    error_tracker_dashboard("/errors",
      csp_nonce_assign_key: %{script: :csp_nonce},
      on_mount: [{AprsmeWeb.UserAuth, :ensure_admin}]
    )
  end

  scope "/", AprsmeWeb do
    pipe_through [:browser, :require_authenticated_user, :require_admin_user]

    live_session :require_admin_user,
      on_mount: [
        {AprsmeWeb.UserAuth, :ensure_admin},
        {AprsmeWeb.LocaleHook, :set_locale},
        {AprsmeWeb.CurrentPathHook, :set_current_path}
      ] do
      live "/badpackets", BadPacketsLive.Index, :index
    end
  end

  scope "/", AprsmeWeb do
    pipe_through [:browser]

    delete "/users/log_out", UserSessionController, :delete

    live_session :current_user,
      on_mount: [
        {AprsmeWeb.UserAuth, :mount_current_user},
        {AprsmeWeb.LocaleHook, :set_locale},
        {AprsmeWeb.CurrentPathHook, :set_current_path}
      ] do
      live "/users/confirm/:token", UserConfirmationLive, :edit
      live "/users/confirm", UserConfirmationInstructionsLive, :new
    end
  end

  # Readiness: no rate limiting to avoid false K8s probe failures. It does
  # check the database, but the result is cached for a short TTL in the
  # controller, so unthrottled traffic costs at most one SELECT per window.
  scope "/", AprsmeWeb do
    pipe_through :accepts_json
    get "/ready", PageController, :ready
  end

  # Full readiness (database). More expensive than /ready, so it sits behind
  # the router with its own per-IP limiter; the endpoint-level probe answers
  # only cheap liveness for /live and /startup.
  scope "/", AprsmeWeb do
    pipe_through [:accepts_json, :health_limiter]
    get "/health", PageController, :health
    get "/health/db", PageController, :health
  end

  # Public status endpoint — cluster-wide status call. Namespaced limiter
  # bucket: the shared :public_api prefix would let status polling eat the
  # v1 API allowance for the same IP (one {key, window} counter per prefix),
  # and vice versa. The payload itself is cached for a few seconds.
  scope "/", AprsmeWeb do
    pipe_through [:accepts_json, :status_limiter]
    get "/status.json", PageController, :status_json
  end

  # Agent/crawler discovery endpoints
  scope "/", AprsmeWeb do
    get "/sitemap.xml", PageController, :sitemap
    get "/.well-known/api-catalog", PageController, :api_catalog
  end

  ## Authentication routes

  scope "/", AprsmeWeb do
    pipe_through [:browser, :auth, :no_store, :redirect_if_user_is_authenticated]

    live_session :redirect_if_user_is_authenticated,
      on_mount: [
        {AprsmeWeb.UserAuth, :redirect_if_user_is_authenticated},
        {AprsmeWeb.LocaleHook, :set_locale},
        {AprsmeWeb.CurrentPathHook, :set_current_path}
      ] do
      live "/users/register", UserRegistrationLive, :new
      live "/users/log_in", UserLoginLive, :new
      live "/users/reset_password", UserForgotPasswordLive, :new
      live "/users/reset_password/:token", UserResetPasswordLive, :edit
    end

    post "/users/log_in", UserSessionController, :create
  end

  scope "/", AprsmeWeb do
    pipe_through [:browser, :no_store, :require_authenticated_user]

    live_session :require_authenticated_user,
      on_mount: [
        {AprsmeWeb.UserAuth, :ensure_authenticated},
        {AprsmeWeb.LocaleHook, :set_locale},
        {AprsmeWeb.CurrentPathHook, :set_current_path}
      ] do
      live "/users/settings", UserSettingsLive, :edit
      live "/users/settings/confirm_email/:token", UserSettingsLive, :confirm_email
    end
  end

  scope "/export", AprsmeWeb do
    pipe_through [:browser, :export_limiter]

    get "/:callsign/track.gpx", ExportController, :track_gpx
    get "/:callsign/packets.csv", ExportController, :packets_csv
  end

  scope "/", AprsmeWeb do
    pipe_through :browser

    live_session :regular_pages,
      session: {__MODULE__, :regular_pages_session, []},
      on_mount: [
        {AprsmeWeb.UserAuth, :mount_current_user},
        {AprsmeWeb.LocaleHook, :set_locale},
        {AprsmeWeb.CurrentPathHook, :set_current_path}
      ] do
      live "/status", StatusLive.Index, :index
      live "/packets", PacketsLive.Index, :index
      live "/packets/:callsign", PacketsLive.CallsignView, :index
      live "/weather/:callsign", WeatherLive.CallsignView, :index
      live "/about", AboutLive, :index
      live "/api", ApiDocsLive, :index
      live "/info/:callsign", InfoLive.Show, :show
      live "/", MapLive.Index, :index
      live "/:callsign", MapLive.Index, :index
    end
  end

  # API v1 routes
  scope "/api/v1", AprsmeWeb.Api.V1, as: :api_v1 do
    pipe_through :api

    get "/callsign/:callsign", CallsignController, :show
    get "/weather/nearby", WeatherController, :nearby
  end

  # Enable LiveDashboard and Swoosh mailbox preview in development
  if Application.compile_env(:aprsme, :dev_routes) do
    # If you want to use the LiveDashboard in production, you should put
    # it behind authentication and allow only admins to access it.
    # If your application does not have an admins-only section yet,
    # you can use Plug.BasicAuth to set up some basic authentication
    # as long as you are also using SSL (which you should anyway).

    scope "/dev" do
      pipe_through :browser

      forward "/mailbox", Plug.Swoosh.MailboxPreview
    end
  end
end
