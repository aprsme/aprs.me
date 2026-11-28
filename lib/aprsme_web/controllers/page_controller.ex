defmodule AprsmeWeb.PageController do
  @moduledoc false
  use AprsmeWeb, :controller

  alias Aprsme.Cluster.LeaderElection

  def health(conn, _params) do
    version = :aprsme |> Application.spec(:vsn) |> List.to_string()
    respond_health(conn, version, Application.get_env(:aprsme, :health_status, :healthy))
  end

  defp respond_health(conn, version, :draining) do
    health_error(conn, version, "draining", "Application is draining connections")
  end

  defp respond_health(conn, version, _status) do
    respond_shutdown_or_db(conn, version, Aprsme.ShutdownHandler.shutting_down?())
  end

  defp respond_shutdown_or_db(conn, version, true) do
    health_error(conn, version, "shutting_down", "Application is shutting down")
  end

  defp respond_shutdown_or_db(conn, version, false) do
    respond_db_check(conn, version, db_healthy?())
  end

  defp respond_db_check(conn, version, true) do
    json(conn, %{
      status: "ok",
      version: version,
      database: "connected",
      timestamp: DateTime.utc_now()
    })
  end

  defp respond_db_check(conn, version, false) do
    conn
    |> put_status(503)
    |> json(%{
      status: "error",
      version: version,
      database: "disconnected",
      timestamp: DateTime.utc_now()
    })
  end

  defp health_error(conn, version, status, message) do
    conn
    |> put_status(503)
    |> json(%{
      status: status,
      version: version,
      message: message,
      timestamp: DateTime.utc_now()
    })
  end

  defp db_healthy? do
    # Bound the probe: /health is polled hardest exactly when the DB is slow,
    # and an unbounded query would hold a pool connection for the full
    # DB_TIMEOUT (30s) per poll and starve packet writes.
    # :db_health_check in the process dictionary is the test seam for
    # simulating a dead database; it returns the health boolean (or raises).
    # Nothing outside tests sets it.
    case Process.get(:db_health_check) do
      nil -> match?(%{}, Aprsme.Repo.query!("SELECT 1", [], timeout: 1_000))
      fun when is_function(fun, 0) -> fun.() == true
    end
  rescue
    _ -> false
  end

  # /ready is public and unthrottled (kubelet probes must never be rate
  # limited), so the DB check behind it is cached: anonymous traffic can cost
  # at most one SELECT per TTL window instead of one pool checkout per request.
  # The TTL is shorter than the probe period (5s), so every kubelet probe still
  # sees a fresh result. A lock keeps a burst at TTL expiry from running the
  # query concurrently; requests arriving mid-check reuse the last result.
  @readiness_table :readiness_cache
  @readiness_ttl_ms 2_000
  # Longer than the 1s query timeout: a lock this old belongs to a request
  # process that died mid-check, so it is taken over.
  @readiness_stale_lock_ms 5_000

  @doc false
  def reset_readiness_cache do
    _ = :ets.delete_all_objects(@readiness_table)
    :ok
  end

  defp cached_db_healthy? do
    now = System.monotonic_time(:millisecond)

    case :ets.lookup(@readiness_table, :db) do
      [{:db, healthy, checked_at}] when now - checked_at < @readiness_ttl_ms -> healthy
      cached -> refresh_db_check(now, cached)
    end
  end

  defp refresh_db_check(now, cached) do
    stale_before = now - @readiness_stale_lock_ms
    _ = :ets.select_delete(@readiness_table, [{{:lock, :"$1"}, [{:<, :"$1", stale_before}], [true]}])

    if :ets.insert_new(@readiness_table, {:lock, now}) do
      try do
        healthy = db_healthy?()
        true = :ets.insert(@readiness_table, {:db, healthy, System.monotonic_time(:millisecond)})
        healthy
      after
        :ets.delete(@readiness_table, :lock)
      end
    else
      # Another request is running the check. Reuse its last result; with none
      # yet, report not ready (the next probe will see the fresh value).
      case cached do
        [{:db, healthy, _}] -> healthy
        [] -> false
      end
    end
  end

  @sitemap_paths ~w(/ /about /api /status /packets)

  def sitemap(conn, _params) do
    base_url = AprsmeWeb.Endpoint.url()

    urls =
      Enum.map(@sitemap_paths, fn path ->
        "  <url><loc>#{base_url}#{path}</loc></url>"
      end)

    xml = """
    <?xml version="1.0" encoding="UTF-8"?>
    <urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">
    #{Enum.join(urls, "\n")}
    </urlset>
    """

    conn
    |> put_resp_content_type("application/xml")
    |> send_resp(200, xml)
  end

  def api_catalog(conn, _params) do
    base_url = AprsmeWeb.Endpoint.url()
    ws_url = String.replace(base_url, ~r/^http/, "ws")

    body = %{
      linkset: [
        %{
          anchor: "#{base_url}/api/v1",
          "service-doc": [%{href: "#{base_url}/api", type: "text/html"}],
          status: [%{href: "#{base_url}/status.json", type: "application/json"}]
        },
        %{
          anchor: "#{ws_url}/mobile/websocket",
          "service-doc": [
            %{
              href: "https://github.com/aprsme/aprs.me/blob/main/docs/mobile-api.md",
              type: "text/markdown"
            }
          ],
          status: [%{href: "#{base_url}/status.json", type: "application/json"}]
        }
      ]
    }

    conn
    |> put_resp_content_type("application/linkset+json")
    |> send_resp(200, Jason.encode!(body))
  end

  def ready(conn, _params) do
    # Readiness observes drain/shutdown AND the database: a pod that cannot
    # reach Postgres 500s every page, so it must leave the Endpoints list
    # instead of taking traffic. The query is bounded (1s) so a slow pool
    # fails the probe fast rather than holding a connection, and its result is
    # cached briefly (see cached_db_healthy?/0) so public traffic cannot drain
    # the pool through this unthrottled route.
    version = :aprsme |> Application.spec(:vsn) |> List.to_string()
    respond_ready(conn, version, Application.get_env(:aprsme, :health_status, :healthy))
  end

  defp respond_ready(conn, version, :draining) do
    health_error(conn, version, "draining", "Application is draining connections")
  end

  defp respond_ready(conn, version, _status) do
    cond do
      Aprsme.ShutdownHandler.shutting_down?() ->
        health_error(conn, version, "shutting_down", "Application is shutting down")

      not cached_db_healthy?() ->
        health_error(conn, version, "unavailable", "Database is unreachable")

      true ->
        json(conn, %{
          status: "ready",
          version: version,
          timestamp: DateTime.utc_now()
        })
    end
  end

  def status_json(conn, _params) do
    json(conn, cached_status_payload())
  end

  # `/status.json` is public and hits the cluster-wide LeaderElection call,
  # so the payload is cached briefly (the page polls at most every few
  # seconds) and never includes the APRS-IS login id or server-side filter.
  defp cached_status_payload do
    case Aprsme.Cache.get(:query_cache, "status_json_payload") do
      {:ok, cached} when cached != nil ->
        cached

      _ ->
        payload = build_status_payload()
        _ = Aprsme.Cache.put(:query_cache, "status_json_payload", payload, ttl: 5_000)
        payload
    end
  end

  defp build_status_payload do
    # Get cluster-wide APRS-IS connection status
    aprs_status = LeaderElection.get_cluster_aprs_status()

    # Get application version
    version = :aprsme |> Application.spec(:vsn) |> List.to_string()

    # Calculate uptime in a human-readable format
    uptime_display = format_uptime(aprs_status.uptime_seconds)

    %{
      aprs_is: %{
        connected: aprs_status.connected,
        server: aprs_status.server,
        port: aprs_status.port,
        connected_at: aprs_status.connected_at,
        uptime_seconds: aprs_status.uptime_seconds,
        uptime_display: uptime_display
      },
      application: %{
        version: version,
        timestamp: DateTime.utc_now()
      }
    }
  end

  defp format_uptime(seconds) when seconds <= 0, do: "Not connected"

  defp format_uptime(seconds) do
    days = div(seconds, 86_400)
    hours = div(rem(seconds, 86_400), 3600)
    minutes = div(rem(seconds, 3600), 60)
    secs = rem(seconds, 60)
    format_uptime_parts(days, hours, minutes, secs)
  end

  defp format_uptime_parts(d, h, m, s) when d > 0, do: "#{d}d #{h}h #{m}m #{s}s"
  defp format_uptime_parts(_d, h, m, s) when h > 0, do: "#{h}h #{m}m #{s}s"
  defp format_uptime_parts(_d, _h, m, s) when m > 0, do: "#{m}m #{s}s"
  defp format_uptime_parts(_d, _h, _m, s), do: "#{s}s"
end
