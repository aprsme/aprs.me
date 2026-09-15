defmodule AprsmeWeb.Plugs.HealthCheck do
  @moduledoc """
  Allocation-free liveness probes served from the endpoint, ahead of the
  router.

  These must stay cheap: they run before any rate limiting, so any work they
  do is unbounded. `/live` and `/startup` only prove the application is
  answering. Anything more expensive (database readiness) lives behind the
  router at `/health` and `/health/db`, where the per-IP health limiter
  applies.
  """

  import Plug.Conn

  @probe_paths %{
    "/live" => :liveness,
    "/startup" => :liveness
  }

  def init(opts), do: opts

  def call(%{request_path: path} = conn, _opts) do
    case Map.fetch(@probe_paths, path) do
      {:ok, :liveness} ->
        respond(conn, check_liveness())

      :error ->
        conn
    end
  end

  defp respond(conn, {:ok, message}) do
    conn
    |> put_resp_content_type("text/plain")
    |> send_resp(200, message)
    |> halt()
  end

  defp respond(conn, {:error, message}) do
    conn
    |> put_resp_content_type("text/plain")
    |> send_resp(503, message)
    |> halt()
  end

  # Liveness probe - only fails if the application is truly broken.
  # Continue returning OK even during shutdown to prevent unnecessary restarts.
  defp check_liveness do
    _ = Application.get_env(:aprsme, :env)
    {:ok, "OK"}
  rescue
    _ -> {:error, "Liveness check failed: application not responding"}
  end
end
