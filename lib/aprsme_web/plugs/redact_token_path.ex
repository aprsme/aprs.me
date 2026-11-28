defmodule AprsmeWeb.Plugs.RedactTokenPath do
  @moduledoc """
  Emits the request log line for token-bearing routes with the token segment
  replaced, so the raw bearer token never reaches the logs.

  The conn itself is left alone: `Plug.Telemetry`'s request logging is skipped
  for these paths by `AprsmeWeb.Plugs.LogFilter`, and mutating
  `conn.request_path` would corrupt the LiveView mount, which re-derives path
  params from it.

  Also assigns `:suppress_analytics` so the root layout skips the third-party
  analytics script on pages reached via a bearer-token URL.
  """

  @behaviour Plug

  import Plug.Conn

  alias Aprsme.SensitivePaths

  require Logger

  @impl true
  def init(opts), do: opts

  @impl true
  def call(conn, _opts) do
    redacted = SensitivePaths.redact(conn.request_path)

    if redacted == conn.request_path do
      conn
    else
      Logger.info([conn.method, ?\s, redacted])
      assign(conn, :suppress_analytics, true)
    end
  end
end
