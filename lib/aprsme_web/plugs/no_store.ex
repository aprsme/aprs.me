defmodule AprsmeWeb.Plugs.NoStore do
  @moduledoc """
  Disables caching for authentication-sensitive responses so browsers do not
  retain them (including in the back-forward cache) on shared devices.
  """
  @behaviour Plug

  import Plug.Conn

  @impl Plug
  def init(opts), do: opts

  @impl Plug
  def call(conn, _opts) do
    conn
    |> put_resp_header("cache-control", "no-store, no-cache, must-revalidate, max-age=0")
    |> put_resp_header("pragma", "no-cache")
    |> put_resp_header("expires", "0")
  end
end
