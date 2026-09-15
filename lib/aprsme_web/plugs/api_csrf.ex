defmodule AprsmeWeb.Plugs.ApiCSRF do
  @moduledoc """
  CSRF protection for API endpoints.

  Mutating requests must present an `x-csrf-token` header that validates
  against the session's CSRF token via `Plug.CSRFProtection`. GET requests
  are non-mutating and skip the check.

  A bare `X-Requested-With: XMLHttpRequest` header used to be accepted as
  sufficient. Custom headers do block simple cross-site form posts, but the
  header carries no session binding: anything that can script the origin
  (or a future permissive CORS response) would satisfy it. Since every API
  route is currently GET-only, requiring a real token breaks no caller and
  leaves no trap armed for the first mutating endpoint.
  """

  import Phoenix.Controller
  import Plug.Conn

  def init(opts) do
    opts
  end

  def call(%{method: "GET"} = conn, _opts) do
    # GET requests are non-mutating; skip CSRF checks so GET-only API routes
    # keep working without a token.
    conn
  end

  def call(conn, _opts) do
    case get_req_header(conn, "x-csrf-token") do
      [token] when byte_size(token) > 0 ->
        validate_csrf_token(conn, token)

      _ ->
        reject_request(conn)
    end
  end

  defp validate_csrf_token(conn, token) do
    case get_session(conn, "_csrf_token") do
      nil ->
        reject_request(conn)

      session_token ->
        if Plug.CSRFProtection.valid_state_and_csrf_token?(session_token, token) do
          conn
        else
          reject_request(conn)
        end
    end
  rescue
    _ ->
      reject_request(conn)
  end

  defp reject_request(conn) do
    conn
    |> put_status(:forbidden)
    |> json(%{
      error: "CSRF protection failed",
      message: "Include a valid x-csrf-token header"
    })
    |> halt()
  end
end
