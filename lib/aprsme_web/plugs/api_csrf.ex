defmodule AprsmeWeb.Plugs.ApiCSRF do
  @moduledoc """
  CSRF protection for API endpoints using `X-Requested-With` or a valid CSRF token.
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
    check_csrf_protection(conn)
  end

  defp check_csrf_protection(conn) do
    case get_req_header(conn, "x-requested-with") do
      ["XMLHttpRequest"] ->
        # Valid AJAX request
        conn

      _ ->
        # Check for CSRF token in header
        case get_req_header(conn, "x-csrf-token") do
          [token] when byte_size(token) > 0 ->
            # Validate CSRF token
            validate_csrf_token(conn, token)

          _ ->
            reject_request(conn)
        end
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
      message: "Include X-Requested-With: XMLHttpRequest header or valid CSRF token"
    })
    |> halt()
  end
end
