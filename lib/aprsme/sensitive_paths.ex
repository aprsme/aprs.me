defmodule Aprsme.SensitivePaths do
  @moduledoc """
  Redacts one-time-token path segments before a path is logged or mailed.

  The confirmation, password-reset and email-change routes carry a bearer
  token as the path segment right after the route prefix. Any log line or
  error report that quotes the raw path leaks the token while it is still
  valid, so those paths are rewritten with the segment replaced.

  Matching is done on non-empty path segments, the same way `Plug` builds
  `conn.path_info`, so doubled separators (`/users//reset_password//TOKEN`)
  that still route to the token page are redacted too.
  """

  @filtered "[FILTERED]"

  # Route prefixes (as segments) whose next segment is a one-time token. The
  # bare routes (`/users/confirm`, `/users/reset_password`) share the prefix
  # but carry no token, so only longer paths are rewritten.
  @token_path_prefixes [
    ~w(users confirm),
    ~w(users reset_password),
    ~w(users settings confirm_email)
  ]

  @doc """
  Returns `path` with the token segment replaced by `[FILTERED]` when it
  matches a known token-bearing route, unchanged otherwise.

  A redacted path is normalized (empty segments dropped) but keeps any
  deeper segments and a trailing slash so it still shows where the request
  was headed.
  """
  @spec redact(binary()) :: binary()
  def redact(path) when is_binary(path) do
    segments = path |> String.split("/") |> Enum.reject(&(&1 == ""))

    Enum.find_value(@token_path_prefixes, path, fn prefix ->
      case Enum.split(segments, length(prefix)) do
        {^prefix, [_token | rest]} -> rebuild(prefix ++ [@filtered | rest], path)
        _ -> nil
      end
    end)
  end

  defp rebuild(segments, original) do
    trailing = if String.ends_with?(original, "/"), do: "/", else: ""
    "/" <> Enum.join(segments, "/") <> trailing
  end
end
