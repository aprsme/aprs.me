defmodule AprsmeWeb.ErrorTrackerFilter do
  @moduledoc """
  Sanitizes ErrorTracker occurrence context before it is stored.

  The login controller and the registration, settings and reset-password
  LiveViews receive the typed password (and reset tokens) inside
  `request.params` and `live_view.event_params`. An exception in those
  handlers would otherwise persist the raw values to the error_tracker
  tables, where `/errors` displays them.
  """

  @behaviour ErrorTracker.Filter

  @filtered "[FILTERED]"
  @sensitive_keys Enum.map(Aprsme.LogSanitizer.sensitive_fields(), &Atom.to_string/1)
  @path_keys ~w(request.path live_view.uri)
  @token_path_patterns [
    {~r{/users/reset_password/[^/?#]+}, "/users/reset_password/[FILTERED]"},
    {~r{/users/confirm/[^/?#]+}, "/users/confirm/[FILTERED]"},
    {~r{/users/settings/confirm_email/[^/?#]+}, "/users/settings/confirm_email/[FILTERED]"}
  ]

  @impl true
  def sanitize(context) when is_map(context), do: filter_value(context)
  def sanitize(other), do: other

  defp filter_value(%{__struct__: _} = struct), do: struct

  defp filter_value(map) when is_map(map) do
    Map.new(map, fn {key, value} ->
      cond do
        sensitive_key?(key) -> {key, @filtered}
        path_key?(key) and is_binary(value) -> {key, scrub_token_paths(value)}
        true -> {key, filter_value(value)}
      end
    end)
  end

  defp filter_value(list) when is_list(list), do: Enum.map(list, &filter_value/1)
  defp filter_value(other), do: other

  defp sensitive_key?(key) when is_binary(key), do: key in @sensitive_keys
  defp sensitive_key?(key) when is_atom(key), do: Atom.to_string(key) in @sensitive_keys
  defp sensitive_key?(_key), do: false

  defp path_key?(key) when is_binary(key), do: key in @path_keys
  defp path_key?(key) when is_atom(key), do: Atom.to_string(key) in @path_keys
  defp path_key?(_key), do: false

  defp scrub_token_paths(value) do
    Enum.reduce(@token_path_patterns, value, fn {pattern, replacement}, acc ->
      Regex.replace(pattern, acc, replacement)
    end)
  end
end
