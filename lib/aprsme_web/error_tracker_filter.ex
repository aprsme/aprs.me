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

  # `request.path` is a bare path and `live_view.uri` a full URL, so the path
  # component is pulled out and run through the shared token redaction,
  # which also catches doubled separators that still route to the token page.
  defp scrub_token_paths(value) do
    case URI.parse(value) do
      %URI{path: path} = uri when is_binary(path) ->
        redacted = Aprsme.SensitivePaths.redact(path)
        if redacted == path, do: value, else: URI.to_string(%{uri | path: redacted})

      _ ->
        value
    end
  end
end
