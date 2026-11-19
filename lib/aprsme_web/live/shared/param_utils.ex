defmodule AprsmeWeb.Live.Shared.ParamUtils do
  @moduledoc """
  Shared parameter parsing, validation, and sanitization utilities.
  Used across multiple LiveView modules for consistent parameter handling.
  """

  @doc """
  Parse float value within specified range with sanitization.
  """
  @spec parse_float_in_range(binary() | any(), float(), float(), float()) :: float()
  def parse_float_in_range(str, default, min, max) when is_binary(str) do
    parse_in_range(str, default, min, max, &Float.parse/1, fn v -> finite?(v) && v end)
  end

  def parse_float_in_range(_, default, _, _), do: default

  @doc """
  Parse integer value within specified range with sanitization.
  """
  @spec parse_int_in_range(binary() | any(), integer(), integer(), integer()) :: integer()
  def parse_int_in_range(str, default, min, max) when is_binary(str) do
    parse_in_range(str, default, min, max, &Integer.parse/1)
  end

  def parse_int_in_range(_, default, _, _), do: default

  defp parse_in_range(str, default, min, max, parser, validator \\ fn v -> v end) do
    sanitized = sanitize_numeric_string(str)

    case parser.(sanitized) do
      {val, _} when val >= min and val <= max ->
        validator.(val) || default

      _ ->
        default
    end
  end

  # Sanitize numeric strings to prevent injection attacks.
  @spec sanitize_numeric_string(binary()) :: binary()
  defp sanitize_numeric_string(str) when is_binary(str) do
    # Remove any potentially dangerous characters, keeping only numbers, dots, minus, and e/E for scientific notation
    str
    |> String.trim()
    |> String.replace(~r/[^\d\.\-eE]/, "")
    # Prevent extremely long inputs
    |> limit_string_length(20)
  end

  # Limit string length to prevent DoS attacks.
  defp limit_string_length(str, max_length) when byte_size(str) > max_length do
    :binary.part(str, 0, max_length)
  end

  defp limit_string_length(str, _), do: str

  # Check if a float is finite (not infinity or NaN).
  @spec finite?(float() | any()) :: boolean()
  defp finite?(float) when is_float(float) do
    # Elixir floats can never be infinity or NaN, so a parsed float is always finite.
    true
  end

  defp finite?(_), do: false

  @doc """
  Safely parse and clamp coordinate values.
  """
  @spec safe_parse_coordinate(binary() | number() | any(), float(), float(), float()) :: float()
  def safe_parse_coordinate(value, default, min, max) when is_binary(value) do
    case parse_float_in_range(value, default, min, max) do
      ^default -> default
      parsed -> clamp_coordinate(parsed, min, max)
    end
  end

  def safe_parse_coordinate(value, _default, min, max) when is_number(value) do
    clamp_coordinate(value, min, max)
  end

  def safe_parse_coordinate(_, default, _, _), do: default

  # Clamp coordinate value within bounds.
  @spec clamp_coordinate(number(), number(), number()) :: float()
  defp clamp_coordinate(value, min, max) when is_number(value) do
    value |> max(min) |> min(max)
  end

  @doc """
  Clamp zoom level within valid range.
  """
  @spec clamp_zoom(binary() | integer() | float() | any()) :: integer()
  def clamp_zoom(zoom) when is_binary(zoom) do
    parse_int_in_range(zoom, 5, 1, 20)
  end

  def clamp_zoom(zoom) when is_integer(zoom) do
    max(1, min(20, zoom))
  end

  def clamp_zoom(zoom) when is_float(zoom) do
    max(1, min(20, trunc(zoom)))
  end

  def clamp_zoom(_), do: 5

  @doc """
  Validate callsign format.
  """
  @spec valid_callsign?(binary()) :: boolean()
  def valid_callsign?(callsign) when is_binary(callsign) do
    # The strict AX.25 gate lives in Aprsme.Callsign; `routable_callsign?/1`
    # below stays the separate URL-safety check.
    Aprsme.Callsign.valid_ax25?(callsign)
  end

  def valid_callsign?(_), do: false

  @doc """
  Check whether a callsign can be embedded as a single path segment.

  A tracked callsign is rebuilt into a URL path by `push_patch`, and the
  router cannot match a segment containing `/`, `?`, `#` or `%` (Plug
  decodes `%2F` etc. before the LiveView sees them), so assigning such a
  callsign crashes `live_link_info!/3` on the next URL update. Unlike
  `valid_callsign?/1` this checks routability, not callsign format.
  """
  @spec routable_callsign?(binary()) :: boolean()
  def routable_callsign?(callsign) when is_binary(callsign) do
    callsign != "" and not String.contains?(callsign, ["/", "?", "#", "%"]) and
      not String.match?(callsign, ~r/[\x00-\x1f]/)
  end

  def routable_callsign?(_), do: false

  @doc """
  Sanitize path string for RF path visualization.
  """
  @spec sanitize_path_string(binary() | any()) :: binary()
  def sanitize_path_string(path) when is_binary(path) do
    # Remove potentially dangerous characters, keep only alphanumeric, dash, comma, space, asterisk
    path
    |> String.trim()
    |> String.replace(~r/[^A-Za-z0-9\-,\s\*]/, "")
    |> limit_string_length(200)
  end

  def sanitize_path_string(_), do: ""

  @doc """
  Converts various numeric types to float for consistent display.
  """
  @spec to_float(any()) :: float()
  def to_float(value) do
    Aprsme.EncodingUtils.to_float(value) || 0.0
  end
end
