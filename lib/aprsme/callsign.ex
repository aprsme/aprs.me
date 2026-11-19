defmodule Aprsme.Callsign do
  @moduledoc """
  Validation and normalization for APRS transport-safe identifiers.

  ## Terminology

  This module validates **transport-safe APRS identifiers**, not strict amateur
  radio AX.25 callsigns. The distinction is intentional:

  - **AX.25 callsigns** are short (3-6 chars), format-restricted (e.g. `K5ABC`),
    and used on the RF side by amateur radio operators. The `User` schema uses
    this stricter format for registered user callsigns.

  - **Transport-safe identifiers** accept a broader character set
    (`[A-Z0-9]+` segments separated by hyphens, up to 20 bytes). This includes
    tactical callsigns, object names, gateway identifiers, and other
    APRS-IS originated labels that appear in the `sender`/`destination` fields
    of packets on the APRS internet stream.

  This module purposefully does **not** enforce AX.25 format constraints —
  tightening it would reject valid APRS-IS traffic. Future changes to
  validation rules should remain additive (rejecting more at the edges) rather
  than narrowing the accepted format.

  See also: `AprsmeWeb.Live.Shared.ParamUtils.valid_callsign?/1` for
  user-facing search validation, and `AprsmeWeb.Api.V1.CallsignController`
  for API endpoint validation.
  """

  @safe_identifier_regex ~r/^[A-Z0-9]+(?:-[A-Z0-9]+)*$/

  # A search prefix is a truncated identifier: the trailing segment may be
  # empty (`W5ISP-`) since the user is still typing, but it must still start
  # with an alphanumeric segment and contain no wildcard or LIKE metacharacters.
  @safe_prefix_regex ~r/^[A-Z0-9]+(?:-[A-Z0-9]*)*$/

  @spec valid?(term()) :: boolean()
  def valid?(callsign) when is_binary(callsign) do
    normalized = normalize(callsign)
    byte_size(normalized) in 1..20 and Regex.match?(@safe_identifier_regex, normalized)
  end

  def valid?(_callsign), do: false

  @doc """
  Whether `prefix` is a safe left-anchored fragment of an APRS identifier.

  Accepts an already-normalized prefix. Unlike `valid?/1` the final segment may
  be empty, so `"W5ISP-"` is accepted while `"-9"` and `"W5%"` are not. Used to
  gate prefix searches so a query can never become a LIKE wildcard.
  """
  @spec valid_prefix?(term()) :: boolean()
  def valid_prefix?(prefix) when is_binary(prefix) do
    byte_size(prefix) in 1..20 and Regex.match?(@safe_prefix_regex, prefix)
  end

  def valid_prefix?(_prefix), do: false

  @spec normalize(term()) :: String.t()
  def normalize(callsign) when is_binary(callsign), do: callsign |> String.trim() |> String.upcase()
  def normalize(_callsign), do: ""

  @spec extract_base(term()) :: String.t()
  def extract_base(callsign), do: callsign |> extract_parts() |> elem(0)

  @doc """
  Splits an identifier into its `{base, ssid}` halves.

  The SSID is the trailing numeric segment; identifiers without one report
  `"0"`. Used by `extract_base/1` and by callers that need both halves at once.
  """
  @spec extract_parts(term()) :: {String.t(), String.t()}
  def extract_parts(callsign) when is_binary(callsign) do
    normalized = normalize(callsign)

    case Regex.run(~r/^(.*)-([0-9]+)$/, normalized) do
      [_, base, ssid] -> {base, ssid}
      _ -> {normalized, "0"}
    end
  end

  def extract_parts(_callsign), do: {"", "0"}

  @doc """
  Whether a packet's callsign field matches a tracked pattern.

  Two matching rules exist in the codebase and are kept as explicit variants:

    * `:exact` — the web map's tracked-callsign display. The packet's
      `:sender` must equal the tracked callsign after normalization. An
      untracked (`""`/`nil`) pattern never matches.

    * `:base_or_prefix` — the mobile channel's live filter. A tracked
      pattern containing `*` matches any callsign starting with the literal
      prefix; otherwise the packet matches when its callsign equals the
      pattern or extends it with an SSID (`TRACKED-1` matches `TRACKED`).
      A pattern that reduces to an empty literal prefix never matches.

  Both inputs are normalized (trimmed, upcased) before comparison, so raw
  packet senders and user-typed patterns compare consistently.
  """
  @spec matches?(term(), term(), :exact | :base_or_prefix) :: boolean()
  def matches?(packet_callsign, tracked, :exact) do
    case normalize(packet_callsign) do
      "" -> false
      normalized -> normalized == normalize(tracked)
    end
  end

  def matches?(packet_callsign, tracked, :base_or_prefix) do
    packet = normalize(packet_callsign)
    pattern = normalize(tracked)

    cond do
      packet == "" or pattern == "" -> false
      String.contains?(pattern, "*") -> prefix_match?(packet, pattern)
      true -> packet == pattern or String.starts_with?(packet, pattern <> "-")
    end
  end

  defp prefix_match?(packet, pattern) do
    prefix = pattern |> String.split("*", parts: 2) |> hd()

    prefix != "" and String.starts_with?(packet, prefix)
  end

  @doc """
  Whether `callsign` is a well-formed AX.25-style identifier: 1-6
  alphanumerics, optionally followed by a `-` and a 1-2 character SSID.

  This is the stricter gate the map's track/search forms apply — narrower
  than `valid?/1`, which accepts the broader transport-safe identifier set
  (long tactical names, object names) that APRS-IS actually carries. Case is
  normalized before matching.
  """
  @spec valid_ax25?(term()) :: boolean()
  def valid_ax25?(callsign) when is_binary(callsign) do
    callsign
    |> normalize()
    |> String.match?(~r/^[A-Z0-9]{1,6}(-[A-Z0-9]{1,2})?$/)
  end

  def valid_ax25?(_callsign), do: false
end
