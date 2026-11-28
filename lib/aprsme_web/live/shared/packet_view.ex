defmodule AprsmeWeb.Live.Shared.PacketView do
  @moduledoc """
  The normalized read-model of one APRS packet for frontend projections.

  The map (DataBuilder), the mobile channel, and the packets LiveViews each
  used to re-derive the same fields — display callsign, coordinates, symbol,
  timestamp, comment — through their own `get_packet_field` fallback chains.
  This module is the single projection: one `of/1` call returns every field a
  frontend needs, and each consumer renders its own shape on top.

  Field access goes through `AprsmeWeb.Live.Shared.PacketUtils.get_packet_field/3`,
  which checks the top-level atom key, the string key, and `:data_extended` —
  so struct packets, string-keyed broadcast payloads, and extended-data-only
  packets all read consistently.
  """

  alias Aprsme.EncodingUtils
  alias AprsmeWeb.Live.Shared.CoordinateUtils
  alias AprsmeWeb.Live.Shared.PacketUtils

  @type t :: %{
          packet: map(),
          id: term(),
          callsign: String.t(),
          callsign_group: String.t(),
          sender: String.t() | nil,
          original_sender: String.t() | nil,
          object_name: String.t() | nil,
          item_name: String.t() | nil,
          base_callsign: String.t(),
          ssid: String.t() | nil,
          lat: number() | nil,
          lon: number() | nil,
          symbol_table_id: String.t(),
          symbol_code: String.t(),
          comment: String.t(),
          timestamp: String.t(),
          data_extended: map(),
          weather: boolean(),
          data_type: String.t(),
          path: String.t(),
          altitude: term(),
          speed: term(),
          course: term()
        }

  @doc """
  Build the normalized view of `packet`.

  `data_extended` is passed through as a map (tuples inside are NOT
  stringified — that is a wire-format concern owned by the map's DataBuilder).
  """
  @spec of(map()) :: t()
  def of(packet) when is_map(packet) do
    {lat, lon, data_extended} = CoordinateUtils.get_coordinates(packet)

    %{
      packet: packet,
      id: field(packet, :id),
      callsign: callsign(packet),
      callsign_group: callsign_group(packet),
      sender: field(packet, :sender),
      original_sender: field(packet, :original_sender),
      object_name: field(packet, :object_name),
      item_name: field(packet, :item_name),
      base_callsign: field(packet, :base_callsign, ""),
      ssid: field(packet, :ssid),
      lat: lat,
      lon: lon,
      symbol_table_id: field(packet, :symbol_table_id, "/"),
      symbol_code: field(packet, :symbol_code, ">"),
      comment: comment(packet),
      timestamp: timestamp(packet),
      data_extended: data_extended || %{},
      weather: weather?(packet),
      data_type: to_string(field(packet, :data_type, "unknown")),
      path: field(packet, :path, ""),
      altitude: field(packet, :altitude),
      speed: field(packet, :speed),
      course: field(packet, :course)
    }
  end

  @doc """
  The display callsign: object/item name when present, else the sender —
  the same label the map shows.
  """
  @spec callsign(map()) :: String.t()
  def callsign(packet), do: PacketUtils.display_name(packet)

  @doc """
  The grouping callsign: `generate_callsign/1` (base + SSID) — used to group
  packets that belong to the same station on the map.
  """
  @spec callsign_group(map()) :: String.t()
  def callsign_group(packet), do: PacketUtils.generate_callsign(packet)

  @doc "ISO-8601 timestamp, or `\"\"` when the packet has no usable received_at."
  @spec timestamp(map()) :: String.t()
  def timestamp(packet), do: PacketUtils.get_timestamp(packet)

  @doc "Sanitized comment text (may be `\"\"`)."
  @spec comment(map()) :: String.t()
  def comment(packet) do
    packet
    |> field(:comment, "")
    |> to_string()
    |> EncodingUtils.sanitize_comment()
  end

  @doc "Whether the packet carries weather data."
  @spec weather?(map()) :: boolean()
  def weather?(packet), do: PacketUtils.has_weather_data?(packet)

  @doc """
  The mobile-channel projection: atom keys, `nil` values stripped.

  Two explicit decisions live here:

    * `callsign` is the originating station: `original_sender` on live
      frames, the row's `sender` on history. It is the mobile contract, NOT
      the map's display name. `sender` is the display label (the object/item
      name for object/item packets on live frames), and `object_name` /
      `item_name` carry the object or item name on both paths.
    * `data_extended` is included when non-empty. The old mobile payload
      dropped it silently; the map already sends it (`safe_data_extended`).
      Payload-size implication: extended maps are typically a few hundred
      bytes; raw tuples are NOT stringified here (that normalization stays in
      DataBuilder), so a consumer needing JSON-safe values must handle them.
  """
  @spec to_map(t()) :: map()
  def to_map(%{packet: packet} = view) do
    %{
      id: view.id,
      # `callsign` is the originating station on both the live and history
      # paths: live payloads carry it as :original_sender (the broadcast
      # :sender holds the object/item name), history rows as base + SSID via
      # callsign_group, which equals the row's `sender` column.
      callsign: view.original_sender || view.sender || view.callsign_group,
      sender: view.sender,
      original_sender: view.original_sender,
      object_name: view.object_name,
      item_name: view.item_name,
      base_callsign: view.base_callsign,
      ssid: view.ssid,
      lat: to_float(view.lat),
      lng: to_float(view.lon),
      timestamp: nil_if_empty(view.timestamp),
      symbol_table_id: view.symbol_table_id,
      symbol_code: view.symbol_code,
      comment: nil_if_empty(raw_comment(packet)),
      altitude: view.altitude,
      speed: view.speed,
      course: view.course,
      path: nil_if_empty(view.path),
      data_type: nil_if_unknown(view.data_type),
      data_extended: nil_if_empty_map(view.data_extended)
    }
    |> Enum.reject(fn {_k, v} -> is_nil(v) end)
    |> Map.new()
  end

  # --- Private ----------------------------------------------------------------

  defp field(packet, key, default \\ nil), do: PacketUtils.get_packet_field(packet, key, default)

  # The mobile payload historically sent the comment unsanitized; keep that
  # contract here (map-side rendering sanitizes via PacketView.comment/1).
  defp raw_comment(packet), do: field(packet, :comment)

  defp to_float(nil), do: nil
  defp to_float(value) when is_float(value), do: value
  defp to_float(value) when is_integer(value), do: value * 1.0

  defp to_float(value) when is_binary(value) do
    case Float.parse(value) do
      {float, _} -> float
      :error -> nil
    end
  end

  defp to_float(%Decimal{} = value), do: Decimal.to_float(value)
  defp to_float(_), do: nil

  defp nil_if_empty(""), do: nil
  defp nil_if_empty(value), do: value

  defp nil_if_empty_map(map) when map == %{}, do: nil
  defp nil_if_empty_map(map), do: map

  # The old mobile packet never sent data_type; keep it out unless present.
  defp nil_if_unknown("unknown"), do: nil
  defp nil_if_unknown(value), do: value
end
