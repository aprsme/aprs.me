defmodule AprsmeWeb.Live.Shared.PacketUtils do
  @moduledoc """
  Shared packet processing and memory management utilities.
  Used across multiple LiveView modules for consistent packet handling.
  """

  @doc """
  Get unique callsign key from packet.
  Returns the display name, or "__unknown__" if none is available.
  """
  @spec get_callsign_key(map()) :: binary()
  def get_callsign_key(packet) when is_map(packet) do
    case display_name(packet) do
      "" -> "__unknown__"
      callsign -> callsign
    end
  end

  def get_callsign_key(_packet), do: "__unknown__"

  @doc """
  Prune oldest packets from a map to enforce memory limits.
  """
  @spec prune_oldest_packets(map(), integer()) :: map()
  def prune_oldest_packets(packets_map, max_count) when map_size(packets_map) <= max_count do
    packets_map
  end

  def prune_oldest_packets(packets_map, max_count) do
    # Convert to list, sort by timestamp, take newest max_count packets
    packets_map
    |> Enum.to_list()
    |> Enum.sort_by(
      fn {_key, packet} ->
        case packet do
          %{received_at: %DateTime{} = dt} -> DateTime.to_unix(dt)
          %{"received_at" => timestamp} when is_integer(timestamp) -> timestamp
          _ -> 0
        end
      end,
      :desc
    )
    |> Enum.take(max_count)
    |> Map.new()
  end

  @trail_duration_options [1, 6, 12, 24, 48, 168]

  @doc """
  Configured packet retention in days. Windows the UI offers beyond this
  cannot be answered by the partitioned packets table.
  """
  @spec packet_retention_days() :: integer()
  def packet_retention_days do
    Application.get_env(:aprsme, :packet_retention_days, 7)
  end

  @doc """
  Trail durations the map may offer: the option set clipped to what the
  configured retention can actually answer. Always contains at least 1.
  """
  @spec trail_duration_options() :: [pos_integer()]
  def trail_duration_options do
    retention_hours = packet_retention_days() * 24
    options = Enum.filter(@trail_duration_options, &(&1 <= retention_hours))
    if options == [], do: [1], else: options
  end

  @doc """
  Parse trail duration with validation and bounds checking.
  """
  @spec parse_trail_duration(any()) :: 1 | 6 | 12 | 24 | 48 | 168
  def parse_trail_duration(duration) when is_binary(duration) do
    case Integer.parse(duration) do
      {hours, ""} when hours in @trail_duration_options ->
        # A request for a window retention cannot answer settles on the
        # longest option that still fits.
        min(hours, Enum.max(trail_duration_options()))

      _ ->
        # Default to 1 hour if invalid
        1
    end
  end

  def parse_trail_duration(_), do: 1

  @doc """
  Parse historical hours with validation.
  """
  @spec parse_historical_hours(any()) :: 1 | 3 | 6 | 12 | 24
  def parse_historical_hours(hours) when is_binary(hours) do
    case Integer.parse(hours) do
      {h, ""} when h in [1, 3, 6, 12, 24] ->
        h

      _ ->
        # Default to 1 hour if invalid
        1
    end
  end

  def parse_historical_hours(_), do: 1

  @doc """
  Check if packet contains weather data.
  Uses the pre-computed has_weather boolean when available (DB structs),
  falls back to field-by-field scan for live PubSub payloads.
  """
  @spec has_weather_data?(map()) :: boolean()
  def has_weather_data?(packet) do
    case Map.get(packet, :has_weather) do
      nil ->
        Enum.any?(Aprsme.EncodingUtils.weather_fields(), fn field ->
          value = get_packet_field(packet, field, nil)
          not is_nil(value)
        end)

      bool when is_boolean(bool) ->
        bool
    end
  end

  @doc """
  Get weather field value from packet with fallback.
  """
  @spec get_weather_field(map(), atom()) :: any()
  def get_weather_field(packet, field) do
    data_extended = Map.get(packet, :data_extended, Map.get(packet, "data_extended", %{})) || %{}

    Map.get(packet, field) ||
      Map.get(packet, to_string(field)) ||
      Map.get(data_extended, field) ||
      Map.get(data_extended, to_string(field))
  end

  @doc """
  Get received_at from packet (handles both atom-keyed and string-keyed maps).
  """
  @spec get_received_at(map()) :: DateTime.t() | NaiveDateTime.t() | String.t() | integer() | nil
  def get_received_at(%{received_at: value}), do: value
  def get_received_at(%{"received_at" => value}), do: value
  def get_received_at(_packet), do: nil

  @doc """
  Get packet field value with fallback and default.
  """
  @spec get_packet_field(map(), atom() | String.t(), any()) :: any()
  def get_packet_field(packet, field, default \\ nil) do
    case Map.get(packet, field) do
      nil ->
        case Map.get(packet, to_string(field)) do
          nil ->
            de =
              Map.get(packet, :data_extended, Map.get(packet, "data_extended")) || %{}

            Map.get(de, field) || Map.get(de, to_string(field)) || default

          val ->
            val
        end

      val ->
        val
    end
  end

  # Private helper functions

  @doc """
  Check if a packet is within the time threshold (not too old).
  """
  @spec packet_within_time_threshold?(struct(), any()) :: boolean()
  def packet_within_time_threshold?(%{received_at: received_at}, threshold) when not is_nil(received_at) do
    threshold_dt = convert_threshold_to_datetime(threshold)
    DateTime.compare(received_at, threshold_dt) in [:gt, :eq]
  end

  def packet_within_time_threshold?(_packet, _threshold), do: true

  defp convert_threshold_to_datetime(threshold) when is_integer(threshold) do
    # Assume seconds since epoch
    DateTime.from_unix!(threshold)
  end

  defp convert_threshold_to_datetime(threshold) when is_binary(threshold) do
    case DateTime.from_iso8601(threshold) do
      {:ok, dt, _} -> dt
      _ -> DateTime.utc_now()
    end
  end

  defp convert_threshold_to_datetime(%DateTime{} = threshold), do: threshold
  defp convert_threshold_to_datetime(_), do: DateTime.utc_now()

  @doc """
  Extracts symbol information from a packet with fallbacks.
  """
  @spec get_symbol_info(map()) :: {String.t(), String.t()}
  def get_symbol_info(packet) do
    AprsmeWeb.AprsSymbol.extract_from_packet(packet)
  end

  @doc """
  Extracts timestamp from a packet in ISO8601 format.
  """
  @spec get_timestamp(map()) :: String.t()
  def get_timestamp(packet) do
    received_at = Map.get(packet, :received_at)

    case received_at do
      nil ->
        ""

      %DateTime{} = dt ->
        DateTime.to_iso8601(dt)

      %NaiveDateTime{} = ndt ->
        ndt
        |> DateTime.from_naive!("Etc/UTC")
        |> DateTime.to_iso8601()

      timestamp when is_binary(timestamp) ->
        # If it's already a string, try to parse and reformat it
        case DateTime.from_iso8601(timestamp) do
          {:ok, dt, _} -> DateTime.to_iso8601(dt)
          _ -> timestamp
        end

      _ ->
        ""
    end
  end

  @doc """
  Generates a callsign string with SSID if present.
  """
  @spec generate_callsign(map()) :: String.t()
  def generate_callsign(packet) do
    base_callsign = get_packet_field(packet, :base_callsign, "")
    ssid = get_packet_field(packet, :ssid, nil)
    format_callsign_with_ssid(base_callsign, ssid)
  end

  @doc """
  Get the display name for a packet.

  For APRS objects, returns the object_name. For APRS items, returns the
  item_name. Otherwise, falls back to the sender callsign.

  For objects and items, show the object/item name to distinguish them from
  the station that created them. For example, a repeater object should show
  the repeater name, not the station that's reporting it.

  Keyed off the name fields rather than `data_type`: the map query selects
  `object_name`/`item_name` but not `data_type`, and falling back to the
  sender there would label every object a gateway beacons with the gateway's
  own callsign, stacking them all on one label.
  """
  @spec display_name(map()) :: String.t()
  def display_name(packet) do
    object_name = get_packet_field(packet, :object_name, nil)
    item_name = get_packet_field(packet, :item_name, nil)

    cond do
      non_empty_string?(object_name) -> String.trim(object_name)
      non_empty_string?(item_name) -> String.trim(item_name)
      true -> get_packet_field(packet, :sender, "")
    end
  end

  @doc """
  The originating station callsign for rendering in sender/link contexts.

  Live broadcast payloads put the object or item name in `:sender` and keep
  the station in `:original_sender`; stored packets carry the real sender
  already. `original_sender` wins so live and reloaded rows agree, and so an
  object name like `146.94-TX` never lands in a callsign link.
  """
  @spec display_sender(map()) :: String.t()
  def display_sender(packet) when is_map(packet) do
    get_packet_field(packet, :original_sender) ||
      get_packet_field(packet, :sender) ||
      ""
  end

  @doc """
  The object or item name carried by a packet, or nil for ordinary packets.
  """
  @spec object_or_item_name(map()) :: String.t() | nil
  def object_or_item_name(packet) when is_map(packet) do
    get_packet_field(packet, :object_name) || get_packet_field(packet, :item_name)
  end

  defp non_empty_string?(value) when is_binary(value), do: String.trim(value) != ""
  defp non_empty_string?(_), do: false

  defp format_callsign_with_ssid(base_callsign, nil), do: base_callsign
  defp format_callsign_with_ssid(base_callsign, ""), do: base_callsign
  defp format_callsign_with_ssid(base_callsign, ssid), do: "#{base_callsign}-#{ssid}"
end
