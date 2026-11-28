defmodule Aprsme.PacketIngest do
  @moduledoc """
  Turns a parser-produced packet map into the storage row and broadcast payload
  the packet pipeline persists and publishes.

  `prepare/1` is the single transform from the GenStage event shape (whatever
  the APRS parser emitted) to `{insert_attrs, broadcast_info} | nil`. Everything
  the row needs — field renames, coordinate normalization, item/object
  detection, sanitization, the deterministic primary key — lives here so the
  consumer only orchestrates batching and the writer only persists.

  `classify/1` runs `prepare/1` over a batch, drops unparseable packets,
  validates callersigns and deduplicates on the composite primary key.
  """

  alias Aprsme.EncodingUtils
  alias Aprsme.PacketFieldWhitelist

  require Logger

  @type prepared :: {insert_attrs :: map(), broadcast_info :: map()}
  @type row :: {key :: {binary() | nil, integer() | nil}, insert_attrs :: map(), broadcast_info :: map()}

  @doc """
  Prepares one parser packet map for insertion.

  Returns `{insert_attrs, broadcast_info}` or `nil` when preparation fails —
  the packet is counted as invalid rather than crashing the batch.
  """
  @spec prepare(map()) :: prepared() | nil
  def prepare(packet_data) do
    # received_at is stamped at second precision in Is.dispatch.
    current_time = Map.get(packet_data, :received_at) || DateTime.truncate(DateTime.utc_now(), :second)
    raw_packet = packet_data[:raw_packet] || ""

    # Extract additional data from the parsed packet including raw packet
    attrs = Aprsme.Packet.extract_additional_data(packet_data, raw_packet)
    attrs = Map.put_new(attrs, :received_at, current_time)

    # Detect and set item/object fields
    attrs = detect_item_or_object(attrs)

    # Object/item detection is the last reader of `information_field`, `alive`,
    # and `live_killed`. Drop them here rather than in the insert whitelist:
    # `base_attrs` below feeds both the insert row and the broadcast payload,
    # and that payload is copied once per BEAM `send` on the way to every
    # connected client. `information_field` is derived from `raw_packet` on read
    # via `Aprsme.Packet.information_field/1`.
    attrs = Map.drop(attrs, [:information_field, "information_field", :alive, "alive", :live_killed, "live_killed"])

    # Sanitize packet data (truncate + encoding) in one pass
    attrs = Aprsme.PacketSanitizer.sanitize_packet_with_encoding(attrs)

    # Normalize data_type to string if it's an atom
    attrs = normalize_data_type(attrs)

    # `base_attrs` holds the fields shared by insert and broadcast payloads.
    # Insert-only fields are added after building the broadcast payload to avoid
    # Map.drop/put churn on every packet.
    base_attrs =
      attrs
      |> convert_coordinate_field_names()
      |> convert_field_names()
      |> normalize_packet_attrs()
      |> patch_lat_lon_from_data_extended()
      |> then(fn attrs ->
        {lat, lon} = extract_position(attrs)
        set_lat_lon(attrs, lat, lon)
      end)
      |> normalize_ssid()
      |> then(fn attrs ->
        Map.put(attrs, :device_identifier, Aprsme.DeviceParser.extract_device_identifier(attrs))
      end)
      |> Map.drop([:data_extended, "id"])
      |> normalize_numeric_types()

    packet_id = derive_packet_id(raw_packet)

    insert_attrs =
      base_attrs
      |> create_location_geometry()
      |> Map.put(:id, packet_id)
      |> remove_non_schema_fields()

    bcast_info = build_broadcast_info(base_attrs, packet_id)

    {insert_attrs, bcast_info}
  rescue
    error ->
      Logger.error("Failed to prepare packet for batch insert: #{inspect(error)}")
      nil
  end

  @doc """
  Prepares and classifies a batch of parser packets.

  Returns `{rows, invalid_count}` where each row is
  `{pk_key, insert_attrs, broadcast_info}` and `pk_key` is the composite
  primary key `{id, received_at_unix_second}`. Rows are deduplicated on that
  key: the first occurrence wins and later duplicates are dropped so one key
  never reaches `Repo.insert_all` twice in the same statement.
  """
  @spec classify(list(map())) :: {list(row()), non_neg_integer()}
  def classify(packets) do
    # Use Stream for memory-efficient packet preparation.
    # prepare/1 returns {insert_attrs, broadcast_info} or nil; nil flows into
    # classify_packet so prepare failures are counted, not silently dropped.
    packet_stream = Stream.map(packets, &prepare/1)

    {rows_rev, invalid_count, _seen} = Enum.reduce(packet_stream, {[], 0, MapSet.new()}, &classify_packet/2)

    {Enum.reverse(rows_rev), invalid_count}
  end

  @doc """
  True when `attrs` carries a callersign the pipeline is willing to store.
  """
  @spec valid_packet?(map() | nil) :: boolean()
  def valid_packet?(nil), do: false
  def valid_packet?(%{sender: sender}), do: Aprsme.Callsign.valid?(sender)
  def valid_packet?(_), do: false

  @doc """
  Composite primary key of a packet row, normalized so a value about to be
  inserted and the value PostgreSQL returns compare equal: `received_at` is a
  `:utc_datetime` column, so sub-second precision is dropped on the way in.
  """
  @spec packet_key(map()) :: {binary() | nil, integer() | nil}
  def packet_key(%{id: id, received_at: received_at}), do: {id, to_unix_second(received_at)}
  def packet_key(attrs), do: {Map.get(attrs, :id), to_unix_second(Map.get(attrs, :received_at))}

  @doc """
  True when any weather field carries a value — the same derivation
  `Aprsme.Packet.put_has_weather/1` applies to stored rows.
  """
  @spec has_weather?(map()) :: boolean()
  def has_weather?(attrs) do
    Enum.any?(EncodingUtils.weather_fields(), &weather_value?(attrs, &1))
  end

  @doc """
  Coerces parser numeric shapes into what the schema columns accept:
  integer weather values become floats, float values in integer columns
  (`wind_direction`, `course`) are rounded.
  """
  @spec normalize_numeric_types(map()) :: map()
  def normalize_numeric_types(attrs) do
    # Convert integer values to floats for float fields
    float_fields = [
      :temperature,
      :humidity,
      :wind_speed,
      :wind_gust,
      :pressure,
      :rain_1h,
      :rain_24h,
      :rain_since_midnight,
      :snow,
      :speed,
      :altitude
    ]

    attrs =
      Enum.reduce(float_fields, attrs, fn field, acc ->
        case Map.get(acc, field) do
          value when is_integer(value) -> Map.put(acc, field, value * 1.0)
          _ -> acc
        end
      end)

    # Integer columns reject floats outright (Ecto.ChangeError in insert_all).
    # Parsers derive these from scaled values — an Ultimeter wind direction is
    # `counts * 360 / 256`, a Mic-E course is arithmetic — so round them here.
    Enum.reduce([:wind_direction, :course], attrs, fn field, acc ->
      case Map.get(acc, field) do
        value when is_float(value) -> Map.put(acc, field, round(value))
        _ -> acc
      end
    end)
  end

  @doc """
  Derives `lat`/`lon`/`has_position`/`location` from a map carrying coordinate
  fields. Used by `prepare/1` (via `set_lat_lon/3` + `create_location_geometry/1`)
  and by test fixtures that bypass the parser path.
  """
  @spec put_location(map()) :: map()
  def put_location(%{lat: lat, lon: lon} = attrs) do
    case {EncodingUtils.to_float(lat), EncodingUtils.to_float(lon)} do
      {lat_f, lon_f} when is_float(lat_f) and is_float(lon_f) ->
        attrs
        |> set_lat_lon(lat_f, lon_f)
        |> create_location_geometry()

      _ ->
        attrs
    end
  end

  def put_location(attrs), do: attrs

  # Deterministic UUID derived from raw packet content. The packets table has a
  # composite primary key (id, received_at); a stable id means a packet
  # re-received in the same second collides on that key and is skipped by
  # on_conflict: :nothing rather than inserted twice.
  @spec derive_packet_id(binary()) :: <<_::288>>
  defp derive_packet_id(raw_packet) when is_binary(raw_packet) do
    :sha256
    |> :crypto.hash(raw_packet)
    |> binary_part(0, 16)
    |> Ecto.UUID.load!()
  end

  # Pre-build the broadcast payload and routing info once per packet.
  # `:sender` is replaced with the display identifier (object/item name)
  # while `:original_sender` keeps the station callsign exactly as the
  # history row stores it in `sender`, so live consumers can render or route
  # on the originating station and reconcile the frame with history rows.
  # `routing_callsign` is the trimmed, upcased form used only for topic routing.
  defp build_broadcast_info(attrs, packet_id) do
    identifier =
      attrs[:object_name] || attrs[:item_name] || attrs[:sender]

    original_sender = attrs[:sender] || attrs[:base_callsign]

    routing_callsign =
      if is_binary(original_sender) and original_sender != "" do
        original_sender |> String.trim() |> String.upcase()
      end

    payload =
      attrs
      |> Map.put(:id, packet_id)
      |> Map.put(:sender, identifier)
      |> Map.put(:original_sender, original_sender)
      |> Map.put(:latitude, attrs[:lat])
      |> Map.put(:longitude, attrs[:lon])

    %{
      payload: payload,
      routing_callsign: routing_callsign,
      has_weather: attrs[:has_weather] == true
    }
  end

  # Helper function to remove fields that exist in parser output but not in database schema
  defp remove_non_schema_fields(attrs) do
    # Use whitelist approach - only keep fields that are in our schema
    PacketFieldWhitelist.filter_fields(attrs)
  end

  # Detect if packet is an item or object and set appropriate fields
  defp detect_item_or_object(attrs) do
    cond do
      object_packet?(attrs) -> attrs |> apply_object_fields() |> mark_killed()
      item_packet?(attrs) -> attrs |> apply_item_fields() |> mark_killed()
      true -> attrs
    end
  end

  # An owner kills an object/item by replacing the `*` after its name with
  # `_`. The parser reports that as live_killed: "_" / alive: 0; fall back to
  # the raw information_field marker whenever live_killed is absent, since a
  # malformed kill can still carry the parser's default alive: 1.
  defp mark_killed(attrs) do
    killed? =
      cond do
        attrs[:live_killed] == "_" -> true
        attrs[:alive] in [0, "0", false] -> true
        is_nil(attrs[:live_killed]) -> killed_marker?(attrs[:information_field])
        true -> false
      end

    if killed?, do: Map.put(attrs, :is_killed, true), else: attrs
  end

  defp killed_marker?(info) when is_binary(info) do
    String.match?(info, ~r/^;.{9}_/) or String.match?(info, ~r/^\).{1,9}_/)
  end

  defp killed_marker?(_info), do: false

  # The parser hands us `information_field` at the top level; the field
  # whitelist strips it before insert because it is derived from `raw_packet`
  # on read (`Aprsme.Packet.information_field/1`). Object and item detection
  # runs before the whitelist, so it reads the attr directly.
  defp object_packet?(attrs) do
    info_field = attrs[:information_field]

    attrs[:data_type] == "object" or attrs["data_type"] == "object" or
      (is_binary(info_field) and String.starts_with?(info_field, ";"))
  end

  # The parser emits `itemname: nil` for non-item packets, so presence of the
  # key proves nothing — only a real name does. Checking Map.has_key? marked
  # every non-object packet is_item.
  defp item_packet?(attrs) do
    match?(%{itemname: name} when is_binary(name), attrs) or
      match?(%{"itemname" => name} when is_binary(name), attrs)
  end

  defp apply_object_fields(attrs) do
    info_field = attrs[:information_field]

    object_name =
      extract_object_name(attrs) ||
        extract_object_name_from_info_field(info_field)

    attrs
    |> Map.put(:object_name, object_name)
    |> Map.put(:is_object, true)
    |> Map.delete(:itemname)
    |> Map.delete("itemname")
  end

  defp apply_item_fields(attrs) do
    attrs
    |> Map.put(:item_name, extract_item_name(attrs))
    |> Map.put(:is_item, true)
    |> Map.delete(:itemname)
    |> Map.delete("itemname")
  end

  defp extract_item_name(attrs) do
    case attrs do
      %{itemname: name} when is_binary(name) -> name
      %{"itemname" => name} when is_binary(name) -> name
      _ -> nil
    end
  end

  defp extract_object_name(attrs) do
    case attrs[:data_extended] do
      %{name: name} when is_binary(name) -> name
      %{"name" => name} when is_binary(name) -> name
      _ -> nil
    end
  end

  defp extract_object_name_from_info_field(nil), do: nil

  defp extract_object_name_from_info_field(info_field) do
    # Object format: ;OBJECTNAM*DDHHMMz... or ;OBJECTNAM_DDHHMMz... (killed)
    # Object names are 9 printable ASCII characters followed by * (alive) or _ (killed)
    case Regex.run(~r/^;(.{9})[*_]/, info_field) do
      [_, name] -> String.trim(name)
      _ -> nil
    end
  end

  # Convert field names that don't match our schema
  defp convert_field_names(attrs) do
    attrs
    |> then(fn a ->
      # Convert aprs_messaging? to aprs_messaging
      case Map.get(a, :aprs_messaging?) do
        nil ->
          a

        value ->
          a
          |> Map.put(:aprs_messaging, value)
          |> Map.delete(:aprs_messaging?)
          |> Map.delete("aprs_messaging?")
      end
    end)
    |> then(fn a ->
      # Convert timestamp from integer to string if needed
      case Map.get(a, :timestamp) do
        timestamp when is_integer(timestamp) ->
          Map.put(a, :timestamp, Integer.to_string(timestamp))

        _ ->
          a
      end
    end)
  end

  # Convert latitude/longitude to lat/lon if present at top level
  defp convert_coordinate_field_names(attrs) do
    attrs
    |> then(fn a ->
      case Map.get(a, :latitude) do
        nil -> a
        lat -> a |> Map.put(:lat, lat) |> Map.delete(:latitude)
      end
    end)
    |> then(fn a ->
      case Map.get(a, :longitude) do
        nil -> a
        lon -> a |> Map.put(:lon, lon) |> Map.delete(:longitude)
      end
    end)
  end

  # Helper functions copied from Packets module for consistency
  defp normalize_packet_attrs(attrs) do
    attrs
    |> Map.put_new(:base_callsign, attrs[:sender])
    |> Map.put_new(:data_type, "unknown")
    |> Map.put_new(:destination, "")
    |> Map.put_new(:path, "")
    |> Map.put_new(:ssid, "")
    |> Map.put_new(:data_extended, %{})
  end

  defp patch_lat_lon_from_data_extended(attrs) do
    case attrs[:data_extended] do
      %{latitude: lat, longitude: lon} when not is_nil(lat) and not is_nil(lon) ->
        attrs
        |> Map.put(:lat, lat)
        |> Map.put(:lon, lon)
        |> Map.put(:has_position, true)

      _ ->
        attrs
    end
  end

  defp extract_position(packet_data) do
    if not is_nil(packet_data[:lat]) and not is_nil(packet_data[:lon]) do
      {EncodingUtils.to_float(packet_data.lat), EncodingUtils.to_float(packet_data.lon)}
    else
      extract_position_from_data_extended(packet_data[:data_extended])
    end
  end

  defp extract_position_from_data_extended(nil), do: {nil, nil}

  defp extract_position_from_data_extended(data_extended) when is_map(data_extended) do
    if has_standard_position?(data_extended) do
      extract_standard_position(data_extended)
    else
      extract_position_from_data_extended_case(data_extended)
    end
  end

  defp extract_position_from_data_extended(_), do: {nil, nil}

  defp has_standard_position?(data_extended) when is_map(data_extended) and not is_struct(data_extended) do
    not is_nil(data_extended[:latitude]) and not is_nil(data_extended[:longitude])
  end

  defp has_standard_position?(_), do: false

  defp extract_standard_position(data_extended) when is_map(data_extended) and not is_struct(data_extended) do
    {EncodingUtils.to_float(data_extended[:latitude]), EncodingUtils.to_float(data_extended[:longitude])}
  end

  defp extract_standard_position(_), do: {nil, nil}

  defp extract_position_from_data_extended_case(%{__struct__: module} = data_extended) do
    if function_exported?(module, :fetch, 2) do
      extract_position_from_access(data_extended)
    else
      {nil, nil}
    end
  end

  defp extract_position_from_data_extended_case(data_extended) do
    extract_position_from_access(data_extended)
  end

  defp extract_position_from_access(data_extended) do
    lat = extract_lat_from_ext_map(data_extended)
    lon = extract_lon_from_ext_map(data_extended)
    {EncodingUtils.to_float(lat), EncodingUtils.to_float(lon)}
  end

  defp extract_lat_from_ext_map(ext_map) do
    ext_map[:latitude] ||
      (Map.has_key?(ext_map, :position) && ext_map[:position][:latitude])
  end

  defp extract_lon_from_ext_map(ext_map) do
    ext_map[:longitude] ||
      (Map.has_key?(ext_map, :position) && ext_map[:position][:longitude])
  end

  # A tracker without a GPS fix beacons 0000.00N/00000.00W; treat that exact
  # pair as "no position" rather than a real point in the Gulf of Guinea. A
  # single zero coordinate (equator or prime meridian) is still a real place.
  defguardp valid_coordinates?(lat, lon)
            when is_float(lat) and is_float(lon) and not (lat == 0.0 and lon == 0.0) and
                   lat >= -90.0 and lat <= 90.0 and lon >= -180.0 and lon <= 180.0

  # extract_position already ran to_float; lat/lon are floats or nil here.
  # This is the single place position validity is decided: a coordinate pair
  # outside the globe (a corrupt Mic-E latitude decodes to 95.2, say) is stored
  # as "no position" — never as `has_position: true` with no geometry, which
  # would surface in position queries and broadcasts as a station without a
  # place on the map.
  defp set_lat_lon(attrs, lat, lon) do
    {lat, lon} = if valid_coordinates?(lat, lon), do: {round_coord(lat), round_coord(lon)}, else: {nil, nil}

    attrs
    |> Map.put(:lat, lat)
    |> Map.put(:lon, lon)
    |> Map.put(:has_position, is_float(lat))
  end

  defp round_coord(n) when is_float(n), do: Float.round(n, 6)
  defp round_coord(_), do: nil

  # Must run AFTER encoding sanitization so the struct survives intact.
  defp create_location_geometry(%{lat: lat, lon: lon} = attrs) when valid_coordinates?(lat, lon) do
    Map.put(attrs, :location, %Geo.Point{coordinates: {lon, lat}, srid: 4326})
  end

  defp create_location_geometry(attrs), do: attrs

  defp normalize_ssid(attrs) do
    case Map.get(attrs, :ssid) do
      nil -> attrs
      ssid -> Map.put(attrs, :ssid, to_string(ssid))
    end
  end

  defp normalize_data_type(attrs), do: EncodingUtils.normalize_data_type(attrs)

  # classify_packet/2 folds one prepared packet into the accumulator:
  # {rows_rev, invalid_count, seen_keys}. Rows accumulate reversed so the final
  # Enum.reverse/1 yields arrival order.
  defp classify_packet(nil, {rows, invalid, seen}), do: {rows, invalid + 1, seen}

  defp classify_packet({insert_attrs, bcast}, {rows, invalid, seen}) do
    if valid_packet?(insert_attrs) do
      collect_row(packet_key(insert_attrs), insert_attrs, bcast, {rows, invalid, seen})
    else
      {rows, invalid + 1, seen}
    end
  end

  # Keep the first row for a composite primary key and drop later duplicates so
  # one key is never inserted twice in the same statement.
  defp collect_row(key, insert_attrs, bcast, {rows, invalid, seen}) do
    if MapSet.member?(seen, key) do
      {rows, invalid, seen}
    else
      {[{key, insert_attrs, bcast} | rows], invalid, MapSet.put(seen, key)}
    end
  end

  defp to_unix_second(%DateTime{} = at), do: DateTime.to_unix(at, :second)

  defp to_unix_second(%NaiveDateTime{} = at), do: NaiveDateTime.diff(at, ~N[1970-01-01 00:00:00])
  defp to_unix_second(other), do: other

  defp weather_value?(attrs, field) do
    value = attrs[field] || attrs[to_string(field)]
    not is_nil(value) and value != ""
  end
end
