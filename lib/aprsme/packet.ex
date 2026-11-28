defmodule Aprsme.Packet do
  @moduledoc false
  use Ecto.Schema

  @primary_key {:id, :binary_id, autogenerate: true}
  @foreign_key_type :binary_id

  schema "packets" do
    field(:base_callsign, :string)
    field(:data_type, :string)
    field(:destination, :string)
    field(:path, :string)
    field(:sender, :string)
    field(:ssid, :string)
    field(:received_at, :utc_datetime)
    field(:lat, :decimal)
    field(:lon, :decimal)
    field(:location, Geo.PostGIS.Geometry)
    field(:has_position, :boolean, default: false)

    # Original raw packet and symbol information
    field(:raw_packet, :string)
    field(:symbol_code, :string)
    field(:symbol_table_id, :string)

    # Additional packet data
    field(:comment, :string)
    field(:timestamp, :string)
    field(:aprs_messaging, :boolean, default: false)

    # Weather data
    field(:temperature, :float)
    field(:humidity, :float)
    field(:wind_speed, :float)
    field(:wind_direction, :integer)
    field(:wind_gust, :float)
    field(:pressure, :float)
    field(:rain_1h, :float)
    field(:rain_24h, :float)
    field(:rain_since_midnight, :float)
    field(:snow, :float)

    # Movement
    field(:course, :integer)
    field(:speed, :float)
    field(:altitude, :float)

    # Message-specific fields
    field(:addressee, :string)
    field(:message_text, :string)
    field(:message_number, :string)

    field(:has_weather, :boolean, default: false)

    # JSONB column for display-only fields (PHG, telemetry, radiorange, etc.)
    field(:data, :map, default: %{})

    field(:device_identifier, :string)

    # APRS Items/Objects support
    field(:item_name, :string)
    field(:object_name, :string)
    field(:is_item, :boolean, default: false)
    field(:is_object, :boolean, default: false)
    field(:is_killed, :boolean, default: false)
  end

  @type t :: %__MODULE__{}

  @doc """
  The APRS information field: everything in `raw_packet` after the first `:`.

  This used to be stored a second time as `data["information_field"]`, which
  cost ~90 B/row on disk and in every in-memory broadcast copy of the packet.
  Deriving it from `raw_packet` is one `:binary.split/2`.

  Returns `nil` when there is no raw packet or it carries no `:`.

  ## Examples

      iex> Aprsme.Packet.information_field(%{raw_packet: "N0CALL>APRS,TCPIP*:!4903.50N/07201.75W-Hi"})
      "!4903.50N/07201.75W-Hi"

      iex> Aprsme.Packet.information_field(%{raw_packet: "N0CALL>APRS::N0CALL-1 :hi{1"})
      ":N0CALL-1 :hi{1"

      iex> Aprsme.Packet.information_field(%{raw_packet: "no colon here"})
      nil

      iex> Aprsme.Packet.information_field(%{raw_packet: nil})
      nil
  """
  @spec information_field(map()) :: String.t() | nil
  def information_field(packet) when is_map(packet) do
    packet
    |> Map.get(:raw_packet)
    |> split_information_field()
  end

  defp split_information_field(raw) when is_binary(raw) do
    case :binary.split(raw, ":") do
      [_header, information] -> information
      _no_colon -> nil
    end
  end

  defp split_information_field(_raw), do: nil

  @doc """
  Extracts additional data from the raw packet and data_extended structure
  and merges it with the packet attributes for storage.
  """
  @spec extract_additional_data(map(), String.t() | nil) :: map()
  def extract_additional_data(attrs, raw_packet \\ nil) do
    data_extended = attrs[:data_extended] || %{}

    # Start with the base attributes and add the raw packet
    base_attrs = Map.put(attrs, :raw_packet, raw_packet)

    # Remove raw_weather_data from base attributes
    base_attrs = Map.delete(base_attrs, :raw_weather_data)
    base_attrs = Map.delete(base_attrs, "raw_weather_data")

    # Check if symbol data exists at the top level of attrs (from APRS parser)
    # and preserve it if not already in base_attrs
    base_attrs = add_symbol_data(base_attrs, attrs)

    # `data_extended` is a plain map for every packet type the parser emits,
    # Mic-E included, so one extraction path covers them all.
    additional_data = extract_from_map(data_extended)

    # Merge all extracted data, then sweep display-only fields into data map
    # and strip dead parser compat fields
    base_attrs
    |> merge_extracted_data(additional_data, attrs)
    |> put_has_weather()
    |> collect_into_data_map()
    |> strip_dead_fields()
  end

  defp add_symbol_data(base_attrs, attrs) do
    base_attrs
    |> maybe_put(:symbol_code, attrs[:symbol_code])
    |> maybe_put(:symbol_table_id, attrs[:symbol_table_id])
  end

  defp merge_extracted_data(base_attrs, additional_data, attrs) do
    # Process telemetry fields from top-level attrs if not already processed
    telemetry_data =
      if Map.has_key?(additional_data, :telemetry_vals) do
        # Already processed from data_extended
        %{}
      else
        # Process from top-level attrs
        put_telemetry_fields(%{}, attrs)
      end

    # Process radio range from top-level attrs
    radio_range_data = put_radio_range_field(%{}, attrs)

    base_attrs
    |> Map.merge(additional_data)
    |> Map.merge(telemetry_data)
    |> Map.merge(radio_range_data)
  end

  # Fields that get swept into the JSONB `data` column. `information_field` is
  # deliberately absent: it is a verbatim substring of `raw_packet`, so
  # `information_field/1` derives it instead of storing it twice. The consumer's
  # field whitelist drops the top-level attr before insert.
  @data_fields ~w[telemetry_seq telemetry_vals telemetry_bits phg_power phg_height
    phg_gain phg_directivity radiorange posresolution
    position_ambiguity luminosity rain_midnight]a

  defp collect_into_data_map(attrs) do
    {data_values, remaining} =
      Enum.reduce(@data_fields, {%{}, attrs}, fn field, {data, rest} ->
        case Map.pop(rest, field) do
          {nil, rest} -> {data, rest}
          {value, rest} -> {Map.put(data, to_string(field), value), rest}
        end
      end)

    existing_data = Map.get(remaining, :data, %{}) || %{}
    Map.put(remaining, :data, Map.merge(existing_data, data_values))
  end

  # Dead parser compat fields, never read and safe to strip. `alive` is NOT
  # here: PacketIngest reads it to flag killed objects/items before the
  # field whitelist drops it (it is not a column).
  @dead_fields ~w[srccallsign dstcallsign origpacket body header
    posambiguity symboltable symbolcode messaging]a

  defp strip_dead_fields(attrs) do
    Map.drop(attrs, @dead_fields)
  end

  # Extract data from standard map-based data_extended
  # Convert struct to map if possible, otherwise return empty map
  defp extract_from_map(data_extended) when is_struct(data_extended) do
    data_extended
    |> Map.from_struct()
    |> extract_from_map()
  rescue
    _ -> %{}
  end

  defp extract_from_map(data_extended) when is_map(data_extended) do
    # Remove raw_weather_data before processing
    data_extended = Map.delete(data_extended, :raw_weather_data)
    data_extended = Map.delete(data_extended, "raw_weather_data")

    # Handle nested data_extended structures
    nested_data_extended = data_extended[:data_extended]

    # Merge data from both levels
    combined_data =
      if nested_data_extended do
        Map.merge(data_extended, nested_data_extended)
      else
        data_extended
      end

    result =
      %{}
      |> put_symbol_fields(combined_data)
      |> extract_weather_data(combined_data)
      |> put_weather_fields(combined_data)
      |> put_equipment_fields(combined_data)
      |> put_message_fields(combined_data)
      |> put_telemetry_fields(combined_data)
      |> put_radio_range_field(combined_data)

    # Don't override data_type - trust the APRS parser's determination
    # The parser already correctly identifies weather packets by:
    # 1. Data type indicator (e.g., "_" for weather)
    # 2. Symbol (e.g., "/_" for weather station)
    # 3. Actual weather data patterns in the content
    result
  end

  # Anything the parser could not turn into a map carries no extractable data.
  defp extract_from_map(_data_extended), do: %{}

  defp put_symbol_fields(map, data_extended) do
    # First try to get symbol data from the data_extended map
    symbol_code = data_extended[:symbol_code]
    symbol_table_id = data_extended[:symbol_table_id]

    # Clean comment by removing altitude and PHG data
    comment = clean_comment(data_extended[:comment])

    map
    |> maybe_put(:symbol_code, symbol_code)
    |> maybe_put(:symbol_table_id, symbol_table_id)
    |> maybe_put(:comment, comment)
    |> maybe_put(:timestamp, data_extended[:timestamp])
    |> maybe_put(
      :aprs_messaging,
      data_extended[:aprs_messaging?]
    )
    |> maybe_put(:position_ambiguity, data_extended[:position_ambiguity])
    |> maybe_put(:posresolution, data_extended[:posresolution])
  end

  defp put_weather_fields(map, data_extended) do
    Enum.reduce(Aprsme.EncodingUtils.weather_fields(), map, fn field, acc ->
      value = data_extended[field] || data_extended[to_string(field)]
      maybe_put(acc, field, value)
    end)
  end

  # `has_weather` is the only gate left on the weather read paths: the partial
  # GiST index behind the nearby-weather query, the weather badge/page probes in
  # `PacketUtils` and `Packets.get_latest_weather_packet/1`, and the
  # `weather:<callsign>` broadcast. It therefore has to be true for exactly the
  # rows whose weather columns are populated, which is what the read paths used
  # to test with an 11-way `IS NOT NULL` disjunction.
  #
  # So it is derived here, from the merged attrs, and never taken from the
  # parser. The parser sets it only when it emits a `:wx`/`:weather` sub-map
  # (`process_weather_data/2`): weather arriving as plain keys — top level of
  # `data_extended` via `put_weather_fields/2`, or top level of `attrs` for
  # device/legacy parser paths — was stored with the columns set and the flag
  # false, and a sub-map carrying no storable value set the flag on a row with
  # no weather columns at all.
  defp put_has_weather(attrs) do
    Map.put(attrs, :has_weather, Aprsme.PacketIngest.has_weather?(attrs))
  end

  # Equipment identification comes from the device cache keyed on
  # `device_identifier`, not from the parser, so `manufacturer` and
  # `equipment_type` are no longer extracted or stored.
  defp put_equipment_fields(map, data_extended) do
    # Extract altitude from comment if not already in data_extended
    altitude =
      get_field_value(data_extended, :altitude) ||
        extract_altitude_from_comment(get_field_value(data_extended, :comment))

    # Extract PHG from comment if not already in data_extended
    phg =
      get_field_value(data_extended, :phg) ||
        extract_phg_from_comment(get_field_value(data_extended, :comment))

    # Update data_extended with extracted values
    data_extended =
      data_extended
      |> Map.put(:altitude, altitude)
      |> Map.put(:phg, phg)

    map
    |> maybe_put(:course, get_field_value(data_extended, :course))
    |> maybe_put(:speed, get_field_value(data_extended, :speed))
    |> maybe_put(:altitude, altitude)
    # Don't add :phg to the map - it will be split into individual fields by put_phg_fields
    |> put_phg_fields(data_extended)
  end

  defp put_phg_fields(map, data_extended) do
    put_phg_fields_for(map, get_field_value(data_extended, :phg))
  end

  # PHG comes in two shapes: a parsed map, or a 4-char string (e.g. "1060").
  # Match on the shape directly instead of `cond`-ing on is_map/is_binary.
  defp put_phg_fields_for(map, phg) when is_map(phg) do
    map
    |> maybe_put(:phg_power, get_field_value(phg, :power))
    |> maybe_put(:phg_height, get_field_value(phg, :height))
    |> maybe_put(:phg_gain, get_field_value(phg, :gain))
    |> maybe_put(:phg_directivity, get_field_value(phg, :directivity))
  end

  defp put_phg_fields_for(map, phg) when is_binary(phg) and byte_size(phg) == 4 do
    parse_phg_string(map, phg)
  end

  defp put_phg_fields_for(map, _phg), do: map

  # Parse PHG string format (e.g., "1060" -> power=1, height=0, gain=6, dir=0)
  defp parse_phg_string(
         map,
         <<power::binary-size(1), height::binary-size(1), gain::binary-size(1), dir::binary-size(1)>>
       ) do
    map
    |> maybe_put(:phg_power, calculate_phg_power(power))
    |> maybe_put(:phg_height, calculate_phg_height(height))
    |> maybe_put(:phg_gain, String.to_integer(gain))
    |> maybe_put(:phg_directivity, calculate_phg_directivity(dir))
  rescue
    _ -> map
  end

  defp parse_phg_string(map, _), do: map

  defp put_message_fields(map, data_extended) do
    map
    |> maybe_put(:addressee, data_extended[:addressee])
    |> maybe_put(:message_text, data_extended[:message_text])
    |> maybe_put(
      :message_number,
      data_extended[:message_number]
    )
  end

  defp put_telemetry_fields(map, data_extended) do
    telemetry = data_extended[:telemetry] || data_extended

    map
    |> maybe_put(:telemetry_seq, parse_telemetry_seq(telemetry))
    |> maybe_put(:telemetry_vals, parse_telemetry_vals(telemetry))
    |> maybe_put(:telemetry_bits, telemetry[:bits])
  end

  defp parse_telemetry_seq(telemetry) do
    case telemetry[:seq] do
      nil -> nil
      seq when is_integer(seq) -> seq
      seq when is_binary(seq) -> parse_integer_string(seq)
      _ -> nil
    end
  end

  defp parse_telemetry_vals(telemetry) do
    case telemetry[:vals] do
      nil -> nil
      vals when is_list(vals) -> Enum.map(vals, &normalize_telemetry_value/1)
      _ -> nil
    end
  end

  defp parse_integer_string(str) do
    case Integer.parse(str) do
      {num, _} -> num
      _ -> nil
    end
  end

  defp normalize_telemetry_value(val) when is_integer(val), do: val
  defp normalize_telemetry_value(val) when is_float(val), do: round(val)

  defp normalize_telemetry_value(val) when is_binary(val) do
    case Float.parse(val) do
      {num, _} -> round(num)
      _ -> 0
    end
  end

  defp normalize_telemetry_value(_), do: 0

  # Extract weather data from various formats, including new wx field
  defp extract_weather_data(attrs, data_extended) do
    weather_data = find_weather_data(data_extended)

    # Check for dedicated wx field from improved parser
    wx_data = data_extended[:wx]

    final_weather_data = wx_data || weather_data
    process_weather_data(attrs, final_weather_data)
  end

  defp find_weather_data(data_extended) do
    data_extended[:weather] ||
      data_extended[:weather_report] ||
      data_extended[:raw_weather_data]
  end

  defp process_weather_data(attrs, weather_data) do
    case weather_data do
      weather when is_map(weather) and map_size(weather) > 0 ->
        attrs
        |> process_map_weather_data(weather)
        |> Map.put(:has_weather, true)

      _ ->
        attrs
    end
  end

  # Peet Bros Ultimeter reports name their readings after the instrument; the
  # table stores them under the canonical weather columns. The mapping is by
  # key presence, so a weather map that already uses canonical keys is untouched.
  #
  # Only fields 1-5 of the packet are mapped (peak wind, direction, outside
  # temperature, barometer). The `aprs` parser decodes a 12-field layout, but
  # APRS101's Ultimeter 2000 packet has 13 fields whose 6th-8th are barometer
  # delta and correction; past field 5 the parser's names (outdoor_humidity,
  # rain_today, wind_average) do not line up with APRS101, so those values are
  # not stored rather than stored under the wrong column.
  @ultimeter_fields %{
    outdoor_temperature: :temperature,
    barometer: :pressure,
    wind_peak: :wind_gust
  }

  defp process_map_weather_data(attrs, weather) do
    weather =
      weather
      |> Map.drop([:raw_weather_data, "raw_weather_data"])
      |> rename_ultimeter_fields()
      # A weather map reports "not measured" as nil (e.g. `timestamp: nil` on a
      # positioned weather packet). Merging that would erase the value the
      # packet itself already carries.
      |> Map.reject(fn {_key, value} -> is_nil(value) end)

    # Only merge weather data, don't override data_type
    Map.merge(attrs, weather)
  end

  defp rename_ultimeter_fields(weather) do
    Enum.reduce(@ultimeter_fields, weather, fn {ultimeter_key, field}, acc ->
      case Map.pop(acc, ultimeter_key) do
        {nil, acc} -> acc
        {value, acc} -> Map.put_new(acc, field, value)
      end
    end)
  end

  # Helper to put a value only if it's not nil
  defp maybe_put(map, _key, nil), do: map
  defp maybe_put(map, _key, ""), do: map
  defp maybe_put(map, key, value), do: Map.put(map, key, value)

  # Clean comment by removing altitude and PHG data
  defp clean_comment(nil), do: nil

  defp clean_comment(comment) when is_binary(comment) do
    comment
    |> strip_weather_data()
    # Remove altitude
    |> String.replace(~r/\s*\/A=-?\d{5,6}/, "")
    # Remove PHG
    |> String.replace(~r/PHG\d{4}\s*/, "")
    # Remove RNG
    |> String.replace(~r/RNG\d{4}\s*/, "")
    |> String.trim()
    |> case do
      "" -> nil
      cleaned -> cleaned
    end
  end

  defp clean_comment(comment), do: comment

  defp strip_weather_data(comment) do
    # Matches position-included format (XXX/XXX) and positionless format (cXXXsXXX)
    case Regex.run(~r/^_?(?:[\d .]{3}\/[\d .]{3}|c[\d .]{3}s[\d .]{3})/, comment) do
      [match] ->
        rest = String.slice(comment, String.length(match)..-1//1)

        # Only strip if at least one weather field follows the preamble
        if match_wx_field(rest) do
          strip_wx_fields(rest)
        else
          comment
        end

      nil ->
        comment
    end
  end

  defp strip_wx_fields(str) do
    case match_wx_field(str) do
      nil -> str
      match -> str |> String.slice(String.length(match)..-1//1) |> strip_wx_fields()
    end
  end

  # APRS weather fields: each is a letter prefix + fixed number of digits/spaces
  defp match_wx_field(str) do
    Enum.find_value(
      [
        ~r/^g[\d .]{3}/,
        ~r/^t[\d .-]{3}/,
        ~r/^r[\d .]{3}/,
        ~r/^p[\d .]{3}/,
        ~r/^P[\d .]{3}/,
        ~r/^h[\d .]{2}/,
        ~r/^b[\d .]{5}/,
        ~r/^s[\d .]{3}/,
        ~r/^[Ll][\d .]{3}/
      ],
      fn pat ->
        case Regex.run(pat, str) do
          [match] -> match
          nil -> nil
        end
      end
    )
  end

  # Extract altitude from APRS comment field (e.g., "/A=000680" means 680 feet).
  # The regex captures exactly six digits, so Integer.parse always succeeds.
  defp extract_altitude_from_comment(comment) when is_binary(comment) do
    case Regex.run(~r/\/A=(\d{6})/, comment) do
      [_, altitude_str] -> String.to_integer(altitude_str) * 1.0
      _ -> nil
    end
  end

  defp extract_altitude_from_comment(_), do: nil

  # Extract PHG (Power-Height-Gain) from APRS comment field (e.g., "PHG5530")
  defp extract_phg_from_comment(nil), do: nil

  defp extract_phg_from_comment(comment) when is_binary(comment) do
    case Regex.run(~r/PHG(\d)(\d)(\d)(\d)/, comment) do
      [_, power, height, gain, dir] ->
        %{
          power: calculate_phg_power(power),
          height: calculate_phg_height(height),
          gain: String.to_integer(gain),
          directivity: calculate_phg_directivity(dir)
        }

      _ ->
        nil
    end
  end

  defp extract_phg_from_comment(_), do: nil

  # The PHG regex captures single digits 0-9, so Integer.parse always
  # succeeds and the value is always in 0..9. No fallback clauses needed.

  # PHG power calculation: power = n^2 watts
  defp calculate_phg_power(<<n>>) when n in ?0..?9, do: (n - ?0) * (n - ?0)

  # PHG height calculation: height = 10 * 2^n feet
  defp calculate_phg_height(<<n>>) when n in ?0..?9, do: 10 * trunc(:math.pow(2, n - ?0))

  # PHG directivity: 0-8 = directional (n * 45 degrees), 9 = omni (360 degrees)
  defp calculate_phg_directivity(<<?9>>), do: 360
  defp calculate_phg_directivity(<<n>>) when n in ?0..?8, do: (n - ?0) * 45

  # Extract radio range field
  defp put_radio_range_field(map, data) do
    maybe_put(map, :radiorange, get_field_value(data, :radiorange))
  end

  # Helper to get field value from either atom or string key. All call sites
  # pass a map (dialyzer proves this); no fallback clause needed.
  defp get_field_value(data, field) when is_map(data) do
    data[field] || data[to_string(field)]
  end
end
