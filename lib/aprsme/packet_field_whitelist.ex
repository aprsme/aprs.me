defmodule Aprsme.PacketFieldWhitelist do
  @moduledoc """
  Maintains a whitelist of allowed fields for APRS packets based on the database schema.
  This ensures only valid fields are passed to database operations.
  """

  # Define all valid fields from the Packet schema
  # This list is derived from the schema definition in lib/aprsme/packet.ex
  # Using string list to handle both atom and string keys consistently
  @allowed_fields ~w[
    addressee
    altitude
    aprs_messaging
    base_callsign
    comment
    course
    dao
    data
    data_type
    destination
    device_identifier
    equipment_type
    has_position
    has_weather
    humidity
    id
    is_item
    is_object
    item_name
    lat
    location
    lon
    manufacturer
    message_number
    message_text
    object_name
    path
    pressure
    rain_1h
    rain_24h
    rain_since_midnight
    raw_packet
    received_at
    region
    sender
    snow
    speed
    ssid
    symbol_code
    symbol_table_id
    temperature
    timestamp
    wind_direction
    wind_gust
    wind_speed
    inserted_at
    updated_at
  ]

  @allowed_set MapSet.new(@allowed_fields)
  @allowed_atom_fields MapSet.new(Enum.map(@allowed_fields, &String.to_atom/1))

  @doc """
  Filters a map to only include allowed fields.
  Handles both atom and string keys. Real pipeline attrs maps use atom keys
  almost exclusively, so atoms are checked against a pre-built atom MapSet
  first, avoiding a `to_string/1` allocation per key on the hot path.
  """
  def filter_fields(attrs) when is_map(attrs) do
    Map.new(Enum.filter(attrs, fn {key, _value} -> field_allowed_key?(key) end))
  end

  defp field_allowed_key?(key) when is_atom(key), do: MapSet.member?(@allowed_atom_fields, key)
  defp field_allowed_key?(key), do: MapSet.member?(@allowed_set, to_string(key))
end
