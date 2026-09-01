defmodule Aprsme.DeviceParser do
  @moduledoc """
  Extracts device identifiers from APRS packet data using pattern matching.

  A Mic-E destination field carries the encoded latitude, never a TOCALL, so
  Mic-E packets are identified from their comment prefix/suffix by
  `Aprs.DeviceParser`. Every other packet type is identified by its
  destination.
  """

  @doc """
  Extracts a device identifier from packet data.
  Returns the device identifier string or nil if not found.
  """
  @spec extract_device_identifier(map()) :: String.t() | nil
  def extract_device_identifier(packet_data) when is_map(packet_data) do
    find_device_identifier(packet_data)
  end

  def extract_device_identifier(_), do: nil

  # Pattern matching for different data structures
  defp find_device_identifier(%{device_identifier: id}) when is_binary(id) and id != "", do: id
  defp find_device_identifier(%{"device_identifier" => id}) when is_binary(id) and id != "", do: id

  defp find_device_identifier(packet) do
    case mic_e_data_type(packet) do
      nil -> find_by_destination(packet)
      data_type -> Aprs.DeviceParser.extract_device_identifier(%{data_type: data_type, comment: comment(packet)})
    end
  end

  defp find_by_destination(%{destination: dest}) when is_binary(dest) and dest != "", do: dest
  defp find_by_destination(%{"destination" => dest}) when is_binary(dest) and dest != "", do: dest

  defp find_by_destination(%{data_extended: data_ext} = packet) when is_map(data_ext) do
    extract_from_symbol_data(data_ext) || find_by_destination(Map.delete(packet, :data_extended))
  end

  defp find_by_destination(%{"data_extended" => data_ext} = packet) when is_map(data_ext) do
    extract_from_symbol_data(data_ext) || find_by_destination(Map.delete(packet, "data_extended"))
  end

  defp find_by_destination(_), do: nil

  # `data_type` reaches us as an atom straight off the parser and as a string
  # once `Aprsme.EncodingUtils.normalize_data_type/1` has run.
  defp mic_e_data_type(%{data_type: :mic_e}), do: :mic_e
  defp mic_e_data_type(%{data_type: :mic_e_old}), do: :mic_e_old
  defp mic_e_data_type(%{data_type: "mic_e"}), do: :mic_e
  defp mic_e_data_type(%{data_type: "mic_e_old"}), do: :mic_e_old
  defp mic_e_data_type(%{"data_type" => "mic_e"}), do: :mic_e
  defp mic_e_data_type(%{"data_type" => "mic_e_old"}), do: :mic_e_old
  defp mic_e_data_type(_), do: nil

  # The parser's own comment still carries the Mic-E device prefix/suffix; the
  # top-level one has been through `Aprsme.Packet`'s comment cleaning.
  defp comment(%{data_extended: %{comment: comment}}) when is_binary(comment), do: comment
  defp comment(%{"data_extended" => %{comment: comment}}) when is_binary(comment), do: comment
  defp comment(%{"data_extended" => %{"comment" => comment}}) when is_binary(comment), do: comment
  defp comment(%{comment: comment}) when is_binary(comment), do: comment
  defp comment(%{"comment" => comment}) when is_binary(comment), do: comment
  defp comment(_), do: nil

  # Pattern matching for symbol data extraction
  defp extract_from_symbol_data(%{symbol_table_id: table, symbol_code: code})
       when is_binary(table) and is_binary(code) do
    "#{table}#{code}"
  end

  defp extract_from_symbol_data(%{"symbol_table_id" => table, "symbol_code" => code})
       when is_binary(table) and is_binary(code) do
    "#{table}#{code}"
  end

  defp extract_from_symbol_data(_), do: nil
end
