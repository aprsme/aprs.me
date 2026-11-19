defmodule Aprsme.DeviceEnrichment do
  @moduledoc """
  Device-info enrichment for packets rendered by LiveView modules.

  Lives in the `aprsme` context (not `aprsme_web`) because it is a pure
  domain concern — it reads `Aprsme.DeviceCache` and writes four packet
  fields — and both web consumers (info show, packets callsign view) used to
  reach across the context boundary for it.
  """

  alias Aprsme.DeviceCache

  @doc """
  Enriches packet with device information.
  """
  def enrich_with_device_info(packet) do
    device_identifier = get_device_identifier(packet)

    device = lookup_device_info(device_identifier)

    packet
    |> Map.put(:device_model, device && device.model)
    |> Map.put(:device_vendor, device && device.vendor)
    |> Map.put(:device_contact, device && device.contact)
    |> Map.put(:device_class, device && device.class)
  end

  @doc """
  Batch enrich multiple packets with device info for better performance.
  """
  @spec enrich_packets_with_device_info([map()]) :: [map()]
  def enrich_packets_with_device_info(packets) when is_list(packets) do
    # Get unique device identifiers from all packets
    device_identifiers =
      packets
      |> Enum.map(&get_device_identifier/1)
      |> Enum.reject(&nil_or_empty?/1)
      |> Enum.uniq()

    # Batch lookup devices (DeviceCache is already optimized with caching)
    device_map =
      Map.new(device_identifiers, fn identifier -> {identifier, DeviceCache.lookup_device(identifier)} end)

    # Enrich packets using the cached device map
    Enum.map(packets, fn packet ->
      device_identifier = get_device_identifier(packet)
      device = Map.get(device_map, device_identifier)

      packet
      |> Map.put(:device_model, device && device.model)
      |> Map.put(:device_vendor, device && device.vendor)
      |> Map.put(:device_contact, device && device.contact)
      |> Map.put(:device_class, device && device.class)
    end)
  end

  defp get_device_identifier(packet) do
    Map.get(packet, :device_identifier)
  end

  defp lookup_device_info(nil), do: nil
  defp lookup_device_info(""), do: nil
  defp lookup_device_info(identifier), do: DeviceCache.lookup_device(identifier)

  defp nil_or_empty?(nil), do: true
  defp nil_or_empty?(""), do: true
  defp nil_or_empty?(_), do: false
end
