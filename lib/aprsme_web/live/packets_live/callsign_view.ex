defmodule AprsmeWeb.PacketsLive.CallsignView do
  @moduledoc false
  use AprsmeWeb, :live_view

  alias Aprsme.Callsign
  alias Aprsme.DeviceEnrichment
  alias Aprsme.DeviceParser
  alias Aprsme.EncodingUtils
  alias Aprsme.Packets
  alias AprsmeWeb.Live.Shared.PacketBuffer
  alias AprsmeWeb.Live.Shared.PacketUtils, as: SharedPacketUtils

  @flush_interval_ms 150

  @impl true
  def mount(%{"callsign" => callsign}, _session, socket) do
    normalized = Callsign.normalize(callsign)

    if Callsign.valid?(normalized) do
      socket = subscribe_if_connected(socket, normalized)
      stored = get_stored_packets(normalized, 100)
      {:ok, assign_valid(socket, normalized, stored)}
    else
      {:ok, assign_invalid(socket, normalized)}
    end
  end

  defp subscribe_if_connected(socket, callsign) do
    _ =
      if connected?(socket) do
        case family_base(callsign) do
          # The writer publishes each packet on a topic named for the full
          # sender, SSID included, so no single topic covers a bare base
          # callsign. The all-packets topic does; handle_info filters it back
          # down to the station family.
          nil -> Phoenix.PubSub.subscribe(Aprsme.PubSub, "packets:#{callsign}")
          _base -> Phoenix.PubSub.subscribe(Aprsme.PubSub, "postgres:aprsme_packets")
        end
      end

    socket
  end

  # Only a hyphen-free callsign names a station family. `Callsign.extract_base/1`
  # strips just a numeric SSID, so testing against it would also treat
  # non-numeric suffixes such as `N4FOX-R` or `ER-EA5GVK` as bare bases.
  defp family_base(callsign) do
    if String.contains?(callsign, "-"), do: nil, else: callsign
  end

  defp assign_valid(socket, callsign, stored) do
    socket
    |> assign(:page_title, gettext("Packets for %{callsign}", callsign: callsign))
    |> assign(:callsign, callsign)
    |> assign(:family_base, family_base(callsign))
    |> assign(:packets, stored)
    |> assign(:live_packets, [])
    |> assign(:all_packets, stored)
    |> assign(:error, nil)
    |> PacketBuffer.init()
  end

  defp assign_invalid(socket, callsign) do
    socket
    |> assign(:page_title, gettext("Packets for %{callsign}", callsign: callsign))
    |> assign(:callsign, callsign)
    |> assign(:packets, [])
    |> assign(:live_packets, [])
    |> assign(:all_packets, [])
    |> assign(:error, "Invalid callsign format")
  end

  @impl true
  def handle_info({:postgres_packet, payload}, socket) do
    # Buffer in socket.private to avoid triggering a rerender on every packet.
    # A periodic flush timer drains the buffer and updates assigns in one batch,
    # which keeps client-side morphdom from being overwhelmed during high-traffic bursts.
    if family_packet?(socket.assigns[:family_base], payload) do
      {:noreply, PacketBuffer.enqueue(socket, payload, @flush_interval_ms)}
    else
      {:noreply, socket}
    end
  end

  @impl true
  def handle_info(:flush_packets, socket) do
    {:noreply,
     PacketBuffer.flush(socket, fn socket, packets ->
       {updated_stored, updated_live} =
         packets
         # Sanitize encoding first, then batch enrich with device info
         # (enrich_packets_with_device_info batches device lookups internally)
         |> Enum.map(&EncodingUtils.sanitize_packet/1)
         |> DeviceEnrichment.enrich_packets_with_device_info()
         # Add canonical device identifier per-packet
         |> Enum.map(&enrich_packet_with_device_identifier/1)
         # Accumulate through the packet list update logic
         |> Enum.reduce({socket.assigns.packets, socket.assigns.live_packets}, fn enriched, {stored, live} ->
           update_packet_lists(stored, live, enriched)
         end)

       all_packets = get_all_packets_list(updated_stored, updated_live)

       assign(socket,
         packets: updated_stored,
         live_packets: updated_live,
         all_packets: all_packets
       )
     end)}
  end

  def handle_info(_message, socket), do: {:noreply, socket}

  # The exact-callsign topic already carries only the target sender, so nil
  # passes everything through; a base callsign narrows the all-packets topic
  # back to that station's SSID family.
  defp family_packet?(nil, _payload), do: true

  defp family_packet?(base, payload) do
    payload
    |> originating_callsign()
    |> Callsign.matches?(base, :base_or_prefix)
  end

  defp originating_callsign(payload) do
    payload_field(payload, :original_sender) ||
      payload_field(payload, :base_callsign) ||
      payload_field(payload, :sender) ||
      ""
  end

  defp payload_field(payload, field) do
    Map.get(payload, field) || Map.get(payload, to_string(field))
  end

  defp enrich_packet_with_device_identifier(sanitized_payload) do
    device_identifier =
      Map.get(sanitized_payload, :device_identifier) ||
        DeviceParser.extract_device_identifier(sanitized_payload)

    canonical_identifier = resolve_canonical_identifier(device_identifier)
    Map.put(sanitized_payload, :device_identifier, canonical_identifier)
  end

  defp resolve_canonical_identifier(identifier) when is_binary(identifier) do
    case Aprsme.DeviceIdentification.lookup_device_by_identifier(identifier) do
      %{identifier: canonical} -> canonical
      nil -> identifier
    end
  end

  defp resolve_canonical_identifier(identifier), do: identifier

  defp get_stored_packets(callsign, limit) do
    callsign
    |> Packets.get_packets_for_callsign(limit)
    |> Enum.map(&EncodingUtils.sanitize_packet/1)
    |> DeviceEnrichment.enrich_packets_with_device_info()
  rescue
    error ->
      require Logger

      Logger.error("Failed to fetch stored packets for callsign #{callsign}: #{inspect(error)}")
      []
  end

  # Helper to get all packets (stored + live) in chronological order
  # Combines stored and live packets, sorts by timestamp (newest first), and limits to 100
  defp get_all_packets_list(stored, live) do
    # Combine and sort by received_at timestamp (newest first)
    (live ++ stored)
    |> Enum.sort_by(&get_timestamp_microseconds/1, :desc)
    # Ensure we never exceed 100 total
    |> Enum.take(100)
  end

  # Deterministic row id for the template: stored packets carry :id, live
  # payloads may not. System.unique_integer per render made morphdom destroy
  # and recreate those rows on every flush, losing row state.
  def packet_row_id(packet) do
    # Stored packets arrive as atom-keyed structs; live broadcast payloads are
    # string-keyed plain maps. Normalize to string keys once so the row-id and
    # fallback-key paths don't each probe both key types.
    normalized =
      packet
      |> then(fn p -> if is_struct(p), do: Map.from_struct(p), else: p end)
      |> Map.new(fn {k, v} -> {to_string(k), v} end)

    case normalized["id"] do
      nil -> stable_packet_key(normalized)
      # `id` is a hash of the raw packet text, so a station repeating the same
      # beacon stores many rows with one id; the unique key is (id, received_at).
      id -> "#{id}-#{get_timestamp_microseconds(normalized)}"
    end
  end

  defp stable_packet_key(packet) do
    seed =
      Enum.join(
        [
          packet["sender"],
          packet["raw_packet"],
          inspect(SharedPacketUtils.get_received_at(packet))
        ],
        "|"
      )

    :sha256 |> :crypto.hash(seed) |> Base.encode16(case: :lower) |> binary_part(0, 16)
  end

  defp get_timestamp_microseconds(%DateTime{} = dt), do: DateTime.to_unix(dt, :microsecond)

  defp get_timestamp_microseconds(packet) when is_map(packet) do
    packet
    |> SharedPacketUtils.get_received_at()
    |> get_timestamp_microseconds()
  end

  defp get_timestamp_microseconds(dt) when is_binary(dt) do
    case DateTime.from_iso8601(dt) do
      {:ok, parsed_dt, _} -> DateTime.to_unix(parsed_dt, :microsecond)
      _ -> 0
    end
  end

  defp get_timestamp_microseconds(_), do: 0

  # Helper to update stored and live packet lists, keeping total <= 100.
  # Dispatches on capacity: at-cap with no stored, at-cap with stored, under-cap.
  defp update_packet_lists(current_stored, current_live, sanitized_payload) do
    total = length(current_live) + length(current_stored)
    do_update(total, current_stored, current_live, sanitized_payload)
  end

  defp do_update(total, [], current_live, payload) when total >= 100, do: {[], [payload | Enum.drop(current_live, -1)]}

  defp do_update(total, current_stored, current_live, payload) when total >= 100,
    do: {Enum.drop(current_stored, -1), [payload | current_live]}

  defp do_update(_total, current_stored, current_live, payload), do: {current_stored, [payload | current_live]}
end
