defmodule AprsmeWeb.PacketsLive.Index do
  @moduledoc false
  use AprsmeWeb, :live_view
  use Gettext, backend: AprsmeWeb.Gettext

  alias Aprsme.EncodingUtils

  require Logger

  # Configurable so tests can push the timer out of the way and drive
  # :flush_packets explicitly: a burst that takes longer than the interval to
  # enqueue would otherwise be split across two flushes at a nondeterministic
  # point, which changes which rows the stream's :limit sheds.
  @flush_interval_ms Application.compile_env(:aprsme, :packets_live_flush_interval_ms, 150)
  @max_stream_size 100

  @impl true
  def mount(_params, _session, socket) do
    if connected?(socket) do
      case Phoenix.PubSub.subscribe(Aprsme.PubSub, "postgres:aprsme_packets") do
        :ok ->
          :ok

        {:error, reason} ->
          Logger.error("Failed to subscribe to postgres:aprsme_packets: #{inspect(reason)}")
      end
    end

    {:ok,
     socket
     |> put_private(:packet_buffer, [])
     |> put_private(:flush_timer, nil)
     |> put_private(:last_announce_at, nil)
     |> assign(:page_title, gettext("Live packets"))
     |> assign(:packet_count, 0)
     # Throttled mirror of packet_count for the sr-only aria-live region —
     # announcing every 150ms flush buries screen readers in chatter.
     |> assign(:announced_packet_count, 0)
     |> stream(:packets, [], at: 0)}
  end

  @impl true
  def handle_info({:postgres_packet, payload}, socket) do
    # Buffer in socket.private to avoid triggering a rerender on every packet.
    # A periodic flush timer drains the buffer and batch-inserts into the stream,
    # which keeps client-side morphdom from being overwhelmed during high-traffic bursts.
    socket = update_in(socket.private.packet_buffer, &[payload | &1])
    socket = ensure_flush_timer(socket)
    {:noreply, socket}
  end

  @impl true
  def handle_info(:flush_packets, socket) do
    packets = Enum.reverse(socket.private.packet_buffer)
    socket = put_private(socket, :packet_buffer, [])
    socket = put_private(socket, :flush_timer, nil)

    # Batch insert all accumulated packets into the stream. Processing
    # newest-first with at: 0 preserves descending-chronological order, and the
    # positive :limit tells LiveView to keep only the first @max_stream_size
    # rows. The bound has to be expressed as an insert option: a LiveStream is
    # only enumerable from a template for-comprehension, so the stream cannot be
    # listed and trimmed from handle_info.
    socket =
      Enum.reduce(packets, socket, fn payload, s ->
        sanitized = EncodingUtils.sanitize_packet(payload)
        stream_insert(s, :packets, sanitized, at: 0, limit: @max_stream_size)
      end)

    # Track the visible row count for the page's aria-live status region. The
    # stream itself only carries pending inserts between renders, so it cannot
    # be counted directly.
    socket = update(socket, :packet_count, &min(&1 + length(packets), @max_stream_size))

    socket = maybe_announce_count(socket)

    {:noreply, socket}
  end

  # Refresh the announced count at most once every 5s regardless of flush rate.
  defp maybe_announce_count(socket) do
    now = System.monotonic_time(:second)
    last = socket.private.last_announce_at

    if is_nil(last) or now - last >= 5 do
      socket
      |> put_private(:last_announce_at, now)
      |> assign(:announced_packet_count, socket.assigns.packet_count)
    else
      socket
    end
  end

  defp ensure_flush_timer(socket) do
    if socket.private.flush_timer do
      socket
    else
      timer = Process.send_after(self(), :flush_packets, @flush_interval_ms)
      put_private(socket, :flush_timer, timer)
    end
  end

  # Extract a coordinate (:lat or :lon) from a packet, checking multiple sources:
  # 1. Direct :lat/:lon keys
  # 2. Packet struct with PostGIS location
  # 3. data_extended map with :latitude/:longitude keys
  defp extract_coordinate(packet, which) when which in [:lat, :lon] do
    direct_key = which
    extended_key = if which == :lat, do: :latitude, else: :longitude

    Map.get(packet, direct_key) ||
      extract_from_location(packet, which) ||
      extract_from_data_extended(packet, extended_key)
  end

  # Format a coordinate value for display with up to 6 decimal places.
  defp format_coordinate(nil), do: ""

  defp format_coordinate(value) when is_float(value) do
    "~.6f" |> :io_lib.format([value]) |> List.to_string()
  end

  defp format_coordinate(value) when is_binary(value) do
    Regex.replace(~r/(\d+\.\d{1,6})\d*/, value, "\\1")
  end

  defp format_coordinate(value), do: to_string(value)

  defp extract_from_location(%Aprsme.Packet{location: %Geo.Point{coordinates: {_lon, lat}}}, :lat), do: lat
  defp extract_from_location(%Aprsme.Packet{location: %Geo.Point{coordinates: {lon, _lat}}}, :lon), do: lon
  defp extract_from_location(_, _), do: nil

  defp extract_from_data_extended(packet, key) do
    case Map.get(packet, :data_extended) do
      %{} = data -> Map.get(data, key) || Map.get(data, to_string(key))
      _ -> nil
    end
  end
end
