defmodule AprsmeWeb.Live.Shared.PacketBuffer do
  @moduledoc """
  The `socket.private` packet buffer shared by the packet-streaming
  LiveViews (`PacketsLive.Index`, `PacketsLive.CallsignView`,
  `InfoLive.Show`).

  High-traffic bursts would otherwise rerender once per packet; instead each
  view buffers `{:postgres_packet, _}` payloads and drains them on a
  `:flush_packets` timer tick, applying whatever batch update the view owns
  in one pass.

  Usage:

      # mount / assign_valid:
      socket
      |> PacketBuffer.init()

      # handle_info({:postgres_packet, payload}, socket):
      {:noreply, PacketBuffer.enqueue(socket, payload, @flush_interval_ms)}

      # handle_info(:flush_packets, socket):
      {:noreply, PacketBuffer.flush(socket, fn socket, packets -> ... end)}
  """

  import Phoenix.LiveView, only: [put_private: 3]

  alias Phoenix.LiveView.Socket

  @buffer_key :packet_buffer
  @timer_key :flush_timer

  @doc "Initialize the buffer and flush timer slots (call from mount)."
  @spec init(Socket.t()) :: Socket.t()
  def init(socket) do
    socket
    |> put_private(@buffer_key, [])
    |> put_private(@timer_key, nil)
  end

  @doc """
  Prepend `payload` to the buffer and arm the flush timer if needed.
  Returns the socket; the caller wraps it in `{:noreply, socket}`.
  """
  @spec enqueue(Socket.t(), term(), pos_integer()) :: Socket.t()
  def enqueue(socket, payload, interval_ms) do
    socket = put_private(socket, @buffer_key, [payload | socket.private[@buffer_key]])
    ensure_flush_timer(socket, interval_ms)
  end

  @doc """
  Drain the buffer (oldest-first) and hand `{socket, packets}` to `fun`.
  The buffer and timer are cleared before `fun` runs, so `fun` sees a clean
  slate and may itself enqueue more packets.
  """
  @spec flush(Socket.t(), (Socket.t(), [term()] -> Socket.t())) ::
          Socket.t()
  def flush(socket, fun) do
    packets = Enum.reverse(socket.private[@buffer_key] || [])

    socket
    |> put_private(@buffer_key, [])
    |> put_private(@timer_key, nil)
    |> fun.(packets)
  end

  defp ensure_flush_timer(socket, interval_ms) do
    if socket.private[@timer_key] do
      socket
    else
      timer = Process.send_after(self(), :flush_packets, interval_ms)
      put_private(socket, @timer_key, timer)
    end
  end
end
