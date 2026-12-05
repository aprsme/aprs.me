defmodule AprsmeWeb.Live.Shared.PacketBufferTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.Live.Shared.PacketBuffer
  alias Phoenix.LiveView.Socket

  # A long interval keeps the timer from firing during the test; every test
  # cancels what it armed.
  @interval_ms 60_000

  defp new_socket, do: PacketBuffer.init(%Socket{})

  describe "init/1" do
    test "starts with an empty buffer and no timer" do
      socket = new_socket()

      assert socket.private.packet_buffer == []
      assert socket.private.flush_timer == nil
    end
  end

  describe "enqueue/3" do
    test "prepends payloads and arms a flush timer" do
      socket = new_socket() |> PacketBuffer.enqueue(:first, @interval_ms) |> PacketBuffer.enqueue(:second, @interval_ms)
      on_exit(fn -> Process.cancel_timer(socket.private.flush_timer) end)

      assert socket.private.packet_buffer == [:second, :first]
      assert is_reference(socket.private.flush_timer)
    end

    test "keeps the first timer instead of re-arming on later payloads" do
      once = PacketBuffer.enqueue(new_socket(), :first, @interval_ms)
      twice = PacketBuffer.enqueue(once, :second, @interval_ms)
      on_exit(fn -> Process.cancel_timer(once.private.flush_timer) end)

      assert twice.private.flush_timer == once.private.flush_timer
    end

    test "the armed timer delivers a single :flush_packets message after the interval" do
      socket = PacketBuffer.enqueue(new_socket(), :first, 1)
      _socket = PacketBuffer.enqueue(socket, :second, 1)

      assert_receive :flush_packets, 1_000
      refute_receive :flush_packets, 50
    end
  end

  describe "flush/2" do
    test "hands the buffered payloads to the callback oldest-first" do
      socket = new_socket() |> PacketBuffer.enqueue(:first, @interval_ms) |> PacketBuffer.enqueue(:second, @interval_ms)
      on_exit(fn -> Process.cancel_timer(socket.private.flush_timer) end)
      test_pid = self()

      PacketBuffer.flush(socket, fn socket, packets ->
        send(test_pid, {:flushed, packets})
        socket
      end)

      assert_received {:flushed, [:first, :second]}
    end

    test "clears the buffer and timer before running the callback" do
      socket = PacketBuffer.enqueue(new_socket(), :first, @interval_ms)
      on_exit(fn -> Process.cancel_timer(socket.private.flush_timer) end)
      test_pid = self()

      flushed =
        PacketBuffer.flush(socket, fn socket, _packets ->
          send(test_pid, {:inside, socket.private.packet_buffer, socket.private.flush_timer})
          socket
        end)

      assert_received {:inside, [], nil}
      assert flushed.private.packet_buffer == []
      assert flushed.private.flush_timer == nil
    end

    test "payloads enqueued by the callback arm a fresh timer" do
      socket = PacketBuffer.enqueue(new_socket(), :first, @interval_ms)
      on_exit(fn -> Process.cancel_timer(socket.private.flush_timer) end)

      flushed =
        PacketBuffer.flush(socket, fn socket, _packets -> PacketBuffer.enqueue(socket, :later, @interval_ms) end)

      on_exit(fn -> Process.cancel_timer(flushed.private.flush_timer) end)

      assert flushed.private.packet_buffer == [:later]
      assert is_reference(flushed.private.flush_timer)
    end
  end
end
