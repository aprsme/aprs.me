defmodule Aprsme.PacketPipeline.BatchBufferTest do
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog

  alias Aprsme.PacketPipeline.BatchBuffer

  defp buffer(batch_size, max_batch_size) do
    BatchBuffer.new(batch_size: batch_size, batch_timeout: 1000, max_batch_size: max_batch_size)
  end

  describe "push/2 at the max_batch_size boundary" do
    test "a burst of exactly max_batch_size is processed as a carry action with nothing left over" do
      events = for i <- 1..3, do: %{i: i}

      assert {:process_carry, packets, rest} = BatchBuffer.push(buffer(2, 3), events)

      assert packets == events
      assert rest.batch == []
      assert rest.batch_length == 0
    end

    test "one event below max_batch_size is a plain process action" do
      events = for i <- 1..2, do: %{i: i}

      assert {:process, packets, rest} = BatchBuffer.push(buffer(2, 3), events)

      assert packets == events
      assert rest.batch_length == 0
    end

    test "carryover past max_batch_size is logged with its size" do
      events = for i <- 1..5, do: %{i: i}

      log = capture_log(fn -> assert {:process_carry, _packets, _rest} = BatchBuffer.push(buffer(2, 3), events) end)

      assert log =~ "Carrying over 2 packets past batch-size limit"
    end

    test "a burst that leaves no remainder logs no carryover" do
      events = for i <- 1..3, do: %{i: i}

      log = capture_log(fn -> assert {:process_carry, _packets, _rest} = BatchBuffer.push(buffer(2, 3), events) end)

      refute log =~ "Carrying over"
    end
  end
end
