defmodule Aprsme.PipelineShutdownDrainTest do
  # async: false: the pipeline processes are globally named and write through
  # the shared sandbox connection.
  use Aprsme.DataCase, async: false

  alias Aprsme.Packet
  alias Aprsme.PacketProducer
  alias Aprsme.ShutdownHandler

  describe "supervisor-driven shutdown" do
    test "the producer writes its queue when its supervisor stops it" do
      sup =
        start_supervised!(%{
          id: :producer_only,
          type: :supervisor,
          start: {Supervisor, :start_link, [[{PacketProducer, max_buffer_size: 100}], [strategy: :one_for_one]]}
        })

      # No consumers are subscribed, so the packet stays in the producer queue.
      PacketProducer.submit_packet(parsed_position("DRAINQ-1>APRS,TCPIP*:!3240.46N/09657.49W-dq"))
      _ = :sys.get_state(PacketProducer)

      assert :ok = Supervisor.terminate_child(sup, PacketProducer)
      assert Repo.exists?(from p in Packet, where: p.sender == "DRAINQ-1")
    end

    test "stop_pipeline flushes in-flight packets and leaves the pipeline stopped" do
      sup =
        start_supervised!(
          {Aprsme.PacketPipelineSupervisor,
           batch_size: 1000, batch_timeout: 60_000, num_consumers: 2, max_buffer_size: 1000}
        )

      Enum.each(1..5, fn n ->
        PacketProducer.submit_packet(parsed_position("DRAINS-#{n}>APRS,TCPIP*:!3240.46N/09657.49W-ds"))
      end)

      _ = :sys.get_state(PacketProducer)

      assert :ok = ShutdownHandler.stop_pipeline(sup)

      senders =
        Repo.all(from p in Packet, where: like(p.sender, "DRAINS-%"), select: p.sender)

      assert Enum.sort(senders) == Enum.map(1..5, &"DRAINS-#{&1}")

      # Nothing restarts: the supervisor is the original one and both children
      # stay stopped instead of crash-looping back into existence.
      Process.sleep(100)
      assert Process.alive?(sup)
      assert Process.whereis(PacketProducer) == nil
      assert Process.whereis(Aprsme.PacketConsumerPool) == nil

      assert Enum.all?(Supervisor.which_children(sup), fn {_id, pid, _type, _mods} -> pid == :undefined end)
    end
  end

  defp parsed_position(raw) do
    {:ok, parsed} = Aprs.parse(raw)

    parsed
    |> Map.put(:raw_packet, raw)
    |> Map.put(:received_at, DateTime.truncate(parsed.received_at, :second))
  end
end
