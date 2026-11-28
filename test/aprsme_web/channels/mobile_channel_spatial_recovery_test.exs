defmodule AprsmeWeb.MobileChannelSpatialRecoveryTest do
  # async: false — kills the shared Aprsme.SpatialPubSub GenServer, whose
  # registrations other tests also depend on.
  use AprsmeWeb.ChannelCase, async: false

  alias Aprsme.SpatialPubSub
  alias AprsmeWeb.MobileUserSocket
  alias Phoenix.Socket.Message

  setup do
    # Unique peer address per test so the IP-keyed rate limiter does not
    # share a bucket across tests in this file.
    n = System.unique_integer([:positive, :monotonic])
    <<a, b, c, d>> = <<n::32>>

    {:ok, socket} =
      connect(MobileUserSocket, %{}, connect_info: %{peer_data: %{address: {a, b, c, d}}})

    {:ok, _, socket} = subscribe_and_join(socket, "mobile:packets", %{})

    %{socket: socket}
  end

  defp restart_spatial_pubsub do
    pid = Process.whereis(SpatialPubSub)
    ref = Process.monitor(pid)
    Process.exit(pid, :kill)
    assert_receive {:DOWN, ^ref, :process, ^pid, _}, 5_000
    wait_until(fn -> Process.whereis(SpatialPubSub) != nil end)
  end

  defp wait_until(fun, attempts \\ 100)
  defp wait_until(_fun, 0), do: raise("condition not met in time")

  defp wait_until(fun, attempts) do
    if fun.() do
      :ok
    else
      Process.sleep(25)
      wait_until(fun, attempts - 1)
    end
  end

  defp channel_assign(socket, key) do
    socket.channel_pid
    |> :sys.get_state()
    |> Map.get(:assigns)
    |> Map.get(key)
  end

  defp positioned_packet(sender) do
    %{
      sender: sender,
      lat: 33.1,
      lon: -96.1,
      received_at: DateTime.truncate(DateTime.utc_now(), :second)
    }
  end

  describe "SpatialPubSub restart recovery" do
    test "callsign subscriber resumes live packets without resubscribing", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      client_id = channel_assign(socket, :callsign_client_id)
      assert SpatialPubSub.registered?(client_id)

      restart_spatial_pubsub()

      # The socket monitors SpatialPubSub and re-registers on its own once
      # the supervisor restarts it.
      wait_until(fn -> SpatialPubSub.registered?(client_id) end)

      SpatialPubSub.broadcast_packet(positioned_packet("W5ISP-9"))
      assert_receive %Message{event: "packet", payload: %{callsign: "W5ISP-9"}}, 1_000
    end

    test "bounds subscriber resumes live packets without a pan", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      client_id = channel_assign(socket, :client_id)
      assert SpatialPubSub.registered?(client_id)

      restart_spatial_pubsub()

      wait_until(fn -> SpatialPubSub.registered?(client_id) end)

      SpatialPubSub.broadcast_packet(positioned_packet("TEST-1"))
      assert_receive %Message{event: "packet", payload: %{callsign: "TEST-1"}}, 1_000
    end

    test "re-subscribing callsign restores a registration lost to a restart", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      client_id = channel_assign(socket, :callsign_client_id)

      restart_spatial_pubsub()

      # Let the monitor-driven recovery spend itself, then drop the
      # registration again with no :DOWN and no retry pending, so only the
      # re-subscribe refresh can restore it.
      wait_until(fn -> SpatialPubSub.registered?(client_id) end)
      wait_until(fn -> channel_assign(socket, :spatial_restore_timer) == nil end)
      SpatialPubSub.unregister_client(client_id)
      refute SpatialPubSub.registered?(client_id)

      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      assert SpatialPubSub.registered?(client_id)
      assert channel_assign(socket, :spatial_restore_timer) == nil

      SpatialPubSub.broadcast_packet(positioned_packet("W5ISP-9"))
      assert_receive %Message{event: "packet", payload: %{callsign: "W5ISP-9"}}, 1_000
    end
  end

  describe "re-register retry limits" do
    # Fills SpatialPubSub to its client cap from a throwaway process, so
    # every further new registration is refused with :client_limit_exceeded.
    # Killing the filler releases all of them through SpatialPubSub's monitors.
    defp fill_spatial_pubsub do
      test_pid = self()

      filler =
        spawn(fn ->
          fill_until_refused(0)
          send(test_pid, :filled)
          Process.sleep(:infinity)
        end)

      assert_receive :filled, 30_000

      # Wait for SpatialPubSub to drain the filler's registrations so the
      # next test does not queue behind thousands of :DOWN messages or hit
      # the cap.
      on_exit(fn ->
        Process.exit(filler, :kill)
        wait_until(fn -> not SpatialPubSub.registered?("filler_0") end)
        :sys.get_state(SpatialPubSub)
      end)

      filler
    end

    defp fill_until_refused(n) do
      case SpatialPubSub.register_unbounded("filler_#{n}") do
        {:ok, _} -> fill_until_refused(n + 1)
        {:error, :client_limit_exceeded} -> :ok
      end
    end

    defp drop_callsign_registration(socket) do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      client_id = channel_assign(socket, :callsign_client_id)
      SpatialPubSub.unregister_client(client_id)
      refute SpatialPubSub.registered?(client_id)
      client_id
    end

    test "a refused re-subscribe schedules a retry that restores the registration", %{socket: socket} do
      client_id = drop_callsign_registration(socket)
      filler = fill_spatial_pubsub()

      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _
      refute SpatialPubSub.registered?(client_id)
      assert channel_assign(socket, :spatial_restore_timer)

      # Capacity frees up before the retries run out: the pending retry, not
      # another client push, restores the registration.
      Process.exit(filler, :kill)

      wait_until(fn -> SpatialPubSub.registered?(client_id) end)
    end

    test "a permanent refusal stops retrying after the attempt cap", %{socket: socket} do
      client_id = drop_callsign_registration(socket)
      _filler = fill_spatial_pubsub()

      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      # Every retry is refused; the socket backs off and then stops with no
      # retry left pending instead of re-arming forever.
      wait_until(
        fn ->
          channel_assign(socket, :spatial_restore_timer) == nil and
            channel_assign(socket, :spatial_restore_attempts) == 6
        end,
        200
      )

      Process.sleep(100)
      assert channel_assign(socket, :spatial_restore_timer) == nil
      assert channel_assign(socket, :spatial_restore_attempts) == 6
      refute SpatialPubSub.registered?(client_id)
    end
  end
end
