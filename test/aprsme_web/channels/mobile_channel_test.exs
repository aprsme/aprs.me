defmodule AprsmeWeb.MobileChannelTest do
  use AprsmeWeb.ChannelCase, async: true

  import Aprsme.RateWindow
  import ExUnit.CaptureLog

  alias Aprsme.Packet
  alias Aprsme.PacketIngest
  alias Aprsme.Repo
  alias Aprsme.SpatialPubSub
  alias AprsmeWeb.MobileChannel
  alias AprsmeWeb.MobileUserSocket
  alias Phoenix.Socket.Message

  setup do
    # Create test packets with truncated timestamps (no microseconds)
    now = DateTime.truncate(DateTime.utc_now(), :second)

    {:ok, packet1} =
      Repo.insert(%Packet{
        sender: "W5ISP-9",
        base_callsign: "W5ISP",
        lat: Decimal.new("33.1225"),
        lon: Decimal.new("-96.124"),
        received_at: now,
        symbol_table_id: "/",
        symbol_code: ">",
        comment: "Test packet 1"
      })

    {:ok, packet2} =
      Repo.insert(%Packet{
        sender: "W5ISP-1",
        base_callsign: "W5ISP",
        lat: Decimal.new("33.15"),
        lon: Decimal.new("-96.10"),
        received_at: now,
        symbol_table_id: "/",
        symbol_code: ">",
        comment: "Test packet 2"
      })

    {:ok, packet3} =
      Repo.insert(%Packet{
        sender: "K5GVL-10",
        base_callsign: "K5GVL",
        lat: Decimal.new("33.20"),
        lon: Decimal.new("-96.15"),
        received_at: now,
        symbol_table_id: "/",
        symbol_code: "#",
        comment: "Test packet 3"
      })

    # Direct inserts bypass the ingest writer, which maintains `stations`;
    # callsign search reads it, so keep it in sync here.
    Aprsme.Packets.upsert_stations(
      Enum.map([packet1, packet2, packet3], fn p ->
        %{
          sender: p.sender,
          base_callsign: p.base_callsign,
          received_at: p.received_at,
          lat: p.lat,
          lon: p.lon,
          has_weather: p.has_weather,
          is_object: p.is_object,
          is_item: p.is_item
        }
      end)
    )

    # Each connection gets a unique raw peer address so the per-IP aggregate
    # rate-limit bucket (see MobileChannel.check_rate_limit/3) and the
    # per-IP connect limit are not shared across unrelated tests in this file.
    peer_address = unique_peer_address()
    {:ok, socket} = connect(MobileUserSocket, %{}, connect_info: %{peer_data: %{address: peer_address}})
    {:ok, _, socket} = subscribe_and_join(socket, "mobile:packets", %{})

    %{
      socket: socket,
      packet1: packet1,
      packet2: packet2,
      packet3: packet3,
      peer_ip: peer_address |> :inet.ntoa() |> to_string()
    }
  end

  # Opens another websocket from the given address and joins the channel.
  # ChannelTest.connect/2 uses the test process as the transport pid, so a
  # forwarding process stands in as this socket's transport: it gets its own
  # per-socket rate-limit bucket like a separate client connection while every
  # reply and push still reaches the test process.
  defp join_from(ip) do
    address = if is_binary(ip), do: ip |> String.to_charlist() |> :inet.parse_address() |> elem(1), else: ip
    test_pid = self()
    transport = spawn_link(fn -> forward_to(test_pid) end)

    {:ok, socket} = connect(MobileUserSocket, %{}, connect_info: %{peer_data: %{address: address}})
    {:ok, _, socket} = subscribe_and_join(%{socket | transport_pid: transport}, "mobile:packets", %{})
    socket
  end

  defp forward_to(pid) do
    receive do
      msg ->
        send(pid, msg)
        forward_to(pid)
    end
  end

  defp unique_peer_address do
    n = System.unique_integer([:positive, :monotonic])
    <<a, b, c, d>> = <<n::32>>
    {a, b, c, d}
  end

  describe "join" do
    test "successful join stamps the peer ip and has no other assigns", %{socket: socket, peer_ip: peer_ip} do
      assigns = Map.get(socket, :assigns)
      assert assigns.peer_ip == peer_ip
      # The join arms a monitor on SpatialPubSub so the socket can re-register
      # if it restarts.
      assert is_pid(assigns.spatial_pubsub_pid)

      assert assigns |> Map.delete(:peer_ip) |> Map.delete(:spatial_pubsub_pid) == %{
               user_agent: "unknown"
             }

      assert {:module, _} = Code.ensure_loaded(MobileChannel)
      assert MobileChannel.__info__(:functions) != []
    end
  end

  describe "subscribe_bounds" do
    test "subscribes to bounds successfully", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, %{bounds: bounds, message: message}
      assert bounds.north == 33.2
      assert bounds.south == 33.0
      assert bounds.east == -96.0
      assert bounds.west == -96.2
      assert message == "Subscribed to packet stream"
    end

    test "rejects invalid bounds - north less than south", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.0,
          "south" => 33.2,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :error, %{message: "North must be greater than south"}
    end

    test "rejects invalid bounds - latitude out of range", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 91.0,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :error, %{message: "Latitude must be between -90 and 90"}
    end

    test "rejects invalid bounds - longitude out of range", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => 181.0,
          "west" => -96.2
        })

      assert_reply ref, :error, %{message: "Longitude must be between -180 and 180"}
    end

    test "rejects integers too large to convert to float", %{socket: socket} do
      # An integer beyond float range raises ArithmeticError on `* 1.0` — the
      # frame must get the invalid-bounds reply, not crash the channel.
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => 10 ** 400
        })

      assert_reply ref, :error, %{message: "All bounds must be numeric"}
      assert Process.alive?(socket.channel_pid)
    end

    test "accepts integer coordinates and converts to float", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 34,
          "south" => 33,
          "east" => -96,
          "west" => -97
        })

      assert_reply ref, :ok, %{bounds: bounds}
      assert is_float(bounds.north)
      assert is_float(bounds.south)
      assert is_float(bounds.east)
      assert is_float(bounds.west)
    end

    test "rejects invalid numeric strings without crashing", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => "abc",
          "south" => "33.0",
          "east" => "-96.0",
          "west" => "-96.2"
        })

      assert_reply ref, :error, %{message: "All bounds must be numeric"}
    end

    test "accepts bounds spanning the antimeridian", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 10,
          "south" => -10,
          "east" => -170,
          "west" => 170
        })

      assert_reply ref, :ok, %{bounds: bounds}
      assert bounds.west == 170.0
      assert bounds.east == -170.0
    end
  end

  describe "update_bounds" do
    test "updates bounds successfully when subscribed", %{socket: socket} do
      # First subscribe
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      # Then update
      ref =
        push(socket, "update_bounds", %{
          "north" => 33.3,
          "south" => 32.9,
          "east" => -95.9,
          "west" => -96.3
        })

      assert_reply ref, :ok, %{bounds: bounds, message: message}
      assert bounds.north == 33.3
      assert bounds.south == 32.9
      assert message == "Bounds updated"
    end

    test "rejects update when not subscribed", %{socket: socket} do
      ref =
        push(socket, "update_bounds", %{
          "north" => 33.3,
          "south" => 32.9,
          "east" => -95.9,
          "west" => -96.3
        })

      assert_reply ref, :error, %{message: "Not subscribed. Call subscribe_bounds first."}
    end

    test "rejects invalid bounds on update", %{socket: socket} do
      # First subscribe
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      # Try to update with invalid bounds
      ref =
        push(socket, "update_bounds", %{
          "north" => 32.9,
          "south" => 33.3,
          "east" => -95.9,
          "west" => -96.3
        })

      assert_reply ref, :error, %{message: "North must be greater than south"}
    end

    test "rejects invalid numeric strings on update without crashing", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      ref =
        push(socket, "update_bounds", %{
          "north" => "bad",
          "south" => "32.9",
          "east" => "-95.9",
          "west" => "-96.3"
        })

      assert_reply ref, :error, %{message: "All bounds must be numeric"}
    end

    test "repeating update_bounds with unchanged bounds is a no-op success", %{socket: socket} do
      bounds = %{"north" => 33.2, "south" => 33.0, "east" => -96.0, "west" => -96.2}

      ref = push(socket, "subscribe_bounds", bounds)
      assert_reply ref, :ok, _

      # The first update uses the same normalized bounds as the subscription,
      # so it short-circuits without touching SpatialPubSub.
      ref = push(socket, "update_bounds", bounds)
      assert_reply ref, :ok, %{bounds: %{north: 33.2, south: 33.0, east: -96.0, west: -96.2}, message: "Bounds updated"}

      # And again — unchanged bounds keep replying success without churn.
      ref = push(socket, "update_bounds", bounds)
      assert_reply ref, :ok, %{message: "Bounds updated"}
    end

    test "a normal pan sequence within budget updates the subscription", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      # A handful of small pans stays well within the update_bounds budget.
      for i <- 1..10 do
        ref =
          push(socket, "update_bounds", %{
            "north" => 33.2 + i * 0.01,
            "south" => 33.0,
            "east" => -96.0 + i * 0.01,
            "west" => -96.2
          })

        assert_reply ref, :ok, %{message: "Bounds updated"}
      end
    end

    test "update_bounds is rate limited after sustained panning", %{socket: socket} do
      avoid_rate_window_rollover()

      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      # update_bounds has a more generous pan budget than subscribe/search, but
      # it is still finite: once exceeded every further update is denied.
      {results, last_accepted} =
        Enum.map_reduce(1..125, nil, fn i, last ->
          bounds = %{north: 33.0 + i * 0.001, south: 32.9, east: -95.9, west: -96.3}

          ref =
            push(socket, "update_bounds", %{
              "north" => bounds.north,
              "south" => bounds.south,
              "east" => bounds.east,
              "west" => bounds.west
            })

          assert_reply ref, status, _
          {status, if(status == :ok, do: bounds, else: last)}
        end)

      assert :error in results

      # Denied pans leave the registration on the last accepted rectangle:
      # the channel assigns still hold it, and a packet inside the denied
      # rectangle but outside it is not delivered.
      channel_state = :sys.get_state(socket.channel_pid)
      assert channel_state.assigns.bounds == last_accepted

      packet = %{
        sender: "DENIED-1",
        lat: last_accepted.north + 0.0005,
        lon: -96.1,
        received_at: DateTime.truncate(DateTime.utc_now(), :second)
      }

      SpatialPubSub.broadcast_packet(packet)
      # Sync the broadcast cast and the channel mailbox before refuting.
      _ = :sys.get_state(SpatialPubSub)
      refute_packet_pushed(socket, "DENIED-1")
    end
  end

  describe "unsubscribe" do
    test "unsubscribes successfully when subscribed", %{socket: socket} do
      # First subscribe
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      # Then unsubscribe
      ref = push(socket, "unsubscribe", %{})
      assert_reply ref, :ok, %{message: "Unsubscribed from packet stream"}
    end

    test "returns message when not subscribed", %{socket: socket} do
      ref = push(socket, "unsubscribe", %{})
      assert_reply ref, :ok, %{message: "Not subscribed"}
    end

    test "releases a callsign subscription and stops its deliveries", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      # Drain the history batch for the packet seeded in setup so it cannot be
      # mistaken for the delivery asserted absent below.
      assert_receive %Message{event: "packets"}

      ref = push(socket, "unsubscribe", %{})
      assert_reply ref, :ok, %{message: "Unsubscribed from callsign updates"}

      packet = %{
        sender: "W5ISP-9",
        lat: Decimal.new("33.1"),
        lon: Decimal.new("-96.1"),
        received_at: DateTime.truncate(DateTime.utc_now(), :second)
      }

      send(socket.channel_pid, {:spatial_packet, packet})

      refute_packet_pushed(socket, "W5ISP-9")
    end
  end

  describe "search_callsign" do
    test "searches for callsign with default limit", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "W5ISP"})

      assert_reply ref, :ok, %{results: results, count: count}
      assert count == length(results)
      assert count >= 0
      # At least W5ISP-9 and W5ISP-1
      assert count >= 2
    end

    test "searches for specific SSID", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "W5ISP-9"})

      assert_reply ref, :ok, %{results: results, count: count}
      assert count >= 1
      # Should find W5ISP-9
      assert Enum.any?(results, fn r -> r.callsign == "W5ISP-9" end)
    end

    test "searches with wildcard", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "W5ISP*"})

      assert_reply ref, :ok, %{results: results, count: count}
      assert count >= 2
      # All results should start with W5ISP
      assert Enum.all?(results, fn r -> String.starts_with?(r.callsign, "W5ISP") end)
    end

    test "respects limit parameter", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "W5ISP", "limit" => 1})

      assert_reply ref, :ok, %{results: _results, count: count}
      assert count <= 1
    end

    test "limits to max of 500", %{socket: socket} do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      rows =
        for i <- 1..505 do
          %{
            sender: "CAPTEST-#{i}",
            base_callsign: "CAPTEST",
            lat: Decimal.new("33.1"),
            lon: Decimal.new("-96.1"),
            received_at: now,
            symbol_table_id: "/",
            symbol_code: ">",
            has_position: true,
            has_weather: false,
            aprs_messaging: false,
            is_item: false,
            is_object: false
          }
        end

      Repo.insert_all(Packet, rows)
      # Direct inserts bypass the ingest writer, which maintains `stations`.
      Aprsme.Packets.upsert_stations(rows)

      ref = push(socket, "search_callsign", %{"query" => "CAPTEST", "limit" => 1000})

      assert_reply ref, :ok, %{results: results, count: 500, truncated: true}
      assert length(results) == 500
    end

    test "accepts string limit values", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "W5ISP", "limit" => "1"})

      assert_reply ref, :ok, %{count: count}
      assert count <= 1
    end

    test "normalizes callsign to uppercase", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "w5isp"})

      assert_reply ref, :ok, %{results: _results, count: count}
      assert count >= 2
    end

    test "rejects match-all and leading-wildcard queries", %{socket: socket} do
      # Each of these previously became ILIKE '%' or an unanchored pattern and
      # scanned the retained history.
      for query <- ["", "   ", "*", "**", "%", "_", "W"] do
        ref = push(socket, "search_callsign", %{"query" => query})
        assert_reply ref, :error, %{message: message}
        assert message =~ "at least 2 callsign characters"
      end

      for query <- ["*W5ISP", "W5*SP"] do
        ref = push(socket, "search_callsign", %{"query" => query})
        assert_reply ref, :error, %{message: message}
        assert message =~ "trailing"
      end
    end

    test "rejects queries containing LIKE metacharacters", %{socket: socket} do
      for query <- ["W5ISP%", "W5ISP_", "W5\\ISP", "W5 ISP"] do
        ref = push(socket, "search_callsign", %{"query" => query})
        assert_reply ref, :error, %{message: message}
        assert message =~ "callsign prefix"
      end
    end

    test "rejects queries longer than 20 characters", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => String.duplicate("W5ISP", 5)})
      assert_reply ref, :error, %{message: message}
      assert message =~ "max 20 characters"
    end

    test "lat and lon serialize as JSON numbers", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "W5ISP-9"})
      assert_reply ref, :ok, %{results: results}

      assert [result | _] = results
      assert result.callsign == "W5ISP-9"

      decoded =
        result
        |> Jason.encode!()
        |> Jason.decode!()

      assert is_float(decoded["lat"])
      assert is_float(decoded["lon"])
    end

    test "returns the sender's newest positioned packet, not null coordinates", %{socket: socket} do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      # A status packet is the newest frame; the position it should not shadow
      # arrived one minute earlier.
      {:ok, _} =
        Repo.insert(%Packet{
          sender: "W5STA-1",
          base_callsign: "W5STA",
          ssid: "1",
          has_position: false,
          received_at: now,
          raw_packet: "W5STA-1>APRS:>status",
          data_type: "status"
        })

      {:ok, _} =
        Repo.insert(%Packet{
          sender: "W5STA-1",
          base_callsign: "W5STA",
          ssid: "1",
          lat: Decimal.new("33.4"),
          lon: Decimal.new("-96.5"),
          location: %Geo.Point{coordinates: {-96.5, 33.4}, srid: 4326},
          has_position: true,
          received_at: DateTime.shift(now, minute: -1)
        })

      sync_stations!()
      ref = push(socket, "search_callsign", %{"query" => "W5STA-1"})
      assert_reply ref, :ok, %{results: results}

      assert [result | _] = results
      assert result.callsign == "W5STA-1"
      assert result.lat == 33.4
      assert result.lon == -96.5
    end

    test "returns a status-only station with null coordinates", %{socket: socket} do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      {:ok, _} =
        Repo.insert(%Packet{
          sender: "W5NOP-2",
          base_callsign: "W5NOP",
          ssid: "2",
          has_position: false,
          received_at: now,
          raw_packet: "W5NOP-2>APRS:>status only",
          data_type: "status"
        })

      sync_stations!()
      ref = push(socket, "search_callsign", %{"query" => "W5NOP-2"})
      assert_reply ref, :ok, %{results: results, count: 1}

      assert [result] = results
      assert result.callsign == "W5NOP-2"
      assert result.last_seen == now
      assert is_nil(result.lat)
      assert is_nil(result.lon)
    end

    test "keeps last_seen on the newest packet of any type", %{socket: socket} do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      {:ok, _} =
        Repo.insert(%Packet{
          sender: "W5LST-3",
          base_callsign: "W5LST",
          ssid: "3",
          has_position: false,
          received_at: now,
          raw_packet: "W5LST-3>APRS:>status",
          data_type: "status"
        })

      {:ok, _} =
        Repo.insert(%Packet{
          sender: "W5LST-3",
          base_callsign: "W5LST",
          ssid: "3",
          lat: Decimal.new("33.4"),
          lon: Decimal.new("-96.5"),
          location: %Geo.Point{coordinates: {-96.5, 33.4}, srid: 4326},
          has_position: true,
          received_at: DateTime.shift(now, minute: -5)
        })

      sync_stations!()
      ref = push(socket, "search_callsign", %{"query" => "W5LST-3"})
      assert_reply ref, :ok, %{results: [result]}

      assert result.last_seen == now
      assert result.lat == 33.4
      assert result.lon == -96.5
    end

    test "skips no-GPS-fix default positions", %{socket: socket} do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      {:ok, _} =
        Repo.insert(%Packet{
          sender: "W5GPS-4",
          base_callsign: "W5GPS",
          ssid: "4",
          lat: Decimal.new("0.0"),
          lon: Decimal.new("0.0"),
          location: %Geo.Point{coordinates: {0.0, 0.0}, srid: 4326},
          has_position: true,
          received_at: now
        })

      {:ok, _} =
        Repo.insert(%Packet{
          sender: "W5GPS-4",
          base_callsign: "W5GPS",
          ssid: "4",
          lat: Decimal.new("33.4"),
          lon: Decimal.new("-96.5"),
          location: %Geo.Point{coordinates: {-96.5, 33.4}, srid: 4326},
          has_position: true,
          received_at: DateTime.shift(now, minute: -1)
        })

      {:ok, _} =
        Repo.insert(%Packet{
          sender: "W5GPS-5",
          base_callsign: "W5GPS",
          ssid: "5",
          lat: Decimal.new("0.0"),
          lon: Decimal.new("0.0"),
          location: %Geo.Point{coordinates: {0.0, 0.0}, srid: 4326},
          has_position: true,
          received_at: now
        })

      sync_stations!()
      ref = push(socket, "search_callsign", %{"query" => "W5GPS"})
      assert_reply ref, :ok, %{results: results}

      by_call = Map.new(results, &{&1.callsign, &1})
      assert by_call["W5GPS-4"].lat == 33.4
      assert by_call["W5GPS-4"].lon == -96.5
      assert is_nil(by_call["W5GPS-5"].lat)
      assert is_nil(by_call["W5GPS-5"].lon)
    end

    test "skips object and item positions when locating the station", %{socket: socket} do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      # The station's own position is older than the object and item it
      # parked; the search must report where the station is, not its objects.
      for {flags, offset} <- [{[is_object: true], 0}, {[is_item: true], -1}] do
        {:ok, _} =
          Repo.insert(
            struct!(
              %Packet{
                sender: "W5OBJ-6",
                base_callsign: "W5OBJ",
                ssid: "6",
                lat: Decimal.new("40.0"),
                lon: Decimal.new("-100.0"),
                location: %Geo.Point{coordinates: {-100.0, 40.0}, srid: 4326},
                has_position: true,
                received_at: DateTime.shift(now, minute: offset)
              },
              flags
            )
          )
      end

      {:ok, _} =
        Repo.insert(%Packet{
          sender: "W5OBJ-6",
          base_callsign: "W5OBJ",
          ssid: "6",
          lat: Decimal.new("33.4"),
          lon: Decimal.new("-96.5"),
          location: %Geo.Point{coordinates: {-96.5, 33.4}, srid: 4326},
          has_position: true,
          received_at: DateTime.shift(now, minute: -2)
        })

      sync_stations!()
      ref = push(socket, "search_callsign", %{"query" => "W5OBJ-6"})
      assert_reply ref, :ok, %{results: [result]}

      assert result.lat == 33.4
      assert result.lon == -96.5
    end

    test "returns one row per callsign, newest first", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "W5ISP"})
      assert_reply ref, :ok, %{results: results}

      callsigns = Enum.map(results, & &1.callsign)
      assert callsigns == Enum.uniq(callsigns)

      last_seens = Enum.map(results, & &1.last_seen)
      assert last_seens == Enum.sort(last_seens, {:desc, DateTime})
    end

    test "excludes stations not heard within the search window", %{socket: socket} do
      {:ok, _stale} =
        Repo.insert(%Packet{
          sender: "W5OLD-3",
          base_callsign: "W5OLD",
          received_at: DateTime.utc_now() |> DateTime.shift(day: -3) |> DateTime.truncate(:second)
        })

      ref = push(socket, "search_callsign", %{"query" => "W5OLD"})
      assert_reply ref, :ok, %{results: results}
      assert results == []
    end
  end

  # Direct Repo.insert calls bypass the ingest writer, which maintains
  # `stations`; callsign search reads it, so replay every stored packet.
  defp sync_stations! do
    Packet
    |> Repo.all()
    |> Enum.map(&Map.take(&1, [:sender, :base_callsign, :received_at, :lat, :lon, :has_weather, :is_object, :is_item]))
    |> Aprsme.Packets.upsert_stations()
  end

  defp drain_traced_calls(acc) do
    receive do
      {:trace, _pid, :call, {mod, fun, _args}} -> drain_traced_calls([{mod, fun} | acc])
    after
      0 -> Enum.reverse(acc)
    end
  end

  describe "subscribe_callsign" do
    test "subscribes to callsign successfully", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})

      assert_reply ref, :ok, %{callsign: callsign, message: message}
      assert callsign == "W5ISP-9"
      assert message == "Subscribed to callsign updates"
    end

    test "the live subscription exists before history is loaded, so no packet falls in the gap", %{socket: socket} do
      # Trace the channel process: SpatialPubSub registration must happen before
      # the history query, not after it.
      # Patterns only attach to loaded modules.
      Code.ensure_loaded!(Aprsme.Packets)
      Code.ensure_loaded!(SpatialPubSub)
      :erlang.trace_pattern({SpatialPubSub, :register_unbounded, 1}, true, [:local])
      :erlang.trace_pattern({Aprsme.Packets, :get_callsign_history, 3}, true, [:local])
      :erlang.trace(socket.channel_pid, true, [:call, {:tracer, self()}])

      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, %{callsign: "W5ISP-9"}

      :erlang.trace(socket.channel_pid, false, [:call])

      # Messages from one traced process arrive in the order the calls happened.
      order = drain_traced_calls([])

      assert order == [{SpatialPubSub, :register_unbounded}, {Aprsme.Packets, :get_callsign_history}]
    end

    test "subscribes with custom hours_back", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9", "hours_back" => 48})

      assert_reply ref, :ok, %{callsign: "W5ISP-9"}
    end

    test "limits hours_back to maximum of 168", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9", "hours_back" => 200})

      assert_reply ref, :ok, %{callsign: "W5ISP-9"}
      # Should not crash even with hours_back > 168
    end

    test "accepts string hours_back values", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9", "hours_back" => "24"})

      assert_reply ref, :ok, %{callsign: "W5ISP-9"}
    end

    test "normalizes callsign to uppercase", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "w5isp-9"})

      assert_reply ref, :ok, %{callsign: callsign}
      assert callsign == "W5ISP-9"
    end

    test "subscribes with wildcard pattern", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP*"})

      assert_reply ref, :ok, %{callsign: "W5ISP*"}
    end

    test "subscribes with a bare callsign prefix", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP"})

      assert_reply ref, :ok, %{callsign: "W5ISP"}
    end

    test "rejects empty, bare, leading, interior and prefixless wildcard patterns", %{socket: socket} do
      for pattern <- ["", "*", "**", "*W5ISP", "W5*SP", "%", "W"] do
        ref = push(socket, "subscribe_callsign", %{"callsign" => pattern})
        assert_reply ref, :error, %{message: _}
      end

      # Nothing was tracked: the channel still reports no active callsign.
      ref = push(socket, "unsubscribe_callsign", %{})
      assert_reply ref, :ok, %{message: "Not tracking any callsign"}
    end

    test "history replay is capped and reports truncation via callsign_history", %{socket: socket} do
      # 1200 rows for one sender inside the 24h window, well over the
      # default 1000-row replay cap.
      now = DateTime.truncate(DateTime.utc_now(), :second)

      rows =
        for i <- 1..1200 do
          %{
            id: Ecto.UUID.generate(),
            sender: "LOTS-9",
            received_at: DateTime.shift(now, second: -i)
          }
        end

      Repo.insert_all(Packet, rows)

      ref = push(socket, "subscribe_callsign", %{"callsign" => "LOTS-9"})
      assert_reply ref, :ok, _

      assert_receive %Message{
        event: "callsign_history",
        payload: %{callsign: "LOTS-9", count: 1000, truncated: true}
      }

      assert collect_packets_count() == 1000

      # A client asking for a larger page gets the full window.
      ref = push(socket, "subscribe_callsign", %{"callsign" => "LOTS-9", "limit" => 1500})
      assert_reply ref, :ok, _

      assert_receive %Message{
        event: "callsign_history",
        payload: %{callsign: "LOTS-9", count: 1200, truncated: false}
      }

      assert collect_packets_count() == 1200
    end
  end

  describe "unsubscribe_callsign" do
    test "unsubscribes from callsign successfully", %{socket: socket} do
      # First subscribe
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      # Then unsubscribe
      ref = push(socket, "unsubscribe_callsign", %{})
      assert_reply ref, :ok, %{message: "Unsubscribed from callsign updates"}
    end

    test "returns message when not tracking", %{socket: socket} do
      ref = push(socket, "unsubscribe_callsign", %{})
      assert_reply ref, :ok, %{message: "Not tracking any callsign"}
    end
  end

  describe "streaming packets" do
    test "receives streaming packet when subscribed to bounds", %{socket: socket} do
      # Subscribe to bounds
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      # Simulate streaming packet
      packet = %{
        sender: "TEST-1",
        lat: Decimal.new("33.1"),
        lon: Decimal.new("-96.1"),
        received_at: DateTime.truncate(DateTime.utc_now(), :second)
      }

      send(socket.channel_pid, {:spatial_packet, packet})

      # Should receive the packet
      pushed_packet = assert_packet_pushed("TEST-1")
      assert pushed_packet.callsign == "TEST-1"
    end

    test "filters streaming packet by tracked callsign", %{socket: socket} do
      # Subscribe to callsign
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      # No mailbox drain needed: the assertions below match on the callsign this
      # test sends, so a historical or foreign push cannot be mistaken for it.

      # Simulate matching packet
      packet1 = %{
        sender: "W5ISP-9",
        lat: Decimal.new("33.1"),
        lon: Decimal.new("-96.1"),
        received_at: DateTime.truncate(DateTime.utc_now(), :second)
      }

      send(socket.channel_pid, {:spatial_packet, packet1})

      # Should receive the packet
      pushed_packet = assert_packet_pushed("W5ISP-9")
      assert pushed_packet.callsign == "W5ISP-9"

      # Simulate non-matching packet
      packet2 = %{
        sender: "K5GVL-10",
        lat: Decimal.new("33.1"),
        lon: Decimal.new("-96.1"),
        received_at: DateTime.truncate(DateTime.utc_now(), :second)
      }

      send(socket.channel_pid, {:spatial_packet, packet2})

      # Should NOT receive the packet
      refute_packet_pushed(socket, "K5GVL-10")
    end

    test "receives live postgres packets after subscribing by callsign only", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      packet = %{
        "sender" => "W5ISP-9",
        "lat" => 33.1,
        "lon" => -96.1,
        "received_at" => DateTime.truncate(DateTime.utc_now(), :second)
      }

      send(socket.channel_pid, {:spatial_packet, packet})

      pushed_packet = assert_packet_pushed("W5ISP-9")
      assert pushed_packet.callsign == "W5ISP-9"
    end

    test "wildcard callsign matches multiple SSIDs", %{socket: socket} do
      # Subscribe to wildcard
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP*"})
      assert_reply ref, :ok, _

      # Simulate packets with different SSIDs
      for ssid <- ["-1", "-9", "-15"] do
        packet = %{
          sender: "W5ISP#{ssid}",
          lat: Decimal.new("33.1"),
          lon: Decimal.new("-96.1"),
          received_at: DateTime.truncate(DateTime.utc_now(), :second)
        }

        send(socket.channel_pid, {:spatial_packet, packet})

        # Should receive all W5ISP-* packets
        pushed_packet = assert_packet_pushed("W5ISP#{ssid}")
        assert String.starts_with?(pushed_packet.callsign, "W5ISP")
      end
    end

    test "subscribing to callsign replaces the bounds subscription", %{socket: socket} do
      # Subscribe to bounds
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      # Tracking a callsign is an unbounded subscription that replaces the
      # bounded viewport: a socket holds at most one registration.
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      # A packet within the old bounds but NOT matching the tracked callsign is
      # no longer delivered because the bounds subscription was released.
      packet = %{
        sender: "K5GVL-10",
        lat: Decimal.new("33.1"),
        lon: Decimal.new("-96.1"),
        received_at: DateTime.truncate(DateTime.utc_now(), :second)
      }

      send(socket.channel_pid, {:spatial_packet, packet})

      refute_packet_pushed(socket, "K5GVL-10")
    end

    test "subscribing to bounds twice delivers a streaming packet exactly once", %{socket: socket} do
      bounds = %{
        "north" => 33.2,
        "south" => 33.0,
        "east" => -96.0,
        "west" => -96.2
      }

      ref = push(socket, "subscribe_bounds", bounds)
      assert_reply ref, :ok, _

      ref = push(socket, "subscribe_bounds", bounds)
      assert_reply ref, :ok, _

      packet = %{
        sender: "DUP-1",
        lat: Decimal.new("33.1"),
        lon: Decimal.new("-96.1"),
        received_at: DateTime.truncate(DateTime.utc_now(), :second)
      }

      send(socket.channel_pid, {:spatial_packet, packet})

      pushed_packet = assert_packet_pushed("DUP-1")
      assert pushed_packet.callsign == "DUP-1"

      refute_packet_pushed(socket, "DUP-1")
    end
  end

  describe "packet data format" do
    test "builds mobile packet with all fields", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      packet = %{
        id: "test-id",
        sender: "W5ISP-9",
        lat: Decimal.new("33.1225"),
        lon: Decimal.new("-96.124"),
        received_at: DateTime.truncate(DateTime.utc_now(), :second),
        symbol_table_id: "/",
        symbol_code: ">",
        comment: "Test comment",
        altitude: 150,
        speed: 45,
        course: 180,
        path: "WIDE1-1,WIDE2-1"
      }

      send(socket.channel_pid, {:spatial_packet, packet})

      pushed_packet = assert_packet_pushed("W5ISP-9")
      assert pushed_packet.id == "test-id"
      assert pushed_packet.callsign == "W5ISP-9"
      assert pushed_packet.lat == 33.1225
      assert pushed_packet.lng == -96.124
      assert pushed_packet.symbol_table_id == "/"
      assert pushed_packet.symbol_code == ">"
      assert pushed_packet.comment == "Test comment"
      assert pushed_packet.altitude == 150
      assert pushed_packet.speed == 45
      assert pushed_packet.course == 180
      assert pushed_packet.path == "WIDE1-1,WIDE2-1"
      assert byte_size(pushed_packet.timestamp) > 0
    end

    test "omits nil fields from packet data", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      packet = %{
        id: "test-id",
        sender: "W5ISP-9",
        lat: Decimal.new("33.1225"),
        lon: Decimal.new("-96.124"),
        received_at: DateTime.truncate(DateTime.utc_now(), :second),
        symbol_table_id: "/",
        symbol_code: ">",
        comment: nil,
        altitude: nil,
        speed: nil,
        course: nil,
        path: nil
      }

      send(socket.channel_pid, {:spatial_packet, packet})

      pushed_packet = assert_packet_pushed("W5ISP-9")
      refute Map.has_key?(pushed_packet, :comment)
      refute Map.has_key?(pushed_packet, :altitude)
      refute Map.has_key?(pushed_packet, :speed)
      refute Map.has_key?(pushed_packet, :course)
      refute Map.has_key?(pushed_packet, :path)
    end
  end

  describe "subscribe_bounds with historical options" do
    test "accepts string limit and hours_back values", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2,
          "limit" => "10",
          "hours_back" => "2"
        })

      assert_reply ref, :ok, %{message: "Subscribed to packet stream"}
    end
  end

  describe "packet data type conversions" do
    setup %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _
      :ok
    end

    test "converts integer and binary coordinates to floats, handles NaiveDateTime timestamps",
         %{socket: socket} do
      # Covers to_float(integer), to_float(binary), and format_timestamp(NaiveDateTime).
      {:ok, naive} = NaiveDateTime.new(2026, 1, 1, 12, 0, 0)

      packet = %{
        id: "mixed-1",
        sender: "TYP-1",
        lat: 33,
        lon: "-96.5",
        received_at: naive,
        symbol_table_id: "/",
        symbol_code: ">"
      }

      send(socket.channel_pid, {:spatial_packet, packet})

      pushed = assert_packet_pushed("TYP-1")
      assert pushed.lat == 33.0
      assert pushed.lng == -96.5
      # NaiveDateTime format_timestamp converts to ISO8601.
      assert byte_size(pushed.timestamp) > 0
    end

    test "nil and unparseable coordinates get dropped from the payload", %{socket: socket} do
      packet = %{
        id: "nil-1",
        sender: "TYP-2",
        # nil coordinates → to_float(nil) returns nil and the field is rejected.
        lat: nil,
        lon: nil,
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: ">"
      }

      send(socket.channel_pid, {:spatial_packet, packet})

      # Packet still pushes but lat/lng are missing (nil fields get stripped).
      pushed = assert_packet_pushed("TYP-2")
      refute Map.has_key?(pushed, :lat)
      refute Map.has_key?(pushed, :lng)
    end
  end

  describe "handle_info catch-all and spatial_packet path" do
    test "unknown messages push nothing and leave the channel serving real packets", %{socket: socket} do
      # Hits the `def handle_info(_message, socket)` catch-all clause.
      send(socket.channel_pid, :totally_unrelated_message)
      send(socket.channel_pid, :another_unknown)

      # :sys.get_state/1 is a call, so it queues behind both messages and
      # returns only once the channel has handled them — no sleep needed.
      _ = :sys.get_state(socket.channel_pid)
      refute_received %Message{event: "packet"}

      # The catch-all must be inert, not merely quiet: a real packet arriving
      # on an active subscription afterwards is still built and pushed.
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      send(
        socket.channel_pid,
        {:spatial_packet,
         %{
           sender: "AFTER-1",
           lat: 33.0,
           lon: -96.5,
           received_at: DateTime.truncate(DateTime.utc_now(), :second)
         }}
      )

      assert assert_packet_pushed("AFTER-1").lat == 33.0
    end

    test "spatial_packet without tracked callsign pushes packet to client", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      packet = %{
        id: "pg-1",
        sender: "PGTEST-1",
        lat: 33.0,
        lon: -96.5,
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: ">"
      }

      send(socket.channel_pid, {:spatial_packet, packet})
      pushed = assert_packet_pushed("PGTEST-1")
      assert pushed.lat == 33.0
    end
  end

  describe "postgres_packet path: positionless packets reach callsign subscribers" do
    test "delivers a positionless packet for the tracked callsign live", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "WX1"})
      assert_reply ref, :ok, _

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet, %{sender: "WX1", data_type: "status", received_at: DateTime.utc_now()}}
      )

      assert_packet_pushed("WX1")
    end

    test "delivers positionless packets from SSID variants of a tracked base callsign", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "WX5"})
      assert_reply ref, :ok, _

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet, %{sender: "WX5-9", data_type: "message", received_at: DateTime.utc_now()}}
      )

      assert_packet_pushed("WX5-9")
    end

    test "a positioned packet on the all-packets topic is not pushed again", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "WX2"})
      assert_reply ref, :ok, _

      # Positioned packets already arrive as :spatial_packet through the
      # unbounded registration; the topic copy must not produce a second push.
      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet, %{sender: "WX2", lat: 33.0, lon: -96.5, received_at: DateTime.utc_now()}}
      )

      refute_packet_pushed(socket, "WX2")
    end

    test "positionless packets for other callsigns are filtered", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "WX4"})
      assert_reply ref, :ok, _

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet, %{sender: "OTHER1", data_type: "status", received_at: DateTime.utc_now()}}
      )

      refute_packet_pushed(socket, "OTHER1")
    end

    test "positionless packets stop after unsubscribe_callsign", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "WX3"})
      assert_reply ref, :ok, _

      ref = push(socket, "unsubscribe_callsign", %{})
      assert_reply ref, :ok, _

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet, %{sender: "WX3", data_type: "status", received_at: DateTime.utc_now()}}
      )

      refute_packet_pushed(socket, "WX3")
    end
  end

  describe "handle_in catch-all: malformed frames" do
    test "an unknown event replies with an error instead of crashing", %{socket: socket} do
      ref = push(socket, "not_a_real_event", %{"whatever" => 1})

      assert_reply ref, :error, %{message: message}
      assert message =~ "Unsupported event"

      # The channel survived: a subsequent known event is still served.
      ref2 = push(socket, "unsubscribe", %{})
      assert_reply ref2, :ok, %{message: "Not subscribed"}
    end

    test "subscribe_bounds with a missing key replies with an error", %{socket: socket} do
      ref = push(socket, "subscribe_bounds", %{"north" => 33.2, "south" => 33.0})

      assert_reply ref, :error, %{message: message}
      assert message =~ "Unsupported event"
    end

    test "subscribe_bounds with an empty payload replies with an error", %{socket: socket} do
      ref = push(socket, "subscribe_bounds", %{})

      assert_reply ref, :error, %{message: message}
      assert message =~ "Unsupported event"
    end

    test "search_callsign with a non-binary query replies with an error", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => 42})

      assert_reply ref, :error, %{message: message}
      assert message =~ "Unsupported event"
    end

    test "subscribe_callsign with a non-binary callsign replies with an error", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => ["W5ISP"]})

      assert_reply ref, :error, %{message: message}
      assert message =~ "Unsupported event"
    end
  end

  # The unsubscribe budget (120 releases per 60s, keyed on the socket) is
  # charged only when a frame has something to release; idle frames are free.
  describe "unsubscribe rate limiting" do
    setup :avoid_rate_window_rollover

    test "idle unsubscribe frames are free and leave the budget for a real one", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      ref = push(socket, "unsubscribe", %{})
      assert_reply ref, :ok, %{message: "Unsubscribed from packet stream"}

      # Far more idle retries than @unsubscribe_limit: none may be refused.
      for _ <- 1..150 do
        ref = push(socket, "unsubscribe", %{})
        assert_reply ref, :ok, %{message: "Not subscribed"}
      end

      # The spam above must not have spent the allowance a real release needs.
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      ref = push(socket, "unsubscribe", %{})
      assert_reply ref, :ok, %{message: "Unsubscribed from packet stream"}
    end

    test "idle unsubscribe_callsign frames are free and leave the budget for a real one", %{socket: socket} do
      for _ <- 1..150 do
        ref = push(socket, "unsubscribe_callsign", %{})
        assert_reply ref, :ok, %{message: "Not tracking any callsign"}
      end

      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP"})
      assert_reply ref, :ok, _

      ref = push(socket, "unsubscribe_callsign", %{})
      assert_reply ref, :ok, %{message: "Unsubscribed from callsign updates"}
    end

    test "a real unsubscribe is refused once the per-socket bucket is exhausted", %{socket: socket} do
      exhaust_rate_limit("unsubscribe", socket)

      # Idle frames stay free even with a full bucket.
      ref = push(socket, "unsubscribe", %{})
      assert_reply ref, :ok, %{message: "Not subscribed"}

      # The real release pays — and is refused.
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      refused = push(socket, "unsubscribe", %{})
      assert_reply refused, :error, %{message: message}
      assert message =~ "Rate limit exceeded"
    end

    test "a real unsubscribe_callsign is refused once the per-socket bucket is exhausted", %{
      socket: socket
    } do
      exhaust_rate_limit("unsubscribe_callsign", socket)

      ref = push(socket, "unsubscribe_callsign", %{})
      assert_reply ref, :ok, %{message: "Not tracking any callsign"}

      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP"})
      assert_reply ref, :ok, _

      refused = push(socket, "unsubscribe_callsign", %{})
      assert_reply refused, :error, %{message: message}
      assert message =~ "Rate limit exceeded"
    end
  end

  describe "type-conversion helper edge cases" do
    setup %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 34.0,
          "south" => 32.0,
          "east" => -96.0,
          "west" => -98.0
        })

      assert_reply ref, :ok, _
      :ok
    end

    test "to_float handles Decimal lat/lon values", %{socket: socket} do
      packet = %{
        id: "dec-1",
        sender: "DEC-1",
        lat: Decimal.new("33.0"),
        lon: Decimal.new("-96.5"),
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: ">"
      }

      send(socket.channel_pid, {:spatial_packet, packet})
      pushed = assert_packet_pushed("DEC-1")
      assert pushed.lat == 33.0
      assert pushed.lng == -96.5
    end

    test "to_float drops un-castable atom coords", %{socket: socket} do
      packet = %{
        id: "atom-1",
        sender: "ATM-1",
        lat: :not_a_number,
        lon: :still_not,
        received_at: DateTime.utc_now(),
        symbol_table_id: "/",
        symbol_code: ">"
      }

      send(socket.channel_pid, {:spatial_packet, packet})
      pushed = assert_packet_pushed("ATM-1")
      refute Map.has_key?(pushed, :lat)
      refute Map.has_key?(pushed, :lng)
    end

    test "format_timestamp returns nil for unsupported value types", %{socket: socket} do
      packet = %{
        id: "ts-1",
        sender: "TS-1",
        lat: 33.0,
        lon: -96.0,
        # Non-DateTime/NaiveDateTime/nil — format_timestamp(_) → nil → field stripped.
        received_at: 12_345,
        symbol_table_id: "/",
        symbol_code: ">"
      }

      send(socket.channel_pid, {:spatial_packet, packet})
      pushed = assert_packet_pushed("TS-1")
      refute Map.has_key?(pushed, :timestamp)
    end
  end

  describe "subscribe_bounds limit and hours_back parsing" do
    test "ensure_integer parses string limit and hours_back from payload", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 34.0,
          "south" => 32.0,
          "east" => -95.0,
          "west" => -97.0,
          "limit" => "42",
          "hours_back" => "2"
        })

      assert_reply ref, :ok, _
    end

    test "ensure_integer falls back to default for unparseable limit/hours_back", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 34.0,
          "south" => 32.0,
          "east" => -95.0,
          "west" => -97.0,
          "limit" => "not-a-number",
          "hours_back" => :atom
        })

      # Defaults kick in; the call should still succeed.
      assert_reply ref, :ok, _
    end
  end

  describe "rate limiting" do
    setup :avoid_rate_window_rollover

    setup %{socket: socket} do
      # Subscribe and wait for historical batch pushes, then drain the mailbox
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      # Drain any historical packet pushes
      drain_mailbox()

      :ok
    end

    test "subscribe_bounds is rate-limited after repeated calls", %{socket: socket} do
      # Call subscribe_bounds many times with different bounds — each call re-subscribes
      bounds = %{"north" => 33.2, "south" => 33.0, "east" => -96.0, "west" => -96.2}

      results =
        Enum.map(1..35, fn i ->
          bounds = Map.put(bounds, "north", 33.0 + i * 0.01)
          ref = push(socket, "subscribe_bounds", bounds)
          assert_reply ref, status, _
          status
        end)

      # At least some requests should be denied
      assert :error in results
    end

    test "re-joining on the same websocket does not reset the budget", %{socket: socket} do
      exhaust_rate_limit("update_bounds", socket)

      # A fresh phx_join replaces the channel process but keeps the transport,
      # so the exhausted bucket must still apply to the new channel.
      Process.unlink(socket.channel_pid)
      ref = leave(socket)
      assert_reply ref, :ok

      {:ok, _, rejoined} = subscribe_and_join(socket, "mobile:packets", %{})
      assert rejoined.channel_pid != socket.channel_pid
      assert rejoined.transport_pid == socket.transport_pid

      ref =
        push(rejoined, "update_bounds", %{
          "north" => 33.3,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :error, %{message: message, retry_after_ms: retry_after}
      assert message =~ "Rate limit exceeded"
      assert retry_after > 0
    end

    test "a second socket from the same IP gets its own per-socket budget", %{socket: socket, peer_ip: peer_ip} do
      exhaust_rate_limit("update_bounds", socket)

      other = join_from(peer_ip)
      ref = push(other, "subscribe_bounds", %{"north" => 33.2, "south" => 33.0, "east" => -96.0, "west" => -96.2})
      assert_reply ref, :ok, _

      ref = push(other, "update_bounds", %{"north" => 33.3, "south" => 33.0, "east" => -96.0, "west" => -96.2})
      assert_reply ref, :ok, _
    end

    test "fresh sockets from one IP cannot exceed the per-IP aggregate", %{socket: socket, peer_ip: peer_ip} do
      # Spending the per-IP ceiling (4x the per-socket limit) through the
      # aggregate bucket denies a brand-new socket from the same address even
      # though its own per-socket bucket is untouched.
      for _ <- 1..120 do
        {:allow, _} = Aprsme.RateLimiter.hit({:ip, peer_ip, "search_callsign"}, 60_000, 120)
      end

      ref = push(socket, "search_callsign", %{"query" => "W5ISP"})
      assert_reply ref, :error, %{message: message, retry_after_ms: retry_after}
      assert message =~ "Rate limit exceeded"
      assert retry_after > 0

      other = join_from(peer_ip)
      ref = push(other, "search_callsign", %{"query" => "W5ISP"})
      assert_reply ref, :error, %{message: "Rate limit exceeded; retry later"}

      # A different source address is unaffected.
      elsewhere = join_from(unique_peer_address())
      ref = push(elsewhere, "search_callsign", %{"query" => "W5ISP"})
      assert_reply ref, :ok, _
    end

    test "the per-IP aggregate allows 4x the per-socket limit across sockets", %{peer_ip: peer_ip} do
      sockets = for _ <- 1..5, do: join_from(peer_ip)

      statuses =
        for s <- sockets, _ <- 1..30 do
          ref = push(s, "search_callsign", %{"query" => "W5ISP"})
          assert_reply ref, status, _
          status
        end

      # The setup socket shares the IP but has made no calls, so the five new
      # sockets get exactly 120 allowed searches between them.
      assert Enum.count(statuses, &(&1 == :ok)) == 120
      assert Enum.count(statuses, &(&1 == :error)) == 30
    end

    test "search_callsign is rate-limited after repeated calls", %{socket: socket} do
      results =
        Enum.map(1..35, fn _i ->
          ref = push(socket, "search_callsign", %{"query" => "W5ISP"})
          assert_reply ref, status, _
          status
        end)

      assert :error in results
    end

    test "subscribe_callsign is rate-limited after repeated calls", %{socket: socket} do
      results =
        Enum.map(1..35, fn i ->
          ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-#{i}"})
          assert_reply ref, status, _
          status
        end)

      assert :error in results
    end
  end

  defp drain_mailbox do
    receive do
      _ -> drain_mailbox()
    after
      50 -> :ok
    end
  end

  # The channel's limiter key is {transport_pid, op} with the unsubscribe
  # buckets at 120 releases per 60s (MobileChannel). Charging the bucket
  # directly lets a test reach the denial edge in one frame instead of 121
  # subscription round-trips, which pure pushes cannot reach anyway:
  # re-arming a subscription costs a subscribe_bounds token (30/60s per
  # socket).
  defp exhaust_rate_limit(op, socket) do
    key = {socket.transport_pid, op}

    for _ <- 1..120 do
      {:allow, _} = Aprsme.RateLimiter.hit(key, 60_000, 120)
    end

    :ok
  end

  # Aprsme.SpatialPubSub is a VM-wide bus, so a channel subscribed to bounds
  # also receives positioned packets broadcast by any concurrently running test
  # whose coordinates fall inside those bounds. These tests deliver their own
  # packet straight to the channel pid, so match on the callsign they sent
  # rather than taking whichever "packet" push arrives first — a selective
  # receive skips foreign pushes instead of mistaking one for the expected one.
  defp assert_packet_pushed(callsign) do
    assert_receive %Message{event: "packet", payload: %{callsign: ^callsign} = payload}
    payload
  end

  # Sums the `count` field across all pending "packets" batch events in the
  # mailbox. History replays arrive before anything else can push, so the
  # mailbox holds exactly the replay once it is drained.
  defp collect_packets_count(acc \\ 0) do
    receive do
      %Message{event: "packets", payload: %{count: n}} -> collect_packets_count(acc + n)
    after
      0 -> acc
    end
  end

  describe "object and item packet callsign consistency" do
    setup do
      {:ok, packet} =
        Repo.insert(%Packet{
          sender: "W5XYZ-10",
          base_callsign: "W5XYZ",
          ssid: "10",
          object_name: "EL-12345",
          is_object: true,
          lat: Decimal.new("33.1"),
          lon: Decimal.new("-96.1"),
          location: %Geo.Point{coordinates: {-96.1, 33.1}, srid: 4326},
          has_position: true,
          received_at: DateTime.truncate(DateTime.utc_now(), :second),
          symbol_table_id: "/",
          symbol_code: ">"
        })

      %{object_packet: packet}
    end

    test "live and history payloads agree on callsign and object_name", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => 33.2,
          "south" => 33.0,
          "east" => -96.0,
          "west" => -96.2
        })

      assert_reply ref, :ok, _

      assert_receive %Message{event: "packets", payload: %{packets: packets}}
      assert history_entry = Enum.find(packets, &(&1.object_name == "EL-12345"))
      assert history_entry.callsign == "W5XYZ-10"

      send(socket.channel_pid, {:spatial_packet, object_broadcast_payload()})

      live = assert_packet_pushed("W5XYZ-10")
      assert live.callsign == history_entry.callsign
      assert live.object_name == "EL-12345"
      assert live.sender == "EL-12345"
    end

    test "subscribe_callsign with an SSID delivers that station's object packets live", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5XYZ-10"})
      assert_reply ref, :ok, %{callsign: "W5XYZ-10"}

      send(socket.channel_pid, {:spatial_packet, object_broadcast_payload()})

      live = assert_packet_pushed("W5XYZ-10")
      assert live.callsign == "W5XYZ-10"
      assert live.object_name == "EL-12345"
    end
  end

  defp refute_packet_pushed(socket, callsign) do
    _ = :sys.get_state(socket.channel_pid)
    refute_received %Message{event: "packet", payload: %{callsign: ^callsign}}
  end

  # Build the broadcast payload through PacketIngest.prepare/1 so the test
  # exercises the real build_broadcast_info/2: :sender is the display name,
  # :original_sender the originating station as stored in the history row.
  defp object_broadcast_payload do
    info = ";EL-12345 *192200z3306.00N/09606.00W>Test"

    {_insert_attrs, %{payload: payload}} =
      PacketIngest.prepare(%{
        sender: "W5XYZ-10",
        base_callsign: "W5XYZ",
        ssid: "10",
        data_type: "object",
        lat: 33.1,
        lon: -96.1,
        information_field: info,
        raw_packet: "W5XYZ-10>APRS:" <> info,
        received_at: DateTime.truncate(DateTime.utc_now(), :second)
      })

    payload
  end

  defp channel_assigns(socket), do: :sys.get_state(socket.channel_pid).assigns

  defp with_assigns(socket, extra), do: %{socket | assigns: Map.merge(socket.assigns, Map.new(extra))}

  defp unique_client_id(prefix), do: "#{prefix}_#{System.unique_integer([:positive])}"

  @valid_bounds %{"north" => 33.2, "south" => 33.0, "east" => -96.0, "west" => -96.2}

  describe "search_callsign truncation boundary" do
    test "a result set that exactly fills the limit is not truncated", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "W5ISP", "limit" => 2})

      assert_reply ref, :ok, %{count: 2, truncated: false}
    end

    test "a result set larger than the limit is truncated", %{socket: socket} do
      ref = push(socket, "search_callsign", %{"query" => "W5ISP", "limit" => 1})

      assert_reply ref, :ok, %{count: 1, truncated: true}
    end
  end

  describe "bounds coordinate parsing" do
    test "numeric strings are trimmed and parsed to floats", %{socket: socket} do
      ref =
        push(socket, "subscribe_bounds", %{
          "north" => "33.2",
          "south" => " 33.0 ",
          "east" => "-96.0",
          "west" => "-96.2"
        })

      assert_reply ref, :ok, %{bounds: %{north: 33.2, south: 33.0, east: -96.0, west: -96.2}}
    end

    test "an integer of exactly 1.0e15 is converted and fails the latitude range check", %{socket: socket} do
      ref = push(socket, "subscribe_bounds", %{@valid_bounds | "north" => 1_000_000_000_000_000})

      assert_reply ref, :error, %{message: "Latitude must be between -90 and 90"}
    end

    test "an integer just above 1.0e15 is rejected as non-numeric", %{socket: socket} do
      ref = push(socket, "subscribe_bounds", %{@valid_bounds | "north" => 1_000_000_000_000_001})

      assert_reply ref, :error, %{message: "All bounds must be numeric"}
    end
  end

  describe "subscribe_callsign prefix length boundary" do
    test "a prefix of exactly 2 characters is accepted", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5"})

      assert_reply ref, :ok, %{callsign: "W5"}
    end

    test "a prefix of 1 character is rejected", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W"})

      assert_reply ref, :error, %{message: "Callsign must start with at least 2 characters"}
    end
  end

  describe "registration lifecycle" do
    test "unsubscribe releases the viewport registration and clears the channel state", %{socket: socket} do
      ref = push(socket, "subscribe_bounds", @valid_bounds)
      assert_reply ref, :ok, _

      client_id = channel_assigns(socket).client_id
      assert SpatialPubSub.registered?(client_id)

      ref = push(socket, "unsubscribe", %{})
      assert_reply ref, :ok, %{message: "Unsubscribed from packet stream"}

      assigns = channel_assigns(socket)
      assert assigns.client_id == nil
      assert assigns.subscribed == false
      assert assigns.bounds == nil
      refute SpatialPubSub.registered?(client_id)
    end

    test "re-subscribing a callsign keeps its existing registration", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _
      first_id = channel_assigns(socket).callsign_client_id

      ref = push(socket, "subscribe_callsign", %{"callsign" => "W5ISP-9"})
      assert_reply ref, :ok, _

      assert channel_assigns(socket).callsign_client_id == first_id
      assert SpatialPubSub.registered?(first_id)
    end

    test "a socket with no subscription ignores spatial packets", %{socket: socket} do
      packet = %{sender: "IDLE-1", lat: 33.0, lon: -96.5, received_at: DateTime.truncate(DateTime.utc_now(), :second)}

      send(socket.channel_pid, {:spatial_packet, packet})

      refute_packet_pushed(socket, "IDLE-1")
    end
  end

  # :sys.get_state/1 is a call, so it queues behind the {:spatial_packet, _}
  # message just sent: once it returns the channel has already decided whether
  # to push, and refute_received needs no timing window to be meaningful.

  describe "all-packets topic membership while tracking a callsign" do
    defp broadcast_positionless(sender) do
      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet, %{sender: sender, data_type: "status", received_at: DateTime.utc_now()}}
      )
    end

    test "tracking twice joins the topic once, so a packet is delivered once", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "WXD"})
      assert_reply ref, :ok, _
      ref = push(socket, "subscribe_callsign", %{"callsign" => "WXD"})
      assert_reply ref, :ok, _
      assert channel_assigns(socket).callsign_feed_subscribed == true

      broadcast_positionless("WXD-1")
      _ = :sys.get_state(socket.channel_pid)

      assert_received %Message{event: "packet", payload: %{callsign: "WXD-1"}}
      refute_received %Message{event: "packet", payload: %{callsign: "WXD-1"}}
    end

    test "unsubscribe_callsign leaves the topic and a later subscribe rejoins it", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "WXE"})
      assert_reply ref, :ok, _
      ref = push(socket, "unsubscribe_callsign", %{})
      assert_reply ref, :ok, _
      assert channel_assigns(socket).callsign_feed_subscribed == false

      ref = push(socket, "subscribe_callsign", %{"callsign" => "WXE"})
      assert_reply ref, :ok, _

      broadcast_positionless("WXE-1")
      assert_packet_pushed("WXE-1")
    end

    test "a packet with only one coordinate is delivered as positionless", %{socket: socket} do
      ref = push(socket, "subscribe_callsign", %{"callsign" => "WXF"})
      assert_reply ref, :ok, _
      now = DateTime.utc_now()

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet, %{sender: "WXF-1", lat: 33.0, lon: nil, received_at: now}}
      )

      Phoenix.PubSub.broadcast(
        Aprsme.PubSub,
        "postgres:aprsme_packets",
        {:postgres_packet, %{sender: "WXF-2", lat: nil, lon: -96.5, received_at: now}}
      )

      assert_packet_pushed("WXF-1")
      assert_packet_pushed("WXF-2")
    end
  end

  describe "unmatched event telemetry" do
    test "reports a map payload as type map", %{socket: socket} do
      test_pid = self()
      channel_pid = socket.channel_pid
      handler_id = "mobile-unmatched-#{System.unique_integer([:positive])}"

      :ok =
        :telemetry.attach(
          handler_id,
          [:aprsme, :payload, :rejected],
          fn _event, _measurements, metadata, _config ->
            if self() == channel_pid, do: send(test_pid, {:rejected, metadata})
          end,
          nil
        )

      on_exit(fn -> :telemetry.detach(handler_id) end)

      ref = push(socket, "no_such_event", %{"a" => 1})
      assert_reply ref, :error, _

      assert_received {:rejected, %{reason: "unmatched_event", payload_type: "map"}}
    end
  end

  # These tests call the channel callbacks directly with the joined socket, so
  # the SpatialPubSub registrations they create belong to the test process
  # (cleaned up by SpatialPubSub's monitor on exit) and the restore timers
  # deliver to the test mailbox instead of the shared SpatialPubSub being killed.
  describe "SpatialPubSub :DOWN handling" do
    test "a :DOWN from an unrelated process changes nothing", %{socket: socket} do
      assert {:noreply, ^socket} = MobileChannel.handle_info({:DOWN, make_ref(), :process, self(), :normal}, socket)
    end

    test "a :DOWN from the monitored SpatialPubSub clears the pid and arms the first retry", %{socket: socket} do
      pid = socket.assigns.spatial_pubsub_pid

      log =
        capture_log(fn ->
          assert {:noreply, restarted} = MobileChannel.handle_info({:DOWN, make_ref(), :process, pid, :killed}, socket)

          assert restarted.assigns.spatial_pubsub_pid == nil
          assert restarted.assigns.spatial_restore_attempts == 1
          assert is_reference(restarted.assigns.spatial_restore_timer)
        end)

      refute log =~ "retrying"
      assert_receive :restore_spatial_registration, 1_000
    end
  end

  describe "restoring the SpatialPubSub registration" do
    test "re-monitors SpatialPubSub and resets the attempt counter when nothing is registered", %{socket: socket} do
      stale =
        with_assigns(socket, spatial_pubsub_pid: nil, spatial_restore_timer: make_ref(), spatial_restore_attempts: 3)

      assert {:noreply, restored} = MobileChannel.handle_info(:restore_spatial_registration, stale)

      assert restored.assigns.spatial_pubsub_pid == Process.whereis(SpatialPubSub)
      assert restored.assigns.spatial_restore_timer == nil
      assert restored.assigns.spatial_restore_attempts == 0
    end

    test "re-registers an active callsign subscription", %{socket: socket} do
      client_id = unique_client_id("restore_callsign")
      refute SpatialPubSub.registered?(client_id)

      tracking =
        with_assigns(socket,
          callsign_subscription_active: true,
          callsign_client_id: client_id,
          spatial_restore_attempts: 2
        )

      assert {:noreply, restored} = MobileChannel.handle_info(:restore_spatial_registration, tracking)

      assert SpatialPubSub.registered?(client_id)
      assert restored.assigns.spatial_restore_attempts == 0
    end

    test "re-registers a bounds subscription", %{socket: socket} do
      client_id = unique_client_id("restore_bounds")
      refute SpatialPubSub.registered?(client_id)

      bounded =
        with_assigns(socket,
          subscribed: true,
          client_id: client_id,
          bounds: %{north: 33.2, south: 33.0, east: -96.0, west: -96.2},
          spatial_restore_attempts: 2
        )

      assert {:noreply, restored} = MobileChannel.handle_info(:restore_spatial_registration, bounded)

      assert SpatialPubSub.registered?(client_id)
      assert restored.assigns.spatial_restore_attempts == 0
    end

    test "a refused re-registration with no attempts recorded arms the first retry", %{socket: socket} do
      refused = refusing_bounds_socket(socket)
      refute Map.has_key?(refused.assigns, :spatial_restore_attempts)

      log =
        capture_log(fn ->
          assert {:noreply, retrying} = MobileChannel.handle_info(:restore_spatial_registration, refused)

          assert retrying.assigns.spatial_restore_attempts == 1
          assert is_reference(retrying.assigns.spatial_restore_timer)
        end)

      assert log =~ "failed: :invalid_bounds, retrying"
      assert_receive :restore_spatial_registration, 1_000
    end

    test "a refused re-registration counts one more attempt", %{socket: socket} do
      refused = socket |> refusing_bounds_socket() |> with_assigns(spatial_restore_attempts: 2)

      assert {:noreply, retrying} = MobileChannel.handle_info(:restore_spatial_registration, refused)

      assert retrying.assigns.spatial_restore_attempts == 3
      assert is_reference(retrying.assigns.spatial_restore_timer)
      assert_receive :restore_spatial_registration, 1_000
    end

    test "the last allowed attempt (5 of 6) still arms a retry", %{socket: socket} do
      refused = socket |> refusing_bounds_socket() |> with_assigns(spatial_restore_attempts: 5)

      assert {:noreply, retrying} = MobileChannel.handle_info(:restore_spatial_registration, refused)

      assert retrying.assigns.spatial_restore_attempts == 6
      assert is_reference(retrying.assigns.spatial_restore_timer)
      assert_receive :restore_spatial_registration, 1_000
    end

    test "after 6 attempts it gives up and names the callsign client in the log", %{socket: socket} do
      refused =
        socket
        |> refusing_bounds_socket()
        |> with_assigns(spatial_restore_attempts: 6, callsign_client_id: "callsign_client_for_log")

      log =
        capture_log(fn ->
          assert {:noreply, gave_up} = MobileChannel.handle_info(:restore_spatial_registration, refused)

          assert gave_up.assigns.spatial_restore_attempts == 6
          assert gave_up.assigns.spatial_restore_timer == nil
        end)

      assert log =~ ~s(Giving up re-registering mobile client "callsign_client_for_log")
      assert log =~ "after 6 attempts"
    end

    # A bounds subscription whose stored viewport SpatialPubSub rejects, so the
    # re-register fails the way a transient refusal would.
    defp refusing_bounds_socket(socket) do
      with_assigns(socket,
        subscribed: true,
        client_id: unique_client_id("refused_bounds"),
        bounds: %{north: 10.0, south: 20.0, east: 1.0, west: 0.0},
        spatial_restore_timer: nil
      )
    end
  end

  describe "terminate" do
    test "releases a bounds registration", %{socket: socket} do
      assert {:reply, {:ok, _}, subscribed} = MobileChannel.handle_in("subscribe_bounds", @valid_bounds, socket)
      client_id = subscribed.assigns.client_id
      assert SpatialPubSub.registered?(client_id)

      assert MobileChannel.terminate(:shutdown, subscribed) == :ok

      refute SpatialPubSub.registered?(client_id)
    end

    test "releases a callsign registration", %{socket: socket} do
      assert {:reply, {:ok, _}, tracking} =
               MobileChannel.handle_in("subscribe_callsign", %{"callsign" => "W5ISP-9"}, socket)

      client_id = tracking.assigns.callsign_client_id
      assert SpatialPubSub.registered?(client_id)

      assert MobileChannel.terminate(:shutdown, tracking) == :ok

      refute SpatialPubSub.registered?(client_id)
    end

    test "returns :ok for a socket that never subscribed", %{socket: socket} do
      assert MobileChannel.terminate(:normal, socket) == :ok
    end
  end

  describe "update_bounds against an unbounded registration" do
    setup %{socket: socket} do
      client_id = unique_client_id("unbounded_viewport")
      {:ok, _topic} = SpatialPubSub.register_unbounded(client_id)
      bounds = %{north: 33.2, south: 33.0, east: -96.0, west: -96.2}

      %{
        client_id: client_id,
        bounds: bounds,
        subscribed: with_assigns(socket, subscribed: true, client_id: client_id, bounds: bounds)
      }
    end

    test "unchanged bounds reply success without asking SpatialPubSub", %{subscribed: socket, bounds: bounds} do
      assert {:reply, {:ok, %{bounds: ^bounds, message: "Bounds updated"}}, ^socket} =
               MobileChannel.handle_in("update_bounds", @valid_bounds, socket)
    end

    test "changed bounds report the SpatialPubSub refusal and log it", %{subscribed: socket, client_id: client_id} do
      payload = %{@valid_bounds | "north" => 33.3}

      log =
        capture_log(fn ->
          assert {:reply, {:error, %{message: "Failed to update bounds: unbounded_client"}}, ^socket} =
                   MobileChannel.handle_in("update_bounds", payload, socket)
        end)

      assert log =~ "Failed to update viewport for #{client_id}: :unbounded_client"
    end
  end
end
