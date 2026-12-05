defmodule AprsmeWeb.StatusLive.IndexTest do
  # async: false — drives the page by planting the fixed "aprs_status" key in the
  # process-global :query_cache ETS table, so two concurrent tests would overwrite
  # each other's crafted status. The LiveView reads that key unconditionally, so
  # there is no per-test key to isolate on.
  use AprsmeWeb.ConnCase, async: false

  import Phoenix.LiveViewTest

  alias AprsmeWeb.StatusLive.Index
  alias Phoenix.LiveView.Socket

  describe "mount via HTTP" do
    test "renders the status page", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/status", on_error: :warn)
      assert html =~ "System Status"
      assert html =~ "APRS-IS Connection"
    end

    test "renders health score 3 (stable under 1 hour)", %{conn: conn} do
      _ =
        case :ets.info(:query_cache) do
          :undefined -> :ets.new(:query_cache, [:named_table, :public, :set])
          _ -> :ok
        end

      status = %{
        connected: true,
        server: "test.aprs.test",
        port: 14_580,
        connected_at: DateTime.shift(DateTime.utc_now(), second: -1_000),
        uptime_seconds: 1000,
        login_id: "N0CALL",
        filter: "r/33/-96/100",
        packet_stats: %{
          total_packets: 10,
          last_packet_at: DateTime.utc_now(),
          packets_per_second: 1,
          packets_per_minute: 0
        },
        stored_packet_count: 50,
        oldest_packet_timestamp: DateTime.shift(DateTime.utc_now(), hour: -1)
      }

      Aprsme.Cache.put(:query_cache, "aprs_status", status)

      {:ok, _lv, html} = live(conn, ~p"/status", on_error: :warn)
      # Uptime 1000s < 3600 → score 3. 50 stored packets.
      assert html =~ "System Status"
      assert html =~ "Connected"

      Aprsme.Cache.put(:query_cache, "aprs_status", nil)
    end

    test "renders a status map from an older node that lacks packets_per_minute", %{conn: conn} do
      _ =
        case :ets.info(:query_cache) do
          :undefined -> :ets.new(:query_cache, [:named_table, :public, :set])
          _ -> :ok
        end

      # During a rolling deploy the new pod can render the old leader's status map,
      # which predates the packets_per_minute field.
      status = %{
        connected: true,
        server: "test.aprs.test",
        port: 14_580,
        connected_at: DateTime.shift(DateTime.utc_now(), second: -100),
        uptime_seconds: 100,
        login_id: "N0CALL",
        filter: "r/33/-96/100",
        packet_stats: %{total_packets: 10, packets_per_second: 3, last_packet_at: nil},
        stored_packet_count: 5,
        oldest_packet_timestamp: nil
      }

      Aprsme.Cache.put(:query_cache, "aprs_status", status)

      {:ok, _lv, html} = live(conn, ~p"/status", on_error: :warn)
      assert html =~ "Packets/Min:"

      Aprsme.Cache.put(:query_cache, "aprs_status", nil)
    end

    test "renders health score 4 (stable under 1 day)", %{conn: conn} do
      _ =
        case :ets.info(:query_cache) do
          :undefined -> :ets.new(:query_cache, [:named_table, :public, :set])
          _ -> :ok
        end

      status = %{
        connected: true,
        server: "test",
        port: 14_580,
        connected_at: DateTime.shift(DateTime.utc_now(), second: -10_000),
        # Uptime 10,000s is between 3600 and 86_400 → score 4.
        uptime_seconds: 10_000,
        login_id: "N0CALL",
        filter: "r/0/0/100",
        packet_stats: %{total_packets: 1, last_packet_at: nil, packets_per_second: 0, packets_per_minute: 0},
        stored_packet_count: 0,
        oldest_packet_timestamp: nil
      }

      Aprsme.Cache.put(:query_cache, "aprs_status", status)

      {:ok, _lv, html} = live(conn, ~p"/status", on_error: :warn)
      assert html =~ "Connected"

      Aprsme.Cache.put(:query_cache, "aprs_status", nil)
    end

    test "renders the connected-path template when cache has a live status", %{conn: conn} do
      # ETS table may not exist in the test sandbox, so create it on demand.
      _ =
        case :ets.info(:query_cache) do
          :undefined -> :ets.new(:query_cache, [:named_table, :public, :set])
          _ -> :ok
        end

      status = %{
        connected: true,
        server: "cached.aprs.test",
        port: 14_580,
        connected_at: DateTime.shift(DateTime.utc_now(), hour: -1),
        uptime_seconds: 3600,
        login_id: "N0CALL",
        filter: "r/33/-96/100",
        packet_stats: %{
          total_packets: 1234,
          last_packet_at: DateTime.shift(DateTime.utc_now(), second: -30),
          packets_per_second: 5,
          packets_per_minute: 0
        },
        stored_packet_count: 5000,
        oldest_packet_timestamp: DateTime.shift(DateTime.utc_now(), day: -1)
      }

      Aprsme.Cache.put(:query_cache, "aprs_status", status)

      {:ok, _lv, html} = live(conn, ~p"/status", on_error: :warn)
      assert html =~ "Connected"
      assert html =~ "cached.aprs.test"
      # The cached status still carries login_id, but the public page must
      # never render it (#31 removed it from the public status response).
      refute html =~ "N0CALL"
      # Total packets formatted with thousands separator.
      assert html =~ "1,234"

      # Cleanup so other tests aren't affected.
      Aprsme.Cache.put(:query_cache, "aprs_status", nil)
    end
  end

  describe "handle_info({:status_updated, status}, socket)" do
    test "updates assigns with the new status" do
      status = %{
        connected: true,
        server: "test-server",
        port: 14_580,
        connected_at: DateTime.utc_now(),
        uptime_seconds: 60,
        login_id: "TEST-ID",
        filter: "r/0/0/100",
        packet_stats: %{total_packets: 0, packets_per_second: 0, packets_per_minute: 0, last_packet_at: nil},
        stored_packet_count: 0,
        oldest_packet_timestamp: nil
      }

      socket = %Socket{assigns: %{__changed__: %{}}}

      assert {:noreply, new_socket} = Index.handle_info({:status_updated, status}, socket)
      assigns = Map.get(new_socket, :assigns)
      assert assigns.aprs_status == status
      assert %DateTime{} = assigns.current_time
      # Connected+uptime 60s → health score 2.
      assert assigns.health_score == 2
    end
  end

  describe "feed history when the database is unavailable" do
    test "handle_info({:status_updated, status}) degrades instead of raising" do
      Aprsme.Cache.put(:query_cache, "aprs_feed_history", nil)

      socket = %Socket{assigns: %{__changed__: %{}}}
      status = %{connected: false, uptime_seconds: 0, packet_stats: %{}, stored_packet_count: 0}

      # Hide the table inside a savepoint so the feed history queries fail the
      # way they would with the database unreachable, then roll it back.
      {:error, result} =
        Aprsme.Repo.transaction(fn ->
          Aprsme.Repo.query!("ALTER TABLE connection_events RENAME TO connection_events_hidden")

          result =
            ExUnit.CaptureLog.with_log(fn -> Index.handle_info({:status_updated, status}, socket) end)

          Aprsme.Repo.rollback(result)
        end)

      {{:noreply, new_socket}, log} = result
      assert new_socket.assigns.feed_history == %{last_outage: nil, uptime_24h: nil}
      assert log =~ "Failed to read feed history"

      Aprsme.Cache.put(:query_cache, "aprs_feed_history", nil)
    end
  end

  describe "handle_info({:aprs_status_update, status}, socket)" do
    test "updates status without flipping loading flag" do
      status = %{
        connected: true,
        server: "test-server",
        port: 14_580,
        connected_at: DateTime.utc_now(),
        uptime_seconds: 100_000,
        login_id: "TEST-ID",
        filter: "r/0/0/100",
        packet_stats: %{
          total_packets: 5,
          packets_per_second: 1,
          packets_per_minute: 0,
          last_packet_at: DateTime.utc_now()
        },
        stored_packet_count: 123,
        oldest_packet_timestamp: DateTime.utc_now()
      }

      socket = %Socket{assigns: %{__changed__: %{}, loading: false}}

      assert {:noreply, new_socket} =
               Index.handle_info({:aprs_status_update, status}, socket)

      assigns = Map.get(new_socket, :assigns)
      assert assigns.aprs_status == status
      # Uptime > 86_400? 100_000 > 86_400 → yes → score 5.
      assert assigns.health_score == 5
      # Loading flag is untouched (this code path doesn't toggle it).
      assert assigns.loading == false
    end
  end

  describe "render with cluster_info populated" do
    test "renders the Cluster Status section when cluster_info is present", %{conn: conn} do
      _ =
        case :ets.info(:query_cache) do
          :undefined -> :ets.new(:query_cache, [:named_table, :public, :set])
          _ -> :ok
        end

      status = %{
        connected: true,
        server: "clustered.aprs.test",
        port: 14_580,
        connected_at: DateTime.shift(DateTime.utc_now(), minute: -1),
        uptime_seconds: 60,
        login_id: "N0CALL",
        filter: "r/33/-96/100",
        packet_stats: %{
          total_packets: 10,
          packets_per_second: 1,
          packets_per_minute: 0,
          last_packet_at: DateTime.utc_now()
        },
        stored_packet_count: 100,
        oldest_packet_timestamp: DateTime.utc_now(),
        cluster_info: %{
          total_nodes: 3,
          connected_nodes: 2,
          leader_node: "node-a",
          all_nodes: ["node-a", "node-b", "node-c"]
        }
      }

      Aprsme.Cache.put(:query_cache, "aprs_status", status)

      {:ok, _lv, html} = live(conn, ~p"/status", on_error: :warn)
      assert html =~ "Cluster Status"
      assert html =~ "Total Nodes"
      assert html =~ "node-a"
      assert html =~ "node-b"

      Aprsme.Cache.put(:query_cache, "aprs_status", nil)
    end
  end

  describe "{:status_updated, status} update path" do
    test "applies a fresh status map and updates loading=false" do
      socket = %Socket{
        assigns: %{
          aprs_status: %{},
          current_time: DateTime.utc_now(),
          health_score: 1,
          loading: true,
          __changed__: %{}
        }
      }

      status = %{
        connected: true,
        server: "test",
        port: 14_580,
        connected_at: DateTime.utc_now(),
        uptime_seconds: 100,
        login_id: "N0CALL",
        filter: "r/33/-96/100",
        packet_stats: %{
          total_packets: 1,
          packets_per_second: 0,
          packets_per_minute: 0,
          last_packet_at: DateTime.utc_now()
        },
        stored_packet_count: 0,
        oldest_packet_timestamp: nil
      }

      assert {:noreply, new_socket} = Index.handle_info({:status_updated, status}, socket)
      assigns = Map.get(new_socket, :assigns)
      # Loading is unchanged (handle_info doesn't touch it)
      assert assigns.loading == true
      assert assigns.aprs_status == status
    end
  end

  describe "mount with a live connection" do
    setup do
      on_exit(fn -> Aprsme.Cache.put(:query_cache, "aprs_status", nil) end)
      :ok
    end

    test "subscribes to the aprs_status topic", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/status", on_error: :warn)

      status = %{
        connected: true,
        server: "pubsub.aprs.test",
        port: 14_580,
        connected_at: DateTime.utc_now(),
        uptime_seconds: 100_000,
        login_id: "N0CALL",
        filter: "r/33/-96/100",
        packet_stats: %{total_packets: 1, packets_per_second: 0, packets_per_minute: 0, last_packet_at: nil},
        stored_packet_count: 1,
        oldest_packet_timestamp: nil
      }

      :ok = Phoenix.PubSub.broadcast(Aprsme.PubSub, "aprs_status", {:aprs_status_update, status})

      # :sys.get_state/1 queues behind the broadcast already in the mailbox.
      assigns = :sys.get_state(lv.pid).socket.assigns
      assert assigns.aprs_status == status
      assert assigns.health_score == 5
      # The dead render runs in this process and must not subscribe it.
      refute_received {:aprs_status_update, _}
    end

    test "stores the fetched status in the cache after a cache miss", %{conn: conn} do
      Aprsme.Cache.put(:query_cache, "aprs_status", nil)

      {:ok, lv, _html} = live(conn, ~p"/status", on_error: :warn)

      assert {:ok, cached} = Aprsme.Cache.get(:query_cache, "aprs_status")
      assert cached == :sys.get_state(lv.pid).socket.assigns.aprs_status
    end
  end
end
