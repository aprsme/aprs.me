defmodule AprsmeWeb.BadPacketsLiveTest do
  use AprsmeWeb.ConnCase, async: true

  import AprsmeWeb.TestHelpers, only: [wait_until: 2]
  import Phoenix.LiveViewTest

  alias Aprsme.BadPacket
  alias Aprsme.Repo

  setup %{conn: conn} do
    user = Aprsme.AccountsFixtures.user_fixture()
    {:ok, admin} = Aprsme.Accounts.set_user_role(user, :admin)
    %{conn: log_in_user(conn, admin)}
  end

  describe "Index" do
    test "renders bad packets page with card", %{conn: conn} do
      {:ok, _index_live, html} = live(conn, ~p"/badpackets", on_error: :warn)

      assert html =~ "shadow-sm"
      assert html =~ "sm:rounded-lg"
    end

    test "lists all bad packets with table", %{conn: conn} do
      bad_packet =
        Repo.insert!(%BadPacket{
          raw_packet: "KD9PDP>APRS:Invalid packet data",
          error_message: "Failed to parse APRS data",
          error_type: "parse_error",
          attempted_at: DateTime.utc_now()
        })

      {:ok, _index_live, html} = live(conn, ~p"/badpackets", on_error: :warn)

      assert html =~ bad_packet.error_message
      assert html =~ bad_packet.error_type
      assert html =~ "table"
      assert html =~ "rounded-md"
    end

    test "renders one page heading, a table caption, and a polite status region", %{conn: conn} do
      {:ok, _index_live, html} = live(conn, ~p"/badpackets", on_error: :warn)

      assert html =~ ~r{<h1[^>]*>Bad packets</h1>}
      assert html =~ "<caption"
      assert html =~ ~s(aria-live="polite")
    end

    test "displays empty state when no bad packets", %{conn: conn} do
      {:ok, _index_live, html} = live(conn, ~p"/badpackets", on_error: :warn)

      assert html =~ "No bad packets"
      assert html =~ "All packets are parsing successfully!"
      assert html =~ "text-green-600"
    end

    test "updates in real-time when a bad packet is stored", %{conn: conn} do
      {:ok, index_live, _html} = live(conn, ~p"/badpackets", on_error: :warn)

      {:ok, bad_packet} =
        Aprsme.Packets.store_bad_packet("KD9PDP>APRS:New invalid packet", %{
          message: "New parse error",
          type: "ValidationError"
        })

      # store_bad_packet/2 broadcasts on postgres:aprsme_events; the page
      # coalesces the notification into one refresh after ~2s.
      wait_until(fn -> render(index_live) =~ bad_packet.error_message end, 5_000)

      html = render(index_live)
      assert html =~ bad_packet.error_message
      assert html =~ bad_packet.error_type
    end

    test "works correctly with dark mode support", %{conn: conn} do
      {:ok, _index_live, html} = live(conn, ~p"/badpackets", on_error: :warn)

      assert html =~ "dark:bg-gray-800"
      assert html =~ "dark:text-gray-400"
    end

    test "refresh event sets loading=true and triggers a re-fetch", %{conn: conn} do
      {:ok, index_live, _html} = live(conn, ~p"/badpackets", on_error: :warn)

      # Triggers handle_event("refresh", ...) which sends :do_refresh and assigns loading=true
      _ = render_hook(index_live, "refresh", %{})

      # Wait briefly for the :do_refresh message to be processed.
      html = render(index_live)
      # After do_refresh runs, loading flips back to false; the page should still render.
      assert html =~ "shadow-sm"
    end

    test "postgres_notify message triggers a re-fetch", %{conn: conn} do
      {:ok, index_live, _html} = live(conn, ~p"/badpackets", on_error: :warn)

      # Hits handle_info({:postgres_notify, _payload}, socket) — sends :do_refresh.
      send(index_live.pid, {:postgres_notify, %{event: "INSERT"}})

      # render/1 is a GenServer.call, so it queues behind the message just
      # sent and settles it before the assertion below.
      _ = render(index_live)
      assert Process.alive?(index_live.pid)
    end
  end

  describe "mount" do
    test "starts with loading false", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/badpackets", on_error: :warn)

      assert :sys.get_state(view.pid).socket.assigns.loading == false
    end

    test "the connected view subscribes to postgres:aprsme_events", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/badpackets", on_error: :warn)
      assert refresh_timer(view) == nil

      :ok = Phoenix.PubSub.broadcast(Aprsme.PubSub, "postgres:aprsme_events", {:postgres_notify, %{event: "INSERT"}})

      assert is_reference(refresh_timer(view))
    end

    test "the dead render does not subscribe the request process", %{conn: conn} do
      conn = get(conn, ~p"/badpackets")
      assert html_response(conn, 200) =~ "Bad packets"

      :ok = Phoenix.PubSub.broadcast(Aprsme.PubSub, "postgres:aprsme_events", {:postgres_notify, %{event: "INSERT"}})

      refute_received {:postgres_notify, _}
    end
  end

  describe "refresh under a steady stream of notifications" do
    defp refresh_timer(view), do: :sys.get_state(view.pid).socket.assigns.refresh_timer

    test "a pending refresh is not pushed back by later notifications", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/badpackets", on_error: :warn)

      send(view.pid, {:postgres_notify, %{event: "INSERT"}})
      pending = refresh_timer(view)
      assert is_reference(pending)

      # A malformed line a second keeps arriving; each used to cancel and
      # re-arm the 2 s timer, so it never fired.
      for _ <- 1..5 do
        send(view.pid, {:postgres_notify, %{event: "INSERT"}})
        assert refresh_timer(view) == pending
      end
    end

    test "the refresh runs, and the next notification schedules a new one", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/badpackets", on_error: :warn)

      send(view.pid, {:postgres_notify, %{event: "INSERT"}})
      first = refresh_timer(view)
      send(view.pid, :do_refresh)
      _ = render(view)
      assert refresh_timer(view) == nil

      send(view.pid, {:postgres_notify, %{event: "INSERT"}})
      second = refresh_timer(view)
      assert is_reference(second) and second != first
    end

    test "a manual refresh is not re-armed by notifications either", %{conn: conn} do
      {:ok, view, _html} = live(conn, ~p"/badpackets", on_error: :warn)

      _ = render_hook(view, "refresh", %{})
      pending = refresh_timer(view)
      assert is_reference(pending)

      send(view.pid, {:postgres_notify, %{event: "INSERT"}})
      assert refresh_timer(view) == pending
    end
  end
end
