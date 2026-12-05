defmodule AprsmeWeb.Live.Shared.PacketUtilsRetentionTest do
  # Not async: these tests mutate the global :packet_retention_days
  # application env, which other modules read on every query.
  use AprsmeWeb.ConnCase, async: false

  import Phoenix.ConnTest, except: [build_conn: 0]
  import Phoenix.LiveViewTest

  alias AprsmeWeb.Live.Shared.PacketUtils

  setup do
    original = Application.get_env(:aprsme, :packet_retention_days)
    Application.put_env(:aprsme, :packet_retention_days, 1)

    on_exit(fn ->
      if is_nil(original) do
        Application.delete_env(:aprsme, :packet_retention_days)
      else
        Application.put_env(:aprsme, :packet_retention_days, original)
      end
    end)

    Mox.stub(Aprsme.PacketsMock, :get_recent_packets, fn _opts -> [] end)

    :ok
  end

  test "options and parsing clamp to configured retention" do
    # Production runs PACKET_RETENTION_DAYS=1, so nothing past 24h may
    # be offered or accepted.
    assert PacketUtils.trail_duration_options() == [1, 6, 12, 24]
    assert PacketUtils.parse_trail_duration("168") == 24
    assert PacketUtils.parse_trail_duration("48") == 24
    assert PacketUtils.parse_trail_duration("12") == 12
  end

  test "options always offer the 1 hour window, even when retention is under a day" do
    Application.put_env(:aprsme, :packet_retention_days, 0)

    assert PacketUtils.trail_duration_options() == [1]
  end

  test "update_trail_duration stores the clamped value so the select keeps a selection", %{conn: conn} do
    {:ok, view, _html} = live(conn, "/?lat=33&lng=-96&z=10", on_error: :warn)

    render_hook(view, "update_trail_duration", %{"trail_duration" => "168"})

    assert_push_event(view, "update_trail_duration", %{duration_hours: 24})
    assert has_element?(view, ~s(#trail-duration option[value="24"][selected]))
    assert assert_patch(view) =~ "trail=24"
  end
end
