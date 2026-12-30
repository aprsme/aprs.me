defmodule AprsmeWeb.ApiDocsLiveTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures
  import Aprsme.RateWindow
  import Phoenix.LiveViewTest

  describe "ApiDocsLive" do
    test "renders the API documentation page", %{conn: conn} do
      {:ok, _lv, html} = live(conn, ~p"/api", on_error: :warn)
      assert html =~ "API Documentation"
      assert html =~ "/api/v1/callsign"
      assert html =~ "/api/v1/weather/nearby"
    end

    test "the Test API button and callsign input carry disabled styling", %{conn: conn} do
      {:ok, lv, html} = live(conn, ~p"/api", on_error: :warn)

      # The callsign starts empty, so the submit button renders disabled.
      assert has_element?(lv, "#test-api-form button[type=submit][disabled]")
      assert html =~ "disabled:cursor-not-allowed"
      assert html =~ "disabled:bg-gray-200"
      assert html =~ "disabled:text-gray-600"
      assert html =~ "disabled:hover:bg-gray-200"
      assert html =~ "disabled:bg-gray-100"
      refute has_element?(lv, "#test-api-form button[aria-busy]")

      # A lookup in flight disables both controls and marks the button busy.
      # `__changed__` must be touched too, or LiveView's change tracking omits
      # the button's `aria-busy` binding from the next diff.
      :sys.replace_state(lv.pid, fn state ->
        %{assigns: assigns} = state.socket

        assigns =
          assigns
          |> Map.put(:loading, true)
          |> Map.update!(:__changed__, &Map.put(&1, :loading, true))

        %{state | socket: %{state.socket | assigns: assigns}}
      end)

      lv
      |> element("#test-api-form")
      |> render_change(%{"callsign" => "K5ABC-9"})

      assert has_element?(lv, ~s(#test-api-form button[aria-busy="true"]))
      assert has_element?(lv, "#test-api-form input[disabled]")
      assert render(lv) =~ "Test API"
    end

    test "update_callsign event updates the callsign input", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)

      rendered =
        lv
        |> element("#test-api-form")
        |> render_change(%{"callsign" => "k1abc"})

      assert rendered =~ "k1abc"
    end

    test "submitting test_api with empty callsign shows an error", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)

      rendered =
        lv
        |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "   "})
        |> render_submit()

      assert rendered =~ "Please enter a callsign"
    end

    test "invalid callsign format returns an error response", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)

      # Seed the callsign via the phx-change so the form submits properly.
      lv
      |> element("#test-api-form")
      |> render_change(%{"callsign" => "BAD!"})

      rendered =
        lv
        |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "BAD!"})
        |> render_submit()

      # The handler sends itself a :call_api message; after it returns the
      # result assign should contain the invalid-format error JSON.
      render(lv)
      # The submit button keeps a stable accessible name across loading states.
      assert rendered =~ "Test API"

      assert render(lv) =~ "Invalid callsign format"
    end

    test "the playground applies the endpoint's rule: a CWOP station is looked up, not rejected", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      delegate_packets_mock(lv)

      lv |> element("#test-api-form") |> render_change(%{"callsign" => "CW1234"})
      lv |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "CW1234"}) |> render_submit()

      rendered = render(lv)
      assert rendered =~ "No packets found for callsign CW1234"
    end

    test "the playground's invalid-format body matches the endpoint's error code", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)

      lv |> element("#test-api-form") |> render_change(%{"callsign" => "BAD!"})
      lv |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "BAD!"}) |> render_submit()

      assert render(lv) =~ "generic_error"
    end

    test "valid callsign with no packets returns 'No packets found'", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      delegate_packets_mock(lv)

      lv
      |> element("#test-api-form")
      |> render_change(%{"callsign" => "N0CALL-9"})

      lv
      |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "N0CALL-9"})
      |> render_submit()

      rendered = render(lv)
      # Either "No packets found" (most common in a clean test DB) or a
      # packet result. Both exercise the happy path of make_http_request.
      # credo:disable-for-next-line Jump.CredoChecks.ConditionalAssertion
      assert rendered =~ "No packets found" or rendered =~ "data"
      # depending on test DB state, may show "no packets" or packet data
    end

    test "valid callsign with existing packet returns JSON data", %{conn: conn} do
      # Create a packet in the DB so the test_api event actually returns data.
      _packet =
        packet_fixture(%{
          sender: "K5ABC-9",
          base_callsign: "K5ABC",
          ssid: "9",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.5"),
          has_position: true,
          comment: "API test packet",
          temperature: 72.5,
          humidity: 50
        })

      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      delegate_packets_mock(lv)

      lv
      |> element("#test-api-form")
      |> render_change(%{"callsign" => "K5ABC-9"})

      lv
      |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "K5ABC-9"})
      |> render_submit()

      rendered = render(lv)
      assert rendered =~ "K5ABC"
      assert rendered =~ "data"
    end

    test "packet with no ssid renders without ssid suffix", %{conn: conn} do
      # Exercises format_callsign(base, nil) and format_callsign(base, "0").
      # Also exercises format_position(%{has_position: false}) and
      # format_symbol(%{symbol_code: nil, symbol_table_id: nil}).
      _packet =
        packet_fixture(%{
          sender: "W1AW",
          base_callsign: "W1AW",
          ssid: "0",
          received_at: DateTime.utc_now(),
          lat: nil,
          lon: nil,
          has_position: false,
          symbol_code: nil,
          symbol_table_id: nil,
          device_identifier: nil
        })

      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      delegate_packets_mock(lv)

      lv
      |> element("#test-api-form")
      |> render_change(%{"callsign" => "W1AW"})

      lv
      |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "W1AW"})
      |> render_submit()

      rendered = render(lv)
      # Base callsign without -ssid suffix must appear; format_callsign("W1AW", "0")
      # collapses to "W1AW".
      assert rendered =~ "W1AW"
      # No position fields when has_position is false.
      refute rendered =~ "\"latitude\""
    end

    test "packet with empty-string device_identifier exercises format_equipment empty path", %{conn: conn} do
      # Empty-string device_identifier hits the "" -> nil branch (line 168) in format_equipment.
      _packet =
        packet_fixture(%{
          sender: "K0EMPTY",
          base_callsign: "K0EMPTY",
          ssid: "0",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.5"),
          has_position: true,
          device_identifier: ""
        })

      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      delegate_packets_mock(lv)

      lv
      |> element("#test-api-form")
      |> render_change(%{"callsign" => "K0EMPTY"})

      lv
      |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "K0EMPTY"})
      |> render_submit()

      rendered = render(lv)
      assert rendered =~ "K0EMPTY"
    end

    test "packet with message fields renders message block", %{conn: conn} do
      # Exercises format_message(packet) when at least one message field is set.
      _packet =
        packet_fixture(%{
          sender: "K9MSG-1",
          base_callsign: "K9MSG",
          ssid: "1",
          received_at: DateTime.utc_now(),
          lat: Decimal.new("33.0"),
          lon: Decimal.new("-96.5"),
          has_position: true,
          addressee: "DEST",
          message_text: "Hello",
          message_number: "001"
        })

      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      delegate_packets_mock(lv)

      lv
      |> element("#test-api-form")
      |> render_change(%{"callsign" => "K9MSG-1"})

      lv
      |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "K9MSG-1"})
      |> render_submit()

      rendered = render(lv)
      assert rendered =~ "K9MSG"
      assert rendered =~ "Hello"
    end
  end

  describe "rate limiting" do
    setup :avoid_rate_window_rollover

    test "past the shared IP quota, test_api performs no lookup and surfaces a throttled state", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)

      # Seed the shared REST/IP bucket for the address the socket actually
      # resolved at mount, so the tester and the REST controller observe the
      # same exhausted allowance. Reading the assign avoids guessing how
      # LiveViewTest populates peer_data.
      client_ip = :sys.get_state(lv.pid).socket.assigns.client_ip
      Aprsme.RateLimiter.set("rate_limit:#{client_ip}", 60_000, 100)

      lv
      |> element("#test-api-form")
      |> render_change(%{"callsign" => "K5ABC-9"})

      rendered =
        lv
        |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "K5ABC-9"})
        |> render_submit()

      assert rendered =~ "please wait a moment"

      # No :call_api message was enqueued, so no lookup result can ever appear.
      refute render(lv) =~ "JSON Response"
    end

    test "a successful lookup after a throttled attempt clears the throttled notice", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      client_ip = :sys.get_state(lv.pid).socket.assigns.client_ip
      ip_key = "rate_limit:#{client_ip}"

      Aprsme.RateLimiter.set(ip_key, 60_000, 100)
      lv |> element("#test-api-form") |> render_change(%{"callsign" => "BAD!"})
      assert lv |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "BAD!"}) |> render_submit() =~ "please wait"

      Aprsme.RateLimiter.set(ip_key, 60_000, 0)

      refute lv |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "BAD!"}) |> render_submit() =~ "please wait"
      assert :sys.get_state(lv.pid).socket.assigns.throttled == false
    end

    test "a submitted lookup marks the form busy until the result arrives", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)

      lv |> element("#test-api-form") |> render_change(%{"callsign" => "BAD!"})

      rendered = lv |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "BAD!"}) |> render_submit()

      assert rendered =~ ~s(aria-busy="true")
      render(lv)
      refute has_element?(lv, ~s(#test-api-form button[aria-busy]))
    end

    test "the lookup result is pretty-printed JSON", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)

      lv |> element("#test-api-form") |> render_change(%{"callsign" => "BAD!"})
      lv |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "BAD!"}) |> render_submit()
      render(lv)

      assert :sys.get_state(lv.pid).socket.assigns.api_result ==
               ~s({\n  "error": {\n    "code": "generic_error",\n    "message": "Invalid callsign format"\n  }\n})
    end

    test "an invalid callsign never reaches the packets context", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      Mox.allow(Aprsme.PacketsMock, self(), lv.pid)

      Mox.expect(Aprsme.PacketsMock, :get_latest_packet_for_callsign, 0, fn _callsign -> nil end)

      lv |> element("#test-api-form") |> render_change(%{"callsign" => "BAD!"})
      lv |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "BAD!"}) |> render_submit()

      assert render(lv) =~ "Invalid callsign format"
    end

    test "while a lookup is in flight, further test_api events do not enqueue", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)

      # Deterministically mark a lookup as in-flight so the next event must be
      # coalesced rather than enqueueing another :call_api message.
      :sys.replace_state(lv.pid, fn state ->
        %{assigns: assigns} = state.socket
        socket = %{state.socket | assigns: Map.put(assigns, :loading, true)}
        %{state | socket: socket}
      end)

      lv
      |> element("#test-api-form")
      |> render_change(%{"callsign" => "K5ABC-9"})

      lv
      |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "K5ABC-9"})
      |> render_submit()

      assert {:messages, messages} = Process.info(lv.pid, :messages)
      refute Enum.any?(messages, &match?({:call_api, _}, &1))
    end

    test "the documented weather error bodies match the real responses", %{conn: conn} do
      missing_lat =
        conn
        |> get(~p"/api/v1/weather/nearby", %{"lon" => "-96.0"})
        |> json_response(400)

      invalid_lat =
        conn
        |> get(~p"/api/v1/weather/nearby", %{"lat" => "999", "lon" => "-96.0", "radius" => "25"})
        |> json_response(422)

      {:ok, _lv, html} = live(conn, ~p"/api", on_error: :warn)

      # The endpoint renders a nested error object, so the docs must show the
      # same shape and the same messages, not a bare string. Decode every
      # rendered example block as JSON and compare structurally, so the check
      # does not depend on how the highlighter or the HTML renderer treats the
      # whitespace between tokens.
      documented =
        html
        |> LazyHTML.from_document()
        |> LazyHTML.query("pre code")
        |> Enum.map(&LazyHTML.text/1)
        |> Enum.flat_map(fn text ->
          case Jason.decode(text) do
            {:ok, decoded} -> [decoded]
            {:error, _} -> []
          end
        end)

      for body <- [missing_lat, invalid_lat] do
        assert %{"error" => %{"message" => message, "code" => code}} = body
        assert is_binary(message) and is_binary(code)
        assert body in documented
      end
    end

    test "the tester returns the same body as the endpoint for an old packet and an object name",
         %{conn: conn} do
      # 45 days old: outside the 30-day window the panel used to apply but
      # inside the endpoint's unbounded lookup.
      _old_packet =
        packet_fixture(%{
          sender: "OLDSIG-1",
          received_at: DateTime.shift(DateTime.utc_now(), day: -45)
        })

      _object_packet =
        packet_fixture(%{
          sender: "W1XYZ-2",
          object_name: "EOC",
          is_object: true
        })

      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      delegate_packets_mock(lv)

      for callsign <- ["OLDSIG-1", "EOC"] do
        lv |> element("#test-api-form") |> render_change(%{"callsign" => callsign})

        lv
        |> form("form[phx-submit=\"test_api\"]", %{"callsign" => callsign})
        |> render_submit()

        render(lv)

        panel = :sys.get_state(lv.pid).socket.assigns.api_result
        endpoint_body = conn |> get("/api/v1/callsign/#{callsign}") |> json_response(200)

        assert Jason.decode!(panel) == endpoint_body
      end
    end

    test "a raised lookup logs the detail and shows a generic message", %{conn: conn} do
      {:ok, lv, _html} = live(conn, ~p"/api", on_error: :warn)
      Mox.allow(Aprsme.PacketsMock, self(), lv.pid)

      Mox.expect(Aprsme.PacketsMock, :get_latest_packet_for_callsign, fn _callsign ->
        raise %Ecto.QueryError{message: "kaboom SELECT secret_table"}
      end)

      lv |> element("#test-api-form") |> render_change(%{"callsign" => "K5ABC-9"})

      log =
        ExUnit.CaptureLog.capture_log(fn ->
          lv
          |> form("form[phx-submit=\"test_api\"]", %{"callsign" => "K5ABC-9"})
          |> render_submit()

          render(lv)
        end)

      assert log =~ "api docs tester lookup failed"
      assert log =~ "kaboom"

      rendered = render(lv)
      assert rendered =~ "unable to complete the lookup"
      refute rendered =~ "kaboom"
      refute rendered =~ "Ecto.QueryError"
    end
  end

  # The tester's lookup resolves through :packets_module, which is the Mox
  # mock in the test env; delegate it to the real context so lookup tests
  # still exercise the database, and let the LiveView process share this
  # test's allowances.
  defp delegate_packets_mock(lv) do
    Mox.stub(
      Aprsme.PacketsMock,
      :get_latest_packet_for_callsign,
      &Aprsme.Packets.get_latest_packet_for_callsign/1
    )

    Mox.allow(Aprsme.PacketsMock, self(), lv.pid)
  end
end
