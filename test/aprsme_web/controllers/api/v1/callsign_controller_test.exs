defmodule AprsmeWeb.Api.V1.CallsignControllerTest do
  use AprsmeWeb.ConnCase, async: true

  import Aprsme.PacketsFixtures

  describe "GET /api/v1/callsign/:callsign" do
    test "returns 400 for an invalid callsign format", %{conn: conn} do
      conn = get(conn, ~p"/api/v1/callsign/invalid@callsign")
      assert conn.status == 400
      body = json_response(conn, 400)
      assert body["error"]["message"] =~ "Invalid callsign"
    end

    test "returns empty/not-found response for an unknown callsign", %{conn: conn} do
      conn = get(conn, ~p"/api/v1/callsign/Z9ZZZ-99")
      assert conn.status == 200
      body = json_response(conn, 200)
      # The not_found template renders {data: nil, message: "No packets..."}.
      assert body["data"] == nil
      assert body["message"] =~ "No packets found"
    end

    test "accepts requests from IPv6 clients", %{conn: conn} do
      conn = %{conn | remote_ip: {0x2001, 0xDB8, 0, 0, 0, 0, 0, 1}}
      conn = get(conn, ~p"/api/v1/callsign/Z9ZZZ-99")

      assert conn.status == 200
    end

    test "returns the most recent packet when one exists", %{conn: conn} do
      packet_fixture(%{sender: "W1ABC-9"})

      conn = get(conn, ~p"/api/v1/callsign/W1ABC-9")
      assert conn.status == 200
      body = json_response(conn, 200)
      assert body["data"]["callsign"] == "W1ABC-9"
      assert Map.has_key?(body["data"]["position"], "latitude")
    end

    test "normalizes the callsign to uppercase", %{conn: conn} do
      packet_fixture(%{sender: "K5ABC-1"})

      conn = get(conn, ~p"/api/v1/callsign/k5abc-1")
      assert conn.status == 200
      body = json_response(conn, 200)
      assert body["data"]["callsign"] == "K5ABC-1"
    end

    test "rejects an identifier longer than the 20 bytes the app treats as valid", %{conn: conn} do
      long_callsign = String.duplicate("N0CALL", 4)
      assert byte_size(long_callsign) == 24

      conn = get(conn, ~p"/api/v1/callsign/#{long_callsign}")
      assert conn.status == 400
    end

    test "looks up a CWOP weather station, which is not an amateur callsign", %{conn: conn} do
      packet_fixture(%{sender: "CW1234"})

      conn = get(conn, ~p"/api/v1/callsign/CW1234")
      assert conn.status == 200
      assert json_response(conn, 200)["data"]["callsign"] == "CW1234"
    end

    test "looks up a tactical identifier", %{conn: conn} do
      packet_fixture(%{sender: "EOC-1"})

      conn = get(conn, ~p"/api/v1/callsign/eoc-1")
      assert conn.status == 200
      assert json_response(conn, 200)["data"]["callsign"] == "EOC-1"
    end

    test "the 400 body carries the documented error code", %{conn: conn} do
      conn = get(conn, ~p"/api/v1/callsign/bad@call")

      assert %{"error" => %{"message" => "Invalid callsign format", "code" => "generic_error"}} =
               json_response(conn, 400)
    end
  end
end
