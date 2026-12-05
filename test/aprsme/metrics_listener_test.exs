defmodule Aprsme.MetricsListenerTest do
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog

  alias Aprsme.MetricsListener

  test "a scrape port that cannot be bound is skipped instead of failing startup" do
    {:ok, socket} = :gen_tcp.listen(0, ip: {127, 0, 0, 1})
    {:ok, port} = :inet.port(socket)
    on_exit(fn -> :gen_tcp.close(socket) end)

    log =
      capture_log(fn ->
        assert {:ok, :undefined} =
                 start_supervised({MetricsListener, ip: {127, 0, 0, 1}, port: port})
      end)

    assert log =~ "127.0.0.1:#{port}"
    assert log =~ "metrics are unavailable on this node"
  end

  test "additional configuration does not disable the listener" do
    port = available_port()

    assert {:ok, _pid} =
             start_supervised({MetricsListener, ip: {127, 0, 0, 1}, port: port, future_option: true})

    assert {:ok, %Req.Response{status: 503, body: "Service Unavailable"}} =
             Req.get("http://127.0.0.1:#{port}/metrics", retry: false)
  end

  test "invalid listener configuration is skipped with a warning" do
    log =
      capture_log(fn ->
        assert {:ok, :undefined} =
                 start_supervised({MetricsListener, ip: {127, 0, 0, 1}, port: "4001"})
      end)

    assert log =~ "Ignoring invalid metrics server configuration"
    assert log =~ ":port must be an integer"
  end

  test "an integer port outside 1 through 65535 is skipped with a warning" do
    for port <- [0, 65_536] do
      log =
        capture_log(fn ->
          assert {:ok, :undefined} =
                   start_supervised({MetricsListener, ip: {127, 0, 0, 1}, port: port}, id: {:out_of_range, port})
        end)

      assert log =~ "Ignoring invalid metrics server configuration"
      assert log =~ ":port must be an integer from 1 through 65535"
    end
  end

  defp available_port do
    {:ok, socket} = :gen_tcp.listen(0, ip: {127, 0, 0, 1})
    {:ok, port} = :inet.port(socket)
    :ok = :gen_tcp.close(socket)
    port
  end
end
