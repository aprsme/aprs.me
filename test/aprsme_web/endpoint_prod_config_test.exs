defmodule AprsmeWeb.EndpointProdConfigTest do
  # Mutates :aprsme, :health_status and ShutdownHandler state; async tests
  # (signal_handler_test) can leave shutting_down: true behind, so this must
  # not run in parallel with them.
  use ExUnit.Case, async: false

  alias Ecto.Adapters.SQL.Sandbox

  @prod_config Config.Reader.read!("config/prod.exs", env: :prod)
  @endpoint_config @prod_config |> Keyword.fetch!(:aprsme) |> Keyword.fetch!(AprsmeWeb.Endpoint)
  @ssl_options @endpoint_config |> Keyword.fetch!(:force_ssl) |> Plug.SSL.init()

  setup do
    if pid = Process.whereis(Aprsme.ShutdownHandler) do
      :sys.replace_state(pid, fn state -> %{state | shutting_down: false} end)
    end

    # /ready checks the database from the request process, which here is the
    # test process (Endpoint.call/2 runs inline), so it needs a sandbox
    # connection; and it must not answer from a result cached by another test.
    :ok = Sandbox.checkout(Aprsme.Repo)
    AprsmeWeb.PageController.reset_readiness_cache()
    on_exit(fn -> AprsmeWeb.PageController.reset_readiness_cache() end)

    original = Application.get_env(:aprsme, :health_status)
    Application.put_env(:aprsme, :health_status, :healthy)
    on_exit(fn -> Application.put_env(:aprsme, :health_status, original || :healthy) end)
    :ok
  end

  test "production SSL allows health probes and redirects application requests" do
    ready_conn =
      :get
      |> Plug.Test.conn("/ready")
      |> Map.replace!(:host, "10.42.0.8")
      |> Plug.SSL.call(@ssl_options)

    refute ready_conn.halted
    # The readiness action reached over plain HTTP must report ready, not a
    # redirect (halted above) and not a drain/shutdown 503 (globals reset in setup).
    response = AprsmeWeb.Endpoint.call(ready_conn, [])

    assert response.status == 200
    assert Jason.decode!(response.resp_body)["status"] == "ready"

    for path <- ~w(/live /startup /health /health/db /metrics) do
      conn = :get |> Plug.Test.conn(path) |> Map.replace!(:host, "10.42.0.8") |> Plug.SSL.call(@ssl_options)

      refute conn.halted
    end

    conn = :get |> Plug.Test.conn("/") |> Map.replace!(:host, "10.42.0.8") |> Plug.SSL.call(@ssl_options)

    assert conn.status == 301
    assert Plug.Conn.get_resp_header(conn, "location") == ["https://10.42.0.8/"]
    assert conn.halted
  end
end
