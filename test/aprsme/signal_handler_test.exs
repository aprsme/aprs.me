defmodule Aprsme.SignalHandlerTest do
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  alias Aprsme.SignalHandler

  setup do
    on_exit(fn ->
      SignalHandler.install()

      # install/0 wires the real ShutdownHandler.shutdown() target, and the
      # flag outlives every process — clear it so a stray SIGTERM between
      # tests can't leave shutting_down?() true for the rest of the VM.
      :persistent_term.put({Aprsme.ShutdownHandler, :shutting_down}, false)
    end)
  end

  test "install/0 configures the production shutdown and halt targets" do
    assert :ok = SignalHandler.install()

    assert {SignalHandler, false,
            %{
              shutdown: {Aprsme.ShutdownHandler, :shutdown, []},
              halt: {System, :halt, [1]}
            }} =
             Enum.find(:sys.get_state(:erl_signal_server), fn {handler, _supervised?, _state} ->
               handler == SignalHandler
             end)
  end

  test "install/0 adds the handler when neither it nor Erlang's default handler is registered" do
    for handler <- [SignalHandler, :erl_signal_handler] do
      :gen_event.delete_handler(:erl_signal_server, handler, [])
    end

    refute SignalHandler in :gen_event.which_handlers(:erl_signal_server)
    refute :erl_signal_handler in :gen_event.which_handlers(:erl_signal_server)

    assert :ok = SignalHandler.install(shutdown: {__MODULE__, :notify_shutdown, [self()]})
    assert SignalHandler in :gen_event.which_handlers(:erl_signal_server)

    assert :ok = :gen_event.notify(:erl_signal_server, :sigterm)
    assert_receive :shutdown_requested
  end

  test "install/0 logs that the handler is installed" do
    log = capture_log(fn -> assert :ok = SignalHandler.install() end)

    assert log =~ "SIGTERM signal handler installed"
  end

  test "SIGTERM from Erlang's signal server invokes graceful shutdown" do
    assert :ok = SignalHandler.install(shutdown: {__MODULE__, :notify_shutdown, [self()]})
    assert SignalHandler in :gen_event.which_handlers(:erl_signal_server)
    refute :erl_signal_handler in :gen_event.which_handlers(:erl_signal_server)

    assert :ok = :gen_event.notify(:erl_signal_server, :sigterm)
    assert_receive :shutdown_requested
  end

  test "SIGTERM dispatches shutdown without blocking Erlang's signal server" do
    assert :ok = SignalHandler.install(shutdown: {__MODULE__, :block_shutdown, [self()]})

    assert :ok = :gen_event.notify(:erl_signal_server, :sigterm)
    assert_receive {:shutdown_started, worker}

    signal_server = Process.whereis(:erl_signal_server)
    ran_in_signal_server? = worker == signal_server

    send(worker, :continue)

    refute ran_in_signal_server?
    assert SignalHandler in :gen_event.which_handlers(:erl_signal_server)
    assert_receive {:shutdown_finished, ^worker}
  end

  test "a failing shutdown callback invokes the hard-halt fallback without removing the handler" do
    assert :ok =
             SignalHandler.install(
               shutdown: {__MODULE__, :fail_shutdown, []},
               halt: {__MODULE__, :notify_halt, [self()]}
             )

    assert :ok = :gen_event.notify(:erl_signal_server, :sigterm)
    assert_receive {:halt_requested, worker}
    assert worker != Process.whereis(:erl_signal_server)
    assert SignalHandler in :gen_event.which_handlers(:erl_signal_server)
  end

  test "other signal events are ignored" do
    assert :ok = SignalHandler.install(shutdown: {__MODULE__, :notify_shutdown, [self()]})

    assert :ok = :gen_event.notify(:erl_signal_server, :sigusr2)
    refute_receive :shutdown_requested, 20
  end

  def notify_shutdown(pid), do: send(pid, :shutdown_requested)

  def block_shutdown(pid) do
    worker = self()
    send(pid, {:shutdown_started, worker})

    receive do
      :continue -> send(pid, {:shutdown_finished, worker})
    end
  end

  def fail_shutdown, do: raise("shutdown failed")

  def notify_halt(pid), do: send(pid, {:halt_requested, self()})
end
