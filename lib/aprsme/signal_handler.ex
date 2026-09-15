defmodule Aprsme.SignalHandler do
  @moduledoc """
  Routes SIGTERM events from Erlang's signal server into the graceful shutdown flow.

  Erlang installs `:erl_signal_handler` on `:erl_signal_server` by default. Replacing
  that handler is required because OS signals are delivered as `:gen_event` events,
  not process messages.
  """

  @behaviour :gen_event

  require Logger

  @default_shutdown {Aprsme.ShutdownHandler, :shutdown, []}
  @default_halt {System, :halt, [1]}

  @doc """
  Replaces Erlang's default signal handler with this application's handler.
  """
  def install(opts \\ []) do
    shutdown = Keyword.get(opts, :shutdown, @default_shutdown)
    halt = Keyword.get(opts, :halt, @default_halt)
    handlers = :gen_event.which_handlers(:erl_signal_server)

    result =
      cond do
        __MODULE__ in handlers ->
          :gen_event.swap_handler(
            :erl_signal_server,
            {__MODULE__, :replace},
            {__MODULE__, shutdown: shutdown, halt: halt}
          )

        :erl_signal_handler in handlers ->
          :gen_event.swap_handler(
            :erl_signal_server,
            {:erl_signal_handler, :replace},
            {__MODULE__, shutdown: shutdown, halt: halt}
          )

        true ->
          :gen_event.add_handler(:erl_signal_server, __MODULE__, shutdown: shutdown, halt: halt)
      end

    if result == :ok do
      Logger.info("SIGTERM signal handler installed")
    end

    result
  end

  @impl true
  def init({opts, _replaced_handler_state}) when is_list(opts), do: init(opts)

  def init(opts) do
    {:ok,
     %{
       shutdown: Keyword.fetch!(opts, :shutdown),
       halt: Keyword.fetch!(opts, :halt)
     }}
  end

  @impl true
  def handle_event(:sigterm, %{shutdown: shutdown, halt: halt} = state) do
    Logger.info("Received SIGTERM signal, initiating graceful shutdown...")
    spawn(fn -> run_shutdown(shutdown, halt) end)
    {:ok, state}
  end

  # Preserve the default Erlang handler's behavior for non-graceful halt signals.
  def handle_event(:sigusr1, state) do
    :erlang.halt("Received SIGUSR1")
    {:ok, state}
  end

  def handle_event(:sigquit, state) do
    :erlang.halt()
    {:ok, state}
  end

  def handle_event(_event, state), do: {:ok, state}

  defp run_shutdown({module, function, args}, halt) do
    _ = apply(module, function, args)
  catch
    kind, reason ->
      Logger.error("SIGTERM handling failed: #{inspect({kind, reason})}, halting")
      {module, function, args} = halt
      apply(module, function, args)
  end

  @impl true
  def handle_call(_request, state), do: {:ok, :ok, state}

  @impl true
  def handle_info(_message, state), do: {:ok, state}

  @impl true
  def terminate(_reason, _state), do: :ok

  @impl true
  def code_change(_old_version, state, _extra), do: {:ok, state}
end
