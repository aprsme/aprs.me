defmodule Aprsme.Is do
  @moduledoc false
  use GenServer

  alias Aprsme.ConnectionEvents
  alias Aprsme.Is.LoginParams
  alias Aprsme.Is.PacketStats

  require Logger

  @aprs_timeout 60 * 1000
  @keepalive_interval 20 * 1000
  @backpressure_safety_valve_timeout 30_000
  @fallback_server "noam.aprs2.net"
  @fallback_timeout_seconds 300
  @default_filter "r/33/-96/100"
  # APRS-IS maximum frame length in bytes. A partial line longer than this is
  # malformed; drop the connection rather than buffering unboundedly.
  @max_packet_length 512

  defstruct [
    :server,
    :port,
    :socket,
    :timer,
    :timer_token,
    :keepalive_timer,
    :keepalive_token,
    :connected_at,
    :packet_stats,
    :login_params,
    :safety_valve_timer,
    :failure_started_at,
    buffer: "",
    backpressure_active: false,
    shutting_down: false
  ]

  @type t :: %__MODULE__{
          server: String.t(),
          port: pos_integer(),
          socket: :ssl.sslsocket() | nil,
          timer: reference() | nil,
          timer_token: reference() | nil,
          keepalive_timer: reference() | nil,
          keepalive_token: reference() | nil,
          connected_at: DateTime.t() | nil,
          packet_stats: PacketStats.t(),
          buffer: String.t(),
          login_params: LoginParams.t(),
          backpressure_active: boolean(),
          safety_valve_timer: reference() | nil,
          failure_started_at: DateTime.t() | nil,
          shutting_down: boolean()
        }

  def start_link(opts \\ []) do
    GenServer.start_link(__MODULE__, opts, name: __MODULE__)
  end

  @impl true
  def init(_opts) do
    env = Application.get_env(:aprsme, :env)
    disable_connection = Application.get_env(:aprsme, :disable_aprs_connection, false)

    do_init(env, disable_connection)
  end

  defp do_init(:test, _) do
    Logger.info("APRS-IS connection disabled in test environment")
    {:stop, :test_environment_disabled}
  end

  defp do_init(_, true) do
    Logger.warning("APRS-IS connection explicitly disabled")
    {:stop, :test_environment_disabled}
  end

  defp do_init(_env, false) do
    # Trap exits so we can gracefully shut down
    Process.flag(:trap_exit, true)

    # Add a small delay to prevent rapid reconnection attempts
    Process.sleep(Application.get_env(:aprsme, :is_init_delay_ms, 2_000))

    # Get startup parameters
    server = initial_server()

    # If we fell back to the fallback server in a previous failure streak and
    # the GenServer restarted (e.g. due to timeout), persist the fallback choice.
    server =
      if Application.get_env(:aprsme, :aprs_is_using_fallback, false) do
        Logger.warning("APRS-IS fallback active from previous failure, connecting to #{@fallback_server}")
        @fallback_server
      else
        server
      end

    port = Application.get_env(:aprsme, :aprs_is_port, 14_580)
    default_filter = resolve_default_filter()
    aprs_user_id = Application.get_env(:aprsme, :aprs_is_login_id, "W5ISP")
    aprs_passcode = Application.get_env(:aprsme, :aprs_is_password, "-1")

    # Record connection start time
    connected_at = DateTime.utc_now()

    # Initialize packet statistics
    packet_stats = %PacketStats{last_second_timestamp: System.system_time(:second)}

    # Initialize state without requiring immediate connection
    state = %__MODULE__{
      server: server,
      port: port,
      connected_at: connected_at,
      packet_stats: packet_stats,
      login_params: %LoginParams{
        user_id: aprs_user_id,
        passcode: aprs_passcode,
        filter: default_filter
      },
      failure_started_at: nil
    }

    # Try to connect initially, but don't fail if it doesn't work
    case connect_to_aprs_is(server, port) do
      {:ok, socket} ->
        case send_login_string(socket, aprs_user_id, aprs_passcode, default_filter) do
          :ok ->
            _ = ConnectionEvents.record(:connected, "initial connect")
            {timer, timer_token} = create_timer(@aprs_timeout)
            {keepalive_timer, keepalive_token} = create_keepalive_timer(@keepalive_interval)

            {:ok,
             reset_failure(%{
               state
               | socket: socket,
                 timer: timer,
                 timer_token: timer_token,
                 keepalive_timer: keepalive_timer,
                 keepalive_token: keepalive_token
             })}

          error ->
            Logger.warning("Failed to login to APRS-IS: #{inspect(error)}, will retry")
            :gen_tcp.close(socket)
            schedule_reconnect(5000)
            {:ok, track_failure(state)}
        end

      error ->
        Logger.warning("Unable to establish initial connection to APRS-IS: #{inspect(error)}, will retry")
        schedule_reconnect(5000)
        {:ok, track_failure(state)}
    end
  end

  defp initial_server do
    server_raw = Application.get_env(:aprsme, :aprs_is_server, ~c"dallas.aprs2.net")
    to_server_string(server_raw)
  end

  # Client API

  def get_status do
    status_from(Process.whereis(__MODULE__))
  end

  @doc """
  Closes the APRS-IS socket and suppresses reconnects, for application
  shutdown. Stopping the GenServer would just make its supervisor restart it
  and reopen the feed during the drain window.
  """
  @spec disconnect_for_shutdown() :: :ok
  def disconnect_for_shutdown do
    GenServer.cast(__MODULE__, :disconnect_for_shutdown)
  end

  # GenServer isn't running — return a disconnected snapshot.
  defp status_from(nil), do: disconnected_status(nil)

  defp status_from(pid) when is_pid(pid) do
    __MODULE__
    |> GenServer.call(:get_status, Application.get_env(:aprsme, :is_call_timeout_ms, 5_000))
    |> merge_storage_stats()
  catch
    # GenServer exists but isn't responding — treat as disconnected but
    # fall back to the rotate.aprs2.net default server string.
    :exit, _ -> disconnected_status(~c"rotate.aprs2.net")
  end

  # The storage stats come from Postgres. They run here in the caller, never
  # inside the Is GenServer: a slow database must not stall the socket reader
  # or make a healthy connection look disconnected.
  defp merge_storage_stats(status) do
    {stored_packet_count, oldest_packet_timestamp} = safe_packet_storage_stats()
    %{status | stored_packet_count: stored_packet_count, oldest_packet_timestamp: oldest_packet_timestamp}
  end

  # Build the "I'm not connected" status map. `default_server` is only used
  # when the application config has no server set; pass nil to mean "use
  # whatever is in config, or nil".
  defp disconnected_status(default_server) do
    server = Application.get_env(:aprsme, :aprs_is_server, default_server)
    port = Application.get_env(:aprsme, :aprs_is_port, 14_580)
    {stored_packet_count, oldest_packet_timestamp} = safe_packet_storage_stats()

    %{
      connected: false,
      server: server_to_string(server),
      port: port,
      connected_at: nil,
      uptime_seconds: 0,
      login_id: Application.get_env(:aprsme, :aprs_is_login_id, "W5ISP"),
      filter: resolve_default_filter(),
      packet_stats: default_packet_stats(),
      stored_packet_count: stored_packet_count,
      oldest_packet_timestamp: oldest_packet_timestamp
    }
  end

  defp safe_packet_storage_stats do
    {Aprsme.Packets.get_total_packet_count(), Aprsme.Packets.get_oldest_packet_timestamp()}
  rescue
    DBConnection.OwnershipError ->
      {0, nil}
  catch
    :exit, _ ->
      {0, nil}
  end

  # Server methods

  @spec connect_to_aprs_is(String.t() | charlist(), pos_integer()) ::
          {:ok, :ssl.sslsocket()} | {:error, any()}
  defp connect_to_aprs_is(server, port) do
    # Additional safeguard: prevent connections in test environment
    env = Application.get_env(:aprsme, :env)
    disable_connection = Application.get_env(:aprsme, :disable_aprs_connection, false)

    do_connect_to_aprs_is(server, port, env, disable_connection)
  end

  defp do_connect_to_aprs_is(_server, _port, :test, _) do
    Logger.warning("Attempted APRS-IS connection blocked in test environment")
    {:error, :test_environment_blocked}
  end

  defp do_connect_to_aprs_is(_server, _port, _, true) do
    Logger.warning("Attempted APRS-IS connection blocked in test environment")
    {:error, :test_environment_blocked}
  end

  defp do_connect_to_aprs_is(server, port, _env, false) do
    Logger.debug("Connecting to: #{server}:#{port}")
    opts = [:binary, active: true]
    server_string = to_server_string(server)
    :gen_tcp.connect(String.to_charlist(server_string), port, opts)
  end

  defp to_server_string(server) when is_list(server), do: List.to_string(server)
  defp to_server_string(server) when is_binary(server), do: server

  # The config always defines `aprs_is_default_filter` (nil when APRS_FILTER
  # is unset), which defeats the get_env/3 default, so a stored nil or blank
  # value must fall back to the documented regional filter explicitly.
  @spec resolve_default_filter() :: String.t()
  defp resolve_default_filter do
    case Application.get_env(:aprsme, :aprs_is_default_filter, @default_filter) do
      filter when is_binary(filter) ->
        if String.trim(filter) == "", do: @default_filter, else: filter

      _ ->
        @default_filter
    end
  end

  @spec send_login_string(:ssl.sslsocket(), String.t(), String.t(), String.t()) ::
          :ok | {:error, any()}
  defp send_login_string(socket, aprs_user_id, aprs_passcode, filter) do
    login_string =
      "user #{aprs_user_id} pass #{aprs_passcode} vers aprs.me 0.1 filter #{filter}\r\n"

    Logger.info("Sending login string: user #{aprs_user_id} pass ***** vers aprs.me 0.1 filter #{filter}")

    :gen_tcp.send(socket, login_string)
  end

  defp create_timer(timeout) do
    token = make_ref()
    {Process.send_after(self(), {:aprsme_no_message_timeout, token}, timeout), token}
  end

  defp create_keepalive_timer(interval) do
    token = make_ref()
    {Process.send_after(self(), {:send_keepalive, token}, interval), token}
  end

  @impl true
  def handle_cast(:disconnect_for_shutdown, state) do
    Logger.info("Closing APRS-IS connection for shutdown")
    _ = if socket = state.socket, do: :gen_tcp.close(socket)
    {:noreply, %{state | shutting_down: true, socket: nil}}
  end

  @impl true
  def handle_call(:get_status, _from, state) do
    connected = state.socket != nil

    # In-memory state only. The two storage stats are filled in by the caller
    # of get_status/0 (see merge_storage_stats/1) so a slow Postgres cannot
    # stall the socket reader or pile up inbound APRS-IS data in the mailbox.
    status = %{
      connected: connected,
      server: server_to_string(state.server),
      port: state.port,
      connected_at: if(connected, do: state.connected_at),
      uptime_seconds: if(connected, do: DateTime.diff(DateTime.utc_now(), state.connected_at), else: 0),
      login_id: state.login_params.user_id,
      filter: state.login_params.filter,
      packet_stats: current_packet_stats(state.packet_stats),
      stored_packet_count: nil,
      oldest_packet_timestamp: nil
    }

    {:reply, status, state}
  end

  @impl true
  def handle_info({:aprsme_no_message_timeout, token}, state) do
    cond do
      token != state.timer_token ->
        # Stale timeout from a cancelled timer that was already in transit.
        {:noreply, state}

      state.socket == nil ->
        Logger.debug("Timeout occurred while not connected - ignoring")
        {:noreply, state}

      true ->
        Logger.error("Socket timeout detected. Killing genserver.")
        {:stop, :aprsme_timeout, state}
    end
  end

  @impl true
  def handle_info({:send_keepalive, token}, state) do
    cond do
      token != state.keepalive_token ->
        # Stale keepalive from a cancelled timer that was already in transit.
        # Dropping it kills the orphaned chain instead of rescheduling forever.
        {:noreply, state}

      state.socket == nil ->
        Logger.debug("Skipping keepalive - not connected to APRS-IS")
        # Do not reschedule: a fresh keepalive timer is created on reconnect.
        {:noreply, %{state | keepalive_timer: nil, keepalive_token: nil}}

      true ->
        # Send a comment line as keepalive (APRS-IS standard)
        case :gen_tcp.send(state.socket, "# keepalive\r\n") do
          :ok ->
            Logger.debug("Sent keepalive")
            {keepalive_timer, keepalive_token} = create_keepalive_timer(@keepalive_interval)
            {:noreply, %{state | keepalive_timer: keepalive_timer, keepalive_token: keepalive_token}}

          {:error, reason} ->
            Logger.error("Failed to send keepalive: #{inspect(reason)}")
            {:stop, :normal, state}
        end
    end
  end

  @impl true
  def handle_info({:tcp, socket, data}, %{socket: socket} = state) do
    handle_socket_data(data, state)
  end

  # Data from a stale socket (already closed or replaced) is ignored.
  def handle_info({:tcp, _socket, _data}, state) do
    {:noreply, state}
  end

  @impl true
  def handle_info({:backpressure, :activate}, %{socket: nil} = state) do
    {:noreply, state}
  end

  def handle_info({:backpressure, :activate}, %{backpressure_active: true} = state) do
    {:noreply, state}
  end

  def handle_info({:backpressure, :activate}, state) do
    _ = :inet.setopts(state.socket, active: false)
    cancel_timer(state.timer)
    safety_valve_timer = Process.send_after(self(), :backpressure_safety_valve, @backpressure_safety_valve_timeout)

    Logger.warning("Backpressure activated — socket set to passive mode")

    {:noreply,
     %{state | backpressure_active: true, timer: nil, timer_token: nil, safety_valve_timer: safety_valve_timer}}
  end

  @impl true
  def handle_info({:backpressure, :deactivate}, %{backpressure_active: false} = state) do
    {:noreply, state}
  end

  def handle_info({:backpressure, :deactivate}, %{socket: nil} = state) do
    cancel_safety_valve(state)
    {:noreply, %{state | backpressure_active: false, safety_valve_timer: nil}}
  end

  def handle_info({:backpressure, :deactivate}, state) do
    _ = :inet.setopts(state.socket, active: true)
    cancel_safety_valve(state)
    cancel_timer(state.timer)
    {timer, timer_token} = create_timer(@aprs_timeout)

    Logger.info("Backpressure deactivated — socket resumed active mode")

    {:noreply, %{state | backpressure_active: false, safety_valve_timer: nil, timer: timer, timer_token: timer_token}}
  end

  @impl true
  def handle_info(:backpressure_safety_valve, %{backpressure_active: false} = state) do
    {:noreply, state}
  end

  def handle_info(:backpressure_safety_valve, %{socket: nil} = state) do
    {:noreply, %{state | backpressure_active: false, safety_valve_timer: nil}}
  end

  def handle_info(:backpressure_safety_valve, state) do
    Logger.warning("Backpressure safety valve triggered — forcing resume after timeout")
    _ = :inet.setopts(state.socket, active: true)
    cancel_timer(state.timer)
    {timer, timer_token} = create_timer(@aprs_timeout)

    {:noreply, %{state | backpressure_active: false, safety_valve_timer: nil, timer: timer, timer_token: timer_token}}
  end

  @impl true
  def handle_info({:tcp_closed, socket}, %{socket: socket} = state) do
    Logger.warning("Socket has been closed by remote server - will reconnect")
    {:noreply, disconnect_and_reconnect(state, "tcp_closed")}
  end

  # Close notification for a stale socket — a reconnect is already pending.
  def handle_info({:tcp_closed, _socket}, state) do
    {:noreply, state}
  end

  @impl true
  def handle_info({:tcp_error, socket, reason}, %{socket: socket} = state) do
    Logger.error("Connection error: #{inspect(reason)} - will reconnect")
    {:noreply, disconnect_and_reconnect(state, "tcp_error: #{reason}")}
  end

  # Error notification for a stale socket — a reconnect is already pending.
  def handle_info({:tcp_error, _socket, _reason}, state) do
    {:noreply, state}
  end

  @impl true
  def handle_info(:reconnect, %{shutting_down: true} = state) do
    {:noreply, state}
  end

  def handle_info(:reconnect, %{socket: nil} = state) do
    Logger.info("Attempting to reconnect to APRS-IS...")

    case connect_to_aprs_is(state.server, state.port) do
      {:ok, socket} ->
        case send_login_string(
               socket,
               state.login_params.user_id,
               state.login_params.passcode,
               state.login_params.filter
             ) do
          :ok ->
            Logger.info("Successfully reconnected to APRS-IS")
            _ = ConnectionEvents.record(:connected, "reconnect")
            {timer, timer_token} = create_timer(@aprs_timeout)
            {keepalive_timer, keepalive_token} = create_keepalive_timer(@keepalive_interval)

            # Is is a long-lived GenServer that survives disconnect/reconnect
            # (same pid), so the producer's :DOWN-based backpressure reset
            # never fires here. Explicitly re-sync it.
            Aprsme.PacketProducer.reset_backpressure()

            {:noreply,
             reset_failure(%{
               state
               | socket: socket,
                 # Uptime is the age of *this* connection, not of the process.
                 connected_at: DateTime.utc_now(),
                 timer: timer,
                 timer_token: timer_token,
                 keepalive_timer: keepalive_timer,
                 keepalive_token: keepalive_token,
                 backpressure_active: false,
                 safety_valve_timer: nil
             })}

          error ->
            Logger.warning("Failed to login to APRS-IS: #{inspect(error)}, will retry in 10 seconds")
            :gen_tcp.close(socket)
            schedule_reconnect(10_000)
            {:noreply, track_failure(state)}
        end

      error ->
        Logger.warning("Unable to reconnect to APRS-IS: #{inspect(error)}, will retry in 10 seconds")
        schedule_reconnect(10_000)
        {:noreply, track_failure(state)}
    end
  end

  # A queued :reconnect that fires while already connected (e.g. scheduled by a
  # duplicate tcp_error/tcp_closed pair) must not open a parallel connection.
  def handle_info(:reconnect, state) do
    Logger.debug("Ignoring reconnect request - already connected")
    {:noreply, state}
  end

  defp handle_socket_data(data, state) do
    current_time = System.system_time(:second)

    buffer = state.buffer <> data
    {complete_lines, remaining_buffer} = extract_complete_lines(buffer)

    packet_count =
      Enum.reduce(complete_lines, 0, fn line, count ->
        trimmed = String.trim(line)

        cond do
          trimmed == "" ->
            count

          # Server comments and keepalives (`# aprsc ...`) are not packets.
          String.starts_with?(trimmed, "#") ->
            dispatch(trimmed)
            count

          true ->
            dispatch(trimmed)
            count + 1
        end
      end)

    packet_stats = PacketStats.record(state.packet_stats, current_time, packet_count)

    cond do
      # Incomplete line exceeded the APRS maximum: a malformed frame from a
      # misbehaving peer. Drop the connection instead of buffering unboundedly.
      byte_size(remaining_buffer) > @max_packet_length ->
        handle_oversized_buffer(remaining_buffer, state, packet_stats)

      # No complete frame arrived: leave the liveness timer untouched so a
      # newline-free stream cannot keep the connection alive indefinitely.
      complete_lines == [] ->
        {:noreply, %{state | packet_stats: packet_stats, buffer: remaining_buffer}}

      # Framing progress made: reset liveness and retain the incomplete tail.
      true ->
        cancel_timer(state.timer)
        {timer, timer_token} = create_timer(@aprs_timeout)

        {:noreply,
         %{state | timer: timer, timer_token: timer_token, packet_stats: packet_stats, buffer: remaining_buffer}}
    end
  end

  # An incomplete frame exceeded @max_packet_length. Close the socket, drop the
  # malformed buffered bytes, and schedule a reconnect.
  defp handle_oversized_buffer(tail, state, packet_stats) do
    Logger.warning(
      "Oversized APRS-IS frame received (#{byte_size(tail)} bytes, max #{@max_packet_length}) - " <>
        "dropping connection and reconnecting"
    )

    if state.socket, do: :gen_tcp.close(state.socket)

    {:noreply, %{disconnect_and_reconnect(state, "oversized frame") | buffer: "", packet_stats: packet_stats}}
  end

  # Tear down the active connection and schedule a reconnect. Shared by socket
  # close/error paths and the oversized-frame guard.
  defp disconnect_and_reconnect(state, reason) do
    _ = if state.socket, do: ConnectionEvents.record(:disconnected, reason)

    cancel_timer(state.timer)
    cancel_keepalive_timer(state.keepalive_timer)
    cancel_safety_valve(state)

    _ = if state.shutting_down, do: :ok, else: schedule_reconnect(5000)

    # `buffer` holds the unterminated tail of a line from the connection being
    # torn down. Keeping it would glue that fragment onto the first line the next
    # connection sends, corrupting a packet (or mis-framing the login reply).
    track_failure(%{
      state
      | socket: nil,
        buffer: "",
        timer: nil,
        timer_token: nil,
        keepalive_timer: nil,
        keepalive_token: nil,
        backpressure_active: false,
        safety_valve_timer: nil
    })
  end

  # Extract complete lines from buffer, returning {complete_lines, remaining_buffer}
  @spec extract_complete_lines(String.t()) :: {[String.t()], String.t()}
  defp extract_complete_lines(buffer) do
    # Split by both \r\n and \n to handle different line endings
    parts = String.split(buffer, ~r/\r?\n/, parts: :infinity)

    # The last part might be incomplete
    case parts do
      [] ->
        {[], ""}

      [single] ->
        # No newline found, entire buffer is incomplete
        {[], single}

      parts ->
        # Last element might be incomplete line
        {complete, [maybe_incomplete]} = Enum.split(parts, -1)

        # If buffer ended with newline, maybe_incomplete will be empty string
        if String.ends_with?(buffer, "\n") or String.ends_with?(buffer, "\r\n") do
          {complete ++ [maybe_incomplete], ""}
        else
          {complete, maybe_incomplete}
        end
    end
  end

  @impl true
  def terminate(reason, state) do
    # Do Shutdown Stuff
    Logger.info("Terminating APRS-IS connection: #{inspect(reason)}")

    # Log any remaining buffered data
    case Map.get(state, :buffer, "") do
      "" -> :ok
      buffer -> Logger.warning("Terminating with incomplete packet in buffer: #{inspect(buffer)}")
    end

    # Cancel timers
    _ = if timer = Map.get(state, :timer), do: Process.cancel_timer(timer)
    _ = if timer = Map.get(state, :keepalive_timer), do: Process.cancel_timer(timer)
    _ = if timer = Map.get(state, :safety_valve_timer), do: Process.cancel_timer(timer)

    # Close socket
    case Map.get(state, :socket) do
      nil ->
        :ok

      socket ->
        # Record the stop so a restart or leadership handoff counts as
        # downtime rather than leaving a stale `connected` as the newest event.
        _ = ConnectionEvents.record(:disconnected, "process terminating: #{inspect(reason)}")
        Logger.info("Closing socket")
        :gen_tcp.close(socket)
    end

    :normal
  end

  @impl true
  def code_change(_old_vsn, state, _extra) do
    {:ok, state}
  end

  @spec dispatch(binary) :: :ok
  defp dispatch("# logresp " <> rest) do
    if String.contains?(rest, "unverified") do
      Logger.warning("APRS-IS login unverified: #{String.trim(rest)}")
    else
      Logger.info("APRS-IS login accepted: #{String.trim(rest)}")
    end
  end

  defp dispatch("#" <> comment_text) do
    Logger.debug("COMMENT: " <> String.trim(comment_text))
  end

  defp dispatch(message) do
    case Aprs.parse(message) do
      {:ok, parsed_message} ->
        # Use GenStage pipeline for efficient batch processing
        try do
          # Set received_at and convert struct to map — PacketConsumer.prepare_packet_for_insert
          # handles extract_additional_data and normalize_data_type, so don't duplicate here.
          current_time = DateTime.truncate(DateTime.utc_now(), :second)

          attrs =
            parsed_message
            |> Map.put(:received_at, current_time)
            |> Map.put(:raw_packet, message)

          Aprsme.PacketProducer.submit_packet(attrs)
        rescue
          error ->
            Logger.error("Exception while submitting packet from #{inspect(parsed_message.sender)}: #{inspect(error)}")
            Logger.debug("Raw message: #{inspect(message)}")
            Logger.debug("Parsed message: #{inspect(parsed_message)}")
        end

      {:error, :invalid_packet} ->
        Logger.debug("PARSE ERROR: invalid packet")
        handle_malformed(message, %{message: "Invalid packet format", type: "ParseError"})

      {:error, error} ->
        # The parser reports some rejections as atoms (:packet_too_large);
        # BadPacket stores text.
        error_text = if is_binary(error), do: error, else: inspect(error)
        Logger.debug("PARSE ERROR: " <> error_text)
        handle_malformed(message, %{message: error_text, type: "ParseError"})
    end
  end

  # Route malformed evidence through the BadPacket admission budget before any
  # asynchronous work is spawned. Under a flood, admit/1 sheds: the drop is
  # counted and neither a task nor a database insert happens.
  defp handle_malformed(message, error) do
    :telemetry.execute([:aprsme, :is, :parse_error], %{count: 1}, %{})

    _ =
      case safe_admit_bad_packet(message) do
        :ok ->
          message
          |> store_bad_packet_task(error)
          |> count_pool_drop()

        :shed ->
          :ok
      end

    :ok
  end

  defp store_bad_packet_task(message, error) do
    Aprsme.BroadcastTaskSupervisor.async_execute(fn ->
      Aprsme.Packets.store_bad_packet(message, error)
    end)
  end

  # A full task pool sheds the storage task entirely, and a refused start_child
  # (supervisor restarting, :noproc) loses it the same way: without a counter
  # either drop is invisible next to admitted-then-shed packets. A task that
  # starts and later crashes is not a pool drop and stays out of this counter.
  defp count_pool_drop(:dropped), do: emit_pool_drop()
  defp count_pool_drop({:error, _reason}), do: emit_pool_drop()
  defp count_pool_drop(_result), do: :ok

  defp emit_pool_drop, do: :telemetry.execute([:aprsme, :is, :task_pool_drop], %{count: 1}, %{})

  # The bad-packet rate limiter keeps its ETS table in a separate process. While
  # that process restarts the table is gone and admission raises ArgumentError;
  # fail open (admit) rather than crashing the APRS-IS connection on a
  # malformed line.
  defp safe_admit_bad_packet(message) do
    Aprsme.Packets.admit_bad_packet(message)
  rescue
    ArgumentError -> :ok
  end

  @spec server_to_string(String.t() | charlist() | any()) :: String.t()
  defp server_to_string(server) when is_list(server), do: List.to_string(server)
  defp server_to_string(server) when is_binary(server), do: server
  defp server_to_string(server), do: to_string(server)

  # Counters only move when packets arrive, so a stalled feed would keep showing
  # its last busy second. Settle the rate against the clock at read time.
  defp current_packet_stats(stats) do
    now = System.system_time(:second)

    stats
    |> Map.put(:packets_per_second, PacketStats.per_second(stats, now))
    |> Map.put(:packets_per_minute, PacketStats.per_minute(stats, now))
  end

  @spec default_packet_stats() :: PacketStats.t()
  defp default_packet_stats do
    %PacketStats{last_second_timestamp: System.system_time(:second)}
  end

  defp cancel_safety_valve(%{safety_valve_timer: nil}), do: :ok

  defp cancel_safety_valve(%{safety_valve_timer: timer}) do
    _ = Process.cancel_timer(timer)
    :ok
  end

  defp cancel_timer(nil), do: :ok

  defp cancel_timer(ref) do
    _ = Process.cancel_timer(ref)
    :ok
  end

  defp cancel_keepalive_timer(nil), do: :ok

  defp cancel_keepalive_timer(ref) do
    _ = Process.cancel_timer(ref)
    :ok
  end

  defp schedule_reconnect(delay) do
    Process.send_after(self(), :reconnect, delay)
  end

  # Track a connection failure. If we've been failing continuously for
  # @fallback_timeout_seconds, switch to the fallback server until next restart.
  defp track_failure(state) do
    now = DateTime.utc_now()
    failure_started_at = state.failure_started_at || now

    if DateTime.diff(now, failure_started_at) >= @fallback_timeout_seconds and
         not Application.get_env(:aprsme, :aprs_is_using_fallback, false) do
      Logger.warning(
        "Failed to connect to APRS-IS for #{@fallback_timeout_seconds}s, " <>
          "falling back to #{@fallback_server}"
      )

      Application.put_env(:aprsme, :aprs_is_using_fallback, true)
      %{state | failure_started_at: failure_started_at, server: @fallback_server}
    else
      %{state | failure_started_at: failure_started_at}
    end
  end

  # Reset the failure tracking on a successful connection. `state.server` is
  # kept as-is: it is the server we actually connected to, which may be the
  # fallback — reporting the primary here would mislabel the status.
  defp reset_failure(state) do
    Application.delete_env(:aprsme, :aprs_is_using_fallback)
    %{state | failure_started_at: nil}
  end
end
