defmodule AprsmeWeb.MobileChannel do
  @moduledoc """
  Channel for mobile clients to receive real-time APRS packets filtered by geographic bounds.

  ## Usage

  1. Connect to socket: wss://aprs.me/mobile/websocket
  2. Join channel: mobile:packets
  3. Subscribe to bounds: push "subscribe_bounds" with bounds payload
  4. Receive packets: listen for "packet" events
  5. Update bounds: push "update_bounds" with new bounds

  ## Messages

  ### Client -> Server

  - "subscribe_bounds" - Subscribe to packets within geographic bounds
    Payload: %{north: float, south: float, east: float, west: float}

  - "update_bounds" - Update subscription bounds (e.g., when user pans/zooms map)
    Payload: %{north: float, south: float, east: float, west: float}

  - "unsubscribe" - Stop receiving packets

  - "search_callsign" - Search for callsigns matching a pattern
    Payload: %{query: string, limit: integer (optional)}

  - "subscribe_callsign" - Subscribe to live updates for a callsign pattern
    Payload: %{callsign: string, hours_back: integer (optional)}

  - "unsubscribe_callsign" - Stop receiving updates for tracked callsign

  ### Server -> Client

  - "packet" - New APRS packet within subscribed bounds or matching tracked callsign
    Payload: %{
      id: string,
      callsign: string,
      lat: float,
      lng: float,
      timestamp: string (ISO 8601),
      symbol_table_id: string,
      symbol_code: string,
      comment: string (optional),
      altitude: float (optional),
      speed: float (optional),
      course: integer (optional),
      path: string (optional)
    }

  - "subscription_confirmed" - Bounds subscription successful
    Payload: %{bounds: map, message: string}
  """
  use AprsmeWeb, :channel

  alias Aprsme.Callsign
  alias Aprsme.Packets
  alias AprsmeWeb.Live.Shared.PacketView
  alias AprsmeWeb.Live.Shared.ViewportSubscription
  alias AprsmeWeb.MobileAnalytics

  require Logger

  # Per-socket rate limits on the expensive operations. Streaming packet
  # delivery is unaffected — these only guard client-initiated queries.
  @expensive_op_limit 30
  @expensive_op_scale 60_000

  # Unsubscribes are cheap but touch the SpatialPubSub GenServer; a generous
  # dedicated bucket keeps a spamming client from monopolising it while never
  # inconveniencing a real one.
  @unsubscribe_limit 120

  # update_bounds is the map-pan path. Legitimate clients pan at a few frames
  # per second, so it gets its own, more generous bucket than the one-shot
  # subscribe/search ops: 120 per 60s (2 pans/sec sustained) is comfortable for
  # a human panning a map while still capping anonymous churn well below a
  # sustained stream that could monopolise the SpatialPubSub GenServer.
  @update_bounds_limit 120

  # Each bucket above is per socket. On top of that, every op also charges a
  # per-source-IP aggregate bucket at this multiple of its per-socket limit, so
  # one host cannot multiply the per-socket budgets by opening many sockets
  # (it may open 30 per minute), while a small office NAT with a few clients
  # still fits comfortably.
  @per_ip_multiplier 4

  # Payload size limits. Search query length is validated by
  # Packets.search_callsigns/2 alongside the rest of the prefix rules.
  @max_callsign_length 20

  # Minimum literal prefix length for a callsign subscription. Mirrors
  # Packets.search_callsigns/2's @min_search_prefix so a bare or leading
  # wildcard can never reduce to an empty prefix that matches every packet.
  @min_callsign_prefix 2

  # Invariant: a socket holds at most ONE SpatialPubSub registration. A bounded
  # viewport and an unbounded callsign subscription are mutually exclusive, so a
  # client cannot hold both or re-register repeatedly to accumulate server
  # state. Enforced structurally by release_*_subscription/1 below, not by a
  # counter.

  # Maximum search results returned to mobile clients
  # Reject bounds viewports larger than this (square degrees); prevents
  # clients from subscribing to "global" feeds.
  @max_search_results 500
  @max_bounds_area_deg 1000

  # Delay before re-registering with SpatialPubSub after it dies. The
  # supervisor restarts it quickly, so a short delay usually finds the new
  # pid already registered under the module name; the retry loop covers the
  # gap when it does not. Each retry doubles the delay (capped), and after
  # @spatial_restore_attempts the socket gives up so a permanent refusal such
  # as :client_limit_exceeded cannot spin against the GenServer for the rest
  # of the session. The next :DOWN or client subscribe push starts a fresh
  # round.
  @spatial_restore_delay_ms Application.compile_env(:aprsme, :mobile_spatial_restore_delay_ms, 200)
  @spatial_restore_max_delay_ms 5_000
  @spatial_restore_attempts 6

  @impl true
  def join("mobile:packets", _payload, socket) do
    Logger.info("Mobile client joined packets channel")
    {:ok, %{message: "Connected to APRS mobile channel"}, ensure_spatial_monitor(socket)}
  end

  # Validate bounds
  @impl true
  def handle_in(
        "subscribe_bounds",
        %{"north" => north, "south" => south, "east" => east, "west" => west} = payload,
        socket
      ) do
    # Inside the limiter: a denied frame costs no log line, and the payload
    # itself is never logged — only the event name — so a hostile frame
    # cannot inject log content or flood logs.
    with :ok <- check_rate_limit(socket, "subscribe_bounds") do
      Logger.debug("Mobile websocket received subscribe_bounds")

      MobileAnalytics.track(socket.assigns, "ws_subscribe_bounds")

      bounds = %{
        north: ensure_float(north),
        south: ensure_float(south),
        east: ensure_float(east),
        west: ensure_float(west)
      }

      case validate_bounds(bounds) do
        :ok -> subscribe_to_bounds(socket, bounds, payload)
        {:error, reason} -> {:reply, {:error, %{message: reason}}, socket}
      end
    end
  end

  @impl true
  def handle_in("update_bounds", %{"north" => north, "south" => south, "east" => east, "west" => west}, socket) do
    with :ok <- check_rate_limit(socket, "update_bounds", @update_bounds_limit) do
      Logger.debug("Mobile websocket received update_bounds")

      bounds = %{
        north: ensure_float(north),
        south: ensure_float(south),
        east: ensure_float(east),
        west: ensure_float(west)
      }

      apply_bounds_update(socket, bounds)
    end
  end

  @impl true
  def handle_in("unsubscribe", _payload, socket) do
    # The budget is charged only when there is something to release: an idle
    # client retrying unsubscribe must not burn the shared per-source
    # allowance it needs for the real one later. A callsign subscription
    # counts as something to release: it is the only stream a callsign
    # client holds, so "Not subscribed" must never be the reply while
    # packets still flow.
    cond do
      socket.assigns[:subscribed] && socket.assigns[:bounds] ->
        with :ok <- check_rate_limit(socket, "unsubscribe", @unsubscribe_limit) do
          client_id = socket.assigns.client_id
          socket = release_bounds_subscription(socket)

          Logger.info("Mobile client #{client_id} unsubscribed from packet stream")

          {:reply, {:ok, %{message: "Unsubscribed from packet stream"}}, socket}
        end

      socket.assigns[:tracked_callsign] ->
        release_callsign_stream(socket, "unsubscribe")

      true ->
        {:reply, {:ok, %{message: "Not subscribed"}}, socket}
    end
  end

  @impl true
  def handle_in("search_callsign", %{"query" => query} = payload, socket) when is_binary(query) do
    with :ok <- check_rate_limit(socket, "search_callsign") do
      Logger.debug("Mobile websocket received search_callsign")

      limit =
        payload
        |> Map.get("limit", 50)
        |> ensure_integer(50)
        |> min(@max_search_results)

      # Packets.search_callsigns/2 owns query validation: it rejects empty,
      # bare-wildcard and leading-wildcard queries that would otherwise scan the
      # retained packet history.
      # One extra row is fetched so a full page is reported as truncated
      # rather than looking like the end of the result set.
      case search_callsign(query, limit + 1) do
        {:ok, fetched} ->
          MobileAnalytics.track(socket.assigns, "ws_search_callsign")
          results = Enum.take(fetched, limit)

          {:reply, {:ok, %{results: results, count: length(results), truncated: length(fetched) > limit}}, socket}

        {:error, reason} ->
          emit_payload_rejected("search_callsign_#{reason}", %{length: byte_size(query)})
          {:reply, {:error, %{message: search_error_message(reason)}}, socket}
      end
    end
  end

  @impl true
  def handle_in("subscribe_callsign", %{"callsign" => callsign} = payload, socket) when is_binary(callsign) do
    with :ok <- check_rate_limit(socket, "subscribe_callsign") do
      Logger.debug("Mobile websocket received subscribe_callsign")

      # Normalize callsign - trim whitespace and convert to uppercase
      callsign = callsign |> String.trim() |> String.upcase()

      case validate_subscribe_callsign(callsign) do
        {:ok, _prefix} ->
          MobileAnalytics.track(socket.assigns, "ws_subscribe_callsign")

          hours_back = payload |> Map.get("hours_back", 24) |> ensure_integer(24)
          # Max 1 week
          hours_back = min(hours_back, 168)

          limit = payload |> Map.get("limit", 1000) |> ensure_integer(1000)
          # Same historical cap subscribe_bounds documents.
          limit = limit |> max(1) |> min(5000)

          subscribe_then_load_history(socket, callsign, hours_back, limit)

        {:error, reason} ->
          emit_payload_rejected("subscribe_callsign_#{reason}", %{length: byte_size(callsign)})
          {:reply, {:error, %{message: subscribe_callsign_error_message(reason)}}, socket}
      end
    end
  end

  @impl true
  def handle_in("unsubscribe_callsign", _payload, socket) do
    # Same charge-only-on-release rule as unsubscribe above.
    if socket.assigns[:tracked_callsign] do
      release_callsign_stream(socket, "unsubscribe_callsign")
    else
      {:reply, {:ok, %{message: "Not tracking any callsign"}}, socket}
    end
  end

  # Terminal clause: an unknown event, a missing key, or a mistyped value
  # arrives here instead of raising FunctionClauseError/ArgumentError and
  # crashing the channel (and minting an ErrorTracker row per frame). The
  # payload itself is never logged or mirrored into telemetry — only its
  # rough shape — so a hostile frame cannot inject log content.
  def handle_in(event, payload, socket) do
    # Telemetry stays (cheap, aggregated); the log drops to debug because this
    # clause sits behind no rate limit — one socket can push unknown events at
    # line rate, and a warning per frame hands log volume to the client. The
    # event name goes through inspect/1 so a hostile frame cannot embed
    # newlines or escape sequences to forge log content.
    Logger.debug("Mobile channel unmatched event: #{inspect(event)}")

    :telemetry.execute(
      [:aprsme, :payload, :rejected],
      %{count: 1},
      %{reason: "unmatched_event", payload_type: inspect_type(payload)}
    )

    {:reply, {:error, %{message: "Unsupported event or malformed payload"}}, socket}
  end

  defp inspect_type(value) when is_map(value), do: "map"
  defp inspect_type(value) when is_list(value), do: "list"
  defp inspect_type(value) when is_binary(value), do: "binary"
  defp inspect_type(value) when is_number(value), do: "number"
  defp inspect_type(value) when is_boolean(value), do: "boolean"
  defp inspect_type(value) when is_nil(value), do: "nil"
  defp inspect_type(_value), do: "other"

  @impl true
  def handle_info({:spatial_packet, packet}, socket) do
    # A broadcast already in flight can land after the registration it
    # targeted was released; without the subscription gate an unsubscribed
    # socket would still push it.
    if subscribed?(socket) and should_queue_packet?(socket, packet) do
      packet_data = build_mobile_packet(packet)
      push(socket, "packet", packet_data)
    end

    {:noreply, socket}
  end

  # SpatialPubSub restarted: its registrations are in-memory, so every socket
  # must re-register or live packets stop arriving silently. The socket's
  # PubSub topic subscription survives the restart because the topic is
  # derived from the client id.
  def handle_info({:DOWN, _ref, :process, pid, _reason}, socket) do
    if pid == socket.assigns[:spatial_pubsub_pid] do
      socket =
        socket
        |> assign(:spatial_pubsub_pid, nil)
        |> restart_spatial_restore()

      {:noreply, socket}
    else
      {:noreply, socket}
    end
  end

  def handle_info(:restore_spatial_registration, socket) do
    socket =
      socket
      |> assign(:spatial_restore_timer, nil)
      |> ensure_spatial_monitor()

    if socket.assigns[:spatial_pubsub_pid] do
      {:noreply, reregister_spatial(socket)}
    else
      # Still restarting: retry with backoff until the supervisor brings
      # SpatialPubSub back, the attempts run out, or this socket goes away.
      {:noreply, schedule_spatial_restore(socket, :not_running)}
    end
  end

  # SpatialPubSub drops packets without coordinates before fan-out, so while a
  # callsign is tracked the channel also listens on the writer's all-packets
  # topic to deliver status, message, telemetry and other positionless frames
  # live. Only positionless packets are forwarded here: positioned ones
  # already arrive as :spatial_packet through the unbounded registration, and
  # pushing both would duplicate every position beacon.
  def handle_info({:postgres_packet, packet}, socket) do
    if socket.assigns[:tracked_callsign] && positionless?(packet) &&
         should_queue_packet?(socket, packet) do
      push(socket, "packet", build_mobile_packet(packet))
    end

    {:noreply, socket}
  end

  def handle_info(_message, socket) do
    {:noreply, socket}
  end

  defp ensure_spatial_monitor(socket) do
    case Process.whereis(Aprsme.SpatialPubSub) do
      nil ->
        socket

      pid ->
        if socket.assigns[:spatial_pubsub_pid] == pid do
          socket
        else
          Process.monitor(pid)
          assign(socket, :spatial_pubsub_pid, pid)
        end
    end
  end

  defp reregister_spatial(socket) do
    cond do
      callsign_subscription_active?(socket) ->
        restore_registration(socket, fn ->
          Aprsme.SpatialPubSub.register_unbounded(socket.assigns.callsign_client_id)
        end)

      socket.assigns[:subscribed] && socket.assigns[:client_id] && socket.assigns[:bounds] ->
        restore_registration(socket, fn ->
          ViewportSubscription.re_register_viewport(socket.assigns.client_id, socket.assigns.bounds)
        end)

      true ->
        assign(socket, :spatial_restore_attempts, 0)
    end
  end

  defp restore_registration(socket, register) do
    case register.() do
      :ok ->
        assign(socket, :spatial_restore_attempts, 0)

      {:ok, _topic} ->
        assign(socket, :spatial_restore_attempts, 0)

      {:error, reason} ->
        # Leave a retry pending so a transient refusal (for example capacity
        # churn during a mass re-register) does not permanently silence the
        # socket.
        schedule_spatial_restore(socket, reason)
    end
  end

  # Starts a fresh round of re-register attempts, for a new trigger (a
  # SpatialPubSub :DOWN or a client re-subscribe) rather than a retry.
  defp restart_spatial_restore(socket) do
    socket
    |> assign(:spatial_restore_attempts, 0)
    |> schedule_spatial_restore(nil)
  end

  defp schedule_spatial_restore(socket, reason) do
    attempts = socket.assigns[:spatial_restore_attempts] || 0
    client_id = socket.assigns[:callsign_client_id] || socket.assigns[:client_id]

    cond do
      socket.assigns[:spatial_restore_timer] ->
        # A retry is already pending; a second timer would only double the
        # load on SpatialPubSub.
        socket

      attempts >= @spatial_restore_attempts ->
        Logger.warning(
          "Giving up re-registering mobile client #{inspect(client_id)} with SpatialPubSub after #{attempts} attempts: #{inspect(reason)}"
        )

        socket

      true ->
        if reason do
          Logger.debug(
            "Re-register of mobile client #{inspect(client_id)} with SpatialPubSub failed: #{inspect(reason)}, retrying"
          )
        end

        delay = min(@spatial_restore_delay_ms * Integer.pow(2, attempts), @spatial_restore_max_delay_ms)
        timer = Process.send_after(self(), :restore_spatial_registration, delay)

        assign(socket, spatial_restore_timer: timer, spatial_restore_attempts: attempts + 1)
    end
  end

  defp apply_bounds_update(socket, bounds) do
    if Map.get(socket.assigns, :subscribed, false) do
      do_bounds_update(socket, bounds)
    else
      {:reply, {:error, %{message: "Not subscribed. Call subscribe_bounds first."}}, socket}
    end
  end

  defp do_bounds_update(socket, bounds) do
    case validate_bounds(bounds) do
      :ok ->
        MobileAnalytics.track(socket.assigns, "ws_update_bounds")
        update_subscription_bounds(socket, bounds)

      {:error, reason} ->
        {:reply, {:error, %{message: reason}}, socket}
    end
  end

  defp release_bounds_subscription(socket) do
    # ViewportSubscription owns unregister+unsubscribe; the mobile assigns
    # (:subscribed/:bounds) are layered on top. The old guard skipped the
    # unregister when subscribed was already false.
    socket =
      if socket.assigns[:subscribed] && socket.assigns[:client_id] do
        ViewportSubscription.release_viewport(socket, socket.assigns.client_id, :client_id)
      else
        assign(socket, :client_id, nil)
      end

    socket
    |> assign(:subscribed, false)
    |> assign(:bounds, nil)
  end

  defp release_callsign_subscription(socket) do
    socket
    |> remove_callsign_subscription()
    |> assign(:tracked_callsign, nil)
  end

  defp release_callsign_stream(socket, event) do
    with :ok <- check_rate_limit(socket, event, @unsubscribe_limit) do
      callsign = socket.assigns.tracked_callsign

      socket = release_callsign_subscription(socket)

      Logger.info("Mobile client #{socket.assigns[:client_id]} unsubscribed from callsign: #{callsign}")

      {:reply, {:ok, %{message: "Unsubscribed from callsign updates"}}, socket}
    end
  end

  defp subscribe_to_bounds(socket, bounds, payload) do
    # Enforces the one-registration-per-socket invariant: release any prior
    # bounds subscription AND any unbounded callsign subscription before
    # registering a fresh bounded viewport, so a client cannot hold both or
    # accumulate duplicate subscriptions.
    socket =
      socket
      |> release_bounds_subscription()
      |> release_callsign_subscription()

    # Generate a fresh unique client ID
    client_id = ViewportSubscription.mint_client_id("mobile_")

    case ViewportSubscription.subscribe_viewport(socket, client_id, bounds, :client_id) do
      {:ok, socket} ->
        # Store client info in socket
        socket =
          socket
          |> assign(:bounds, bounds)
          |> assign(:subscribed, true)
          |> ensure_spatial_monitor()

        Logger.info("Mobile client #{client_id} subscribed to bounds: #{inspect(bounds)}")

        # Load and send historical packets
        socket = load_historical_packets(socket, bounds, payload)

        {:reply, {:ok, %{bounds: bounds, message: "Subscribed to packet stream"}}, socket}

      {:error, :invalid_bounds, socket} ->
        {:reply, {:error, %{message: "Invalid bounds"}}, socket}

      {:error, reason, socket} ->
        {:reply, {:error, %{message: "Failed to subscribe: #{reason}"}}, socket}
    end
  end

  # Subscribe first, then load history. The other order leaves a window (the
  # whole history query) in which a packet from the callsign is neither in the
  # history nor delivered live. Packets that arrive while the history loads
  # queue in this process and go out after it; a packet can appear in both,
  # which clients drop by id.
  defp subscribe_then_load_history(socket, callsign, hours_back, limit) do
    case track_callsign(socket, callsign) do
      {:reply, {:ok, _} = reply, socket} ->
        {:reply, reply, load_callsign_history(socket, callsign, hours_back, limit)}

      failure ->
        failure
    end
  end

  defp track_callsign(socket, callsign) do
    case ensure_callsign_subscription(socket) do
      {:ok, socket} ->
        # Store tracked callsign in socket
        socket =
          socket
          |> assign(:tracked_callsign, callsign)
          |> subscribe_all_packets_topic()

        {:reply, {:ok, %{callsign: callsign, message: "Subscribed to callsign updates"}}, socket}

      {:error, reason, socket} ->
        {:reply, {:error, %{message: reason}}, socket}
    end
  end

  # One registration per socket (see ensure_callsign_subscription/1): while a
  # callsign is tracked the viewport is always released, so bounds can never
  # be non-nil here and there is no bounds fallback to consult.
  defp should_queue_packet?(socket, packet) do
    if tracked_callsign = socket.assigns[:tracked_callsign] do
      # The broadcast payload's :sender carries the display identifier — for
      # object/item packets that is the object/item name, not the originating
      # station (see PacketIngest.build_broadcast_info/2). Match the tracked
      # callsign against the originating sender (:original_sender, falling
      # back to base_callsign for payloads that predate it) so a station's
      # object/item packets reach subscribers tracking the station by SSID,
      # and matching :sender keeps tracking an object by name working.
      Callsign.matches?(
        get_field(packet, :original_sender) || get_field(packet, :base_callsign) || "",
        tracked_callsign,
        :base_or_prefix
      ) or
        Callsign.matches?(get_field(packet, :sender) || "", tracked_callsign, :base_or_prefix)
    else
      true
    end
  end

  defp emit_payload_rejected(reason, meta) do
    Logger.warning("Mobile channel payload rejected: #{reason}", meta)

    :telemetry.execute(
      [:aprsme, :payload, :rejected],
      %{count: 1},
      %{reason: reason}
    )
  end

  # Rate limiter for the client-initiated handlers (subscribe_bounds,
  # subscribe_callsign, search_callsign, update_bounds, unsubscribe*). The
  # bucket is keyed on the transport pid (one per websocket), so each socket
  # holds its own budget as the API docs claim and clients sharing one
  # NAT/CGNAT egress do not share a pan or search allowance. The channel pid
  # would not do: a re-join on the same socket replaces the channel process
  # and would start a fresh bucket, so a client could loop phx_join to reset
  # its allowance. The transport pid survives re-joins. Returns :ok on allow or a
  # {:reply, ..., socket} tuple that propagates straight out of the with
  # block to the channel reply path on deny.
  #
  # The per-socket bucket alone would let one host scale its budget with the
  # number of sockets it opens, so an allowed request also charges a per-IP
  # aggregate bucket (@per_ip_multiplier times the per-socket limit). The
  # per-socket bucket is checked first so a socket already over its own budget
  # does not drain the allowance its NAT neighbours share.
  defp check_rate_limit(socket, op) do
    check_rate_limit(socket, op, @expensive_op_limit)
  end

  defp check_rate_limit(socket, op, limit) do
    ip = Map.get(socket.assigns, :peer_ip, "unknown")

    with {:allow, _count} <- Aprsme.RateLimiter.hit({socket.transport_pid, op}, @expensive_op_scale, limit),
         {:allow, _count} <-
           Aprsme.RateLimiter.hit({:ip, ip, op}, @expensive_op_scale, limit * @per_ip_multiplier) do
      :ok
    else
      {:deny, retry_after} ->
        # A denial costs no log line: a client looping pushes can produce them
        # at line rate, and prod runs at :info. The telemetry counter carries
        # the signal instead.
        Logger.debug("Mobile channel rate-limited op=#{op} client=#{inspect(self())}")

        :telemetry.execute(
          [:aprsme, :mobile_channel, :rate_limited],
          %{count: 1},
          %{op: op}
        )

        {:reply, {:error, %{message: "Rate limit exceeded; retry later", retry_after_ms: retry_after}}, socket}
    end
  end

  # Push packets to the client in moderately sized batches under the new
  # `packets` event. Keeps the per-packet `packet` event format intact for
  # streaming deliveries; bulk historical loads move through this path so
  # clients don't get hit with 5000 individual WebSocket frames.
  @packets_batch_size 100
  defp push_packets_batch(_socket, []), do: :ok

  defp push_packets_batch(socket, packets) do
    packets
    |> Stream.map(&build_mobile_packet/1)
    |> Stream.chunk_every(@packets_batch_size)
    |> Enum.each(fn chunk ->
      push(socket, "packets", %{packets: chunk, count: length(chunk)})
    end)
  end

  # Clean up on terminate
  @impl true
  def terminate(_reason, socket) do
    # Unregister only — the process is dying so PubSub.unsubscribe is
    # unnecessary, but the release helpers do it harmlessly.
    _ =
      if socket.assigns[:subscribed] && socket.assigns[:bounds] do
        _ = ViewportSubscription.release_viewport(socket, socket.assigns[:client_id], :client_id)
      end

    _ =
      if callsign_subscription_active?(socket) do
        _ =
          ViewportSubscription.release_unbounded(
            socket,
            true,
            socket.assigns[:callsign_client_id],
            :callsign_client_id,
            :callsign_subscription_active
          )
      end

    :ok
  end

  # The mobile validator shares Aprsme.Bounds' coercion/range/area arithmetic
  # under the :strict policy (longitudes are NOT wrapped — an out-of-range
  # edge is an error, not a silent viewport) plus the stricter 1_000 deg²
  # area cap. Error reasons map onto the channel's user-facing messages in
  # the same precedence order the old cond ladder used.
  defp validate_bounds(bounds) do
    case Aprsme.Bounds.validate(bounds, policy: :strict, max_area: @max_bounds_area_deg) do
      {:ok, _validated} ->
        :ok

      {:error, reason} ->
        bounds_error_reply(reason, bounds)
    end
  end

  defp bounds_error_reply(:non_numeric, _bounds), do: {:error, "All bounds must be numeric"}
  defp bounds_error_reply(:latitude_out_of_range, _bounds), do: {:error, "Latitude must be between -90 and 90"}
  defp bounds_error_reply(:longitude_out_of_range, _bounds), do: {:error, "Longitude must be between -180 and 180"}
  defp bounds_error_reply(:inverted, _bounds), do: {:error, "North must be greater than south"}

  defp bounds_error_reply(:area_too_large, bounds) do
    emit_payload_rejected("bounds_area_too_large", %{area: Aprsme.Bounds.area(bounds)})
    {:error, "Viewport area too large (max #{@max_bounds_area_deg} sq degrees)"}
  end

  # Bignum JSON integers can't be multiplied by 1.0 (ArithmeticError) and are
  # never valid coordinates, so convert only values inside float range and let
  # the rest fall to nil → the invalid-bounds reply instead of a channel crash.
  defp ensure_float(value) when is_integer(value) and abs(value) <= 1.0e15, do: value * 1.0
  defp ensure_float(value) when is_integer(value), do: nil
  defp ensure_float(value) when is_float(value), do: value

  defp ensure_float(value) when is_binary(value) do
    case Float.parse(String.trim(value)) do
      {float, ""} -> float
      _ -> nil
    end
  end

  defp ensure_float(_value), do: nil

  defp ensure_integer(value, _default) when is_integer(value), do: value

  defp ensure_integer(value, default) when is_binary(value) do
    case Integer.parse(String.trim(value)) do
      {int, _} -> int
      :error -> default
    end
  end

  defp ensure_integer(_value, default), do: default

  defp build_mobile_packet(packet) do
    packet
    |> PacketView.of()
    |> PacketView.to_map()
  end

  defp get_field(packet, field, default \\ nil) when is_map(packet) do
    Map.get(packet, field) || Map.get(packet, to_string(field), default)
  end

  defp load_historical_packets(socket, bounds, payload) do
    # Get optional parameters from payload
    limit = payload |> Map.get("limit", 1000) |> ensure_integer(1000)
    hours_back = payload |> Map.get("hours_back", 1) |> ensure_integer(1)

    # Ensure reasonable limits
    limit = min(limit, 5000)
    hours_back = min(hours_back, 24)

    # Query historical packets within bounds
    bounds_list = [
      bounds.west,
      bounds.south,
      bounds.east,
      bounds.north
    ]

    params = %{
      bounds: bounds_list,
      limit: limit,
      hours_back: hours_back
    }

    Logger.debug("Mobile client loading historical packets with params: #{inspect(params)}")

    packets =
      try do
        Packets.get_recent_packets(params)
      rescue
        error ->
          Logger.error("Error loading historical packets for mobile client: #{inspect(error)}")
          []
      end

    Logger.info("Loaded #{length(packets)} historical packets for mobile client")

    # Send historical packets as batched "packets" events rather than one
    # "packet" frame per row — previously a single subscription could queue
    # thousands of WebSocket frames.
    push_packets_batch(socket, packets)

    socket
  end

  defp search_callsign(query, limit) do
    case Packets.search_callsigns(query, limit) do
      {:ok, results} = ok ->
        Logger.info("Search for #{inspect(query)} returned #{length(results)} results")
        ok

      {:error, _reason} = error ->
        error
    end
  rescue
    error ->
      Logger.error("Error searching callsigns: #{inspect(error)}")
      {:ok, []}
  end

  defp search_error_message(:prefix_too_short), do: "Query must start with at least 2 callsign characters"

  defp search_error_message(:prefix_too_long), do: "Query too long (max 20 characters)"

  defp search_error_message(:invalid_wildcard), do: "Wildcards are only allowed as a single trailing '*'"

  defp search_error_message(:invalid_prefix), do: "Query must be a callsign prefix (letters, digits and '-')"

  # Validates a normalized callsign subscription pattern. Mirrors
  # Packets.search_callsigns/2's prefix rules: strip trailing "*" then require
  # a meaningful literal prefix of at least @min_callsign_prefix bytes that is
  # a transport-safe callsign prefix. Bare, leading, interior and prefixless
  # wildcards are rejected so a pattern can never reduce to an empty prefix
  # that matches every packet.
  defp validate_subscribe_callsign(callsign) do
    prefix = String.trim_trailing(callsign, "*")

    cond do
      String.contains?(prefix, "*") -> {:error, :invalid_wildcard}
      byte_size(prefix) < @min_callsign_prefix -> {:error, :prefix_too_short}
      byte_size(prefix) > @max_callsign_length -> {:error, :prefix_too_long}
      not Callsign.valid_prefix?(prefix) -> {:error, :invalid_prefix}
      true -> {:ok, prefix}
    end
  end

  defp subscribe_callsign_error_message(:prefix_too_short),
    do: "Callsign must start with at least #{@min_callsign_prefix} characters"

  defp subscribe_callsign_error_message(:prefix_too_long),
    do: "Callsign too long (max #{@max_callsign_length} characters)"

  defp subscribe_callsign_error_message(:invalid_wildcard), do: "Wildcards are only allowed as a single trailing '*'"

  defp subscribe_callsign_error_message(:invalid_prefix),
    do: "Callsign must be a callsign prefix (letters, digits and '-')"

  defp load_callsign_history(socket, callsign, hours_back, limit) do
    packets =
      try do
        Packets.get_callsign_history(callsign, hours_back, limit)
      rescue
        error ->
          Logger.error("Error loading callsign history: #{inspect(error)}")
          []
      end

    Logger.info("Loaded #{length(packets)} historical packets for callsign #{callsign}")

    # The replay is newest-first capped at `limit` rows, so a full page means
    # the window likely held more and the earliest history was dropped. The
    # meta event lets the client mark the track as truncated instead of
    # silently plotting a partial window.
    push(socket, "callsign_history", %{
      callsign: callsign,
      hours_back: hours_back,
      count: length(packets),
      truncated: length(packets) >= limit
    })

    # Send batched "packets" events — see push_packets_batch/2.
    push_packets_batch(socket, packets)

    socket
  end

  # The mobile callsign match rule (wildcard prefix / base+SSID prefix,
  # empty prefix never matches) lives in Aprsme.Callsign.matches?/3 as the
  # :base_or_prefix variant; see should_queue_packet?/2 for the call site.

  defp update_subscription_bounds(socket, bounds) do
    client_id = socket.assigns.client_id

    # No-op short-circuit: unchanged bounds need no SpatialPubSub work. This
    # removes the cheapest churn vector — a client replaying the same viewport.
    if Map.get(socket.assigns, :bounds) == bounds do
      {:reply, {:ok, %{bounds: bounds, message: "Bounds updated"}}, socket}
    else
      # ViewportSubscription.update_viewport/3 folds in the :not_registered
      # recovery: SpatialPubSub restarts lose registrations, and re-registering
      # without resubscribing is correct here because our PubSub topic is
      # derived from the client_id and the existing subscription survives.
      case ViewportSubscription.update_viewport(client_id, bounds) do
        :ok ->
          finish_bounds_update(socket, bounds)

        {:error, :invalid_bounds} ->
          {:reply, {:error, %{message: "Invalid bounds"}}, socket}

        {:error, reason} ->
          Logger.warning("Failed to update viewport for #{client_id}: #{inspect(reason)}")
          {:reply, {:error, %{message: "Failed to update bounds: #{reason}"}}, socket}
      end
    end
  end

  defp finish_bounds_update(socket, bounds) do
    socket = assign(socket, :bounds, bounds)

    Logger.debug("Mobile client #{socket.assigns.client_id} updated bounds: #{inspect(bounds)}")

    {:reply, {:ok, %{bounds: bounds, message: "Bounds updated"}}, socket}
  end

  defp ensure_callsign_subscription(socket) do
    if callsign_subscription_active?(socket) do
      # SpatialPubSub restarts wipe registrations while the PubSub topic
      # subscription survives, so a re-subscribe refreshes the registration
      # instead of short-circuiting on the socket assign. A failure (for
      # example SpatialPubSub still restarting) schedules the backoff retry
      # rather than failing the client; no :DOWN is coming on this path, so
      # nothing else would repair it.
      socket =
        case Aprsme.SpatialPubSub.register_unbounded(socket.assigns.callsign_client_id) do
          {:ok, _topic} ->
            assign(socket, :spatial_restore_attempts, 0)

          {:error, reason} ->
            Logger.warning(
              "Re-subscribe could not refresh callsign registration #{inspect(socket.assigns.callsign_client_id)}: #{inspect(reason)}"
            )

            restart_spatial_restore(socket)
        end

      {:ok, ensure_spatial_monitor(socket)}
    else
      # One registration per socket: taking an unbounded callsign subscription
      # replaces any bounded viewport so a client cannot hold both and double
      # its SpatialPubSub footprint.
      socket = release_bounds_subscription(socket)

      client_id = ViewportSubscription.mint_client_id("mobile_callsign_")

      case ViewportSubscription.subscribe_unbounded(
             socket,
             client_id,
             :callsign_client_id,
             :callsign_subscription_active
           ) do
        {:ok, socket} ->
          {:ok, ensure_spatial_monitor(socket)}

        {:error, reason, socket} ->
          {:error, "Failed to subscribe to callsign updates: #{reason}", socket}
      end
    end
  end

  defp remove_callsign_subscription(socket) do
    socket
    |> ViewportSubscription.release_unbounded(
      callsign_subscription_active?(socket),
      socket.assigns[:callsign_client_id],
      :callsign_client_id,
      :callsign_subscription_active
    )
    |> unsubscribe_all_packets_topic()
  end

  # The positionless-packet complement to the SpatialPubSub registration (see
  # the :postgres_packet handler). The topic carries every packet, so joining
  # it must track the callsign-subscription lifecycle exactly: joined in
  # track_callsign/2 and left in remove_callsign_subscription/1, which is also
  # reached from unsubscribe_callsign, the generic unsubscribe, and a switch
  # back to a bounds subscription. Channel termination needs no explicit
  # unsubscribe, since PubSub registrations die with the process.
  defp subscribe_all_packets_topic(socket) do
    if !socket.assigns[:callsign_feed_subscribed] do
      :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, "postgres:aprsme_packets")
    end

    assign(socket, :callsign_feed_subscribed, true)
  end

  defp unsubscribe_all_packets_topic(socket) do
    if socket.assigns[:callsign_feed_subscribed] do
      :ok = Phoenix.PubSub.unsubscribe(Aprsme.PubSub, "postgres:aprsme_packets")
    end

    assign(socket, :callsign_feed_subscribed, false)
  end

  defp positionless?(packet) do
    is_nil(get_field(packet, :lat)) or is_nil(get_field(packet, :lon))
  end

  defp callsign_subscription_active?(socket) do
    Map.get(socket.assigns, :callsign_subscription_active, false)
  end

  defp subscribed?(socket) do
    Map.get(socket.assigns, :subscribed, false) or callsign_subscription_active?(socket)
  end
end
