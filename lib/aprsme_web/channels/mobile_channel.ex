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

  alias Aprsme.ApiMetrics
  alias Aprsme.Packets
  alias Aprsme.PlausibleAnalytics
  alias AprsmeWeb.Live.Shared.CoordinateUtils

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
  @max_search_results 200
  @max_bounds_area_deg 1000

  @impl true
  def join("mobile:packets", _payload, socket) do
    Logger.info("Mobile client joined packets channel")
    {:ok, %{message: "Connected to APRS mobile channel"}, socket}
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

      track_event(socket, "ws_subscribe_bounds")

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
    # allowance it needs for the real one later.
    if socket.assigns[:subscribed] && socket.assigns[:bounds] do
      with :ok <- check_rate_limit(socket, "unsubscribe", @unsubscribe_limit) do
        Aprsme.SpatialPubSub.unregister_client(socket.assigns.client_id)
        Phoenix.PubSub.unsubscribe(Aprsme.PubSub, "spatial:subscriber:#{socket.assigns.client_id}")

        socket =
          socket
          |> assign(:subscribed, false)
          |> assign(:bounds, nil)

        Logger.info("Mobile client #{socket.assigns[:client_id]} unsubscribed from packet stream")

        {:reply, {:ok, %{message: "Unsubscribed from packet stream"}}, socket}
      end
    else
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
      case search_callsign(query, limit) do
        {:ok, results} ->
          track_event(socket, "ws_search_callsign")
          {:reply, {:ok, %{results: results, count: length(results)}}, socket}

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
          track_event(socket, "ws_subscribe_callsign")

          hours_back = payload |> Map.get("hours_back", 24) |> ensure_integer(24)
          # Max 1 week
          hours_back = min(hours_back, 168)

          subscribe_then_load_history(socket, callsign, hours_back)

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
      with :ok <- check_rate_limit(socket, "unsubscribe_callsign", @unsubscribe_limit) do
        callsign = socket.assigns.tracked_callsign

        socket =
          socket
          |> remove_callsign_subscription()
          |> assign(:tracked_callsign, nil)

        Logger.info("Mobile client #{socket.assigns[:client_id]} unsubscribed from callsign: #{callsign}")

        {:reply, {:ok, %{message: "Unsubscribed from callsign updates"}}, socket}
      end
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
    if should_queue_packet?(socket, packet) do
      packet_data = build_mobile_packet(packet)
      push(socket, "packet", packet_data)
    end

    {:noreply, socket}
  end

  def handle_info(_message, socket) do
    {:noreply, socket}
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
        track_event(socket, "ws_update_bounds")
        update_subscription_bounds(socket, bounds)

      {:error, reason} ->
        {:reply, {:error, %{message: reason}}, socket}
    end
  end

  defp release_bounds_subscription(socket) do
    if socket.assigns[:subscribed] && socket.assigns[:client_id] do
      Aprsme.SpatialPubSub.unregister_client(socket.assigns.client_id)
      Phoenix.PubSub.unsubscribe(Aprsme.PubSub, "spatial:subscriber:#{socket.assigns.client_id}")
    end

    socket
    |> assign(:subscribed, false)
    |> assign(:bounds, nil)
    |> assign(:client_id, nil)
  end

  defp release_callsign_subscription(socket) do
    socket
    |> remove_callsign_subscription()
    |> assign(:tracked_callsign, nil)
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
    client_id = "mobile_#{System.unique_integer([:positive])}"

    case Aprsme.SpatialPubSub.register_viewport(client_id, bounds) do
      {:ok, topic} ->
        :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

        # Store client info in socket
        socket =
          socket
          |> assign(:client_id, client_id)
          |> assign(:bounds, bounds)
          |> assign(:subscribed, true)

        Logger.info("Mobile client #{client_id} subscribed to bounds: #{inspect(bounds)}")

        # Load and send historical packets
        socket = load_historical_packets(socket, bounds, payload)

        {:reply, {:ok, %{bounds: bounds, message: "Subscribed to packet stream"}}, socket}

      {:error, :invalid_bounds} ->
        {:reply, {:error, %{message: "Invalid bounds"}}, socket}

      {:error, reason} ->
        {:reply, {:error, %{message: "Failed to subscribe: #{reason}"}}, socket}
    end
  end

  # Subscribe first, then load history. The other order leaves a window (the
  # whole history query) in which a packet from the callsign is neither in the
  # history nor delivered live. Packets that arrive while the history loads
  # queue in this process and go out after it; a packet can appear in both,
  # which clients drop by id.
  defp subscribe_then_load_history(socket, callsign, hours_back) do
    case track_callsign(socket, callsign) do
      {:reply, {:ok, _} = reply, socket} ->
        {:reply, reply, load_callsign_history(socket, callsign, hours_back)}

      failure ->
        failure
    end
  end

  defp track_callsign(socket, callsign) do
    case ensure_callsign_subscription(socket) do
      {:ok, socket} ->
        # Store tracked callsign in socket
        socket = assign(socket, :tracked_callsign, callsign)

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
      # station (see PacketConsumer.build_broadcast_info/2). Match the tracked
      # callsign against both fields so a station's object/item packets still
      # reach subscribers tracking the station, and tracking an object or item
      # by name keeps working.
      callsign_matches?(get_field(packet, :sender) || "", tracked_callsign) or
        callsign_matches?(get_field(packet, :base_callsign) || "", tracked_callsign)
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
  # bucket is keyed on the peer IP, so clients sharing one NAT/CGNAT egress
  # share a budget — keep the limits generous. Returns :ok on allow or a
  # {:reply, ..., socket} tuple that propagates straight out of the with block
  # to the channel reply path on deny.
  defp check_rate_limit(socket, op) do
    check_rate_limit(socket, op, @expensive_op_limit)
  end

  defp check_rate_limit(socket, op, limit) do
    ip = Map.get(socket.assigns, :peer_ip, "unknown")
    key = "mobile_channel:#{op}:#{ip}"

    case Aprsme.RateLimiter.hit(key, @expensive_op_scale, limit) do
      {:allow, _count} ->
        :ok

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
    if socket.assigns[:subscribed] && socket.assigns[:bounds] do
      Aprsme.SpatialPubSub.unregister_client(socket.assigns.client_id)
    end

    if callsign_subscription_active?(socket) do
      Aprsme.SpatialPubSub.unregister_client(socket.assigns.callsign_client_id)
    end

    :ok
  end

  defp validate_bounds(%{north: north, south: south, east: east, west: west}) do
    cond do
      not all_numeric?(north, south, east, west) ->
        {:error, "All bounds must be numeric"}

      # Private functions
      not valid_latitudes?(north, south) ->
        {:error, "Latitude must be between -90 and 90"}

      not valid_longitudes?(east, west) ->
        {:error, "Longitude must be between -180 and 180"}

      north <= south ->
        {:error, "North must be greater than south"}

      bounds_area_too_large?(north, south, east, west) ->
        emit_payload_rejected("bounds_area_too_large", %{area: bounds_area(north, south, east, west)})
        {:error, "Viewport area too large (max #{@max_bounds_area_deg} sq degrees)"}

      true ->
        :ok
    end
  end

  defp bounds_area(north, south, east, west) do
    width = if west > east, do: 360 - (west - east), else: east - west
    height = abs(north - south)
    width * height
  end

  defp bounds_area_too_large?(north, south, east, west) do
    bounds_area(north, south, east, west) > @max_bounds_area_deg
  end

  defp all_numeric?(north, south, east, west) do
    is_number(north) and is_number(south) and is_number(east) and is_number(west)
  end

  defp valid_latitudes?(north, south) do
    north >= -90 and north <= 90 and south >= -90 and south <= 90
  end

  defp valid_longitudes?(east, west) do
    east >= -180 and east <= 180 and west >= -180 and west <= 180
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
    # Extract coordinates
    {lat, lon, _data_extended} = CoordinateUtils.get_coordinates(packet)

    # Build minimal packet data for mobile
    %{
      id: get_field(packet, :id),
      callsign: get_field(packet, :sender) || get_field(packet, :base_callsign),
      lat: to_float(lat),
      lng: to_float(lon),
      timestamp: packet |> get_field(:received_at) |> format_timestamp(),
      symbol_table_id: get_field(packet, :symbol_table_id, "/"),
      symbol_code: get_field(packet, :symbol_code, ">"),
      comment: get_field(packet, :comment),
      altitude: get_field(packet, :altitude),
      speed: get_field(packet, :speed),
      course: get_field(packet, :course),
      path: get_field(packet, :path)
    }
    |> Enum.reject(fn {_k, v} -> is_nil(v) end)
    |> Map.new()
  end

  defp get_field(packet, field, default \\ nil) when is_map(packet) do
    Map.get(packet, field) || Map.get(packet, to_string(field), default)
  end

  defp to_float(nil), do: nil
  defp to_float(value) when is_float(value), do: value
  defp to_float(value) when is_integer(value), do: value * 1.0

  defp to_float(value) when is_binary(value) do
    case Float.parse(value) do
      {float, _} -> float
      :error -> nil
    end
  end

  defp to_float(%Decimal{} = value), do: Decimal.to_float(value)
  defp to_float(_), do: nil

  defp format_timestamp(nil), do: nil

  defp format_timestamp(%DateTime{} = dt) do
    DateTime.to_iso8601(dt)
  end

  defp format_timestamp(%NaiveDateTime{} = ndt) do
    ndt
    |> DateTime.from_naive!("Etc/UTC")
    |> DateTime.to_iso8601()
  end

  defp format_timestamp(_), do: nil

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
      not Aprsme.Callsign.valid_prefix?(prefix) -> {:error, :invalid_prefix}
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

  defp load_callsign_history(socket, callsign, hours_back) do
    packets =
      try do
        Packets.get_callsign_history(callsign, hours_back, 1000)
      rescue
        error ->
          Logger.error("Error loading callsign history: #{inspect(error)}")
          []
      end

    Logger.info("Loaded #{length(packets)} historical packets for callsign #{callsign}")

    # Send batched "packets" events — see push_packets_batch/2.
    push_packets_batch(socket, packets)

    socket
  end

  # Callers must pass an admission-validated pattern (see subscribe_callsign);
  # do_callsign_match/2 still refuses an empty literal prefix rather than
  # treating it as match-all.
  @spec callsign_matches?(String.t(), String.t()) :: boolean()
  defp callsign_matches?(packet_callsign, tracked_callsign) do
    do_callsign_match(String.upcase(packet_callsign), String.upcase(tracked_callsign))
  end

  @spec do_callsign_match(String.t(), String.t()) :: boolean()
  defp do_callsign_match(callsign, callsign), do: true

  defp do_callsign_match(packet_callsign, tracked_callsign) do
    prefix = tracked_callsign |> String.split("*", parts: 2) |> hd()

    cond do
      # A bare or leading wildcard reduces to an empty literal prefix. Never
      # treat that as match-all, even if a pattern reaches the matcher without
      # passing admission.
      prefix == "" ->
        false

      String.contains?(tracked_callsign, "*") ->
        String.starts_with?(packet_callsign, prefix)

      true ->
        String.starts_with?(packet_callsign, tracked_callsign <> "-")
    end
  end

  defp update_subscription_bounds(socket, bounds) do
    client_id = socket.assigns.client_id

    # No-op short-circuit: unchanged bounds need no SpatialPubSub work. This
    # removes the cheapest churn vector — a client replaying the same viewport.
    if Map.get(socket.assigns, :bounds) == bounds do
      {:reply, {:ok, %{bounds: bounds, message: "Bounds updated"}}, socket}
    else
      case Aprsme.SpatialPubSub.update_viewport(client_id, bounds) do
        :ok ->
          finish_bounds_update(socket, bounds)

        {:error, :invalid_bounds} ->
          {:reply, {:error, %{message: "Invalid bounds"}}, socket}

        {:error, :not_registered} ->
          # The SpatialPubSub server was restarted and lost our registration.
          # Re-register without re-subscribing: our PubSub topic is derived from
          # the client_id and the existing subscription survives a restart.
          reregister_viewport(socket, client_id, bounds)

        {:error, reason} ->
          Logger.warning("Failed to update viewport for #{client_id}: #{inspect(reason)}")
          {:reply, {:error, %{message: "Failed to update bounds: #{reason}"}}, socket}
      end
    end
  end

  defp reregister_viewport(socket, client_id, bounds) do
    case Aprsme.SpatialPubSub.register_viewport(client_id, bounds) do
      {:ok, _topic} ->
        finish_bounds_update(socket, bounds)

      {:error, :invalid_bounds} ->
        {:reply, {:error, %{message: "Invalid bounds"}}, socket}

      {:error, reason} ->
        Logger.warning("Failed to re-register viewport for #{client_id}: #{inspect(reason)}")
        {:reply, {:error, %{message: "Failed to update bounds: #{reason}"}}, socket}
    end
  end

  defp finish_bounds_update(socket, bounds) do
    socket = assign(socket, :bounds, bounds)

    Logger.debug("Mobile client #{socket.assigns.client_id} updated bounds: #{inspect(bounds)}")

    {:reply, {:ok, %{bounds: bounds, message: "Bounds updated"}}, socket}
  end

  defp ensure_callsign_subscription(socket) do
    if callsign_subscription_active?(socket) do
      {:ok, socket}
    else
      # One registration per socket: taking an unbounded callsign subscription
      # replaces any bounded viewport so a client cannot hold both and double
      # its SpatialPubSub footprint.
      socket = release_bounds_subscription(socket)

      client_id = "mobile_callsign_#{System.unique_integer([:positive])}"

      case Aprsme.SpatialPubSub.register_unbounded(client_id) do
        {:ok, topic} ->
          :ok = Phoenix.PubSub.subscribe(Aprsme.PubSub, topic)

          {:ok,
           socket
           |> assign(:callsign_client_id, client_id)
           |> assign(:callsign_subscription_active, true)}

        {:error, reason} ->
          {:error, "Failed to subscribe to callsign updates: #{reason}", socket}
      end
    end
  end

  defp remove_callsign_subscription(socket) do
    if callsign_subscription_active?(socket) do
      Aprsme.SpatialPubSub.unregister_client(socket.assigns.callsign_client_id)
      Phoenix.PubSub.unsubscribe(Aprsme.PubSub, "spatial:subscriber:#{socket.assigns.callsign_client_id}")

      socket
      |> assign(:callsign_client_id, nil)
      |> assign(:callsign_subscription_active, false)
    else
      socket
    end
  end

  defp callsign_subscription_active?(socket) do
    Map.get(socket.assigns, :callsign_subscription_active, false)
  end

  defp track_event(socket, event_name) do
    ip = Map.get(socket.assigns, :peer_ip, "unknown")
    ua = Map.get(socket.assigns, :user_agent, "unknown")

    PlausibleAnalytics.track(
      %{user_agent: ua, remote_ip: ip, request_path: "/mobile/websocket"},
      event_name
    )

    ApiMetrics.track(%{}, event_name)
  end
end
