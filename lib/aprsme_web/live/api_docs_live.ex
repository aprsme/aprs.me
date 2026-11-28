defmodule AprsmeWeb.ApiDocsLive do
  @moduledoc """
  LiveView for API documentation page.
  """
  use AprsmeWeb, :live_view

  alias AprsmeWeb.Plugs.RateLimiter

  require Logger

  # Shared with the REST API's `:api` pipeline (see router.ex). The tester is
  # mounted on the ordinary browser LiveView session, so it never traverses that
  # pipeline — apply the same per-IP quota here and deliberately reuse the same
  # ETS key ("rate_limit:<ip>") so a client cannot reset its 100/min allowance
  # by switching from REST to this LiveView tester.
  @api_rate_limit_scale 60_000
  @api_rate_limit_limit 100
  @api_rate_limit_prefix "rate_limit"

  # In addition to the shared per-IP allowance, each socket gets its own budget
  # so a single socket cannot exhaust the shared IP bucket on its own.
  @socket_rate_limit_scale 60_000
  @socket_rate_limit_limit 20
  @socket_rate_limit_prefix "rate_limit_socket"

  @impl true
  def mount(_params, _session, socket) do
    {:ok,
     assign(socket,
       page_title: "API Documentation",
       test_callsign: "",
       loading: false,
       api_result: nil,
       error: nil,
       throttled: false,
       # connect_info only exists during mount, so resolve the client address
       # here and key the quota off the assign in handle_event/3.
       client_ip: RateLimiter.extract_socket_ip(socket)
     )}
  end

  @impl true
  def handle_event("update_callsign", %{"callsign" => callsign}, socket) do
    {:noreply, assign(socket, test_callsign: callsign, error: nil)}
  end

  @impl true
  def handle_event("test_api", %{"callsign" => callsign}, socket) do
    normalized_callsign = callsign |> String.trim() |> String.upcase()

    cond do
      normalized_callsign == "" ->
        {:noreply, assign(socket, error: "Please enter a callsign")}

      socket.assigns.loading ->
        # A lookup is already in flight; coalesce the duplicate event rather than
        # queueing another :call_api message behind it.
        {:noreply, socket}

      true ->
        case check_test_api_quota(socket) do
          :ok ->
            send(self(), {:call_api, normalized_callsign})
            {:noreply, assign(socket, loading: true, error: nil, api_result: nil, throttled: false)}

          :throttled ->
            {:noreply, assign(socket, throttled: true, loading: false)}
        end
    end
  end

  @impl true
  def handle_info({:call_api, callsign}, socket) do
    case make_http_request(callsign) do
      {:ok, json_result} ->
        {:noreply, assign(socket, loading: false, api_result: json_result)}

      {:error, error_message} ->
        {:noreply, assign(socket, loading: false, error: error_message)}
    end
  end

  defp check_test_api_quota(socket) do
    ip = socket.assigns.client_ip

    ip_key = "#{@api_rate_limit_prefix}:#{ip}"
    socket_key = "#{@socket_rate_limit_prefix}:#{socket.id}"

    with {:allow, _count} <-
           RateLimiter.check_rate_limit(ip_key, @api_rate_limit_scale, @api_rate_limit_limit),
         {:allow, _count} <-
           RateLimiter.check_rate_limit(
             socket_key,
             @socket_rate_limit_scale,
             @socket_rate_limit_limit
           ) do
      :ok
    else
      {:deny, _retry_after} -> :throttled
    end
  end

  defp make_http_request(callsign) do
    alias AprsmeWeb.Api.V1.CallsignJSON

    # The panel claims to call the API, so it runs the same lookup the
    # controller runs (no 30-day window, and object/item names resolve)
    # and renders it through the same JSON view.
    body =
      if Aprsme.Callsign.valid?(callsign) do
        case packets_module().get_latest_packet_for_callsign(callsign) do
          nil -> CallsignJSON.render("not_found.json", %{callsign: callsign})
          packet -> CallsignJSON.render("show.json", %{packet: packet})
        end
      else
        %{
          "error" => %{
            "message" => "Invalid callsign format",
            "code" => "generic_error"
          }
        }
      end

    {:ok, Jason.encode!(body, pretty: true)}
  rescue
    error ->
      # The inspect text of a Postgrex/Ecto exception carries the SQL
      # statement, module names and file paths; keep it in the log and off
      # the unauthenticated page.
      Logger.error("api docs tester lookup failed: #{Exception.message(error)}")

      {:error, "Request error: unable to complete the lookup"}
  end

  # Resolved per call so tests can point :packets_module at a stub. In
  # production the env is unset and the real context answers.
  defp packets_module do
    Application.get_env(:aprsme, :packets_module, Aprsme.Packets)
  end

  defp highlight_json(text) do
    Regex.replace(
      ~r/(?<!\\)("(?:[^"\\]|\\.)*")(?=\s*:)|(?<!\\)("(?:[^"\\]|\\.)*")|(\btrue\b|\bfalse\b)|(\bnull\b)|(-?\b\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)|([{}[\]\:,])/,
      text,
      fn
        _, key, "", "", "", "", "" ->
          ~s(<span class="json-key">#{key}</span>)

        _, "", str, "", "", "", "" ->
          ~s(<span class="json-string">#{str}</span>)

        _, "", "", bool, "", "", "" ->
          ~s(<span class="json-boolean">#{bool}</span>)

        _, "", "", "", null, "", "" ->
          ~s(<span class="json-null">#{null}</span>)

        _, "", "", "", "", num, "" ->
          ~s(<span class="json-number">#{num}</span>)

        _, "", "", "", "", "", punc ->
          ~s(<span class="json-punc">#{punc}</span>)
      end
    )
  end

  defp callsign_success_json, do: ~s|{
  "data": {
    "id": "d7249877-d4a6-45c2-b314-2a8a355d2566",
    "callsign": "N0CALL-9",
    "base_callsign": "N0CALL",
    "ssid": "9",
    "sender": "N0CALL-9",
    "destination": "APRS",
    "path": "WIDE1-1,WIDE2-1",
    "data_type": "position",
    "information_field": "!4740.00N/12200.00W>Mobile Station",
    "raw_packet": "N0CALL-9>APRS,WIDE1-1,WIDE2-1:!4740.00N/12200.00W>Mobile Station",
    "received_at": "2024-01-15T10:30:45Z",
    "region": null,
    "position": {
      "latitude": 47.666667,
      "longitude": -122.0,
      "course": 90,
      "speed": 35.5,
      "altitude": 500.0
    },
    "symbol": {
      "code": ">",
      "table_id": "/"
    },
    "comment": "Mobile Station",
    "timestamp": null,
    "aprs_messaging": false,
    "weather": null,
    "equipment": {
      "device_identifier": "APK004",
      "device_model": "TM-D710G",
      "device_vendor": "Kenwood",
      "device_class": "rig"
    },
    "message": null,
    "has_position": true,
    "inserted_at": "2024-01-15T10:30:45Z",
    "updated_at": "2024-01-15T10:30:45Z"
  }
}|

  defp callsign_not_found_json, do: ~s|{
  "data": null,
  "message": "No packets found for callsign N0CALL-9"
}|

  defp rate_limit_error_json, do: ~s|{"error": {"message": "Too many requests", "code": "rate_limited"}}|

  defp callsign_error_json, do: ~s|{
  "error": {
    "message": "Invalid callsign format",
    "code": "generic_error"
  }
}|

  defp weather_success_json, do: ~s|{
  "data": [
    {
      "callsign": "N0CALL-13",
      "base_callsign": "N0CALL",
      "position": {
        "lat": 37.7849,
        "lon": -122.4094
      },
      "distance_miles": 0.87,
      "weather": {
        "temperature": 72.5,
        "humidity": 65.0,
        "pressure": 1013.2,
        "wind_speed": 8.5,
        "wind_direction": 270,
        "wind_gust": 12.0,
        "rain_1h": 0.0,
        "rain_24h": 0.5,
        "rain_since_midnight": 0.3
      },
      "symbol": {
        "table_id": "/",
        "code": "_"
      },
      "comment": "Davis Vantage Pro2",
      "last_report": "2026-03-22T15:30:00Z"
    }
  ],
  "meta": {
    "count": 1,
    "params": {
      "latitude": 37.7749,
      "longitude": -122.4194,
      "radius_miles": 25.0,
      "hours": 6,
      "limit": 50
    }
  }
}|

  defp weather_empty_json, do: ~s|{
  "data": [],
  "meta": {
    "count": 0,
    "params": {
      "latitude": 0.0,
      "longitude": -180.0,
      "radius_miles": 10.0,
      "hours": 6,
      "limit": 50
    }
  }
}|

  defp weather_error_param_json, do: ~s|{
  "error": {
    "message": "Missing required parameter: lat",
    "code": "generic_error"
  }
}|

  defp weather_error_invalid_json, do: ~s|{
  "error": {
    "message": "Invalid latitude: must be between -90 and 90",
    "code": "generic_error"
  }
}|

  @impl true
  def render(assigns) do
    ~H"""
    <.page_container max_width="max-w-6xl">
      <div class="mb-8">
        <h1 class="text-4xl font-bold mb-4">APRS.me API Documentation</h1>
        <p class="text-lg text-gray-500 dark:text-gray-400">
          RESTful JSON API for accessing APRS packet data and station information.
        </p>
      </div>

      <!-- API Overview -->
      <div class="bg-white shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10 mb-8">
        <div class="px-6 py-8">
          <h2 class="text-2xl font-semibold text-gray-900 dark:text-white">Overview</h2>
          <p class="mb-4">
            The APRS.me API provides programmatic access to Amateur Radio APRS (Automatic Packet Reporting System)
            data. All API endpoints return JSON data and follow RESTful conventions.
          </p>

          <div class="grid md:grid-cols-2 gap-6 mt-6">
            <div class="bg-indigo-50 dark:bg-indigo-500/10 p-4 rounded-lg">
              <h3 class="font-semibold mb-2">Base URL</h3>
              <code class="text-sm bg-gray-100 dark:bg-gray-800 px-2 py-1 rounded">
                https://aprs.me/api/v1
              </code>
            </div>

            <div class="bg-green-50 dark:bg-green-500/10 p-4 rounded-lg">
              <h3 class="font-semibold mb-2">Content Type</h3>
              <code class="text-sm bg-gray-100 dark:bg-gray-800 px-2 py-1 rounded">
                application/json
              </code>
            </div>
          </div>

          <div class="rounded-md bg-yellow-50 p-4 dark:bg-yellow-500/10 mt-6">
            <div class="flex">
              <svg
                xmlns="http://www.w3.org/2000/svg"
                class="shrink-0 h-6 w-6 text-yellow-700 dark:text-yellow-400"
                fill="none"
                viewBox="0 0 24 24"
                stroke="currentColor"
              >
                <path
                  stroke-linecap="round"
                  stroke-linejoin="round"
                  stroke-width="2"
                  d="M12 9v2m0 4h.01m-6.938 4h13.856c1.54 0 2.502-1.667 1.732-2.5L13.732 4c-.77-.833-1.964-.833-2.732 0L3.732 16.5c-.77.833.192 2.5 1.732 2.5z"
                />
              </svg>
              <div class="ml-3">
                <h3 class="text-sm font-bold text-yellow-700 dark:text-yellow-400">Rate Limiting</h3>
                <div class="text-sm text-yellow-700 dark:text-yellow-400">
                  API requests are rate limited to 100 requests per minute per IP address. Exceeding this limit returns a 429 Too Many Requests response with a Retry-After header and the standard error envelope: <code>{rate_limit_error_json()}</code>.
                </div>
              </div>
            </div>
          </div>
        </div>
      </div>

      <!-- API Endpoints -->
      <div class="space-y-8">
        <!-- Callsign Endpoint -->
        <div class="bg-white shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
          <div class="px-6 py-8">
            <div class="flex items-center justify-between mb-4">
              <h2 class="text-xl font-semibold text-gray-900 dark:text-white">Get Latest Packet by Callsign</h2>
              <span class="inline-flex items-center rounded-md bg-green-100 px-2 py-1 text-xs font-medium text-green-700 dark:bg-green-400/10 dark:text-green-400">
                GET
              </span>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Endpoint</h3>
              <div class="bg-gray-100 dark:bg-gray-800 p-3 rounded-lg">
                <code class="text-sm">GET /api/v1/callsign/{"{callsign}"}</code>
              </div>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Description</h3>
              <p>
                Retrieves the most recent APRS packet for the specified callsign. The callsign can include
                an SSID (e.g., N0CALL-9) or just the base callsign (e.g., N0CALL).
              </p>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Parameters</h3>
              <div class="overflow-x-auto">
                <table class="min-w-full divide-y divide-gray-200 dark:divide-white/10">
                  <thead class="text-left text-sm font-semibold text-gray-900 dark:text-white">
                    <tr>
                      <th class="px-3 py-3.5">Parameter</th>
                      <th class="px-3 py-3.5">Type</th>
                      <th class="px-3 py-3.5">Required</th>
                      <th class="px-3 py-3.5">Description</th>
                    </tr>
                  </thead>
                  <tbody class="divide-y divide-gray-200 dark:divide-white/10">
                    <tr>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                        callsign
                      </td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">string</td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Yes</td>
                      <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                        Station identifier with optional SSID (e.g., N0CALL or N0CALL-9). CWOP weather stations
                        and tactical names are accepted too.
                      </td>
                    </tr>
                  </tbody>
                </table>
              </div>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Example Request</h3>
              <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded-lg overflow-x-auto">
                <pre><code>curl -X GET "https://aprs.me/api/v1/callsign/N0CALL-9" \
     -H "Accept: application/json"</code></pre>
              </div>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Response Format</h3>

              <h4 class="text-md font-medium mb-2">Success Response (200 OK)</h4>
              <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded-lg overflow-x-auto mb-4">
                <pre><code><%= raw highlight_json(callsign_success_json()) %></code></pre>
              </div>

              <h4 class="text-md font-medium mb-2">No Packets Found (200 OK)</h4>
              <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded-lg overflow-x-auto mb-4">
                <pre><code><%= raw highlight_json(callsign_not_found_json()) %></code></pre>
              </div>

              <h4 class="text-md font-medium mb-2">Error Response (400)</h4>
              <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded-lg overflow-x-auto">
                <pre><code><%= raw highlight_json(callsign_error_json()) %></code></pre>
              </div>
            </div>
          </div>
        </div>

        <!-- Weather Nearby Endpoint -->
        <div class="bg-white shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
          <div class="px-6 py-8">
            <div class="flex items-center justify-between mb-4">
              <h2 class="text-xl font-semibold text-gray-900 dark:text-white">Find Nearby Weather Stations</h2>
              <span class="inline-flex items-center rounded-md bg-green-100 px-2 py-1 text-xs font-medium text-green-700 dark:bg-green-400/10 dark:text-green-400">
                GET
              </span>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Endpoint</h3>
              <div class="bg-gray-100 dark:bg-gray-800 p-3 rounded-lg">
                <code class="text-sm">GET /api/v1/weather/nearby</code>
              </div>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Description</h3>
              <p>
                Find weather stations within a specified radius of a geographic point. Returns stations
                with recent weather data, ordered by distance (closest first). Uses PostGIS spatial queries
                for efficient radius filtering and deduplicates by base callsign to avoid duplicate SSIDs.
              </p>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Parameters</h3>
              <div class="overflow-x-auto">
                <table class="min-w-full divide-y divide-gray-200 dark:divide-white/10">
                  <thead class="text-left text-sm font-semibold text-gray-900 dark:text-white">
                    <tr>
                      <th class="px-3 py-3.5">Parameter</th>
                      <th class="px-3 py-3.5">Type</th>
                      <th class="px-3 py-3.5">Required</th>
                      <th class="px-3 py-3.5">Description</th>
                    </tr>
                  </thead>
                  <tbody class="divide-y divide-gray-200 dark:divide-white/10">
                    <tr>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                        lat
                      </td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Yes</td>
                      <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                        Latitude of center point (-90 to 90)
                      </td>
                    </tr>
                    <tr>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                        lon
                      </td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Yes</td>
                      <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                        Longitude of center point (-180 to 180)
                      </td>
                    </tr>
                    <tr>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                        radius
                      </td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Yes</td>
                      <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                        Search radius in miles (0.0001 to 1000)
                      </td>
                    </tr>
                    <tr>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                        hours
                      </td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">integer</td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">No</td>
                      <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                        Time window for recent weather data in hours (default: 6, max: 168)
                      </td>
                    </tr>
                    <tr>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                        limit
                      </td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">integer</td>
                      <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">No</td>
                      <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                        Maximum number of results to return (default: 50, max: 100)
                      </td>
                    </tr>
                  </tbody>
                </table>
              </div>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Example Request</h3>
              <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded-lg overflow-x-auto">
                <pre><code>curl -X GET "https://aprs.me/api/v1/weather/nearby?lat=37.7749&lon=-122.4194&radius=25" \
     -H "Accept: application/json"</code></pre>
              </div>
            </div>

            <div class="mb-4">
              <h3 class="text-lg font-medium mb-2">Response Format</h3>

              <h4 class="text-md font-medium mb-2">Success Response (200 OK)</h4>
              <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded-lg overflow-x-auto mb-4">
                <pre><code><%= raw highlight_json(weather_success_json()) %></code></pre>
              </div>

              <h4 class="text-md font-medium mb-2">Empty Response (200 OK)</h4>
              <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded-lg overflow-x-auto mb-4">
                <pre><code><%= raw highlight_json(weather_empty_json()) %></code></pre>
              </div>

              <h4 class="text-md font-medium mb-2">Error Response (400 Bad Request)</h4>
              <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded-lg overflow-x-auto mb-4">
                <pre><code><%= raw highlight_json(weather_error_param_json()) %></code></pre>
              </div>

              <h4 class="text-md font-medium mb-2">Error Response (422 Unprocessable Entity)</h4>
              <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded-lg overflow-x-auto">
                <pre><code><%= raw highlight_json(weather_error_invalid_json()) %></code></pre>
              </div>
            </div>
          </div>
        </div>

        <!-- Response Fields Documentation -->
        <div class="bg-white shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
          <div class="px-6 py-8">
            <h2 class="text-xl font-semibold text-gray-900 dark:text-white">Response Fields</h2>
            <div class="overflow-x-auto">
              <table class="min-w-full divide-y divide-gray-200 dark:divide-white/10">
                <thead class="text-left text-sm font-semibold text-gray-900 dark:text-white">
                  <tr>
                    <th class="px-3 py-3.5">Field</th>
                    <th class="px-3 py-3.5">Type</th>
                    <th class="px-3 py-3.5">Description</th>
                  </tr>
                </thead>
                <tbody class="divide-y divide-gray-200 dark:divide-white/10">
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">id</td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">string (UUID)</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Unique packet identifier</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">callsign</td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">string</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Full callsign with SSID (e.g., "N0CALL-9")
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      base_callsign
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">string</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Base callsign without SSID</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">ssid</td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">string</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      SSID (Secondary Station Identifier), null if not present
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      received_at
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">datetime</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      When the packet was received (ISO 8601 format)
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">position</td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">object</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Position data (latitude, longitude, course, speed, altitude)
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      position.latitude
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Latitude in degrees</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      position.longitude
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Longitude in degrees</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      position.course
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">integer</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Direction of travel in degrees (0-359)
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      position.speed
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Speed in knots</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      position.altitude
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Altitude in feet</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">symbol</td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">object</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      APRS symbol information (code and table_id)
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">weather</td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">object</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Weather data if present (temperature, humidity, wind, etc.)
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      weather.temperature
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Temperature in °F</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      weather.humidity
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Relative humidity in percent</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      weather.wind_speed
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Wind speed in mph</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      weather.wind_direction
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">integer</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Wind direction in degrees</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      weather.wind_gust
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Wind gust in mph</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      weather.pressure
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Barometric pressure in hPa</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      weather.rain_1h
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Rain in the last hour, in inches
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      weather.rain_24h
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Rain in the last 24 hours, in inches
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      weather.rain_since_midnight
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">float</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Rain since midnight, in inches
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      equipment
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">object</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Equipment information (device_identifier, device_model, device_vendor, device_class,
                      device_contact)
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">message</td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">object</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Message data if the packet is a message
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400 font-mono">
                      raw_packet
                    </td>
                    <td class="whitespace-nowrap px-3 py-4 text-sm text-gray-500 dark:text-gray-400">string</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Original raw APRS packet as received</td>
                  </tr>
                </tbody>
              </table>
            </div>
          </div>
        </div>

        <!-- HTTP Status Codes -->
        <div class="bg-white shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
          <div class="px-6 py-8">
            <h2 class="text-xl font-semibold text-gray-900 dark:text-white">HTTP Status Codes</h2>
            <div class="overflow-x-auto">
              <table class="min-w-full divide-y divide-gray-200 dark:divide-white/10">
                <thead class="text-left text-sm font-semibold text-gray-900 dark:text-white">
                  <tr>
                    <th class="px-3 py-3.5">Status Code</th>
                    <th class="px-3 py-3.5">Description</th>
                  </tr>
                </thead>
                <tbody class="divide-y divide-gray-200 dark:divide-white/10">
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm font-mono text-green-600 dark:text-green-400">200 OK</td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Request successful, packet data returned. A callsign with no recent packets also returns 200,
                      with <code>"data": null</code>
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm font-mono text-yellow-600 dark:text-yellow-400">
                      400 Bad Request
                    </td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Invalid callsign format or malformed request
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm font-mono text-red-600 dark:text-red-400">
                      408 Request Timeout
                    </td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">Request took too long to process</td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm font-mono text-orange-600 dark:text-orange-400">
                      429 Too Many Requests
                    </td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Rate limit exceeded (100 requests per minute per IP)
                    </td>
                  </tr>
                  <tr>
                    <td class="whitespace-nowrap px-3 py-4 text-sm font-mono text-red-600 dark:text-red-400">
                      500 Internal Server Error
                    </td>
                    <td class="px-3 py-4 text-sm text-gray-500 dark:text-gray-400">
                      Server error occurred while processing the request
                    </td>
                  </tr>
                </tbody>
              </table>
            </div>
          </div>
        </div>

        <!-- Future Endpoints -->
        <div class="bg-white shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
          <div class="px-6 py-8">
            <h2 class="text-xl font-semibold text-gray-900 dark:text-white">Planned Endpoints</h2>
            <p class="mb-4">
              The following endpoints are planned for future releases:
            </p>

            <div class="space-y-3">
              <div class="flex items-center justify-between p-3 bg-indigo-50 dark:bg-indigo-500/10 rounded-lg">
                <div>
                  <code class="text-sm font-mono">GET /api/v1/callsign/{"{callsign}"}/history</code>
                  <p class="text-sm text-gray-500 dark:text-gray-400 mt-1">Get historical packets for a callsign</p>
                </div>
                <span class="inline-flex items-center rounded-md bg-indigo-100 px-2 py-1 text-xs font-medium text-indigo-700 dark:bg-indigo-400/10 dark:text-indigo-400">
                  Planned
                </span>
              </div>

              <div class="flex items-center justify-between p-3 bg-indigo-50 dark:bg-indigo-500/10 rounded-lg">
                <div>
                  <code class="text-sm font-mono">GET /api/v1/packets/recent</code>
                  <p class="text-sm text-gray-500 dark:text-gray-400 mt-1">Get recent packets with filtering options</p>
                </div>
                <span class="inline-flex items-center rounded-md bg-indigo-100 px-2 py-1 text-xs font-medium text-indigo-700 dark:bg-indigo-400/10 dark:text-indigo-400">
                  Planned
                </span>
              </div>

              <div class="flex items-center justify-between p-3 bg-indigo-50 dark:bg-indigo-500/10 rounded-lg">
                <div>
                  <code class="text-sm font-mono">GET /api/v1/packets/area</code>
                  <p class="text-sm text-gray-500 dark:text-gray-400 mt-1">Get packets within a geographic area</p>
                </div>
                <span class="inline-flex items-center rounded-md bg-indigo-100 px-2 py-1 text-xs font-medium text-indigo-700 dark:bg-indigo-400/10 dark:text-indigo-400">
                  Planned
                </span>
              </div>

              <div class="flex items-center justify-between p-3 bg-indigo-50 dark:bg-indigo-500/10 rounded-lg">
                <div>
                  <code class="text-sm font-mono">GET /api/v1/weather/{"{callsign}"}</code>
                  <p class="text-sm text-gray-500 dark:text-gray-400 mt-1">
                    Get weather history for a specific weather station
                  </p>
                </div>
                <span class="inline-flex items-center rounded-md bg-indigo-100 px-2 py-1 text-xs font-medium text-indigo-700 dark:bg-indigo-400/10 dark:text-indigo-400">
                  Planned
                </span>
              </div>
            </div>
          </div>
        </div>

        <!-- Interactive API Testing -->
        <div class="bg-white shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
          <div class="px-6 py-8">
            <h2 class="text-xl font-semibold text-gray-900 dark:text-white">Test the API</h2>
            <p class="mb-4">
              Try the API directly from this page. Enter a callsign to see the most recent packet data.
            </p>

            <div class="max-w-md">
              <form phx-submit="test_api" phx-change="update_callsign" id="test-api-form" class="space-y-4">
                <div>
                  <label for="test_callsign" class="block text-sm/6 font-medium text-gray-900 dark:text-white">
                    Callsign (e.g., N0CALL or N0CALL-9)
                  </label>
                  <div class="flex space-x-2 mt-2">
                    <input
                      type="text"
                      id="test_callsign"
                      name="callsign"
                      value={@test_callsign}
                      placeholder="Enter callsign..."
                      class="block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 outline-gray-300 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 disabled:cursor-not-allowed disabled:bg-gray-100 disabled:text-gray-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:outline-white/10 dark:placeholder:text-gray-500 dark:focus:outline-indigo-500 dark:disabled:bg-gray-800 dark:disabled:text-gray-300 flex-1"
                      disabled={@loading}
                    />
                    <button
                      type="submit"
                      disabled={@loading or String.trim(@test_callsign) == ""}
                      aria-busy={@loading && "true"}
                      class="rounded-md bg-indigo-600 px-3 py-2 text-sm font-semibold text-white shadow-xs hover:bg-indigo-500 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-indigo-600 disabled:cursor-not-allowed disabled:bg-gray-200 disabled:text-gray-600 disabled:shadow-none disabled:hover:bg-gray-200 dark:bg-indigo-500 dark:hover:bg-indigo-400 dark:disabled:bg-gray-700 dark:disabled:text-gray-300 dark:disabled:hover:bg-gray-700"
                    >
                      <span class="inline-flex items-center gap-1.5">
                        <svg
                          :if={@loading}
                          class="animate-spin h-4 w-4"
                          xmlns="http://www.w3.org/2000/svg"
                          fill="none"
                          viewBox="0 0 24 24"
                          aria-hidden="true"
                        >
                          <circle class="opacity-25" cx="12" cy="12" r="10" stroke="currentColor" stroke-width="4"></circle>
                          <path class="opacity-75" fill="currentColor" d="M4 12a8 8 0 018-8V0C5.373 0 0 5.373 0 12h4z">
                          </path>
                        </svg>
                        Test API
                      </span>
                    </button>
                  </div>
                </div>
              </form>
            </div>

            <!-- Error Display -->
            <%= if @error do %>
              <div class="rounded-md bg-red-50 p-4 dark:bg-red-500/10 mt-4 max-w-md">
                <div class="flex">
                  <svg
                    xmlns="http://www.w3.org/2000/svg"
                    class="shrink-0 h-6 w-6 text-red-700 dark:text-red-400"
                    fill="none"
                    viewBox="0 0 24 24"
                    stroke="currentColor"
                  >
                    <path
                      stroke-linecap="round"
                      stroke-linejoin="round"
                      stroke-width="2"
                      d="M10 14l2-2m0 0l2-2m-2 2l-2-2m2 2l2 2m7-2a9 9 0 11-18 0 9 9 0 0118 0z"
                    />
                  </svg>
                  <span class="ml-3 text-sm text-red-700 dark:text-red-400">{@error}</span>
                </div>
              </div>
            <% end %>

            <!-- Throttled Feedback -->
            <%= if @throttled do %>
              <div class="rounded-md bg-yellow-50 p-4 dark:bg-yellow-500/10 mt-4 max-w-md">
                <div class="flex">
                  <svg
                    xmlns="http://www.w3.org/2000/svg"
                    class="shrink-0 h-6 w-6 text-yellow-700 dark:text-yellow-400"
                    fill="none"
                    viewBox="0 0 24 24"
                    stroke="currentColor"
                  >
                    <path
                      stroke-linecap="round"
                      stroke-linejoin="round"
                      stroke-width="2"
                      d="M12 9v2m0 4h.01m-6.938 4h13.856c1.54 0 2.502-1.667 1.732-2.5L13.732 4c-.77-.833-1.964-.833-2.732 0L3.732 16.5c-.77.833.192 2.5 1.732 2.5z"
                    />
                  </svg>
                  <span class="ml-3 text-sm text-yellow-700 dark:text-yellow-400">
                    Too many requests — please wait a moment and try again.
                  </span>
                </div>
              </div>
            <% end %>

            <!-- Results Display -->
            <%= if @api_result do %>
              <div class="mt-4">
                <h4 class="text-lg font-medium mb-2">API Response</h4>

                <div class="bg-gray-100 dark:bg-gray-800 border border-gray-200 dark:border-gray-700 rounded-lg p-4">
                  <div class="flex items-center mb-3">
                    <svg class="h-5 w-5 text-indigo-600 dark:text-indigo-400 mr-2" viewBox="0 0 20 20" fill="currentColor">
                      <path
                        fill-rule="evenodd"
                        d="M3 4a1 1 0 011-1h12a1 1 0 011 1v2a1 1 0 01-1 1H4a1 1 0 01-1-1V4zM3 10a1 1 0 011-1h6a1 1 0 011 1v6a1 1 0 01-1 1H4a1 1 0 01-1-1v-6zM14 9a1 1 0 00-1 1v6a1 1 0 001 1h2a1 1 0 001-1v-6a1 1 0 00-1-1h-2z"
                        clip-rule="evenodd"
                      />
                    </svg>
                    <span class="font-medium">JSON Response</span>
                  </div>

                  <div class="bg-gray-900 text-gray-100 dark:bg-gray-950 p-4 rounded text-sm overflow-x-auto">
                    <pre><%= @api_result %></pre>
                  </div>
                </div>
              </div>
            <% end %>
          </div>
        </div>

        <!-- Contact and Support -->
        <div class="bg-white shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
          <div class="px-6 py-8">
            <h2 class="text-xl font-semibold text-gray-900 dark:text-white">Support</h2>
            <p class="mb-4">
              This API is provided free of charge for amateur radio and educational purposes.
              If you encounter issues or have suggestions for improvements, please reach out.
            </p>

            <div class="bg-gray-100 dark:bg-gray-800 p-4 rounded-lg">
              <h3 class="font-semibold mb-2">Guidelines</h3>
              <ul class="space-y-1">
                <li>• Use reasonable request rates to avoid overwhelming the service</li>
                <li>• Cache responses when appropriate to reduce server load</li>
                <li>• Include a User-Agent header identifying your application</li>
                <li>• This service is for amateur radio and educational use</li>
              </ul>
            </div>
          </div>
        </div>
      </div>
    </.page_container>
    """
  end
end
