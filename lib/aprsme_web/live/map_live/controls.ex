defmodule AprsmeWeb.MapLive.Controls do
  @moduledoc """
  Presentational pieces of the map LiveView shell: the locate button, the
  bottom control bar (callsign tracking, trail/historical selects, slideover
  drawer), and the JS command helpers the drawer needs.

  Extracted from `Index` so the LiveView file stays a thin
  mount/events/render orchestrator. Function components only — no state.
  """

  use AprsmeWeb, :html

  import AprsmeWeb.TimeHelpers, only: [time_ago_in_words: 1, time_ago_in_words: 2]

  alias AprsmeWeb.Live.Shared.ParamUtils

  @doc "Locate-me button pushed by the Geolocation client hook."
  def locate_button(assigns) do
    ~H"""
    <button
      type="button"
      class="locate-button"
      phx-click="locate_me"
      aria-label={gettext("Locate me")}
      title={gettext("Locate me")}
    >
      <svg
        xmlns="http://www.w3.org/2000/svg"
        width="20"
        height="20"
        viewBox="0 0 20 20"
        fill="currentColor"
        aria-hidden="true"
      >
        <path
          fill-rule="evenodd"
          d="M5.05 4.05a7 7 0 119.9 9.9L10 18.9l-4.95-4.95a7 7 0 010-9.9zM10 11a2 2 0 100-4 2 2 0 000 4z"
          clip-rule="evenodd"
        />
      </svg>
    </button>
    """
  end

  # Shared drawer side effects. `#aprs-map` is `phx-update="ignore"`, so the class
  # toggling and the resize dispatch have to happen client-side on every toggle.
  def slideover_toggle_js(js) do
    js
    |> JS.push("toggle_slideover")
    |> JS.toggle_class("slideover-open", to: "#aprs-map")
    |> JS.toggle_class("slideover-closed", to: "#aprs-map")
    |> JS.dispatch("phx:map-resize", to: "#aprs-map")
  end

  # Opening is only ever user-initiated (the toggle button), so moving focus into
  # the drawer never steals focus on the initial desktop render.
  def open_slideover_js do
    %JS{}
    |> slideover_toggle_js()
    |> JS.focus_first(to: "#slideover-panel")
  end

  # Every close path (toggle, header close button, backdrop, Escape) returns focus
  # to the toggle. `JS.pop_focus/1` is not enough here: when Escape fires the
  # focused element is inside the drawer that is about to become `inert`, and the
  # browser drops focus to `<body>` instead of restoring the opener.
  def close_slideover_js do
    %JS{}
    |> slideover_toggle_js()
    |> JS.focus(to: ".slideover-toggle")
  end

  def slideover_toggle_label(true), do: gettext("Hide controls")
  def slideover_toggle_label(false), do: gettext("Show controls")

  # The drawer is a persistent sidebar at `lg` and above but a true modal below it.
  # The viewport is unknowable server-side, so the server renders the honest
  # non-modal default (`role="complementary"`, no focus trap) and the `MapDrawer`
  # hook upgrades it to `role="dialog"` + `aria-modal` + a Tab trap only while the
  # `lg:hidden` backdrop is actually present. Trapping focus or setting
  # `aria-modal` unconditionally would strand keyboard users in the desktop
  # sidebar and hide the map from assistive technology.
  def bottom_controls(assigns) do
    ~H"""
    <!-- Slideover Toggle Button -->
    <button
      type="button"
      class={["slideover-toggle", if(@slideover_open, do: "slideover-open", else: "slideover-closed")]}
      phx-click={if @slideover_open, do: close_slideover_js(), else: open_slideover_js()}
      aria-label={slideover_toggle_label(@slideover_open)}
      aria-expanded={to_string(@slideover_open)}
      aria-controls="slideover-panel"
      title={slideover_toggle_label(@slideover_open)}
    >
      <%= if @slideover_open do %>
        <svg
          xmlns="http://www.w3.org/2000/svg"
          width="20"
          height="20"
          viewBox="0 0 24 24"
          fill="none"
          stroke="currentColor"
          stroke-width="2"
          stroke-linecap="round"
          stroke-linejoin="round"
          aria-hidden="true"
        >
          <path d="m9 18 6-6-6-6" />
        </svg>
      <% else %>
        <svg
          xmlns="http://www.w3.org/2000/svg"
          width="20"
          height="20"
          viewBox="0 0 24 24"
          fill="none"
          stroke="currentColor"
          stroke-width="2"
          stroke-linecap="round"
          stroke-linejoin="round"
          aria-hidden="true"
        >
          <path d="m15 18-6-6 6-6" />
        </svg>
      <% end %>
    </button>

    <!-- Loading Indicator -->
    <%= if @historical_loading do %>
      <div class="absolute bottom-4 left-1/2 transform -translate-x-1/2 z-[1000]
                  bg-white rounded-lg shadow-lg px-4 py-2 flex items-center space-x-2">
        <div class="animate-spin rounded-full h-4 w-4 border-b-2 border-indigo-600"></div>
        <span class="text-sm text-gray-600">
          {gettext("Loading historical data...")}
          <%= if @loading_batch && @total_batches do %>
            ({@loading_batch}/{@total_batches})
          <% end %>
        </span>
      </div>
    <% end %>

    <!-- Mobile Backdrop -->
    <%= if @slideover_open do %>
      <div
        class="absolute inset-0 bg-black bg-opacity-50 z-[999] lg:hidden"
        phx-click={close_slideover_js()}
        aria-hidden="true"
      >
      </div>
    <% end %>

    <!-- Control Panel Overlay -->
    <div
      id="slideover-panel"
      class={[
        "slideover-panel",
        if(@slideover_open, do: "slideover-open", else: "slideover-closed")
      ]}
      role="complementary"
      aria-labelledby="slideover-title"
      aria-hidden={!@slideover_open && "true"}
      inert={!@slideover_open}
      phx-hook="MapDrawer"
      data-slideover-open={to_string(@slideover_open)}
      phx-window-keydown={@slideover_open && close_slideover_js()}
      phx-key="escape"
    >
      <div class="flex min-h-0 flex-1 flex-col">
        <!-- Header -->
        <div class="bg-indigo-700 px-5 py-5 dark:bg-indigo-800">
          <div class="flex items-center justify-between">
            <div class="flex items-center gap-2.5">
              <svg
                class="h-5 w-5 text-indigo-200"
                fill="none"
                stroke="currentColor"
                viewBox="0 0 24 24"
              >
                <path
                  stroke-linecap="round"
                  stroke-linejoin="round"
                  stroke-width="2"
                  d="M9.348 14.651a3.75 3.75 0 010-5.303m5.304 0a3.75 3.75 0 010 5.303m-7.425 2.122a6.75 6.75 0 010-9.546m9.546 0a6.75 6.75 0 010 9.546M5.106 18.894c-3.808-3.808-3.808-9.98 0-13.789m13.788 0c3.808 3.808 3.808 9.981 0 13.79M12 12h.008v.007H12V12zm.375 0a.375.375 0 11-.75 0 .375.375 0 01.75 0z"
                />
              </svg>
              <h2 id="slideover-title" class="text-base font-semibold text-white">APRS.me</h2>
            </div>
            <button
              type="button"
              class="relative rounded-md text-indigo-200 hover:text-white focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-white lg:hidden"
              phx-click={close_slideover_js()}
              aria-label={gettext("Close controls")}
              title={gettext("Close controls")}
            >
              <span class="absolute -inset-2.5"></span>
              <svg
                class="h-6 w-6"
                fill="none"
                stroke="currentColor"
                stroke-width="1.5"
                viewBox="0 0 24 24"
                aria-hidden="true"
              >
                <path d="M6 18 18 6M6 6l12 12" stroke-linecap="round" stroke-linejoin="round" />
              </svg>
            </button>
          </div>
          <p class="mt-1 text-sm text-indigo-300 dark:text-indigo-200">
            {gettext("Real-time APRS packet tracking")}
          </p>
        </div>

        <!-- Content -->
        <div class="relative flex-1 overflow-y-auto bg-white px-5 py-5 dark:bg-gray-800 dark:after:absolute dark:after:inset-y-0 dark:after:left-0 dark:after:w-px dark:after:bg-white/10">
          <div class="space-y-5">
            <!-- Callsign Search -->
            <div class="rounded-lg bg-gray-50 p-4 ring-1 ring-gray-950/5 dark:bg-gray-900/50 dark:ring-white/10">
              <label
                for="callsign-search"
                class="mb-3 flex items-center gap-2 text-xs font-semibold uppercase tracking-wider text-gray-500 dark:text-gray-400"
              >
                <svg
                  class="h-3.5 w-3.5 text-indigo-500"
                  fill="none"
                  stroke="currentColor"
                  viewBox="0 0 24 24"
                  aria-hidden="true"
                >
                  <path
                    stroke-linecap="round"
                    stroke-linejoin="round"
                    stroke-width="2"
                    d="M21 21l-6-6m2-5a7 7 0 11-14 0 7 7 0 0114 0z"
                  />
                </svg>
                {gettext("Search Callsign")}
              </label>
              <form
                phx-submit="track_callsign"
                phx-change="update_callsign"
                id="track-callsign-form"
                class="space-y-2"
              >
                <div class="flex gap-2">
                  <input
                    id="callsign-search"
                    type="text"
                    name="callsign"
                    value={if @overlay_callsign in ["", nil], do: @tracked_callsign, else: @overlay_callsign}
                    placeholder={gettext("Enter callsign...")}
                    class="block w-full rounded-md bg-white px-3 py-2 text-sm text-gray-900 shadow-xs outline-1 -outline-offset-1 outline-gray-300 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 uppercase dark:bg-gray-800 dark:text-white dark:outline-white/10 dark:placeholder:text-gray-500 dark:focus:outline-indigo-500"
                  />
                  <button
                    type="submit"
                    class="rounded-md bg-indigo-600 px-3 py-2 text-sm font-semibold text-white shadow-xs hover:bg-indigo-500 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-indigo-600 whitespace-nowrap flex-shrink-0 dark:bg-indigo-500 dark:hover:bg-indigo-400"
                  >
                    {gettext("Track")}
                  </button>
                </div>
                <%= if @tracked_callsign != "" do %>
                  <div class="flex items-center justify-between rounded-md bg-indigo-50 px-3 py-2 dark:bg-indigo-500/10">
                    <span class="text-sm text-indigo-700 font-medium dark:text-indigo-300">
                      {gettext("Tracking:")}
                      <span class="font-bold font-mono">{@tracked_callsign}</span>
                    </span>
                    <div class="flex items-center gap-1.5">
                      <a
                        href={"/export/#{@tracked_callsign}/track.gpx?hours=#{@trail_duration}"}
                        download
                        title={gettext("Download track as GPX")}
                        class="rounded-md bg-indigo-50 px-2 py-1 text-xs font-semibold text-indigo-600 hover:bg-indigo-100 dark:bg-indigo-500/10 dark:text-indigo-400 dark:hover:bg-indigo-500/20"
                      >
                        {gettext("GPX")}
                      </a>
                      <a
                        href={"/export/#{@tracked_callsign}/packets.csv?hours=#{@trail_duration}"}
                        download
                        title={gettext("Download packets as CSV")}
                        class="rounded-md bg-indigo-50 px-2 py-1 text-xs font-semibold text-indigo-600 hover:bg-indigo-100 dark:bg-indigo-500/10 dark:text-indigo-400 dark:hover:bg-indigo-500/20"
                      >
                        {gettext("CSV")}
                      </a>
                      <button
                        type="button"
                        phx-click="clear_tracking"
                        class="rounded-md bg-indigo-50 px-2 py-1 text-xs font-semibold text-indigo-600 hover:bg-indigo-100 dark:bg-indigo-500/10 dark:text-indigo-400 dark:hover:bg-indigo-500/20"
                      >
                        {gettext("Clear")}
                      </button>
                    </div>
                  </div>
                <% end %>
              </form>

              <%= if own_callsign(@current_user) && @tracked_callsign != @current_user.callsign do %>
                <button
                  type="button"
                  phx-click="track_callsign"
                  phx-value-callsign={@current_user.callsign}
                  id="track-own-station"
                  class="mt-2 flex w-full items-center justify-center gap-1.5 rounded-md bg-indigo-50 px-3 py-2 text-sm font-semibold text-indigo-700 hover:bg-indigo-100 dark:bg-indigo-500/10 dark:text-indigo-300 dark:hover:bg-indigo-500/20"
                >
                  {gettext("Track my station: %{callsign}", callsign: @current_user.callsign)}
                </button>
              <% end %>
            </div>

            <!-- Other SSIDs -->
            <%= if @tracked_callsign != "" and @other_ssids != [] do %>
              <div class="rounded-lg bg-gray-50 p-4 ring-1 ring-gray-950/5 dark:bg-gray-900/50 dark:ring-white/10">
                <h3 class="mb-3 flex items-center gap-2 text-xs font-semibold uppercase tracking-wider text-gray-500 dark:text-gray-400">
                  <svg
                    class="h-3.5 w-3.5 text-purple-500"
                    fill="none"
                    stroke="currentColor"
                    viewBox="0 0 24 24"
                    aria-hidden="true"
                  >
                    <path
                      stroke-linecap="round"
                      stroke-linejoin="round"
                      stroke-width="2"
                      d="M15.75 6a3.75 3.75 0 11-7.5 0 3.75 3.75 0 017.5 0zM4.501 20.118a7.5 7.5 0 0114.998 0A17.933 17.933 0 0112 21.75c-2.676 0-5.216-.584-7.499-1.632z"
                    />
                  </svg>
                  {gettext("Other SSIDs")}
                </h3>
                <div class="space-y-1">
                  <%= for ssid_info <- @other_ssids do %>
                    <div class="group flex items-center justify-between rounded-md bg-white px-3 py-2 text-sm ring-1 ring-gray-950/5 hover:ring-indigo-300 dark:bg-gray-800 dark:ring-white/10 dark:hover:ring-indigo-500/50">
                      <button
                        phx-click="track_callsign"
                        phx-value-callsign={ssid_info.callsign}
                        class="font-semibold font-mono text-indigo-600 group-hover:text-indigo-500 cursor-pointer dark:text-indigo-400 dark:group-hover:text-indigo-300"
                      >
                        {ssid_info.callsign}
                      </button>
                      <div class="flex items-center gap-2">
                        <%= if ssid_info.received_at do %>
                          <span class="text-xs text-gray-500 dark:text-gray-400">
                            {time_ago_in_words(ssid_info.received_at)}
                          </span>
                        <% end %>
                        <.link
                          navigate={~p"/info/#{ssid_info.callsign}"}
                          class="text-gray-400 hover:text-indigo-600 dark:hover:text-indigo-400"
                          aria-label={gettext("Station info for %{callsign}", callsign: ssid_info.callsign)}
                          title={gettext("Station info")}
                        >
                          <svg
                            class="h-4 w-4"
                            fill="none"
                            stroke="currentColor"
                            viewBox="0 0 24 24"
                            aria-hidden="true"
                          >
                            <path
                              stroke-linecap="round"
                              stroke-linejoin="round"
                              stroke-width="2"
                              d="M13 16h-1v-4h-1m1-4h.01M21 12a9 9 0 11-18 0 9 9 0 0118 0z"
                            />
                          </svg>
                        </.link>
                      </div>
                    </div>
                  <% end %>
                </div>
              </div>
            <% end %>

            <!-- Trail Duration -->
            <div class="rounded-lg bg-gray-50 p-4 ring-1 ring-gray-950/5 dark:bg-gray-900/50 dark:ring-white/10">
              <label
                for="trail-duration"
                class="mb-3 flex items-center gap-2 text-xs font-semibold uppercase tracking-wider text-gray-500 dark:text-gray-400"
              >
                <svg
                  class="h-3.5 w-3.5 text-emerald-500"
                  fill="none"
                  stroke="currentColor"
                  viewBox="0 0 24 24"
                  aria-hidden="true"
                >
                  <path
                    stroke-linecap="round"
                    stroke-linejoin="round"
                    stroke-width="2"
                    d="M12 8v4l3 3m6-3a9 9 0 11-18 0 9 9 0 0118 0z"
                  />
                </svg>
                {gettext("Trail Duration")}
              </label>
              <p id="trail-duration-hint" class="mb-2 text-xs text-gray-500 dark:text-gray-400">
                {gettext("How much of each station's track stays drawn on the map.")}
              </p>
              <form id="trail-duration-form" phx-change="update_trail_duration">
                <select
                  id="trail-duration"
                  name="trail_duration"
                  aria-describedby="trail-duration-hint"
                  class="block w-full rounded-md bg-white px-3 py-2 text-sm text-gray-900 shadow-xs outline-1 -outline-offset-1 outline-gray-300 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 dark:bg-gray-800 dark:text-white dark:outline-white/10 dark:focus:outline-indigo-500"
                >
                  <option value="1" selected={@trail_duration == "1"}>
                    {ngettext("1 Hour", "%{count} Hours", 1)}
                  </option>
                  <option value="6" selected={@trail_duration == "6"}>
                    {ngettext("1 Hour", "%{count} Hours", 6)}
                  </option>
                  <option value="12" selected={@trail_duration == "12"}>
                    {ngettext("1 Hour", "%{count} Hours", 12)}
                  </option>
                  <option value="24" selected={@trail_duration == "24"}>
                    {ngettext("1 Hour", "%{count} Hours", 24)}
                  </option>
                  <option value="48" selected={@trail_duration == "48"}>
                    {ngettext("1 Hour", "%{count} Hours", 48)}
                  </option>
                  <option value="168" selected={@trail_duration == "168"}>
                    {gettext("1 Week")}
                  </option>
                </select>
              </form>
            </div>

            <!-- Historical Data -->
            <div class="rounded-lg bg-gray-50 p-4 ring-1 ring-gray-950/5 dark:bg-gray-900/50 dark:ring-white/10">
              <label
                for="historical-hours"
                class="mb-3 flex items-center gap-2 text-xs font-semibold uppercase tracking-wider text-gray-500 dark:text-gray-400"
              >
                <svg
                  class="h-3.5 w-3.5 text-amber-500"
                  fill="none"
                  stroke="currentColor"
                  viewBox="0 0 24 24"
                  aria-hidden="true"
                >
                  <path
                    stroke-linecap="round"
                    stroke-linejoin="round"
                    stroke-width="2"
                    d="M12 8v4l3 3m6-3a9 9 0 11-18 0 9 9 0 0118 0z"
                  />
                </svg>
                {gettext("Historical Data")}
              </label>
              <p id="historical-hours-hint" class="mb-2 text-xs text-gray-500 dark:text-gray-400">
                {gettext("How far back to load stored packets when the map moves.")}
              </p>
              <form id="historical-hours-form" phx-change="update_historical_hours">
                <select
                  id="historical-hours"
                  name="historical_hours"
                  aria-describedby="historical-hours-hint"
                  class="block w-full rounded-md bg-white px-3 py-2 text-sm text-gray-900 shadow-xs outline-1 -outline-offset-1 outline-gray-300 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 dark:bg-gray-800 dark:text-white dark:outline-white/10 dark:focus:outline-indigo-500"
                >
                  <option value="1" selected={@historical_hours == "1"}>
                    {ngettext("1 Hour", "%{count} Hours", 1)}
                  </option>
                  <option value="3" selected={@historical_hours == "3"}>
                    {ngettext("1 Hour", "%{count} Hours", 3)}
                  </option>
                  <option value="6" selected={@historical_hours == "6"}>
                    {ngettext("1 Hour", "%{count} Hours", 6)}
                  </option>
                  <option value="12" selected={@historical_hours == "12"}>
                    {ngettext("1 Hour", "%{count} Hours", 12)}
                  </option>
                  <option value="24" selected={@historical_hours == "24"}>
                    {ngettext("1 Hour", "%{count} Hours", 24)}
                  </option>
                </select>
              </form>
            </div>

            <!-- Live feed heartbeat: proof the stream is actually flowing. -->
            <div class="flex items-baseline justify-between gap-3 border-t border-gray-200 pt-4 dark:border-white/10">
              <div class="whitespace-nowrap text-xs font-semibold uppercase tracking-wider text-gray-400 dark:text-gray-500">
                {gettext("Last Update")}
              </div>
              <div class="text-right text-xs text-gray-600 dark:text-gray-300">
                <%= if @last_update_at do %>
                  <span class="font-mono font-medium">{time_ago_in_words(@now, @last_update_at)}</span>
                  <span class="font-mono text-gray-400 dark:text-gray-500">
                    ({Calendar.strftime(@last_update_at, "%H:%M UTC")})
                  </span>
                <% else %>
                  <span class="font-mono text-gray-400">--</span>
                <% end %>
              </div>
            </div>
          </div>
        </div>
      </div>
    </div>
    """
  end

  # The user's own station chip only renders for a signed-in user with a
  # callsign on file that the track_callsign handler will accept. Registration
  # allows some 7-char callsigns (e.g. DL25ABC) that fail the AX.25 gate the
  # handler applies, so showing the chip for those would offer a click that
  # only flashes "Invalid callsign format".
  defp own_callsign(%{callsign: callsign}) when is_binary(callsign) do
    ParamUtils.valid_callsign?(String.upcase(String.trim(callsign)))
  end

  defp own_callsign(_user), do: false
end
