defmodule AprsmeWeb.CoreComponents do
  @moduledoc """
  Provides core UI components.

  The components in this module use Tailwind CSS, a utility-first CSS framework.
  See the [Tailwind CSS documentation](https://tailwindcss.com) to learn how to
  customize the generated components in this module.

  Icons are provided by [heroicons](https://heroicons.com), vendored in priv/heroicons/.
  """
  use Phoenix.Component
  use Gettext, backend: AprsmeWeb.Gettext

  alias Phoenix.LiveView.JS

  # The map lives at "/" and at a bare-callsign path such as "/W5ISP-9".
  @callsign_path_regex ~r{^/[A-Z0-9-]+$}i

  # Single-segment routes that are pages of their own, not the map.
  @static_root_paths ~w(/about /api /badpackets /packets /status)

  @doc """
  Renders a Heroicon SVG inline from priv/heroicons/.
  SVGs are loaded from trusted vendored heroicons directory and are safe to render as raw HTML.
  Usage: <.icon name="arrow-left" outline={true} class="h-5 w-5" />

  The vendored SVGs already carry `aria-hidden="true"`, so decorative icons need no extra markup.
  """
  attr :name, :string, required: true
  attr :outline, :boolean, default: true
  attr :class, :string, default: nil

  def icon(%{name: name, outline: outline, class: class} = assigns) do
    style = if outline, do: "outline", else: "solid"

    svg =
      case Map.get(icons(style), name) do
        nil ->
          "<!-- icon not found: #{name} -->"

        contents ->
          # SVG is from trusted vendored heroicons, safe to modify and render
          Regex.replace(~r/<svg([^>]*?)>/, contents, fn _, attrs ->
            add_class_to_svg_tag(attrs, class)
          end)
      end

    assigns = assign(assigns, :svg, Phoenix.HTML.raw(svg))

    ~H"""
    {@svg}
    """
  end

  # Vendored SVGs are memoized into :persistent_term on first use — icon/1
  # renders on every flash/error/title, so a File.read per call was disk I/O
  # in the render path. Runtime memoization (not a compile-time literal) is
  # deliberate: the release Dockerfile compiles before `COPY priv`, so a
  # compile-time File.cwd!() read would build an image with no icons.
  defp icons(style) do
    case :persistent_term.get({__MODULE__, :icons}, :undefined) do
      :undefined -> load_icons(style)
      cached -> Map.get(cached, style, %{})
    end
  end

  defp load_icons(style) do
    loaded =
      for style <- ~w(outline solid), into: %{} do
        dir =
          Path.join([
            Application.app_dir(:aprsme),
            "priv",
            "heroicons",
            "24",
            style
          ])

        svgs =
          for path <- Path.wildcard(Path.join(dir, "*.svg")), into: %{} do
            {Path.basename(path, ".svg"), File.read!(path)}
          end

        {style, svgs}
      end

    :persistent_term.put({__MODULE__, :icons}, loaded)
    Map.get(loaded, style, %{})
  end

  @doc """
  Renders flash notices.

  ## Examples

      <.flash kind={:info} flash={@flash} />
      <.flash kind={:info} phx-mounted={show("#flash")}>Welcome Back!</.flash>
  """
  attr :id, :string, default: "flash", doc: "the optional id of flash container"
  attr :flash, :map, default: %{}, doc: "the map of flash messages to display"
  attr :title, :string, default: nil
  attr :kind, :atom, values: [:info, :error], doc: "used for styling and flash lookup"
  attr :autoshow, :boolean, default: true, doc: "whether to auto show the flash on mount"
  attr :close, :boolean, default: true, doc: "whether the flash can be closed"
  attr :rest, :global, doc: "the arbitrary HTML attributes to add to the flash container"

  slot :inner_block, doc: "the optional inner block that renders the flash message"

  def flash(assigns) do
    ~H"""
    <div
      :if={msg = render_slot(@inner_block) || Phoenix.Flash.get(@flash, @kind)}
      id={@id}
      phx-mounted={@autoshow && show("##{@id}")}
      role="alert"
      class={[
        "fixed hidden top-2 right-2 w-80 sm:w-96 z-[9999] rounded-lg p-3 shadow-md shadow-zinc-900/5 ring-1 dark:shadow-none",
        @kind == :info &&
          "bg-emerald-50 text-emerald-800 ring-emerald-500 fill-emerald-900 dark:bg-emerald-950 dark:text-emerald-200 dark:ring-emerald-400/40",
        @kind == :error &&
          "bg-rose-50 p-3 text-rose-900 shadow-md ring-rose-500 fill-rose-900 dark:bg-rose-950 dark:text-rose-200 dark:ring-rose-400/40"
      ]}
      {@rest}
    >
      <p :if={@title} class="flex items-center gap-1.5 text-[0.8125rem] font-semibold leading-6">
        <.icon name={flash_icon(@kind)} outline={true} class="h-4 w-4" />
        {@title}
      </p>
      <p class="mt-2 text-[0.8125rem] leading-5">{msg}</p>
      <button
        :if={@close}
        type="button"
        phx-click={JS.push("lv:clear-flash", value: %{key: @kind}) |> hide("##{@id}")}
        class="group absolute top-2 right-1 p-2"
        aria-label={gettext("close")}
      >
        <.icon name="x-mark" outline={false} class="h-5 w-5 stroke-current opacity-40 group-hover:opacity-70" />
      </button>
    </div>
    """
  end

  @doc """
  Standard page shell — one centered container every content page shares so
  widths, gutters, and vertical rhythm stop diverging page to page.

  ## Examples

      <.page_container>...</.page_container>
      <.page_container max_width="max-w-4xl" class="my-4">...</.page_container>
  """
  attr :max_width, :string, default: "max-w-7xl"
  attr :class, :string, default: ""
  slot :inner_block, required: true

  def page_container(assigns) do
    ~H"""
    <div class={["mx-auto px-4 sm:px-6 lg:px-8 py-8", @max_width, @class]}>
      {render_slot(@inner_block)}
    </div>
    """
  end

  # One status icon per flash kind: an info flash must not also show an error marker.
  defp flash_icon(:error), do: "exclamation-circle"
  defp flash_icon(:info), do: "information-circle"

  @doc """
  Renders a simple form.

  ## Examples

      <.simple_form :let={_f} for={%{}} as={:user} phx-submit="save">
        <label for="user_email">Email</label>
        <input type="email" id="user_email" name="user[email]" required />
        <:actions>
          <button type="submit" phx-disable-with="Saving...">Save</button>
        </:actions>
      </.simple_form>
  """
  attr :for, :any, default: nil, doc: "the datastructure for the form"
  attr :as, :any, default: nil, doc: "the server side parameter to collect all input under"

  attr :rest, :global,
    include: ~w(autocomplete name rel action enctype method novalidate target),
    doc: "the arbitrary HTML attributes to apply to the form tag"

  slot :inner_block, required: true
  slot :actions, doc: "the slot for form actions, such as a submit button"

  def simple_form(assigns) do
    ~H"""
    <.form :let={f} for={@for} as={@as} {@rest}>
      <div class="space-y-8 mt-10">
        {render_slot(@inner_block, f)}
        <div :for={action <- @actions} class="mt-2 flex items-center justify-between gap-6">
          {render_slot(action, f)}
        </div>
      </div>
    </.form>
    """
  end

  @doc """
  Renders a modern site header with navigation links.
  """
  attr :class, :string, default: ""
  attr :dev_mode, :boolean, default: false
  attr :current_user, :any, default: nil
  attr :current_path, :string, default: nil

  def header(assigns) do
    ~H"""
    <header class="site-header relative bg-gray-800 dark:bg-gray-800/50 dark:after:pointer-events-none dark:after:absolute dark:after:inset-x-0 dark:after:bottom-0 dark:after:h-px dark:after:bg-white/10">
      <nav class="mx-auto flex max-w-7xl items-center justify-between px-4 py-3 sm:px-6 lg:px-8">
        <div class="flex items-center">
          <.link
            navigate="/"
            class="flex items-center gap-2 text-xl font-bold text-white hover:text-gray-200"
          >
            <svg class="h-6 w-6 text-indigo-400" fill="none" stroke="currentColor" viewBox="0 0 24 24">
              <path
                stroke-linecap="round"
                stroke-linejoin="round"
                stroke-width="2"
                d="M9.348 14.651a3.75 3.75 0 010-5.303m5.304 0a3.75 3.75 0 010 5.303m-7.425 2.122a6.75 6.75 0 010-9.546m9.546 0a6.75 6.75 0 010 9.546M5.106 18.894c-3.808-3.808-3.808-9.98 0-13.789m13.788 0c3.808 3.808 3.808 9.981 0 13.79M12 12h.008v.007H12V12zm.375 0a.375.375 0 11-.75 0 .375.375 0 01.75 0z"
              />
            </svg>
            aprs.me
            <%= if @dev_mode do %>
              <span class="ml-1 inline-flex items-center rounded-md bg-yellow-400/10 px-2 py-0.5 text-xs font-medium text-yellow-500 ring-1 ring-inset ring-yellow-400/20">
                DEV
              </span>
            <% end %>
          </.link>
        </div>
        <div class="hidden lg:flex lg:items-center lg:gap-x-1">
          <.navigation variant={:horizontal} current_user={@current_user} current_path={@current_path} />
        </div>
        <div class="flex items-center gap-2">
          <.theme_selector />
          <div class="relative lg:hidden">
            <button
              type="button"
              id="mobile-menu-button"
              phx-click={
                JS.toggle(to: "#mobile-menu", in: "transition ease-out duration-100", out: "transition ease-in duration-75")
                |> JS.toggle_attribute({"aria-expanded", "true", "false"}, to: "#mobile-menu-button")
              }
              aria-label={gettext("Open main menu")}
              aria-controls="mobile-menu"
              aria-expanded="false"
              class="relative inline-flex items-center justify-center rounded-md p-2 text-gray-400 hover:bg-white/5 hover:text-white focus:outline-2 focus:-outline-offset-1 focus:outline-indigo-500"
            >
              <svg class="h-6 w-6" aria-hidden="true" fill="none" stroke="currentColor" viewBox="0 0 24 24">
                <path
                  stroke-linecap="round"
                  stroke-linejoin="round"
                  stroke-width="1.5"
                  d="M3.75 6.75h16.5M3.75 12h16.5m-16.5 5.25h16.5"
                />
              </svg>
            </button>
            <div
              id="mobile-menu"
              phx-click-away={collapse_menu_js("#mobile-menu", "#mobile-menu-button")}
              phx-window-keydown={collapse_menu_js("#mobile-menu", "#mobile-menu-button")}
              phx-key="escape"
              class="hidden absolute right-0 z-[1100] mt-2 w-56 origin-top-right rounded-md bg-gray-800 py-2 shadow-lg ring-1 ring-white/10"
            >
              <nav aria-label={gettext("Main")}>
                <.navigation variant={:vertical} current_user={@current_user} current_path={@current_path} />
              </nav>
            </div>
          </div>
        </div>
      </nav>
    </header>
    """
  end

  # Renders the light/dark/system theme dropdown for the site header. Only
  # `header/1` mounts it.
  defp theme_selector(assigns) do
    ~H"""
    <div class="relative">
      <button
        type="button"
        id="theme-menu-button"
        phx-click={
          JS.toggle(to: "#theme-menu", in: "transition ease-out duration-100", out: "transition ease-in duration-75")
          |> JS.toggle_attribute({"aria-expanded", "true", "false"}, to: "#theme-menu-button")
        }
        aria-label={gettext("Change theme")}
        aria-controls="theme-menu"
        aria-expanded="false"
        class="relative rounded-full p-1.5 text-gray-400 hover:text-white focus:outline-2 focus:outline-offset-2 focus:outline-indigo-500"
      >
        <svg class="h-5 w-5 fill-current" aria-hidden="true" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24">
          <path d="M12 2.25a.75.75 0 01.75.75v2.25a.75.75 0 01-1.5 0V3a.75.75 0 01.75-.75zM7.5 12a4.5 4.5 0 119 0 4.5 4.5 0 01-9 0zM18.894 6.166a.75.75 0 00-1.06-1.06l-1.591 1.59a.75.75 0 101.06 1.061l1.591-1.59zM21.75 12a.75.75 0 01-.75.75h-2.25a.75.75 0 010-1.5H21a.75.75 0 01.75.75zM17.834 18.894a.75.75 0 001.06-1.06l-1.59-1.591a.75.75 0 10-1.061 1.06l1.59 1.591zM12 18a.75.75 0 01.75.75V21a.75.75 0 01-1.5 0v-2.25A.75.75 0 0112 18zM7.758 17.303a.75.75 0 00-1.061-1.06l-1.591 1.59a.75.75 0 001.06 1.061l1.591-1.59zM6 12a.75.75 0 01-.75.75H3a.75.75 0 010-1.5h2.25A.75.75 0 016 12zM6.697 7.757a.75.75 0 001.06-1.06l-1.59-1.591a.75.75 0 00-1.061 1.06l1.59 1.591z" />
        </svg>
      </button>
      <div
        id="theme-menu"
        phx-click-away={collapse_menu_js("#theme-menu", "#theme-menu-button")}
        phx-window-keydown={collapse_menu_js("#theme-menu", "#theme-menu-button")}
        phx-key="escape"
        aria-labelledby="theme-menu-button"
        class="hidden absolute right-0 z-[1100] mt-2 w-48 origin-top-right rounded-md bg-gray-800 py-1 shadow-lg ring-1 ring-white/10"
      >
        <button
          type="button"
          phx-click={
            JS.dispatch("phx:set-theme", detail: %{theme: "light"})
            |> collapse_menu_js("#theme-menu", "#theme-menu-button")
          }
          data-theme-choice="light"
          class="flex w-full items-center gap-3 px-4 py-2 text-sm text-gray-200 hover:bg-white/5"
        >
          <svg class="h-4 w-4" aria-hidden="true" fill="currentColor" viewBox="0 0 20 20">
            <path
              fill-rule="evenodd"
              d="M10 2a1 1 0 011 1v1a1 1 0 11-2 0V3a1 1 0 011-1zm4 8a4 4 0 11-8 0 4 4 0 018 0zm-.464 4.95l.707.707a1 1 0 001.414-1.414l-.707-.707a1 1 0 00-1.414 1.414zm2.12-10.607a1 1 0 010 1.414l-.706.707a1 1 0 11-1.414-1.414l.707-.707a1 1 0 011.414 0zM17 11a1 1 0 100-2h-1a1 1 0 100 2h1zm-7 4a1 1 0 011 1v1a1 1 0 11-2 0v-1a1 1 0 011-1zM5.05 6.464A1 1 0 106.465 5.05l-.708-.707a1 1 0 00-1.414 1.414l.707.707zm1.414 8.486l-.707.707a1 1 0 01-1.414-1.414l.707-.707a1 1 0 011.414 1.414zM4 11a1 1 0 100-2H3a1 1 0 000 2h1z"
              clip-rule="evenodd"
            />
          </svg>
          {gettext("Light")}
        </button>
        <button
          type="button"
          phx-click={
            JS.dispatch("phx:set-theme", detail: %{theme: "dark"})
            |> collapse_menu_js("#theme-menu", "#theme-menu-button")
          }
          data-theme-choice="dark"
          class="flex w-full items-center gap-3 px-4 py-2 text-sm text-gray-200 hover:bg-white/5"
        >
          <svg class="h-4 w-4" aria-hidden="true" fill="currentColor" viewBox="0 0 20 20">
            <path d="M17.293 13.293A8 8 0 016.707 2.707a8.001 8.001 0 1010.586 10.586z" />
          </svg>
          {gettext("Dark")}
        </button>
        <button
          type="button"
          phx-click={
            JS.dispatch("phx:set-theme", detail: %{theme: "auto"})
            |> collapse_menu_js("#theme-menu", "#theme-menu-button")
          }
          data-theme-choice="auto"
          class="flex w-full items-center gap-3 px-4 py-2 text-sm text-gray-200 hover:bg-white/5"
        >
          <svg class="h-4 w-4" aria-hidden="true" fill="currentColor" viewBox="0 0 20 20">
            <path
              fill-rule="evenodd"
              d="M3 4a1 1 0 011-1h12a1 1 0 110 2H4a1 1 0 01-1-1zm0 4a1 1 0 011-1h12a1 1 0 110 2H4a1 1 0 01-1-1zm0 4a1 1 0 011-1h12a1 1 0 110 2H4a1 1 0 01-1-1z"
              clip-rule="evenodd"
            />
          </svg>
          {gettext("Auto")}
        </button>
      </div>
    </div>
    """
  end

  # Collapses a disclosure popup and resyncs its trigger's `aria-expanded`.
  #
  # Escape is bound with `phx-window-keydown` rather than `phx-keydown` on a
  # wrapper: LiveView's non-window key bindings only fire when the event target
  # itself carries the attribute, so they never see a keypress on a descendant.
  # Hiding an already-hidden popup is a no-op, and no focus is moved, so the
  # window scope costs nothing. The trigger keeps focus while its popup is open,
  # which is where Escape leaves the user.
  defp collapse_menu_js(js \\ %JS{}, menu_id, trigger_id) do
    js
    |> JS.hide(to: menu_id)
    |> JS.set_attribute({"aria-expanded", "false"}, to: trigger_id)
  end

  ## JS Commands

  def show(selector) do
    JS.show(
      to: selector,
      transition:
        {"transition-all transform ease-out duration-300", "opacity-0 translate-y-4 sm:translate-y-0 sm:scale-95",
         "opacity-100 translate-y-0 sm:scale-100"}
    )
  end

  # Only the flash close button chains a hide onto an existing command, and it
  # lives in this module, so the composing form stays private while the layouts
  # keep the bare-selector call.
  def hide(selector), do: hide(%JS{}, selector)

  defp hide(js, selector) do
    JS.hide(js,
      to: selector,
      time: 200,
      transition:
        {"transition-all transform ease-in duration-200", "opacity-100 translate-y-0 sm:scale-100",
         "opacity-0 translate-y-4 sm:translate-y-0 sm:scale-95"}
    )
  end

  @doc """
  Translates an error message using gettext.
  """
  def translate_error({msg, opts}) do
    # When using gettext, we typically pass the strings we want
    # to translate as a static argument:
    #
    #     # Translate "is invalid" in the "errors" domain
    #     dgettext("errors", "is invalid")
    #
    #     # Translate the number of files with plural rules
    #     dngettext("errors", "1 file", "%{count} files", count)
    #
    # Because the error messages we show in our forms and APIs
    # are defined inside Ecto, we need to translate them dynamically.
    # This requires us to call the Gettext module passing our gettext
    # backend as first argument.
    #
    # Note we use the "errors" domain, which means translations
    # should be written to the errors.po file. The :count option is
    # set by Ecto and indicates we should also apply plural rules.
    if count = opts[:count] do
      Gettext.dngettext(AprsmeWeb.Gettext, "errors", msg, msg, count, opts)
    else
      Gettext.dgettext(AprsmeWeb.Gettext, "errors", msg, opts)
    end
  end

  @doc """
  Renders the site navigation links.

  `:horizontal` is the desktop header row and `:vertical` is the mobile
  disclosure menu. Both render the same links in the same order so the two
  menus can never drift apart.
  """
  attr :class, :string, default: ""
  attr :variant, :atom, values: [:horizontal, :vertical], default: :horizontal
  attr :current_user, :any, default: nil
  attr :current_path, :string, default: nil

  def navigation(assigns) do
    assigns = assign(assigns, :links, nav_links(assigns.current_user, assigns.current_path))

    ~H"""
    <.link
      :for={link <- @links}
      navigate={link.navigate}
      aria-current={link.active && "page"}
      class={nav_link_class(@variant, link.style, link.active)}
    >
      {link.label}
    </.link>
    <.link
      :if={@current_user}
      href="/users/log_out"
      method="delete"
      class={nav_link_class(@variant, :default, false)}
    >
      {gettext("Log out")}
    </.link>
    """
  end

  # Sections first, then account links. Every page reachable by a human belongs
  # here: a page that is only reachable by typing its URL may as well not exist.
  defp nav_links(current_user, current_path) do
    account =
      if current_user do
        [nav_link(gettext("Settings"), "/users/settings", current_path)]
      else
        [
          nav_link(gettext("Register"), "/users/register", current_path),
          %{nav_link(gettext("Log in"), "/users/log_in", current_path) | style: :primary}
        ]
      end

    [
      %{nav_link(gettext("Map"), "/", current_path) | active: home_active?(current_path)},
      nav_link(gettext("Packets"), "/packets", current_path),
      nav_link(gettext("Status"), "/status", current_path),
      nav_link("API", "/api", current_path),
      nav_link(gettext("About"), "/about", current_path)
    ] ++ account
  end

  defp nav_link(label, path, current_path) do
    %{label: label, navigate: path, active: nav_active?(current_path, path), style: :default}
  end

  # The current link carries two cues, background *and* text colour: a single
  # cue is the most common way a "you are here" indicator gets missed.
  defp nav_link_class(variant, :default, active?) do
    [
      nav_link_base(variant),
      if(active?, do: "bg-white/10 text-white", else: "text-gray-300")
    ]
  end

  defp nav_link_class(variant, :primary, _active?) do
    [
      nav_link_base(variant),
      "bg-indigo-500 font-semibold text-white shadow-xs hover:bg-indigo-400"
    ]
  end

  defp nav_link_base(:horizontal), do: "rounded-md px-3 py-2 text-sm font-medium hover:bg-white/5 hover:text-white"

  defp nav_link_base(:vertical), do: "block rounded-md px-3 py-2 text-sm font-medium hover:bg-white/5 hover:text-white"

  # A section is current on its own page and on any page nested under it, so
  # "/packets/W5ISP" still shows the user which section they are standing in.
  defp nav_active?(nil, _target), do: false

  defp nav_active?(current_path, target), do: current_path == target or String.starts_with?(current_path, target <> "/")

  # Home is the map, reachable at "/" and at the bare-callsign route ("/W5ISP-9").
  # The router matches the static single-segment routes ahead of "/:callsign", so
  # those paths are never the map.
  defp home_active?(nil), do: false
  defp home_active?("/"), do: true

  defp home_active?(current_path) do
    current_path not in @static_root_paths and Regex.match?(@callsign_path_regex, current_path)
  end

  defp add_class_to_svg_tag(attrs, nil), do: "<svg#{attrs}>"

  defp add_class_to_svg_tag(attrs, class) when is_binary(attrs) do
    # Merge into an existing class attribute rather than dropping the caller's
    # class — a vendored SVG that already declares one used to swallow it.
    if String.contains?(attrs, "class=") do
      merged =
        Regex.replace(~r/class="([^"]*)"/, attrs, fn _, existing ->
          ~s(class="#{class} #{existing}")
        end)

      "<svg#{merged}>"
    else
      "<svg class=\"#{class}\"#{attrs}>"
    end
  end
end
