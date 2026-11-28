defmodule AprsmeWeb.UserSettingsLive do
  @moduledoc false
  use AprsmeWeb, :live_view

  import AprsmeWeb.CoreComponents, only: [translate_error: 1, simple_form: 1, page_container: 1]

  alias Aprsme.Accounts
  alias AprsmeWeb.Plugs.RateLimiter
  alias AprsmeWeb.UserAuth

  # Shown when the shared credential-verification budget is exhausted. The same
  # text for all three forms: they share one budget, so they share one notice.
  @rate_limit_error "Too many password attempts. Please wait a few minutes and try again."

  def render(assigns) do
    ~H"""
    <div class="min-h-screen bg-gray-50 py-12 dark:bg-gray-900">
      <.page_container max_width="max-w-4xl" class="!py-0">
        <div class="text-center mb-8">
          <h1 class="text-4xl font-bold text-gray-900 dark:text-white">Account Settings</h1>
          <p class="mt-2 text-gray-500 dark:text-gray-400">Update your email address, callsign, and password</p>
        </div>

        <div class="grid grid-cols-1 lg:grid-cols-3 gap-8">
          <!-- Change Email Section -->
          <div class="bg-white px-6 py-8 shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
            <h2 class="text-xl font-semibold text-gray-900 mb-6 dark:text-white">Change Email</h2>

            <.simple_form
              :let={f}
              id="email_form"
              for={@email_changeset}
              phx-submit="update_email"
              phx-change="validate_email"
            >
              <div
                :if={@email_changeset.action == :insert}
                role="alert"
                class="rounded-md bg-red-50 p-4 dark:bg-red-500/10"
              >
                <p class="text-sm text-red-700 dark:text-red-400">
                  Oops, something went wrong! Please check the errors below.
                </p>
              </div>

              <div>
                <label for="user_email" class="block text-sm/6 font-medium text-gray-900 dark:text-white">
                  Email
                </label>
                <div class="mt-2">
                  <input
                    type="email"
                    id="user_email"
                    name={Phoenix.HTML.Form.input_name(f, :email)}
                    value={Phoenix.HTML.Form.input_value(f, :email) || ""}
                    class={[
                      "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                      if(field_error?(@email_changeset, :email),
                        do: "outline-red-500 dark:outline-red-400",
                        else: "outline-gray-300 dark:outline-white/10"
                      )
                    ]}
                    placeholder="Enter your email"
                    autocomplete="email"
                    required
                    {field_aria(@email_changeset, :email, "user_email")}
                  />
                </div>
                <div class="min-h-[1.75rem]">
                  <p
                    :if={field_error?(@email_changeset, :email)}
                    id="user_email-error"
                    class="mt-1 text-sm text-red-600 dark:text-red-400"
                  >
                    {translate_error(Keyword.get(@email_changeset.errors, :email))}
                  </p>
                </div>
              </div>

              <div>
                <label
                  for="current_password_for_email"
                  class="block text-sm/6 font-medium text-gray-900 dark:text-white"
                >
                  Current password
                </label>
                <div class="mt-2">
                  <input
                    type="password"
                    name="current_password"
                    id="current_password_for_email"
                    value={@email_form_current_password || ""}
                    class={[
                      "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                      if(field_error?(@email_changeset, :current_password),
                        do: "outline-red-500 dark:outline-red-400",
                        else: "outline-gray-300 dark:outline-white/10"
                      )
                    ]}
                    placeholder="Enter current password"
                    autocomplete="current-password"
                    required
                    {field_aria(@email_changeset, :current_password, "current_password_for_email")}
                  />
                </div>
                <div class="min-h-[1.75rem]">
                  <p
                    :if={field_error?(@email_changeset, :current_password)}
                    id="current_password_for_email-error"
                    class="mt-1 text-sm text-red-600 dark:text-red-400"
                  >
                    {translate_error(Keyword.get(@email_changeset.errors, :current_password))}
                  </p>
                </div>
              </div>

              <div>
                <button
                  type="submit"
                  class="flex w-full justify-center rounded-md bg-indigo-600 px-3 py-1.5 text-sm/6 font-semibold text-white shadow-xs hover:bg-indigo-500 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-indigo-600 dark:bg-indigo-500 dark:hover:bg-indigo-400 dark:focus-visible:outline-indigo-500"
                  phx-disable-with="Changing..."
                >
                  Change Email
                </button>
              </div>
            </.simple_form>
          </div>

          <!-- Change Callsign Section -->
          <div class="bg-white px-6 py-8 shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
            <h2 class="text-xl font-semibold text-gray-900 mb-6 dark:text-white">Change Callsign</h2>

            <.simple_form
              :let={f}
              id="callsign_form"
              for={@callsign_changeset}
              phx-submit="update_callsign"
              phx-change="validate_callsign"
            >
              <div
                :if={@callsign_changeset.action == :insert}
                role="alert"
                class="rounded-md bg-red-50 p-4 dark:bg-red-500/10"
              >
                <p class="text-sm text-red-700 dark:text-red-400">
                  Oops, something went wrong! Please check the errors below.
                </p>
              </div>

              <div>
                <label for="user_callsign" class="block text-sm/6 font-medium text-gray-900 dark:text-white">
                  Callsign
                </label>
                <div class="mt-2">
                  <input
                    type="text"
                    id="user_callsign"
                    name={Phoenix.HTML.Form.input_name(f, :callsign)}
                    value={Phoenix.HTML.Form.input_value(f, :callsign) || ""}
                    class={[
                      "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                      if(field_error?(@callsign_changeset, :callsign),
                        do: "outline-red-500 dark:outline-red-400",
                        else: "outline-gray-300 dark:outline-white/10"
                      )
                    ]}
                    placeholder="Enter your callsign"
                    required
                    {field_aria(@callsign_changeset, :callsign, "user_callsign")}
                  />
                </div>
                <div class="min-h-[1.75rem]">
                  <p
                    :if={field_error?(@callsign_changeset, :callsign)}
                    id="user_callsign-error"
                    class="mt-1 text-sm text-red-600 dark:text-red-400"
                  >
                    {translate_error(Keyword.get(@callsign_changeset.errors, :callsign))}
                  </p>
                </div>
              </div>

              <div>
                <label
                  for="current_password_for_callsign"
                  class="block text-sm/6 font-medium text-gray-900 dark:text-white"
                >
                  Current password
                </label>
                <div class="mt-2">
                  <input
                    type="password"
                    name="current_password"
                    id="current_password_for_callsign"
                    value={@callsign_form_current_password || ""}
                    class={[
                      "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                      if(field_error?(@callsign_changeset, :current_password),
                        do: "outline-red-500 dark:outline-red-400",
                        else: "outline-gray-300 dark:outline-white/10"
                      )
                    ]}
                    placeholder="Enter current password"
                    autocomplete="current-password"
                    required
                    {field_aria(@callsign_changeset, :current_password, "current_password_for_callsign")}
                  />
                </div>
                <div class="min-h-[1.75rem]">
                  <p
                    :if={field_error?(@callsign_changeset, :current_password)}
                    id="current_password_for_callsign-error"
                    class="mt-1 text-sm text-red-600 dark:text-red-400"
                  >
                    {translate_error(Keyword.get(@callsign_changeset.errors, :current_password))}
                  </p>
                </div>
              </div>

              <div>
                <button
                  type="submit"
                  class="flex w-full justify-center rounded-md bg-indigo-600 px-3 py-1.5 text-sm/6 font-semibold text-white shadow-xs hover:bg-indigo-500 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-indigo-600 dark:bg-indigo-500 dark:hover:bg-indigo-400 dark:focus-visible:outline-indigo-500"
                  phx-disable-with="Changing..."
                >
                  Change Callsign
                </button>
              </div>
            </.simple_form>

            <%= if @current_user.callsign not in [nil, ""] do %>
              <p class="mt-4 text-sm text-gray-500 dark:text-gray-400">
                <.link
                  navigate={~p"/info/#{@current_user.callsign}"}
                  class="font-semibold text-indigo-600 hover:text-indigo-500 dark:text-indigo-400 dark:hover:text-indigo-300"
                >
                  View your station's info page
                </.link>
              </p>
            <% end %>
          </div>

          <!-- Change Password Section -->
          <div class="bg-white px-6 py-8 shadow-sm sm:rounded-lg dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
            <h2 class="text-xl font-semibold text-gray-900 mb-6 dark:text-white">Change Password</h2>

            <.simple_form
              :let={f}
              id="password_form"
              for={@password_changeset}
              action={~p"/users/log_in?_action=password_updated"}
              method="post"
              phx-change="validate_password"
              phx-submit="update_password"
              phx-trigger-action={@trigger_submit}
            >
              <div
                :if={@password_changeset.action == :insert}
                role="alert"
                class="rounded-md bg-red-50 p-4 dark:bg-red-500/10"
              >
                <p class="text-sm text-red-700 dark:text-red-400">
                  Oops, something went wrong! Please check the errors below.
                </p>
              </div>

              <input type="hidden" name={Phoenix.HTML.Form.input_name(f, :email)} value={@current_email} />

              <div>
                <label for="user_password" class="block text-sm/6 font-medium text-gray-900 dark:text-white">
                  New password
                </label>
                <div class="mt-2">
                  <input
                    type="password"
                    id="user_password"
                    name={Phoenix.HTML.Form.input_name(f, :password)}
                    value={Phoenix.HTML.Form.input_value(f, :password) || ""}
                    class={[
                      "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                      if(field_error?(@password_changeset, :password),
                        do: "outline-red-500 dark:outline-red-400",
                        else: "outline-gray-300 dark:outline-white/10"
                      )
                    ]}
                    placeholder="Enter new password"
                    autocomplete="new-password"
                    required
                    {field_aria(@password_changeset, :password, "user_password")}
                  />
                </div>
                <div class="min-h-[1.75rem]">
                  <p
                    :if={field_error?(@password_changeset, :password)}
                    id="user_password-error"
                    class="mt-1 text-sm text-red-600 dark:text-red-400"
                  >
                    {translate_error(Keyword.get(@password_changeset.errors, :password))}
                  </p>
                </div>
              </div>

              <div>
                <label
                  for="user_password_confirmation"
                  class="block text-sm/6 font-medium text-gray-900 dark:text-white"
                >
                  Confirm new password
                </label>
                <div class="mt-2">
                  <input
                    type="password"
                    id="user_password_confirmation"
                    name={Phoenix.HTML.Form.input_name(f, :password_confirmation)}
                    value={Phoenix.HTML.Form.input_value(f, :password_confirmation) || ""}
                    class={[
                      "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                      if(field_error?(@password_changeset, :password_confirmation),
                        do: "outline-red-500 dark:outline-red-400",
                        else: "outline-gray-300 dark:outline-white/10"
                      )
                    ]}
                    placeholder="Confirm new password"
                    autocomplete="new-password"
                    required
                    {field_aria(@password_changeset, :password_confirmation, "user_password_confirmation")}
                  />
                </div>
                <div class="min-h-[1.75rem]">
                  <p
                    :if={field_error?(@password_changeset, :password_confirmation)}
                    id="user_password_confirmation-error"
                    class="mt-1 text-sm text-red-600 dark:text-red-400"
                  >
                    {translate_error(Keyword.get(@password_changeset.errors, :password_confirmation))}
                  </p>
                </div>
              </div>

              <div>
                <label
                  for="current_password_for_password"
                  class="block text-sm/6 font-medium text-gray-900 dark:text-white"
                >
                  Current password
                </label>
                <div class="mt-2">
                  <input
                    type="password"
                    name="current_password"
                    id="current_password_for_password"
                    value={@current_password || ""}
                    class={[
                      "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                      if(field_error?(@password_changeset, :current_password),
                        do: "outline-red-500 dark:outline-red-400",
                        else: "outline-gray-300 dark:outline-white/10"
                      )
                    ]}
                    placeholder="Enter current password"
                    autocomplete="current-password"
                    required
                    {field_aria(@password_changeset, :current_password, "current_password_for_password")}
                  />
                </div>
                <div class="min-h-[1.75rem]">
                  <p
                    :if={field_error?(@password_changeset, :current_password)}
                    id="current_password_for_password-error"
                    class="mt-1 text-sm text-red-600 dark:text-red-400"
                  >
                    {translate_error(Keyword.get(@password_changeset.errors, :current_password))}
                  </p>
                </div>
              </div>

              <div>
                <button
                  type="submit"
                  class="flex w-full justify-center rounded-md bg-indigo-600 px-3 py-1.5 text-sm/6 font-semibold text-white shadow-xs hover:bg-indigo-500 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-indigo-600 dark:bg-indigo-500 dark:hover:bg-indigo-400 dark:focus-visible:outline-indigo-500"
                  phx-disable-with="Changing..."
                >
                  Change Password
                </button>
              </div>
            </.simple_form>
          </div>
        </div>
      </.page_container>
    </div>
    """
  end

  def mount(%{"token" => token}, _session, socket) do
    socket =
      case Accounts.update_user_email(socket.assigns.current_user, token) do
        :ok ->
          put_flash(socket, :info, "Email changed successfully.")

        :error ->
          put_flash(socket, :error, "Email change link is invalid or it has expired.")
      end

    {:ok, push_navigate(socket, to: ~p"/users/settings")}
  end

  def mount(_params, session, socket) do
    user = socket.assigns.current_user

    socket =
      socket
      |> assign(:page_title, gettext("Account Settings"))
      |> assign(:live_socket_id, session["live_socket_id"])
      |> assign(:current_password, nil)
      |> assign(:email_form_current_password, nil)
      |> assign(:callsign_form_current_password, nil)
      |> assign(:current_email, user.email)
      |> assign(:email_changeset, Accounts.change_user_email(user))
      |> assign(:callsign_changeset, Accounts.change_user_callsign(user))
      |> assign(:password_changeset, Accounts.change_user_password(user))
      |> assign(:trigger_submit, false)
      # connect_info is only readable during mount, so the client address is
      # resolved once here and reused by the event handlers below.
      |> assign(:client_ip, RateLimiter.extract_socket_ip(socket))

    {:ok, socket}
  end

  def handle_event("validate_email", %{"current_password" => password, "user" => user_params}, socket) do
    email_changeset = Accounts.change_user_email(socket.assigns.current_user, user_params)

    socket =
      assign(socket,
        email_changeset: Map.put(email_changeset, :action, :validate),
        email_form_current_password: password
      )

    {:noreply, socket}
  end

  # The three update_* handlers below all verify the current password with
  # Bcrypt, and they share one attempt budget keyed on (client address, user)
  # so spreading attempts across the forms cannot multiply the work. The budget
  # is consulted before the context call — hence before any hashing — and again
  # inside the context, which is what binds callers other than this LiveView.
  #
  # The validate_* handlers are not covered because they never reach Bcrypt:
  # they build `hash_password: false` changesets and only stash the submitted
  # current password in assigns.
  def handle_event("update_email", %{"current_password" => password, "user" => user_params}, socket) do
    user = socket.assigns.current_user

    with true <- Accounts.credential_attempt_allowed?(user, socket.assigns.client_ip),
         {:ok, applied_user} <- Accounts.apply_user_email(user, password, user_params, socket.assigns.client_ip) do
      deliver_email_change_instructions(socket, applied_user, user.email)
    else
      false -> rate_limited(socket)
      {:error, :rate_limited} -> rate_limited(socket)
      {:error, changeset} -> {:noreply, assign(socket, :email_changeset, Map.put(changeset, :action, :insert))}
    end
  end

  def handle_event("validate_callsign", %{"current_password" => password, "user" => user_params}, socket) do
    callsign_changeset = Accounts.change_user_callsign(socket.assigns.current_user, user_params)

    socket =
      assign(socket,
        callsign_changeset: Map.put(callsign_changeset, :action, :validate),
        callsign_form_current_password: password
      )

    {:noreply, socket}
  end

  def handle_event("update_callsign", %{"current_password" => password, "user" => user_params}, socket) do
    user = socket.assigns.current_user

    with true <- Accounts.credential_attempt_allowed?(user, socket.assigns.client_ip),
         {:ok, _user} <- Accounts.update_user_callsign(user, password, user_params, socket.assigns.client_ip) do
      info = "Callsign updated successfully."
      {:noreply, socket |> put_flash(:info, info) |> push_navigate(to: ~p"/users/settings")}
    else
      false -> rate_limited(socket)
      {:error, :rate_limited} -> rate_limited(socket)
      {:error, changeset} -> {:noreply, assign(socket, :callsign_changeset, Map.put(changeset, :action, :insert))}
    end
  end

  def handle_event("validate_password", %{"current_password" => password, "user" => user_params}, socket) do
    password_changeset = Accounts.change_user_password(socket.assigns.current_user, user_params)

    {:noreply,
     socket
     |> assign(:password_changeset, Map.put(password_changeset, :action, :validate))
     |> assign(:current_password, password)}
  end

  def handle_event("update_password", %{"current_password" => password, "user" => user_params}, socket) do
    current_user = socket.assigns.current_user
    session_tokens = Accounts.list_user_session_tokens(current_user)

    with true <- Accounts.credential_attempt_allowed?(current_user, socket.assigns.client_ip),
         {:ok, user} <-
           Accounts.update_user_password(current_user, password, user_params, socket.assigns.client_ip) do
      # Every other browser's token is gone; close their sockets too.
      :ok = UserAuth.disconnect_sessions(session_tokens, except: socket.assigns.live_socket_id)

      socket =
        socket
        |> assign(:trigger_submit, true)
        |> assign(:password_changeset, Accounts.change_user_password(user, user_params))

      {:noreply, socket}
    else
      false ->
        rate_limited(socket)

      {:error, :rate_limited} ->
        rate_limited(socket)

      {:error, changeset} ->
        # Multi.update returns action :update, but the template's error banner
        # renders only for :insert — mark it so failures are visible.
        {:noreply, assign(socket, :password_changeset, Map.put(changeset, :action, :insert))}
    end
  end

  defp rate_limited(socket), do: {:noreply, put_flash(socket, :error, @rate_limit_error)}

  # The notice is identical whether or not the address is already registered
  # (see Accounts.request_user_email_change/3).
  defp deliver_email_change_instructions(socket, applied_user, current_email) do
    :ok =
      Accounts.request_user_email_change(
        applied_user,
        current_email,
        &url(~p"/users/settings/confirm_email/#{&1}")
      )

    info = "If that address can be used, a link to confirm your email change has been sent to it."
    {:noreply, put_flash(socket, :info, info)}
  end

  # A non-nil changeset action marks a form that has been validated or
  # submitted, which is the only point at which errors should be surfaced.
  defp field_error?(changeset, field), do: !!(changeset.action && Keyword.has_key?(changeset.errors, field))

  # aria-invalid and aria-describedby are omitted entirely while a field is
  # valid, so assistive technology only hears about live errors.
  defp field_aria(changeset, field, id) do
    if field_error?(changeset, field) do
      ["aria-invalid": "true", "aria-describedby": id <> "-error"]
    else
      []
    end
  end
end
