defmodule AprsmeWeb.UserRegistrationLive do
  @moduledoc false
  use AprsmeWeb, :live_view

  import AprsmeWeb.CoreComponents, only: [translate_error: 1, simple_form: 1]

  alias Aprsme.Accounts
  alias Aprsme.Accounts.User
  alias AprsmeWeb.Plugs.RateLimiter

  def render(assigns) do
    ~H"""
    <div class="flex min-h-full flex-col justify-center py-12 sm:px-6 lg:px-8">
      <div class="sm:mx-auto sm:w-full sm:max-w-md">
        <h1 class="text-center text-2xl/9 font-bold tracking-tight text-gray-900 dark:text-white">
          {gettext("Register")}
        </h1>
        <p class="mt-2 text-center text-sm/6 text-gray-500 dark:text-gray-400">
          {gettext("Already registered?")}
          <.link
            navigate={~p"/users/log_in"}
            class="font-semibold text-indigo-600 hover:text-indigo-500 dark:text-indigo-400 dark:hover:text-indigo-300"
          >
            {gettext("Log in")}
          </.link>
        </p>
      </div>

      <div class="mt-10 sm:mx-auto sm:w-full sm:max-w-[480px]">
        <div class="bg-white px-6 py-12 shadow-sm sm:rounded-lg sm:px-12 dark:bg-gray-800/50 dark:shadow-none dark:outline dark:-outline-offset-1 dark:outline-white/10">
          <.simple_form
            :let={f}
            id="registration_form"
            for={@changeset}
            phx-submit="save"
            phx-change="validate"
            as={:user}
          >
            <div :if={@changeset.action == :insert} role="alert" class="rounded-md bg-red-50 p-4 dark:bg-red-500/10">
              <p class="text-sm text-red-700 dark:text-red-400">
                {gettext("Oops, something went wrong! Please check the errors below.")}
              </p>
            </div>

            <div>
              <label for="user_email" class="block text-sm/6 font-medium text-gray-900 dark:text-white">
                {gettext("Email")}
              </label>
              <div class="mt-2">
                <input
                  type="email"
                  id="user_email"
                  name={Phoenix.HTML.Form.input_name(f, :email)}
                  value={Phoenix.HTML.Form.input_value(f, :email) || ""}
                  class={[
                    "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                    if(field_error?(@changeset, :email),
                      do: "outline-red-500 dark:outline-red-400",
                      else: "outline-gray-300 dark:outline-white/10"
                    )
                  ]}
                  placeholder={gettext("Enter your email")}
                  autocomplete="email"
                  required
                  {field_aria(@changeset, :email, "user_email")}
                />
              </div>
              <div class="min-h-[1.75rem]">
                <p
                  :if={field_error?(@changeset, :email)}
                  id="user_email-error"
                  class="mt-1 text-sm text-red-600 dark:text-red-400"
                >
                  {translate_error(Keyword.get(@changeset.errors, :email))}
                </p>
              </div>
            </div>

            <div>
              <label for="user_callsign" class="block text-sm/6 font-medium text-gray-900 dark:text-white">
                {gettext("Callsign")}
              </label>
              <div class="mt-2">
                <input
                  type="text"
                  id="user_callsign"
                  name={Phoenix.HTML.Form.input_name(f, :callsign)}
                  value={Phoenix.HTML.Form.input_value(f, :callsign) || ""}
                  class={[
                    "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                    if(field_error?(@changeset, :callsign),
                      do: "outline-red-500 dark:outline-red-400",
                      else: "outline-gray-300 dark:outline-white/10"
                    )
                  ]}
                  placeholder={gettext("Enter your amateur radio callsign")}
                  required
                  {field_aria(@changeset, :callsign, "user_callsign")}
                />
              </div>
              <div class="min-h-[1.75rem]">
                <p
                  :if={field_error?(@changeset, :callsign)}
                  id="user_callsign-error"
                  class="mt-1 text-sm text-red-600 dark:text-red-400"
                >
                  {translate_error(Keyword.get(@changeset.errors, :callsign))}
                </p>
              </div>
            </div>

            <div>
              <label for="user_password" class="block text-sm/6 font-medium text-gray-900 dark:text-white">
                {gettext("Password")}
              </label>
              <div class="mt-2">
                <input
                  type="password"
                  id="user_password"
                  name={Phoenix.HTML.Form.input_name(f, :password)}
                  value={Phoenix.HTML.Form.input_value(f, :password) || ""}
                  class={[
                    "block w-full rounded-md bg-white px-3 py-1.5 text-base text-gray-900 outline-1 -outline-offset-1 placeholder:text-gray-400 focus:outline-2 focus:-outline-offset-2 focus:outline-indigo-600 sm:text-sm/6 dark:bg-white/5 dark:text-white dark:placeholder:text-gray-500 dark:focus:outline-indigo-500",
                    if(field_error?(@changeset, :password),
                      do: "outline-red-500 dark:outline-red-400",
                      else: "outline-gray-300 dark:outline-white/10"
                    )
                  ]}
                  placeholder={gettext("Enter your password")}
                  autocomplete="new-password"
                  required
                  {field_aria(@changeset, :password, "user_password")}
                />
              </div>
              <div class="min-h-[1.75rem]">
                <p
                  :if={field_error?(@changeset, :password)}
                  id="user_password-error"
                  class="mt-1 text-sm text-red-600 dark:text-red-400"
                >
                  {translate_error(Keyword.get(@changeset.errors, :password))}
                </p>
              </div>
            </div>

            <div>
              <button
                type="submit"
                class="flex w-full justify-center rounded-md bg-indigo-600 px-3 py-1.5 text-sm/6 font-semibold text-white shadow-xs hover:bg-indigo-500 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-indigo-600 dark:bg-indigo-500 dark:hover:bg-indigo-400 dark:focus-visible:outline-indigo-500"
                phx-disable-with={gettext("Creating account...")}
              >
                {gettext("Create an account")}
              </button>
            </div>
          </.simple_form>
        </div>
      </div>
    </div>
    """
  end

  def mount(_params, _session, socket) do
    changeset = Accounts.change_user_registration(%User{})

    socket =
      socket
      |> assign(:page_title, gettext("Register"))
      |> assign(:client_ip, RateLimiter.extract_socket_ip(socket))
      |> assign(:changeset, changeset)

    {:ok, socket, temporary_assigns: [changeset: nil]}
  end

  def handle_event("save", %{"user" => user_params}, socket) do
    case Accounts.register_user(user_params, socket.assigns.client_ip) do
      {:ok, user} ->
        :ok = Accounts.start_user_confirmation(user, &url(~p"/users/confirm/#{&1}"))
        {:noreply, socket |> put_flash(:info, registration_notice()) |> redirect(to: ~p"/users/log_in")}

      {:error, :throttled} ->
        # A spent budget renders exactly like an accepted registration, so a
        # looping client cannot tell it stopped creating accounts and keeps
        # getting the same generic notice.
        {:noreply, socket |> put_flash(:info, registration_notice()) |> redirect(to: ~p"/users/log_in")}

      {:error, %Ecto.Changeset{} = changeset} ->
        if Accounts.email_conflict?(changeset) do
          # A taken email returns the same generic response as a fresh
          # registration, so the form is not an account-existence oracle.
          # A taken callsign renders as an ordinary field error instead:
          # callsign existence is already public (the settings form says
          # "has already been taken"), and answering it like an email
          # conflict would leave the user with no account and no mail.
          {:noreply, socket |> put_flash(:info, registration_notice()) |> redirect(to: ~p"/users/log_in")}
        else
          {:noreply, assign(socket, :changeset, Map.put(changeset, :action, :insert))}
        end
    end
  end

  def handle_event("validate", %{"user" => user_params}, socket) do
    changeset = Accounts.change_user_registration(%User{}, user_params)
    {:noreply, assign(socket, changeset: Map.put(changeset, :action, :validate))}
  end

  defp registration_notice do
    gettext(
      "Check your inbox to confirm your account. If you already have an account, log in or reset your password instead."
    )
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
