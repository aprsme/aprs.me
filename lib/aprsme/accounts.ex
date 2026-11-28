defmodule Aprsme.Accounts do
  @moduledoc """
  The Accounts context.
  """
  import Ecto.Query, warn: false

  alias Aprsme.Accounts.ConfirmationThrottle
  alias Aprsme.Accounts.LoginThrottle
  alias Aprsme.Accounts.PasswordResetThrottle
  alias Aprsme.Accounts.RegistrationThrottle
  alias Aprsme.Accounts.SettingsThrottle
  alias Aprsme.Accounts.User
  ## Database getters
  alias Aprsme.Accounts.UserNotifier
  alias Aprsme.Accounts.UserToken
  alias Aprsme.Repo
  alias Ecto.Multi

  require Logger

  @doc """
  Gets a user by email.

  ## Examples

      iex> get_user_by_email("foo@example.com")
      %User{}

      iex> get_user_by_email("unknown@example.com")
      nil

  """
  def get_user_by_email(email) when is_binary(email) do
    Repo.get_by(User, email: email)
  end

  @doc """
  Authenticates a user by email and password, enforcing email confirmation and
  layered per-source throttling.

  `client_ip` is the sanitized client address (see `AprsmeWeb.Plugs.RemoteIp`)
  and is required: throttling is keyed on the (source, account) pair so that no
  client can push an account into a denied state.

  Returns `{:ok, user}`, `{:error, :invalid_credentials}` or
  `{:error, :unconfirmed}`. A throttled attempt is reported as
  `:invalid_credentials` and takes a comparable amount of work, so neither
  throttle state nor account existence is observable from the outside.
  """
  def authenticate_user(email, password, client_ip) when is_binary(email) and is_binary(password) do
    case LoginThrottle.check(client_ip, email) do
      :throttled ->
        # Burn a hash so a refused attempt costs what a real one does.
        User.valid_password?(%User{}, password)
        {:error, :invalid_credentials}

      :ok ->
        verify_credentials(email, password, client_ip)
    end
  end

  defp verify_credentials(email, password, client_ip) do
    user = Repo.get_by(User, email: email)

    if User.valid_password?(user || %User{}, password) do
      LoginThrottle.reset(client_ip, email)
      confirmation_status(user)
    else
      handle_failed_attempt(email, client_ip, user)
      {:error, :invalid_credentials}
    end
  end

  # No persistent state is written here: the account row is never touched, so a
  # failed attempt cannot create durable denial state for the owner.
  defp handle_failed_attempt(email, client_ip, user) do
    LoginThrottle.record_failure(client_ip, email, notifier(user))

    case LoginThrottle.delay_for_failure(client_ip, email) do
      0 -> :ok
      delay -> Process.sleep(delay)
    end
  end

  # Delivered off the request path so that mailing an existing account cannot
  # be timed against an unregistered one.
  defp notifier(nil), do: fn -> :ok end

  defp notifier(%User{} = user) do
    fn ->
      _task = Task.start(fn -> UserNotifier.deliver_failed_login_alert(user) end)
      :ok
    end
  end

  ## User registration

  defp confirmation_status(%User{confirmed_at: nil}), do: {:error, :unconfirmed}
  defp confirmation_status(%User{} = user), do: {:ok, user}

  @doc "Changes a user's administrative role."
  def set_user_role(%User{} = user, role) when role in [:user, :admin] do
    user
    |> User.role_changeset(%{role: role})
    |> Repo.update()
  end

  @doc """
  Registers a user.

  `client_ip` is the resolved source address of the request. When provided,
  a changeset that passes local validation draws on that source's
  registration budget (see `Aprsme.Accounts.RegistrationThrottle`) —
  validation mistakes are free; an exhausted budget returns
  `{:error, :throttled}` before any database work or mail. Omit it for
  internal callers (seeding, tests) that should not be rate limited.

  ## Examples

      iex> register_user(%{email: "test@example.com", password: "validpassword123"})
      {:ok, %User{}}

      iex> register_user(%{email: "invalid"})
      {:error, %Ecto.Changeset{}}

  """
  def register_user(attrs, client_ip \\ nil) do
    changeset = User.registration_changeset(%User{}, attrs, validate_email: false, validate_callsign: false)

    # Budget is drawn only once the changeset is locally valid: a mistyped
    # form that fails validation must not spend the source's registration
    # allowance, or five typos lock the user out for the hour with the same
    # success-shaped notice the throttle itself renders.
    if changeset.valid? and client_ip != nil and RegistrationThrottle.check(client_ip) == :throttled do
      {:error, :throttled}
    else
      Repo.insert(changeset)
    end
  end

  @doc """
  Returns `true` when a registration changeset failed because the email is
  already taken (a unique constraint violation on `:email`). Used by the
  registration form to return a generic response without revealing that the
  address is registered.

  Callsign conflicts are deliberately not covered: the settings form already
  shows "has already been taken" for a callsign, so its existence is not
  secret, and a callsign conflict renders as an ordinary field error.
  """
  def email_conflict?(%Ecto.Changeset{} = changeset) do
    Enum.any?(changeset.errors, fn
      {:email, {_msg, opts}} -> Keyword.get(opts, :constraint) == :unique
      _ -> false
    end)
  end

  @doc """
  Deletes unconfirmed accounts whose confirmation window has expired, freeing
  their email and callsign for a fresh registration. Returns the number of
  accounts deleted.

  An account holding a confirmation token issued within the window is kept,
  so a genuine late resend is not cut off. That grace is capped: once an
  account is older than twice the window it is deleted regardless of how
  recently a confirmation was re-sent, so repeated resends cannot hold a
  callsign forever.
  """
  def purge_unconfirmed_users do
    validity_days = UserToken.confirm_validity_in_days()
    now = DateTime.utc_now()
    cutoff = DateTime.shift(now, day: -validity_days)
    hard_cutoff = DateTime.shift(now, day: -(validity_days * 2))

    fresh_token_user_ids =
      from(t in UserToken,
        where: t.context == "confirm" and t.inserted_at >= ^cutoff,
        select: t.user_id
      )

    {count, _} =
      User
      |> where([u], is_nil(u.confirmed_at) and u.inserted_at < ^cutoff)
      |> where([u], u.id not in subquery(fresh_token_user_ids) or u.inserted_at < ^hard_cutoff)
      |> Repo.delete_all()

    count
  end

  @doc """
  Returns an `%Ecto.Changeset{}` for tracking user changes.

  ## Examples

      iex> user = %User{}
      iex> change_user_registration(user)
      %Ecto.Changeset{data: %User{}}

  """
  def change_user_registration(%User{} = user, attrs \\ %{}) do
    User.registration_changeset(user, attrs, hash_password: false, validate_email: false, validate_callsign: false)
  end

  @doc """
  Whether `client_ip` may attempt another current-password verification for
  `user`.

  A non-consuming peek at the shared budget that every password-verifying
  settings operation draws from, for callers that want to refuse before doing
  any other work. The authoritative claim happens inside those operations, so
  a `true` here is not a reservation.
  """
  def credential_attempt_allowed?(%User{} = user, client_ip) do
    SettingsThrottle.check(client_ip, user.id) == :ok
  end

  @doc """
  Returns an `%Ecto.Changeset{}` for changing the user email.

  ## Examples

      iex> user = %User{}
      iex> change_user_email(user)
      %Ecto.Changeset{data: %User{}}

  """
  def change_user_email(user, attrs \\ %{}) do
    User.email_changeset(user, attrs, validate_email: false)
  end

  @doc """
  Emulates that the email will change without actually changing
  it in the database.

  `client_ip` is the sanitized client address and is required: the current
  password is verified here, so the attempt is charged to the shared
  credential-verification budget (see `Aprsme.Accounts.SettingsThrottle`)
  before any bcrypt work happens.

  Returns `{:ok, user}`, `{:error, changeset}` or `{:error, :rate_limited}`.

  ## Examples

      iex> user = %User{}
      iex> apply_user_email(user, "valid password", %{email: "new@example.com"}, "198.51.100.4")
      {:ok, %User{}}

      iex> user = %User{}
      iex> apply_user_email(user, "invalid password", %{email: "new@example.com"}, "198.51.100.4")
      {:error, %Ecto.Changeset{}}

  """
  def apply_user_email(user, password, attrs, client_ip) do
    verify_current_password(user, client_ip, fn ->
      # validate_email: false skips the pre-insert uniqueness lookup. Surfacing
      # "has already been taken" here would tell any logged-in user whether an
      # arbitrary address has an account; the unique index still guards the
      # eventual update in update_user_email/2.
      user
      |> User.email_changeset(attrs, validate_email: false)
      |> User.validate_current_password(password)
      |> Ecto.Changeset.apply_action(:update)
    end)
  end

  @doc """
  Updates the user email using the given token.

  If the token matches, the user email is updated and the token is deleted.
  The confirmed_at date is also updated to the current time.
  """
  def update_user_email(user, token) do
    context = "change:#{user.email}"

    with {:ok, query} <- UserToken.verify_change_email_token_query(token, context),
         %UserToken{sent_to: email} <- Repo.one(query),
         {:ok, _} <- Repo.transaction(user_email_multi(user, email, context)) do
      :ok
    else
      _ -> :error
    end
  end

  defp user_email_multi(user, email, context) do
    changeset =
      user
      |> User.email_changeset(%{email: email})
      |> User.confirm_changeset()

    Multi.new()
    |> Multi.update(:user, changeset)
    |> Multi.delete_all(:tokens, UserToken.user_and_contexts_query(user, [context]))
  end

  @doc ~S"""
  Delivers the update email instructions to the given user.

  ## Examples

      iex> user = %User{email: "test@example.com"}
      iex> deliver_user_update_email_instructions(user, "test@example.com", &url(~p"/users/settings/confirm_email/#{&1}"))
      {:ok, %{to: ..., body: ...}}

  """
  def deliver_user_update_email_instructions(%User{} = user, current_email, update_email_url_fun)
      when is_function(update_email_url_fun, 1) do
    url = mint_update_email_url(user, current_email, update_email_url_fun)
    UserNotifier.deliver_update_email_instructions(user, url)
  end

  @doc """
  Starts an email change for `applied_user` (the user with the requested new
  address applied, see `apply_user_email/4`).

  Always returns `:ok`, whether or not another account already uses the new
  address, so the settings form cannot be used to probe which addresses are
  registered. A confirmation link is minted and mailed only when the address is
  free; the mail goes out from an unlinked task so delivery latency never shows
  in the response, and a failed delivery is logged since there is no caller to
  report it to.
  """
  def request_user_email_change(%User{} = applied_user, current_email, update_email_url_fun)
      when is_function(update_email_url_fun, 1) do
    case get_user_by_email(applied_user.email) do
      nil ->
        url = mint_update_email_url(applied_user, current_email, update_email_url_fun)
        _ = Task.start(fn -> deliver_update_email(applied_user, url) end)
        :ok

      %User{} ->
        :ok
    end
  end

  defp mint_update_email_url(user, current_email, update_email_url_fun) do
    {encoded_token, user_token} = UserToken.build_email_token(user, "change:#{current_email}")

    Repo.insert!(user_token)
    update_email_url_fun.(encoded_token)
  end

  defp deliver_update_email(user, url) do
    case UserNotifier.deliver_update_email_instructions(user, url) do
      {:ok, _} -> :ok
      {:error, reason} -> Logger.error("email-change mail delivery failed user_id=#{user.id} reason=#{inspect(reason)}")
    end
  end

  @doc """
  Returns an `%Ecto.Changeset{}` for changing the user callsign.

  ## Examples

      iex> user = %User{}
      iex> change_user_callsign(user)
      %Ecto.Changeset{data: %User{}}

  """
  def change_user_callsign(user, attrs \\ %{}) do
    User.callsign_changeset(user, attrs, validate_callsign: false)
  end

  @doc """
  Updates the user callsign with password validation.

  `client_ip` is the sanitized client address and is required: the attempt is
  charged to the shared credential-verification budget before any bcrypt work.

  Returns `{:ok, user}`, `{:error, changeset}` or `{:error, :rate_limited}`.

  ## Examples

      iex> user = %User{}
      iex> update_user_callsign(user, "valid password", %{callsign: "K1ABC"}, "198.51.100.4")
      {:ok, %User{}}

      iex> user = %User{}
      iex> update_user_callsign(user, "invalid password", %{callsign: "K1ABC"}, "198.51.100.4")
      {:error, %Ecto.Changeset{}}

  """
  def update_user_callsign(user, password, attrs, client_ip) do
    verify_current_password(user, client_ip, fn ->
      changeset =
        user
        |> User.callsign_changeset(attrs)
        |> User.validate_current_password(password)

      Multi.new()
      |> Multi.update(:user, changeset)
      |> Repo.transaction()
      |> transaction_unwrap()
    end)
  end

  @doc """
  Returns an `%Ecto.Changeset{}` for changing the user password.

  ## Examples

      iex> user = %User{}
      iex> change_user_password(user)
      %Ecto.Changeset{data: %User{}}

  """
  def change_user_password(user, attrs \\ %{}) do
    User.password_changeset(user, attrs, hash_password: false)
  end

  @doc """
  Updates the user password.

  `client_ip` is the sanitized client address and is required: the attempt is
  charged to the shared credential-verification budget before any bcrypt work.

  Returns `{:ok, user}`, `{:error, changeset}` or `{:error, :rate_limited}`.

  ## Examples

      iex> user = %User{}
      iex> update_user_password(user, "valid password", %{password: "new_password_123"}, "198.51.100.4")
      {:ok, %User{}}

      iex> user = %User{}
      iex> update_user_password(user, "invalid password", %{password: "new_password_123"}, "198.51.100.4")
      {:error, %Ecto.Changeset{}}

  """
  def update_user_password(user, password, attrs, client_ip) do
    verify_current_password(user, client_ip, fn ->
      changeset =
        user
        |> User.password_changeset(attrs)
        |> User.validate_current_password(password)

      Multi.new()
      |> Multi.update(:user, changeset)
      |> Multi.delete_all(:tokens, UserToken.user_and_contexts_query(user, :all))
      |> Repo.transaction()
      ## Session
      |> transaction_unwrap()
    end)
  end

  # Every settings operation that verifies the current password goes through
  # here, so the shared budget is a bound on total bcrypt work rather than on
  # work per operation, and no alternate caller can reach the verification
  # without being charged.
  #
  # `consume/2` is a single atomic counter update, so it also bounds concurrent
  # verifications: at most the window's budget can start however many arrive at
  # once. A wrong password costs a bounded backoff; a proven password releases
  # the budget again.
  defp verify_current_password(%User{} = user, client_ip, run) when is_function(run, 0) do
    case SettingsThrottle.consume(client_ip, user.id) do
      :throttled -> {:error, :rate_limited}
      :ok -> settle_credential_attempt(run.(), user, client_ip)
    end
  end

  # A wrong current password is the only outcome that costs backoff; any other
  # validation failure still proved the password, so the budget is released.
  defp settle_credential_attempt({:error, %Ecto.Changeset{} = changeset} = result, user, client_ip) do
    if Keyword.has_key?(changeset.errors, :current_password) do
      SettingsThrottle.backoff(client_ip, user.id)
    else
      SettingsThrottle.reset(client_ip, user.id)
    end

    ## Confirmation

    result
  end

  defp settle_credential_attempt({:ok, _updated} = result, user, client_ip) do
    SettingsThrottle.reset(client_ip, user.id)
    result
  end

  @doc """
  Generates a session token.
  """
  def generate_user_session_token(user) do
    {token, user_token} = UserToken.build_session_token(user)
    Repo.insert!(user_token)
    token
  end

  @doc """
  Gets the user with the given signed token.
  """
  def get_user_by_session_token(token) do
    {:ok, query} = UserToken.verify_session_token_query(token)
    Repo.one(query)
  end

  @doc """
  Lists the raw session tokens of `user`, one per logged-in browser.

  Read this *before* a credential change that revokes sessions
  (`update_user_password/4`, `reset_user_password/2` both delete every token),
  then pass the result to `AprsmeWeb.UserAuth.disconnect_sessions/2` once the
  change succeeds: the revoked tokens are what name the live sockets to close.
  """
  def list_user_session_tokens(%User{} = user) do
    user
    |> UserToken.user_and_contexts_query(["session"])
    |> select([t], t.token)
    |> Repo.all()
  end

  @doc """
  Deletes the signed token with the given context.
  """
  def delete_user_session_token(token) do
    Repo.delete_all(UserToken.token_and_context_query(token, "session"))
    :ok
  end

  @doc ~S"""
  Resends confirmation instructions for a client-supplied email address.

  Always returns `:ok`. The address is looked up only after the resend budget
  has been consulted, and nothing about the outcome is reported back, so an
  unknown address, an already-confirmed account and an unconfirmed account are
  indistinguishable to the caller. Callers MUST render the single `:ok` with
  one fixed message and one fixed navigation.

  Two buckets bound the work (see `Aprsme.Accounts.ConfirmationThrottle`): one
  per source and one per address. Both are consulted before any database query
  or mail, so a client cannot use this to flood an address with mail, to
  accumulate confirmation tokens, or to probe which addresses are registered.

  Mail is handed to an unlinked task so delivery latency — the one part of the
  work that is measured in hundreds of milliseconds — never shows up in the
  response for a registered address.
  """
  def resend_confirmation_instructions(email, client_ip, confirmation_url_fun)
      when is_binary(email) and is_function(confirmation_url_fun, 1) do
    case ConfirmationThrottle.check(client_ip, email) do
      :throttled ->
        :ok

      :ok ->
        maybe_send_confirmation_instructions(email, confirmation_url_fun)
    end
  end

  defp maybe_send_confirmation_instructions(email, confirmation_url_fun) do
    case get_user_by_email(email) do
      %User{confirmed_at: nil} = user ->
        {url, minted} = mint_confirmation_url(user, confirmation_url_fun)
        deliver = confirmation_deliverer()
        _task = Task.start(fn -> deliver_confirmation_instructions(user, url, minted, deliver) end)
        :ok

      _unknown_or_confirmed ->
        :ok
    end
  end

  @doc ~S"""
  Delivers the confirmation email instructions to the given user.

  ## Examples

      iex> user = %User{confirmed_at: nil}
      iex> deliver_user_confirmation_instructions(user, &url(~p"/users/confirm/#{&1}"))
      {:ok, %{to: ..., body: ...}}

      iex> confirmed_user = %User{confirmed_at: DateTime.utc_now()}
      iex> deliver_user_confirmation_instructions(confirmed_user, &url(~p"/users/confirm/#{&1}"))
      {:error, :already_confirmed}

  """
  def deliver_user_confirmation_instructions(%User{confirmed_at: nil} = user, confirmation_url_fun)
      when is_function(confirmation_url_fun, 1) do
    {url, minted} = mint_confirmation_url(user, confirmation_url_fun)

    case confirmation_deliverer().(user, url) do
      {:ok, _} = ok ->
        settle_confirmation_tokens(minted)
        ok

      {:error, _reason} = error ->
        discard_confirmation_token(minted)
        error
    end
  end

  def deliver_user_confirmation_instructions(%User{confirmed_at: confirmed_at} = _user, _confirmation_url_fun)
      when not is_nil(confirmed_at) do
    {:error, :already_confirmed}
  end

  @doc """
  Mints a confirmation token for `user` and mails it from an unlinked task.

  Registration calls this rather than `deliver_user_confirmation_instructions/2`:
  a registration for a taken address returns without sending anything, so a
  synchronous send would make mail latency the difference between "new account"
  and "already registered". A failed delivery is logged, since no caller is left
  to report it to.
  """
  def start_user_confirmation(%User{confirmed_at: nil} = user, confirmation_url_fun)
      when is_function(confirmation_url_fun, 1) do
    {url, minted} = mint_confirmation_url(user, confirmation_url_fun)
    deliver = confirmation_deliverer()
    _ = Task.start(fn -> deliver_confirmation_instructions(user, url, minted, deliver) end)
    :ok
  end

  ## Reset password

  # Adds a token alongside any outstanding one instead of replacing it: the
  # outstanding token was delivered, and the new one has not been yet. Only the
  # token's hash is stored, so an outstanding token cannot be handed out a
  # second time. Once the new mail is accepted, settle_confirmation_tokens/1
  # prunes every older token, keeping at most one delivered token per account
  # no matter how many resends are requested; if it is rejected,
  # discard_confirmation_token/1 removes just the new one, so the link the user
  # already holds keeps working. Overlapping sends each touch only their own
  # row or older ones, so any interleaving of successes and failures leaves the
  # newest delivered token live.
  defp mint_confirmation_url(user, confirmation_url_fun) do
    {encoded_token, user_token} = UserToken.build_email_token(user, "confirm")
    minted = Repo.insert!(user_token)
    {confirmation_url_fun.(encoded_token), minted}
  end

  # Delivery runs unlinked so mail latency never lands in the response, which
  # also means a failed delivery has no caller to report to. Log it keyed on
  # the user id, matching the reset path, before touching any tokens so a
  # database problem can never hide the rejection.
  defp deliver_confirmation_instructions(user, url, minted, deliver) do
    case deliver.(user, url) do
      {:ok, _} ->
        settle_confirmation_tokens(minted)

      {:error, reason} ->
        Logger.error("confirmation mail delivery failed user_id=#{user.id} reason=#{inspect(reason)}")
        discard_confirmation_token(minted)
    end
  end

  # The minted token reached the mailer: every token minted before it is
  # superseded. Tokens minted after it belong to sends still in flight and are
  # left for those sends to settle or discard.
  defp settle_confirmation_tokens(%UserToken{id: id, user_id: user_id}) do
    Repo.delete_all(from(t in UserToken, where: t.user_id == ^user_id and t.context == "confirm" and t.id < ^id))
    :ok
  end

  defp discard_confirmation_token(%UserToken{id: id}) do
    Repo.delete_all(from(t in UserToken, where: t.id == ^id and t.context == "confirm"))
    :ok
  end

  # Tests replace the delivery function through the process dictionary so a
  # rejected send can be exercised without touching global mailer config. It
  # is captured in the caller because the unlinked task gets a fresh
  # dictionary.
  defp confirmation_deliverer do
    Process.get(:test_confirmation_deliverer, &UserNotifier.deliver_confirmation_instructions/2)
  end

  @doc """
  Confirms a user by the given token.

  If the token matches, the user account is marked as confirmed
  and the token is deleted.
  """
  def confirm_user(token) do
    with {:ok, query} <- UserToken.verify_email_token_query(token, "confirm"),
         %User{} = user <- Repo.one(query),
         {:ok, %{user: user}} <- Repo.transaction(confirm_user_multi(user)) do
      {:ok, user}
    else
      _ -> :error
    end
  end

  defp confirm_user_multi(user) do
    Multi.new()
    |> Multi.update(:user, User.confirm_changeset(user))
    |> Multi.delete_all(:tokens, UserToken.user_and_contexts_query(user, ["confirm"]))
  end

  @doc ~S"""
  Delivers the reset password email to the given user.

  ## Examples

      iex> user = %User{}
      iex> deliver_user_reset_password_instructions(user, &url(~p"/users/reset_password/#{&1}"))
      {:ok, %{to: ..., body: ...}}

  """
  def deliver_user_reset_password_instructions(%User{} = user, reset_password_url_fun)
      when is_function(reset_password_url_fun, 1) do
    url = mint_reset_password_url(user, reset_password_url_fun)
    UserNotifier.deliver_reset_password_instructions(user, url)
  end

  @doc ~S"""
  Requests password reset instructions for a client-supplied email address.

  Always returns `:ok`. The address is looked up only after the reset budget
  has been consulted, and nothing about the outcome is reported back, so an
  unknown address and a registered one are indistinguishable to the caller.
  Callers MUST render the single `:ok` with one fixed message and one fixed
  navigation.

  Two buckets bound the work (see `Aprsme.Accounts.PasswordResetThrottle`): one
  per source and one per address. Both are consulted before any database query
  or mail, so a client cannot use this to flood an address with mail, to
  accumulate reset tokens, or to probe which addresses are registered.

  Mail is handed to an unlinked task so delivery latency never shows up in the
  response for a registered address.
  """
  def request_password_reset(email, client_ip, reset_password_url_fun)
      when is_binary(email) and is_function(reset_password_url_fun, 1) do
    case PasswordResetThrottle.check(client_ip, email) do
      :throttled ->
        :ok

      :ok ->
        maybe_send_reset_instructions(email, reset_password_url_fun)
    end
  end

  defp maybe_send_reset_instructions(email, reset_password_url_fun) do
    case get_user_by_email(email) do
      %User{} = user ->
        url = mint_reset_password_url(user, reset_password_url_fun)
        _ = Task.start(fn -> deliver_reset_instructions(user, url) end)
        :ok

      _unknown ->
        :ok
    end
  end

  # Delivery runs unlinked so mail latency never lands in the response, which
  # also means a failed delivery has no caller to report to. Log it here —
  # keyed on the user id, not the raw address, matching the throttle's
  # no-PII-in-logs stance — or a mail-provider outage leaves every reset
  # request looking successful with no trace for ops.
  defp deliver_reset_instructions(user, url) do
    case UserNotifier.deliver_reset_password_instructions(user, url) do
      {:ok, _} -> :ok
      {:error, reason} -> Logger.error("reset mail delivery failed user_id=#{user.id} reason=#{inspect(reason)}")
    end
  end

  # Replaces any outstanding reset token instead of adding to it, so repeated
  # requests cannot accumulate usable tokens.
  defp mint_reset_password_url(user, reset_password_url_fun) do
    {encoded_token, user_token} = UserToken.build_email_token(user, "reset_password")

    {:ok, _changes} =
      Multi.new()
      |> Multi.delete_all(:previous_tokens, UserToken.user_and_contexts_query(user, ["reset_password"]))
      |> Multi.insert(:token, user_token)
      |> Repo.transaction()

    reset_password_url_fun.(encoded_token)
  end

  @doc """
  Gets the user by reset password token.

  ## Examples

      iex> get_user_by_reset_password_token("validtoken")
      %User{}

      iex> get_user_by_reset_password_token("invalidtoken")
      nil

  """
  def get_user_by_reset_password_token(token) do
    with {:ok, query} <- UserToken.verify_email_token_query(token, "reset_password"),
         %User{} = user <- Repo.one(query) do
      user
    else
      _ -> nil
    end
  end

  @doc """
  Resets the user password.

  ## Examples

      iex> user = %User{}
      iex> reset_user_password(user, %{password: "new long password", password_confirmation: "new long password"})
      {:ok, %User{}}

      iex> user = %User{}
      iex> reset_user_password(user, %{password: "valid", password_confirmation: "not the same"})
      {:error, %Ecto.Changeset{}}

  """
  def reset_user_password(user, attrs) do
    Multi.new()
    |> Multi.update(:user, User.password_changeset(user, attrs))
    |> Multi.delete_all(:tokens, UserToken.user_and_contexts_query(user, :all))
    |> Repo.transaction()
    |> transaction_unwrap()
  end

  # --- Private helpers ---

  # Unwraps an Ecto.Multi transaction result, converting the verbose
  # {:ok, %{key: value}} / {:error, key, changeset, _} tuple into the
  # standard {:ok, value} / {:error, changeset} shape used by callers.
  defp transaction_unwrap(multi_result) do
    case multi_result do
      {:ok, %{user: user}} -> {:ok, user}
      {:error, :user, changeset, _} -> {:error, changeset}
    end
  end
end
