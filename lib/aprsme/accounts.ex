defmodule Aprsme.Accounts do
  @moduledoc """
  The Accounts context.
  """

  import Ecto.Query, warn: false

  alias Aprsme.Accounts.User
  alias Aprsme.Accounts.UserNotifier
  alias Aprsme.Accounts.UserToken
  alias Aprsme.Repo
  alias Ecto.Multi

  ## Database getters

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

  @max_failed_attempts 5
  @lockout_duration_seconds 15 * 60

  @doc """
  Authenticates a user by email and password, enforcing email
  confirmation and per-account lockout.

  Returns `{:ok, user}` on success, or `{:error, reason}` where reason is one
  of `:invalid_credentials`, `:unconfirmed`, or `:locked`.

  Failed password attempts increment the account's failure counter, and the
  account is locked for #{@lockout_duration_seconds / 60} minutes after
  #{@max_failed_attempts} consecutive failures, independent of source IP.
  """
  def authenticate_user(email, password) when is_binary(email) and is_binary(password) do
    case Repo.get_by(User, email: email) do
      nil ->
        User.valid_password?(%User{}, password)
        {:error, :invalid_credentials}

      user ->
        cond do
          locked?(user) ->
            {:error, :locked}

          User.valid_password?(user, password) ->
            reset_failed_attempts(user)
            confirmation_status(user)

          true ->
            record_failed_attempt(user)
            {:error, :invalid_credentials}
        end
    end
  end

  defp confirmation_status(%User{confirmed_at: nil}), do: {:error, :unconfirmed}
  defp confirmation_status(%User{} = user), do: {:ok, user}

  defp locked?(%User{locked_until: nil}), do: false

  defp locked?(%User{locked_until: locked_until}) do
    DateTime.after?(locked_until, DateTime.utc_now())
  end

  defp reset_failed_attempts(user) do
    if user.failed_attempts != 0 or not is_nil(user.locked_until) do
      {1, _} =
        Repo.update_all(
          from(u in User, where: u.id == ^user.id),
          set: [failed_attempts: 0, locked_until: nil]
        )

      :ok
    else
      :ok
    end
  end

  defp record_failed_attempt(user) do
    Repo.transaction(fn ->
      user = Repo.get!(User, user.id, lock: "FOR UPDATE")
      attempts = user.failed_attempts + 1

      if attempts >= @max_failed_attempts do
        locked_until =
          DateTime.utc_now()
          |> DateTime.shift(second: @lockout_duration_seconds)
          |> DateTime.truncate(:second)

        Repo.update!(Ecto.Changeset.change(user, failed_attempts: 0, locked_until: locked_until))
      else
        Repo.update!(Ecto.Changeset.change(user, failed_attempts: attempts))
      end
    end)
  end

  @doc """
  Gets a single user.

  Raises `Ecto.NoResultsError` if the User does not exist.

  ## Examples

      iex> get_user!(123)
      %User{}

      iex> get_user!(456)
      ** (Ecto.NoResultsError)

  """
  def get_user!(id), do: Repo.get!(User, id)

  @doc "Changes a user's administrative role."
  def set_user_role(%User{} = user, role) when role in [:user, :admin] do
    user
    |> User.role_changeset(%{role: role})
    |> Repo.update()
  end

  ## User registration

  @doc """
  Registers a user.

  ## Examples

      iex> register_user(%{email: "test@example.com", password: "validpassword123"})
      {:ok, %User{}}

      iex> register_user(%{email: "invalid"})
      {:error, %Ecto.Changeset{}}

  """
  def register_user(attrs) do
    %User{}
    |> User.registration_changeset(attrs, validate_email: false, validate_callsign: false)
    |> Repo.insert()
  end

  @doc """
  Returns `true` when a registration changeset failed only because the email
  or callsign is already taken (a unique constraint violation). Used by the
  registration form to return a generic response without revealing which
  field already exists.
  """
  def registration_conflict?(%Ecto.Changeset{} = changeset) do
    Enum.any?(changeset.errors, fn
      {_field, {_msg, opts}} -> Keyword.get(opts, :constraint) == :unique
      _ -> false
    end)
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

  ## Settings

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

  ## Examples

      iex> user = %User{}
      iex> apply_user_email(user, "valid password", %{email: "new@example.com"})
      {:ok, %User{}}

      iex> user = %User{}
      iex> apply_user_email(user, "invalid password", %{email: "new@example.com"})
      {:error, %Ecto.Changeset{}}

  """
  def apply_user_email(user, password, attrs) do
    user
    |> User.email_changeset(attrs)
    |> User.validate_current_password(password)
    |> Ecto.Changeset.apply_action(:update)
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
    {encoded_token, user_token} = UserToken.build_email_token(user, "change:#{current_email}")

    Repo.insert!(user_token)
    UserNotifier.deliver_update_email_instructions(user, update_email_url_fun.(encoded_token))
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

  ## Examples

      iex> user = %User{}
      iex> update_user_callsign(user, "valid password", %{callsign: "K1ABC"})
      {:ok, %User{}}

      iex> user = %User{}
      iex> update_user_callsign(user, "invalid password", %{callsign: "K1ABC"})
      {:error, %Ecto.Changeset{}}

  """
  def update_user_callsign(user, password, attrs) do
    changeset =
      user
      |> User.callsign_changeset(attrs)
      |> User.validate_current_password(password)

    Multi.new()
    |> Multi.update(:user, changeset)
    |> Repo.transaction()
    |> transaction_unwrap()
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

  ## Examples

      iex> user = %User{}
      iex> update_user_password(user, "valid password", %{password: "new_password_123", password_confirmation: "new_password_123"})
      {:ok, %User{}}

      iex> user = %User{}
      iex> update_user_password(user, "invalid password", %{password: "new_password_123", password_confirmation: "new_password_123"})
      {:error, %Ecto.Changeset{}}

  """
  def update_user_password(user, password, attrs) do
    changeset =
      user
      |> User.password_changeset(attrs)
      |> User.validate_current_password(password)

    Multi.new()
    |> Multi.update(:user, changeset)
    |> Multi.delete_all(:tokens, UserToken.user_and_contexts_query(user, :all))
    |> Repo.transaction()
    |> transaction_unwrap()
  end

  ## Session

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
  Deletes the signed token with the given context.
  """
  def delete_user_session_token(token) do
    Repo.delete_all(UserToken.token_and_context_query(token, "session"))
    :ok
  end

  ## Confirmation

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
    {encoded_token, user_token} = UserToken.build_email_token(user, "confirm")
    Repo.insert!(user_token)
    UserNotifier.deliver_confirmation_instructions(user, confirmation_url_fun.(encoded_token))
  end

  def deliver_user_confirmation_instructions(%User{confirmed_at: confirmed_at} = _user, _confirmation_url_fun)
      when not is_nil(confirmed_at) do
    {:error, :already_confirmed}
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

  ## Reset password

  @doc ~S"""
  Delivers the reset password email to the given user.

  ## Examples

      iex> user = %User{}
      iex> deliver_user_reset_password_instructions(user, &url(~p"/users/reset_password/#{&1}"))
      {:ok, %{to: ..., body: ...}}

  """
  def deliver_user_reset_password_instructions(%User{} = user, reset_password_url_fun)
      when is_function(reset_password_url_fun, 1) do
    {encoded_token, user_token} = UserToken.build_email_token(user, "reset_password")
    Repo.insert!(user_token)
    UserNotifier.deliver_reset_password_instructions(user, reset_password_url_fun.(encoded_token))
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
