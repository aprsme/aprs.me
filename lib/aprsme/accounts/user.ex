defmodule Aprsme.Accounts.User do
  @moduledoc false
  use Ecto.Schema

  import Ecto.Changeset

  @type t :: %__MODULE__{}

  schema "users" do
    field(:email, :string)
    field(:callsign, :string)
    field(:password, :string, virtual: true, redact: true)
    field(:hashed_password, :string, redact: true)
    field(:confirmed_at, :naive_datetime)
    field(:role, Ecto.Enum, values: [:user, :admin], default: :user)

    timestamps()
  end

  def role_changeset(user, attrs) do
    user
    |> cast(attrs, [:role])
    |> validate_required([:role])
  end

  @doc """
  A user changeset for registration.

  It is important to validate the length of both email and password.
  Otherwise databases may truncate the email without warnings, which
  could lead to unpredictable or insecure behaviour. Long passwords may
  also be very expensive to hash for certain algorithms.

  ## Options

    * `:hash_password` - Hashes the password so it can be stored securely
      in the database and ensures the password field is cleared to prevent
      leaks in the logs. If password hashing is not needed and clearing the
      password field is not desired (like when using this changeset for
      validations on a LiveView form), this option can be set to `false`.
      Defaults to `true`.

    * `:validate_email` - Validates the uniqueness of the email, in case
      you don't want to validate the uniqueness of the email (like when
      using this changeset for validations on a LiveView form before
      submitting the form), this option can be set to `false`.
      Defaults to `true`.
  """
  def registration_changeset(user, attrs, opts \\ []) do
    user
    |> cast(attrs, [:email, :password, :callsign])
    |> validate_email(opts)
    |> validate_callsign(opts)
    |> validate_password(opts)
  end

  defp validate_email(changeset, opts) do
    changeset
    |> validate_required([:email])
    |> validate_format(:email, ~r/^[^\s]+@[^\s]+$/, message: "must have the @ sign and no spaces")
    |> validate_length(:email, max: 160)
    |> unique_constraint(:email)
    |> maybe_validate_unique_email(opts)
  end

  # ITU amateur callsign shape: a prefix of one or two letters, or a digit
  # followed by one or two letters (2E0ABC, 4X1AB, 9V1XX, 3DA0RS), then the
  # district digit(s) and a one-to-three letter suffix.
  @callsign_format ~r/^(?:[A-Z]{1,2}|[0-9][A-Z]{1,2})[0-9]{1,2}[A-Z]{1,3}$/i

  defp validate_callsign(changeset, opts) do
    changeset
    |> validate_required([:callsign])
    |> validate_format(:callsign, @callsign_format, message: "must be a valid amateur radio callsign")
    |> update_change(:callsign, &String.upcase/1)
    |> validate_length(:callsign, min: 3, max: 10)
    |> unique_constraint(:callsign, name: :users_callsign_lower_index)
    |> maybe_validate_unique_callsign(opts)
  end

  defp validate_password(changeset, opts) do
    changeset
    |> validate_required([:password])
    |> validate_format(:password, ~r/[a-z]/, message: "at least one lower case character")
    |> validate_format(:password, ~r/[A-Z]/, message: "at least one upper case character")
    |> validate_format(:password, ~r/[!?@#$%^&*_0-9]/, message: "at least one digit or punctuation character")
    |> validate_not_common_password()
    |> validate_length(:password, min: 12, max: 72)
    |> maybe_hash_password(opts)
  end

  # Rejects passwords built from trivially common base words (e.g. "password12345",
  # "letmein123456"), pure digit runs, and single repeated characters.
  defp validate_not_common_password(changeset) do
    case get_change(changeset, :password) do
      password when is_binary(password) and password != "" ->
        if common_password?(password) do
          add_error(changeset, :password, "is too common and easily guessed")
        else
          changeset
        end

      _ ->
        changeset
    end
  end

  @common_password_bases ~w(
    password passwrd qwerty qwertyuiop qwertyuiopasdf letmein abc123 abc
    admin administrator root login secret welcome monkey dragon football
    baseball iloveyou princess sunshine shadow master superman batman
    trustno starwars asdfghjkl asdf zxcvbnm 1q2w3e4r zaq12wsx
  )

  defp common_password?(password) do
    normalized = password |> String.downcase() |> String.normalize(:nfc)
    base = String.replace(normalized, ~r/[^a-z]/, "")

    base in @common_password_bases or
      Regex.match?(~r/^[0-9]+$/, normalized) or
      repeated_character?(normalized)
  end

  defp repeated_character?(string) do
    case String.graphemes(string) do
      [] -> false
      [first | rest] -> Enum.all?(rest, &(&1 == first))
    end
  end

  defp maybe_hash_password(changeset, opts) do
    hash_password? = Keyword.get(opts, :hash_password, true)
    password = get_change(changeset, :password)

    do_hash_password(changeset, hash_password?, password)
  end

  defp do_hash_password(changeset, true, password) when is_binary(password) do
    apply_hash(changeset.valid?, changeset, password)
  end

  defp do_hash_password(changeset, _, _), do: changeset

  # Bcrypt has a 72-byte key cap, so we enforce that before hashing and
  # drop the plaintext from the changeset so it can't accidentally leak.
  defp apply_hash(true, changeset, password) do
    changeset
    |> validate_length(:password, max: 72, count: :bytes)
    |> put_change(:hashed_password, Bcrypt.hash_pwd_salt(password))
    |> delete_change(:password)
  end

  defp apply_hash(false, changeset, _password), do: changeset

  defp maybe_validate_unique_email(changeset, opts) do
    if Keyword.get(opts, :validate_email, true) do
      unsafe_validate_unique(changeset, :email, Aprsme.Repo)
    else
      changeset
    end
  end

  defp maybe_validate_unique_callsign(changeset, opts) do
    if Keyword.get(opts, :validate_callsign, true) do
      unsafe_validate_unique(changeset, :callsign, Aprsme.Repo)
    else
      changeset
    end
  end

  @doc """
  A user changeset for changing the email.

  It requires the email to change otherwise an error is added.
  """
  def email_changeset(user, attrs, opts \\ []) do
    user
    |> cast(attrs, [:email])
    |> validate_email(opts)
    |> case do
      %{changes: %{email: _}} = changeset -> changeset
      %{} = changeset -> add_error(changeset, :email, "did not change")
    end
  end

  @doc """
  A user changeset for changing the callsign.

  It requires the callsign to change otherwise an error is added.
  """
  def callsign_changeset(user, attrs, opts \\ []) do
    user
    |> cast(attrs, [:callsign])
    |> validate_callsign(opts)
    |> case do
      %{changes: %{callsign: _}} = changeset -> changeset
      %{} = changeset -> add_error(changeset, :callsign, "did not change")
    end
  end

  @doc """
  A user changeset for changing the password.

  ## Options

    * `:hash_password` - Hashes the password so it can be stored securely
      in the database and ensures the password field is cleared to prevent
      leaks in the logs. If password hashing is not needed and clearing the
      password field is not desired (like when using this changeset for
      validations on a LiveView form), this option can be set to `false`.
      Defaults to `true`.
  """
  def password_changeset(user, attrs, opts \\ []) do
    user
    |> cast(attrs, [:password])
    |> validate_confirmation(:password, message: "does not match password")
    |> validate_password(opts)
  end

  @doc """
  Confirms the account by setting `confirmed_at`.
  """
  def confirm_changeset(user) do
    now = NaiveDateTime.truncate(NaiveDateTime.utc_now(), :second)
    change(user, confirmed_at: now)
  end

  @doc """
  Verifies the password.

  If there is no user or the user doesn't have a password, we call
  `Bcrypt.no_user_verify/0` to avoid timing attacks.
  """
  def valid_password?(%Aprsme.Accounts.User{hashed_password: hashed_password}, password)
      when is_binary(hashed_password) and byte_size(password) > 0 do
    Bcrypt.verify_pass(password, hashed_password)
  end

  def valid_password?(_, _) do
    Bcrypt.no_user_verify()
    false
  end

  @doc """
  Validates the current password otherwise adds an error to the changeset.
  """
  def validate_current_password(changeset, password) do
    check_current_password(valid_password?(changeset.data, password), changeset)
  end

  defp check_current_password(true, changeset), do: changeset
  defp check_current_password(false, changeset), do: add_error(changeset, :current_password, "is not valid")
end
