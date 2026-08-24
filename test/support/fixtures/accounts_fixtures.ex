defmodule Aprsme.AccountsFixtures do
  @moduledoc """
  Test helpers for creating user entities via the `Aprsme.Accounts` context.
  """

  alias Aprsme.Accounts.User

  def unique_user_email, do: "user#{System.unique_integer()}@example.com"
  def valid_user_password, do: "Hello world!123"

  # Users carry a unique constraint on :callsign and the schema grammar is
  # ^[A-Z]{1,2}[0-9]{1,2}[A-Z]{1,3}$. Encoding the counter into BOTH the digit
  # group and a three-letter suffix gives 99 * 26^3 distinct callsigns; the
  # previous `rem(counter, 99)` spanned only 99 and collided once a single test
  # created a double-digit number of users.
  def unique_user_callsign do
    n = System.unique_integer([:positive])
    digits = rem(n, 99) + 1
    m = div(n, 99)

    suffix =
      Enum.map_join([rem(m, 26), rem(div(m, 26), 26), rem(div(m, 676), 26)], fn i -> <<i + ?A>> end)

    "K#{digits}#{suffix}"
  end

  def valid_user_attributes(attrs \\ %{}) do
    Enum.into(attrs, %{
      email: unique_user_email(),
      password: valid_user_password(),
      callsign: unique_user_callsign()
    })
  end

  def user_fixture(attrs \\ %{}) do
    attrs
    |> valid_user_attributes()
    |> unconfirmed_user_fixture()
    |> then(fn user ->
      {:ok, user} = Aprsme.Repo.update(User.confirm_changeset(user))
      user
    end)
  end

  def unconfirmed_user_fixture(attrs \\ %{}) do
    {:ok, user} =
      attrs
      |> valid_user_attributes()
      |> Aprsme.Accounts.register_user()

    user
  end

  def extract_user_token(fun) do
    {:ok, captured_email} = fun.(&"[TOKEN]#{&1}[TOKEN]")
    [_, token | _] = String.split(captured_email.text_body, "[TOKEN]")
    token
  end
end
