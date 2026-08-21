defmodule Aprsme.AccountsFixtures do
  @moduledoc """
  Test helpers for creating user entities via the `Aprsme.Accounts` context.
  """

  alias Aprsme.Accounts.User

  def unique_user_email, do: "user#{System.unique_integer()}@example.com"
  def valid_user_password, do: "Hello world!123"

  def unique_user_callsign do
    num = rem(System.unique_integer([:positive]), 99) + 1
    "K#{num}ABC"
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
