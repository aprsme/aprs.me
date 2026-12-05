defmodule Aprsme.AccountsTest do
  use Aprsme.DataCase, async: true

  import Aprsme.AccountsFixtures

  alias Aprsme.Accounts
  alias Aprsme.Accounts.User
  alias Aprsme.Accounts.UserToken

  # doctests disabled — Elixir 1.20.x requires all functions/imports in scope
  # and no longer supports `...` wildcards in output lines.
  # Real behavior is covered by the describe/test blocks below.
  # doctest Accounts

  # Mirrors the private per-window limits in Aprsme.Accounts.ConfirmationThrottle.
  @confirm_email_limit 3
  @confirm_ip_limit 10
  # Mirrors the private per-window limits in Aprsme.Accounts.PasswordResetThrottle.
  @pwreset_email_limit 3
  @pwreset_ip_limit 5

  describe "get_user_by_email/1" do
    test "returns the user when email matches" do
      user = user_fixture()
      assert Accounts.get_user_by_email(user.email).id == user.id
    end

    test "returns nil for unknown email" do
      assert Accounts.get_user_by_email("nobody@example.com") == nil
    end
  end

  describe "authenticate_user/3" do
    setup do
      # Unique source per test: the IP-scoped throttle buckets live in shared
      # ETS, so tests must not share a client address.
      %{ip: unique_ip()}
    end

    test "returns the user for the right password", %{ip: ip} do
      user = user_fixture()
      assert {:ok, authenticated} = Accounts.authenticate_user(user.email, valid_user_password(), ip)
      assert authenticated.id == user.id
    end

    test "returns invalid_credentials for wrong password", %{ip: ip} do
      user = user_fixture()
      assert {:error, :invalid_credentials} = Accounts.authenticate_user(user.email, "wrong-password-123", ip)
    end

    test "returns invalid_credentials when user doesn't exist", %{ip: ip} do
      assert {:error, :invalid_credentials} = Accounts.authenticate_user("nobody@example.com", "whatever", ip)
    end

    test "returns unconfirmed for a correct password on an unconfirmed account", %{ip: ip} do
      user = unconfirmed_user_fixture()
      assert {:error, :unconfirmed} = Accounts.authenticate_user(user.email, valid_user_password(), ip)
    end

    test "does not write any durable lock state for an account", %{ip: ip} do
      user = user_fixture()

      for _ <- 1..12 do
        assert {:error, :invalid_credentials} = Accounts.authenticate_user(user.email, "wrong-password-123", ip)
      end

      # The pre-fix behaviour persisted a 15 minute lock on the user row after
      # five failures. Nothing about the row may change now.
      assert Repo.get!(User, user.id) == user
    end

    test "a throttled source cannot deny the owner signing in elsewhere", %{ip: attacker_ip} do
      user = user_fixture()

      # Exhaust the attacker's budget against this account.
      for _ <- 1..10 do
        assert {:error, :invalid_credentials} =
                 Accounts.authenticate_user(user.email, "wrong-password-123", attacker_ip)
      end

      # The attacker is now refused even with the real password...
      assert {:error, :invalid_credentials} =
               Accounts.authenticate_user(user.email, valid_user_password(), attacker_ip)

      # ...but the owner, from their own address, is unaffected.
      assert {:ok, _} = Accounts.authenticate_user(user.email, valid_user_password(), unique_ip())
    end

    test "a throttled source is refused identically for registered and unknown emails", %{ip: ip} do
      user = user_fixture()

      for _ <- 1..10 do
        Accounts.authenticate_user(user.email, "wrong-password-123", ip)
      end

      assert Accounts.authenticate_user(user.email, valid_user_password(), ip) ==
               Accounts.authenticate_user("nobody@example.com", valid_user_password(), ip)
    end

    test "one source spraying many accounts is cut off by the per-source budget" do
      ip = unique_ip()
      users = for _ <- 1..4, do: user_fixture()

      # 4 accounts x 8 failures = 32 failures, past the 30 per-source budget.
      for user <- users, _ <- 1..8 do
        Accounts.authenticate_user(user.email, "wrong-password-123", ip)
      end

      # Every account is now refused from this source, including with the
      # correct password.
      for user <- users do
        assert {:error, :invalid_credentials} =
                 Accounts.authenticate_user(user.email, valid_user_password(), ip)
      end

      # A different source is still served.
      assert {:ok, _} = Accounts.authenticate_user(hd(users).email, valid_user_password(), unique_ip())
    end

    test "a successful login clears the source's failure budget", %{ip: ip} do
      user = user_fixture()

      for _ <- 1..9 do
        assert {:error, :invalid_credentials} = Accounts.authenticate_user(user.email, "wrong-password-123", ip)
      end

      assert {:ok, _} = Accounts.authenticate_user(user.email, valid_user_password(), ip)

      # A cleared bucket lands on 1 rather than 0 (Hammer's set/3 takes a
      # positive count), so eight more failures still leave the source served.
      for _ <- 1..8 do
        assert {:error, :invalid_credentials} = Accounts.authenticate_user(user.email, "wrong-password-123", ip)
      end

      assert {:ok, _} = Accounts.authenticate_user(user.email, valid_user_password(), ip)
    end
  end

  describe "authenticate_user/3 guards and delay" do
    test "rejects a non-binary password" do
      assert_raise FunctionClauseError, ~r/authenticate_user\/3/, fn ->
        Accounts.authenticate_user("someone@example.com", unset(), unique_ip())
      end
    end

    test "rejects a non-binary email" do
      assert_raise FunctionClauseError, ~r/authenticate_user\/3/, fn ->
        Accounts.authenticate_user(unset(), "password", unique_ip())
      end
    end

    test "waits the progressive delay after a failed attempt" do
      previous = Application.get_env(:aprsme, :login_delay_step_ms)
      Application.put_env(:aprsme, :login_delay_step_ms, 100)

      on_exit(fn -> Application.put_env(:aprsme, :login_delay_step_ms, previous) end)

      user = user_fixture()
      started = System.monotonic_time(:millisecond)

      assert {:error, :invalid_credentials} = Accounts.authenticate_user(user.email, "wrong-password-123", unique_ip())

      # One recorded failure at 100 ms per failure.
      assert System.monotonic_time(:millisecond) - started >= 100
    end
  end

  describe "register_user/1" do
    test "inserts a new user with valid attrs" do
      attrs = valid_user_attributes()
      assert {:ok, %User{} = user} = Accounts.register_user(attrs)
      assert user.email == attrs.email
    end

    test "returns an error changeset for invalid attrs" do
      assert {:error, %Ecto.Changeset{}} = Accounts.register_user(%{})
    end

    test "invalid registrations do not consume the source budget" do
      ip = unique_ip()

      # Validation failures must draw nothing: five mistyped submits and then
      # the correct one still register.
      for _ <- 1..5 do
        assert {:error, %Ecto.Changeset{}} = Accounts.register_user(%{email: "nope"}, ip)
      end

      assert {:ok, %User{}} = Accounts.register_user(valid_user_attributes(), ip)
    end

    test "returns an error for duplicate email" do
      user = user_fixture()
      assert {:error, changeset} = Accounts.register_user(valid_user_attributes(%{email: user.email}))
      assert "has already been taken" in errors_on(changeset).email
    end
  end

  describe "change_user_registration/2" do
    test "returns a changeset with casted attrs" do
      changeset = Accounts.change_user_registration(%User{}, valid_user_attributes())
      assert %Ecto.Changeset{valid?: true} = changeset
    end
  end

  describe "change_user_email/2" do
    test "returns an email-focused changeset" do
      user = user_fixture()
      changeset = Accounts.change_user_email(user, %{"email" => "new@example.com"})
      assert %Ecto.Changeset{} = changeset
    end
  end

  describe "change_user_password/2" do
    test "returns a password-focused changeset" do
      user = user_fixture()
      changeset = Accounts.change_user_password(user, %{"password" => "new valid password"})
      assert %Ecto.Changeset{} = changeset
    end
  end

  describe "change_user_callsign/2" do
    test "returns a callsign-focused changeset" do
      user = user_fixture()
      changeset = Accounts.change_user_callsign(user, %{"callsign" => "K5XYZ"})
      assert %Ecto.Changeset{} = changeset
    end
  end

  describe "session tokens" do
    test "generate + get + delete round-trip" do
      user = user_fixture()
      token = Accounts.generate_user_session_token(user)
      assert byte_size(token) > 0

      fetched = Accounts.get_user_by_session_token(token)
      assert fetched.id == user.id

      assert :ok = Accounts.delete_user_session_token(token)
      assert Accounts.get_user_by_session_token(token) == nil
    end

    test "get_user_by_session_token returns nil for an invalid token" do
      assert Accounts.get_user_by_session_token("definitely-not-valid") == nil
    end
  end

  describe "apply_user_email/4" do
    test "applies a changed email when the password is correct" do
      user = user_fixture()
      new_email = "new+#{System.unique_integer([:positive])}@example.com"

      assert {:ok, applied} =
               Accounts.apply_user_email(user, valid_user_password(), %{email: new_email}, unique_ip())

      assert applied.email == new_email
    end

    test "returns an error changeset for a wrong password" do
      user = user_fixture()

      assert {:error, %Ecto.Changeset{}} =
               Accounts.apply_user_email(user, "wrong-pass", %{email: "new@example.com"}, unique_ip())
    end

    test "returns an error for a missing email change" do
      user = user_fixture()

      assert {:error, %Ecto.Changeset{}} =
               Accounts.apply_user_email(user, valid_user_password(), %{email: user.email}, unique_ip())
    end

    test "does not reveal that the requested address belongs to another account" do
      user = user_fixture()
      other = user_fixture()

      assert {:ok, applied} =
               Accounts.apply_user_email(user, valid_user_password(), %{email: other.email}, unique_ip())

      assert applied.email == other.email
    end
  end

  describe "request_user_email_change/3" do
    test "mints a token and mails the new address when it is free" do
      user = user_fixture()
      new_email = "free+#{System.unique_integer([:positive])}@example.com"
      applied = %{user | email: new_email}

      assert :ok = Accounts.request_user_email_change(applied, user.email, &"/confirm/#{&1}")

      assert Repo.get_by(UserToken, user_id: user.id, context: "change:#{user.email}")
      assert_receive {:email, %Swoosh.Email{to: [{_, ^new_email}]}}
    end

    test "reports :ok but mints nothing and mails nobody when the address is taken" do
      user = user_fixture()
      other = user_fixture()
      applied = %{user | email: other.email}

      assert :ok = Accounts.request_user_email_change(applied, user.email, &"/confirm/#{&1}")

      refute Repo.get_by(UserToken, user_id: user.id, context: "change:#{user.email}")
      refute_receive {:email, _}, 100
    end
  end

  describe "deliver_user_update_email_instructions/3" do
    test "inserts a change_email token and delivers an email" do
      user = user_fixture()

      token =
        extract_user_token(fn url ->
          Accounts.deliver_user_update_email_instructions(user, user.email, url)
        end)

      assert byte_size(token) > 0

      # The inserted token should exist in the repo.
      assert Aprsme.Repo.get_by(
               UserToken,
               user_id: user.id,
               context: "change:#{user.email}"
             )
    end
  end

  describe "update_user_email/2" do
    test "updates email when token is valid" do
      user = user_fixture()
      new_email = "changed+#{System.unique_integer([:positive])}@example.com"

      token =
        extract_user_token(fn url ->
          Accounts.deliver_user_update_email_instructions(%{user | email: new_email}, user.email, url)
        end)

      assert Accounts.update_user_email(user, token) == :ok

      assert %User{email: ^new_email, confirmed_at: %NaiveDateTime{}} = Repo.get!(User, user.id)
    end

    test "returns :error for an invalid token" do
      user = user_fixture()
      assert Accounts.update_user_email(user, "garbage") == :error
      # Email unchanged.
      assert Repo.get!(User, user.id).email == user.email
    end
  end

  describe "update_user_password/4" do
    test "updates the password and clears all session tokens when successful" do
      user = user_fixture()
      _session_token = Accounts.generate_user_session_token(user)

      assert {:ok, updated_user} =
               Accounts.update_user_password(
                 user,
                 valid_user_password(),
                 %{
                   password: "New valid password1!",
                   password_confirmation: "New valid password1!"
                 },
                 unique_ip()
               )

      assert {:ok, _} = Accounts.authenticate_user(updated_user.email, "New valid password1!", unique_ip())

      # Session tokens for this user should have been cleared.
      assert Aprsme.Repo.get_by(UserToken, user_id: user.id, context: "session") ==
               nil
    end

    test "returns an error changeset for a wrong current password" do
      user = user_fixture()

      assert {:error, %Ecto.Changeset{}} =
               Accounts.update_user_password(
                 user,
                 "wrong",
                 %{
                   password: "New valid password1!",
                   password_confirmation: "New valid password1!"
                 },
                 unique_ip()
               )
    end
  end

  describe "update_user_callsign/4" do
    test "updates the callsign when the password is correct" do
      user = user_fixture()
      new_call = "W#{rem(System.unique_integer([:positive]), 9) + 1}ABC"

      assert {:ok, updated_user} =
               Accounts.update_user_callsign(user, valid_user_password(), %{callsign: new_call}, unique_ip())

      assert updated_user.callsign == new_call
    end

    test "returns an error for wrong password" do
      user = user_fixture()

      assert {:error, %Ecto.Changeset{}} =
               Accounts.update_user_callsign(user, "wrong", %{callsign: "K1ABC"}, unique_ip())
    end
  end

  # The domain layer owns the budget, so these guards hold for any caller — not
  # only the settings LiveView.
  describe "shared credential-verification budget" do
    test "spreading attempts across the three operations does not multiply the budget" do
      user = user_fixture()
      ip = unique_ip()

      spend_credential_budget(user, ip)

      # The budget is spent, so every password-verifying operation is refused
      # before it reaches Bcrypt — including with the correct password.
      assert {:error, :rate_limited} =
               Accounts.apply_user_email(user, valid_user_password(), %{email: unique_user_email()}, ip)

      assert {:error, :rate_limited} =
               Accounts.update_user_callsign(user, valid_user_password(), %{callsign: "W9NEW"}, ip)

      assert {:error, :rate_limited} =
               Accounts.update_user_password(user, valid_user_password(), valid_password_attrs(), ip)

      # Nothing was applied.
      assert Repo.get!(User, user.id).callsign == user.callsign
    end

    test "a spent budget does not deny the owner from another address" do
      user = user_fixture()
      spend_credential_budget(user, unique_ip())

      assert {:ok, _} =
               Accounts.update_user_callsign(user, valid_user_password(), %{callsign: "W9NEW"}, unique_ip())
    end

    test "a spent budget for one account does not deny another account" do
      attacked = user_fixture()
      other = user_fixture()
      ip = unique_ip()

      spend_credential_budget(attacked, ip)

      assert {:ok, _} = Accounts.update_user_callsign(other, valid_user_password(), %{callsign: "W9NEW"}, ip)
    end

    test "a proven password releases the budget" do
      user = user_fixture()
      ip = unique_ip()

      for _ <- 1..9 do
        assert {:error, %Ecto.Changeset{}} =
                 Accounts.update_user_callsign(user, "wrong-password-123", %{callsign: "W9NEW"}, ip)
      end

      assert {:ok, _} = Accounts.update_user_callsign(user, valid_user_password(), %{callsign: "W9NEW"}, ip)

      # A released bucket lands on 1 rather than 0 (Hammer's set/3 takes a
      # positive count), so eight more failures still leave the client served.
      for _ <- 1..8 do
        assert {:error, %Ecto.Changeset{}} =
                 Accounts.update_user_callsign(user, "wrong-password-123", %{callsign: "W8NEW"}, ip)
      end

      assert {:ok, _} = Accounts.update_user_callsign(user, valid_user_password(), %{callsign: "W8NEW"}, ip)
    end

    test "a failure that is not a wrong current password releases the budget instead of backing off" do
      user = user_fixture()
      ip = unique_ip()

      # More invalid-callsign attempts than the 10-per-window budget: each one proved the
      # password, so none of them may leave a failure behind.
      for _ <- 1..12 do
        assert {:error, %Ecto.Changeset{} = changeset} =
                 Accounts.update_user_callsign(user, valid_user_password(), %{callsign: ""}, ip)

        refute Keyword.has_key?(changeset.errors, :current_password)
      end

      assert {:ok, _} = Accounts.update_user_callsign(user, valid_user_password(), %{callsign: "W9NEW"}, ip)
    end

    test "credential_attempt_allowed?/2 reports the same budget without consuming it" do
      user = user_fixture()
      ip = unique_ip()

      assert Accounts.credential_attempt_allowed?(user, ip)
      # Peeking repeatedly must not spend anything.
      for _ <- 1..20, do: assert(Accounts.credential_attempt_allowed?(user, ip))

      spend_credential_budget(user, ip)

      refute Accounts.credential_attempt_allowed?(user, ip)
    end
  end

  describe "confirm_user/1 and deliver_user_confirmation_instructions/2" do
    test "confirmation flow end-to-end" do
      user = unconfirmed_user_fixture()
      refute user.confirmed_at

      token =
        extract_user_token(fn url ->
          Accounts.deliver_user_confirmation_instructions(user, url)
        end)

      assert {:ok, confirmed} = Accounts.confirm_user(token)
      assert confirmed.confirmed_at
    end

    test "deliver_user_confirmation_instructions returns error if already confirmed" do
      user = unconfirmed_user_fixture()

      {:ok, confirmed} =
        Accounts.confirm_user(
          extract_user_token(fn url ->
            Accounts.deliver_user_confirmation_instructions(user, url)
          end)
        )

      # Now delivering again should short-circuit with {:error, :already_confirmed}
      assert {:error, :already_confirmed} =
               Accounts.deliver_user_confirmation_instructions(confirmed, fn _ -> "unused" end)
    end

    test "confirm_user returns :error for an invalid token" do
      assert Accounts.confirm_user("totally-wrong") == :error
    end
  end

  describe "deliver_user_confirmation_instructions/2 token hygiene" do
    test "each delivery replaces the outstanding confirmation token" do
      user = unconfirmed_user_fixture()
      url_fun = fn token -> "https://aprs.me/users/confirm/#{token}" end

      {:ok, _} = Accounts.deliver_user_confirmation_instructions(user, url_fun)
      first = Repo.one!(confirm_tokens(user))

      {:ok, _} = Accounts.deliver_user_confirmation_instructions(user, url_fun)
      second = Repo.one!(confirm_tokens(user))

      # Exactly one live token, and it is a new one: repeated requests cannot
      # accumulate usable confirmation tokens.
      refute second.id == first.id
    end
  end

  describe "confirmation token settlement" do
    test "delivering a confirmation keeps the user's other tokens and other users' confirmation tokens" do
      user = unconfirmed_user_fixture()
      other = unconfirmed_user_fixture()

      {_encoded, reset_token} = UserToken.build_email_token(user, "reset_password")
      reset_token = Repo.insert!(reset_token)
      {_encoded, other_token} = UserToken.build_email_token(other, "confirm")
      other_token = Repo.insert!(other_token)

      assert {:ok, _} = Accounts.deliver_user_confirmation_instructions(user, &confirmation_url/1)

      assert Repo.get(UserToken, reset_token.id)
      assert Repo.get(UserToken, other_token.id)
      assert [_only] = Repo.all(confirm_tokens(user))
    end
  end

  describe "resend_confirmation_instructions/3" do
    test "rejects a non-function url builder" do
      assert_raise FunctionClauseError, ~r/resend_confirmation_instructions\/3/, fn ->
        Accounts.resend_confirmation_instructions("nobody@example.com", unique_ip(), unset())
      end
    end

    test "rejects a non-binary email" do
      assert_raise FunctionClauseError, ~r/resend_confirmation_instructions\/3/, fn ->
        Accounts.resend_confirmation_instructions(unset(), unique_ip(), &confirmation_url/1)
      end
    end

    test "mints a single confirmation token for an unconfirmed account" do
      user = unconfirmed_user_fixture()

      assert :ok = Accounts.resend_confirmation_instructions(user.email, unique_ip(), &confirmation_url/1)

      assert [token] = Repo.all(confirm_tokens(user))
      assert token.context == "confirm"
    end

    test "reports :ok without minting a token for an unknown address" do
      assert :ok =
               Accounts.resend_confirmation_instructions(
                 "nobody-#{System.unique_integer([:positive])}@example.com",
                 unique_ip(),
                 &confirmation_url/1
               )

      assert Repo.all(UserToken) == []
    end

    test "reports :ok without minting a token for an already-confirmed account" do
      user = user_fixture()

      assert :ok = Accounts.resend_confirmation_instructions(user.email, unique_ip(), &confirmation_url/1)

      assert Repo.all(confirm_tokens(user)) == []
    end

    test "the per-address cooldown refuses repeats and stops minting tokens" do
      user = unconfirmed_user_fixture()
      ip = unique_ip()

      for _ <- 1..@confirm_email_limit do
        assert :ok = Accounts.resend_confirmation_instructions(user.email, ip, &confirmation_url/1)
      end

      settled = newest_confirm_token_id(user)

      # Refused requests are reported exactly like accepted ones, and no new
      # token is minted.
      for _ <- 1..3 do
        assert :ok = Accounts.resend_confirmation_instructions(user.email, ip, &confirmation_url/1)
      end

      assert newest_confirm_token_id(user) == settled
    end

    test "the cooldown follows the address across sources" do
      user = unconfirmed_user_fixture()

      for _ <- 1..@confirm_email_limit do
        assert :ok = Accounts.resend_confirmation_instructions(user.email, unique_ip(), &confirmation_url/1)
      end

      settled = newest_confirm_token_id(user)

      assert :ok = Accounts.resend_confirmation_instructions(user.email, unique_ip(), &confirmation_url/1)
      assert newest_confirm_token_id(user) == settled
    end

    test "the per-source budget refuses a client spraying many addresses" do
      ip = unique_ip()
      users = for _ <- 1..@confirm_ip_limit, do: unconfirmed_user_fixture()

      for user <- users do
        assert :ok = Accounts.resend_confirmation_instructions(user.email, ip, &confirmation_url/1)
      end

      # The source's budget is spent; a fresh address gets the same :ok but no
      # token.
      fresh = unconfirmed_user_fixture()
      assert :ok = Accounts.resend_confirmation_instructions(fresh.email, ip, &confirmation_url/1)
      assert Repo.all(confirm_tokens(fresh)) == []
    end

    test "a rejected resend logs the failure and keeps the previously mailed link working" do
      user = unconfirmed_user_fixture()

      {:ok, _} =
        Accounts.deliver_user_confirmation_instructions(user, fn token ->
          Process.put(:mailed_token, token)
          confirmation_url(token)
        end)

      mailed_token = Process.get(:mailed_token)
      previous = Repo.one!(confirm_tokens(user))

      Process.put(:test_confirmation_deliverer, fn _user, _url -> {:error, :rejected} end)

      log =
        ExUnit.CaptureLog.capture_log(fn ->
          assert :ok =
                   Accounts.resend_confirmation_instructions(user.email, unique_ip(), &confirmation_url/1)

          # The delivery task is unlinked; poll until the discard lands.
          assert_eventually(fn ->
            case Repo.all(confirm_tokens(user)) do
              [%{token: hash}] -> hash == previous.token
              _pending -> false
            end
          end)
        end)

      assert log =~ "confirmation mail delivery failed user_id=#{user.id}"

      # The link the user already had still confirms the account.
      assert {:ok, confirmed} = Accounts.confirm_user(mailed_token)
      assert confirmed.id == user.id
    end

    test "a rejected send leaves a token minted by a later successful send alone" do
      user = unconfirmed_user_fixture()
      ok_deliverer = fn _user, url -> {:ok, url} end

      # Send A is rejected, but only after send B has minted and delivered its
      # own token: A's rollback must not destroy B's link.
      Process.put(:test_confirmation_deliverer, fn delivered_user, _url ->
        Process.put(:test_confirmation_deliverer, ok_deliverer)

        {:ok, _} =
          Accounts.deliver_user_confirmation_instructions(delivered_user, fn token ->
            Process.put(:mailed_token, token)
            confirmation_url(token)
          end)

        {:error, :rejected}
      end)

      assert {:error, :rejected} = Accounts.deliver_user_confirmation_instructions(user, &confirmation_url/1)

      assert [_only] = Repo.all(confirm_tokens(user))
      assert {:ok, confirmed} = Accounts.confirm_user(Process.get(:mailed_token))
      assert confirmed.id == user.id
    end

    test "overlapping rejected sends leave the previously delivered link working" do
      user = unconfirmed_user_fixture()

      {:ok, _} =
        Accounts.deliver_user_confirmation_instructions(user, fn token ->
          Process.put(:mailed_token, token)
          confirmation_url(token)
        end)

      previous = Repo.one!(confirm_tokens(user))
      reject = fn _user, _url -> {:error, :rejected} end

      # Send A is still in flight when send B mints; both are rejected, B
      # first. Neither undelivered token may be left as the only live one.
      Process.put(:test_confirmation_deliverer, fn delivered_user, _url ->
        Process.put(:test_confirmation_deliverer, reject)
        {:error, :rejected} = Accounts.deliver_user_confirmation_instructions(delivered_user, &confirmation_url/1)
        {:error, :rejected}
      end)

      assert {:error, :rejected} = Accounts.deliver_user_confirmation_instructions(user, &confirmation_url/1)

      assert [%UserToken{token: hash}] = Repo.all(confirm_tokens(user))
      assert hash == previous.token
      assert {:ok, confirmed} = Accounts.confirm_user(Process.get(:mailed_token))
      assert confirmed.id == user.id
    end

    test "a rejected unlinked send logs the failure and leaves no token behind" do
      user = unconfirmed_user_fixture()
      Process.put(:test_confirmation_deliverer, fn _user, _url -> {:error, :rejected} end)

      log =
        ExUnit.CaptureLog.capture_log(fn ->
          assert :ok = Accounts.start_user_confirmation(user, &confirmation_url/1)

          # With no earlier token, discarding the rejected one leaves none.
          assert_eventually(fn -> Repo.all(confirm_tokens(user)) == [] end)
        end)

      assert log =~ "confirmation mail delivery failed user_id=#{user.id}"
    end
  end

  describe "request_password_reset/3" do
    test "rejects a non-function url builder" do
      assert_raise FunctionClauseError, ~r/request_password_reset\/3/, fn ->
        Accounts.request_password_reset("nobody@example.com", unique_ip(), unset())
      end
    end

    test "rejects a non-binary email" do
      assert_raise FunctionClauseError, ~r/request_password_reset\/3/, fn ->
        Accounts.request_password_reset(unset(), unique_ip(), &reset_url/1)
      end
    end

    test "mails the reset instructions to a registered address" do
      user = user_fixture()
      address = user.email

      assert :ok = Accounts.request_password_reset(address, unique_ip(), &reset_url/1)

      assert_receive {:email, %Swoosh.Email{to: [{_, ^address}]}}, 1_000
    end

    test "reports :ok and replaces the outstanding reset token" do
      user = user_fixture()

      assert :ok = Accounts.request_password_reset(user.email, unique_ip(), &reset_url/1)
      assert :ok = Accounts.request_password_reset(user.email, unique_ip(), &reset_url/1)

      # One live token, and it is a fresh one: repeats cannot accumulate
      # usable reset tokens.
      assert [%{context: "reset_password"}] = Repo.all(reset_tokens(user))
    end

    test "reports :ok without minting a token for an unknown address" do
      assert :ok =
               Accounts.request_password_reset(
                 "nobody-#{System.unique_integer([:positive])}@example.com",
                 unique_ip(),
                 &reset_url/1
               )

      assert Repo.all(UserToken) == []
    end

    test "the per-address bucket refuses repeats and stops minting tokens" do
      user = user_fixture()
      ip = unique_ip()

      for _ <- 1..@pwreset_email_limit do
        assert :ok = Accounts.request_password_reset(user.email, ip, &reset_url/1)
      end

      settled = Repo.one!(reset_tokens(user))

      # Refused requests are reported exactly like accepted ones, and no new
      # token is minted.
      for _ <- 1..3 do
        assert :ok = Accounts.request_password_reset(user.email, ip, &reset_url/1)
      end

      assert Repo.one!(reset_tokens(user)).id == settled.id
    end

    test "the address bucket follows the address across sources" do
      user = user_fixture()

      # Distinct source per request: only the shared per-address budget can
      # refuse the last one.
      for _ <- 1..@pwreset_email_limit do
        assert :ok = Accounts.request_password_reset(user.email, unique_ip(), &reset_url/1)
      end

      settled = Repo.one!(reset_tokens(user))

      assert :ok = Accounts.request_password_reset(user.email, unique_ip(), &reset_url/1)
      assert Repo.one!(reset_tokens(user)).id == settled.id
    end

    test "the per-source budget refuses a client spraying many addresses" do
      ip = unique_ip()
      users = for _ <- 1..@pwreset_ip_limit, do: user_fixture()

      for user <- users do
        assert :ok = Accounts.request_password_reset(user.email, ip, &reset_url/1)
      end

      # The source's budget is spent; a fresh address gets the same :ok but no
      # token.
      fresh = user_fixture()
      assert :ok = Accounts.request_password_reset(fresh.email, ip, &reset_url/1)
      assert Repo.all(reset_tokens(fresh)) == []
    end
  end

  describe "reset_user_password/2 + deliver_user_reset_password_instructions/2" do
    test "reset flow end-to-end" do
      user = user_fixture()

      token =
        extract_user_token(fn url ->
          Accounts.deliver_user_reset_password_instructions(user, url)
        end)

      # get_user_by_reset_password_token should find the user.
      assert Accounts.get_user_by_reset_password_token(token).id == user.id

      assert {:ok, _updated} =
               Accounts.reset_user_password(user, %{
                 password: "Brand new password1!",
                 password_confirmation: "Brand new password1!"
               })

      assert {:ok, _} = Accounts.authenticate_user(user.email, "Brand new password1!", unique_ip())
    end

    test "get_user_by_reset_password_token returns nil for bad token" do
      assert Accounts.get_user_by_reset_password_token("bad") == nil
    end

    test "reset_user_password returns an error changeset for invalid attrs" do
      user = user_fixture()

      assert {:error, %Ecto.Changeset{}} =
               Accounts.reset_user_password(user, %{
                 password: "x",
                 password_confirmation: "y"
               })
    end
  end

  # Distinct source per assertion: LoginThrottle's IP-scoped buckets are shared
  # ETS state across the async suite. Unique rather than random — two random
  # bytes is only 65,536 sources, so concurrent tests collide and spend (or
  # clear) each other's budget.
  defp unique_ip do
    <<a, b, c>> = <<System.unique_integer([:positive, :monotonic])::24>>
    {198, a, b, c}
  end

  # Ten failed verifications spread across all three password-verifying
  # operations: they draw on one shared budget, so this exhausts it.
  defp spend_credential_budget(user, ip) do
    for _ <- 1..4 do
      assert {:error, %Ecto.Changeset{}} =
               Accounts.apply_user_email(user, "wrong-password-123", %{email: unique_user_email()}, ip)
    end

    for _ <- 1..3 do
      assert {:error, %Ecto.Changeset{}} =
               Accounts.update_user_callsign(user, "wrong-password-123", %{callsign: "W9NEW"}, ip)
    end

    for _ <- 1..3 do
      assert {:error, %Ecto.Changeset{}} =
               Accounts.update_user_password(user, "wrong-password-123", valid_password_attrs(), ip)
    end

    :ok
  end

  defp valid_password_attrs do
    %{password: "New valid password1!", password_confirmation: "New valid password1!"}
  end

  defp confirm_tokens(user) do
    from(t in UserToken, where: t.user_id == ^user.id and t.context == "confirm")
  end

  # Deliveries settle in unlinked tasks, so older tokens may still be present
  # while one is in flight; the newest id shows whether anything was minted.
  defp newest_confirm_token_id(user) do
    Repo.one!(from(t in confirm_tokens(user), select: max(t.id)))
  end

  # The confirmation delivery task is unlinked, so a test that needs its side
  # effects polls until they land or the attempts run out.
  defp assert_eventually(fun, attempts \\ 100)
  defp assert_eventually(fun, 0), do: assert(fun.())

  defp assert_eventually(fun, attempts) do
    if !fun.() do
      Process.sleep(10)
      assert_eventually(fun, attempts - 1)
    end
  end

  describe "purge_unconfirmed_users/0" do
    test "deletes unconfirmed accounts older than the confirmation window" do
      stale = unconfirmed_user_fixture()
      cutoff = DateTime.shift(DateTime.utc_now(), day: -(UserToken.confirm_validity_in_days() + 1))
      {1, _} = Repo.update_all(User, set: [inserted_at: DateTime.truncate(cutoff, :second)])

      assert Accounts.purge_unconfirmed_users() == 1
      refute Repo.get(User, stale.id)
    end

    test "keeps recent unconfirmed and old confirmed accounts" do
      fresh = unconfirmed_user_fixture()
      confirmed = user_fixture()
      cutoff = DateTime.shift(DateTime.utc_now(), day: -(UserToken.confirm_validity_in_days() + 1))

      {1, _} =
        Repo.update_all(from(u in User, where: u.id == ^confirmed.id),
          set: [inserted_at: DateTime.truncate(cutoff, :second)]
        )

      assert Accounts.purge_unconfirmed_users() == 0
      assert Repo.get(User, fresh.id)
      assert Repo.get(User, confirmed.id)
    end

    test "keeps an old unconfirmed account whose confirmation token was refreshed" do
      stale = unconfirmed_user_fixture()
      cutoff = DateTime.shift(DateTime.utc_now(), day: -(UserToken.confirm_validity_in_days() + 1))

      {1, _} =
        Repo.update_all(from(u in User, where: u.id == ^stale.id),
          set: [inserted_at: DateTime.truncate(cutoff, :second)]
        )

      {_encoded, fresh_token} = UserToken.build_email_token(stale, "confirm")
      Repo.insert!(fresh_token)

      assert Accounts.purge_unconfirmed_users() == 0
      assert Repo.get(User, stale.id)
    end

    test "deletes an old account whose only recent token is not a confirmation token" do
      stale = unconfirmed_user_fixture()
      age_user(stale, UserToken.confirm_validity_in_days() + 1)

      {_encoded, reset_token} = UserToken.build_email_token(stale, "reset_password")
      Repo.insert!(reset_token)

      assert Accounts.purge_unconfirmed_users() == 1
      refute Repo.get(User, stale.id)
    end

    test "deletes an old account whose confirmation token is past the window" do
      stale = unconfirmed_user_fixture()
      age_user(stale, UserToken.confirm_validity_in_days() + 1)

      {_encoded, old_token} = UserToken.build_email_token(stale, "confirm")
      old_token = Repo.insert!(old_token)
      old = DateTime.shift(DateTime.utc_now(), day: -(UserToken.confirm_validity_in_days() + 1))

      {1, _} =
        Repo.update_all(from(t in UserToken, where: t.id == ^old_token.id),
          set: [inserted_at: DateTime.truncate(old, :second)]
        )

      assert Accounts.purge_unconfirmed_users() == 1
      refute Repo.get(User, stale.id)
    end

    test "deletes an account older than twice the window even with a refreshed token" do
      hoarder = unconfirmed_user_fixture()
      old = DateTime.shift(DateTime.utc_now(), day: -(UserToken.confirm_validity_in_days() * 2 + 1))

      {1, _} =
        Repo.update_all(from(u in User, where: u.id == ^hoarder.id),
          set: [inserted_at: DateTime.truncate(old, :second)]
        )

      {_encoded, fresh_token} = UserToken.build_email_token(hoarder, "confirm")
      Repo.insert!(fresh_token)

      assert Accounts.purge_unconfirmed_users() == 1
      refute Repo.get(User, hoarder.id)
    end

    test "frees a stale account's callsign for re-registration" do
      unconfirmed_user_fixture(%{callsign: "K1ABC"})
      cutoff = DateTime.shift(DateTime.utc_now(), day: -(UserToken.confirm_validity_in_days() + 1))
      {1, _} = Repo.update_all(User, set: [inserted_at: DateTime.truncate(cutoff, :second)])

      assert Accounts.purge_unconfirmed_users() == 1
      assert {:ok, user} = Accounts.register_user(valid_user_attributes(%{callsign: "K1ABC"}))
      assert user.callsign == "K1ABC"
    end
  end

  defp age_user(user, days) do
    old = DateTime.shift(DateTime.utc_now(), day: -days)

    {1, _} =
      Repo.update_all(from(u in User, where: u.id == ^user.id), set: [inserted_at: DateTime.truncate(old, :second)])
  end

  defp confirmation_url(token), do: "https://aprs.me/users/confirm/#{token}"

  defp reset_tokens(user) do
    from(t in UserToken, where: t.user_id == ^user.id and t.context == "reset_password")
  end

  defp reset_url(token), do: "https://aprs.me/users/reset_password/#{token}"

  # A value the type checker cannot prove is nil, for exercising guard clauses with bad input.
  defp unset, do: Process.get(:__never_set__)
end
