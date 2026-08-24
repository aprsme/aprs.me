defmodule Aprsme.Repo.Migrations.DropLoginLockoutFromUsers do
  use Ecto.Migration

  @moduledoc """
  Drops the persistent login lock added in
  `20260821000000_add_login_lockout_to_users.exs`.

  `locked_until` was attacker-writeable: five wrong passwords against an email
  an anonymous client merely guessed denied service to the real owner for
  fifteen minutes, and the distinct "account locked" response confirmed the
  address was registered.

  Failed-attempt throttling now lives in `Aprsme.Accounts.LoginThrottle`, keyed
  on the (client IP, account) pair and held in ephemeral ETS, so no request can
  write durable denial state for an account.
  """

  def up do
    alter table(:users) do
      remove(:failed_attempts)
      remove(:locked_until)
    end
  end

  def down do
    alter table(:users) do
      add(:failed_attempts, :integer, null: false, default: 0)
      add(:locked_until, :utc_datetime)
    end
  end
end
