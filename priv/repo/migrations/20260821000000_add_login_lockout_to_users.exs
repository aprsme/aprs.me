defmodule Aprsme.Repo.Migrations.AddLoginLockoutToUsers do
  use Ecto.Migration

  def change do
    alter table(:users) do
      add(:failed_attempts, :integer, null: false, default: 0)
      add(:locked_until, :utc_datetime)
    end
  end
end
