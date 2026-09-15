defmodule Aprsme.MigrationRepo do
  @moduledoc false

  use Ecto.Repo,
    otp_app: :aprsme,
    adapter: Ecto.Adapters.Postgres
end
