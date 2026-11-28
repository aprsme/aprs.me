defmodule Aprsme.Repo.Migrations.PurgeSensitiveErrorTrackerContexts do
  use Ecto.Migration

  @sensitive_keys ~w(
    password
    current_password
    password_confirmation
    token
    _csrf_token
    passcode
    auth_token
    api_key
    secret
    authorization
    csrf_token
    session_token
    private_key
    database_url
    secret_key_base
    signing_salt
  )
  @sensitive_key_pattern "\"(#{Enum.join(@sensitive_keys, "|")})\"[[:space:]]*:"
  @token_path_pattern "/users/(reset_password|confirm|settings/confirm_email)/[^/?#\"]"

  def up do
    # ErrorTracker stored request and LiveView event params verbatim until
    # AprsmeWeb.ErrorTrackerFilter was configured. Any occurrence whose
    # context still carries one of the sensitive keys or a credential-bearing
    # path may hold a typed password or live token, so the row is deleted.
    # Errors whose occurrences are all sensitive are deleted as parents first:
    # the foreign key removes their occurrences, so the dashboard is not left
    # with an error detail page that has no occurrence to render.
    pattern = "(#{@sensitive_key_pattern})|(#{@token_path_pattern})"

    execute("""
    DELETE FROM error_tracker_errors e
    WHERE EXISTS (
      SELECT 1
      FROM error_tracker_occurrences o
      WHERE o.error_id = e.id
        AND o.context::text ~ '#{pattern}'
    )
    AND NOT EXISTS (
      SELECT 1
      FROM error_tracker_occurrences o
      WHERE o.error_id = e.id
        AND o.context::text !~ '#{pattern}'
    )
    """)

    execute("""
    DELETE FROM error_tracker_occurrences
    WHERE context::text ~ '#{pattern}'
    """)
  end

  def down, do: :ok
end
