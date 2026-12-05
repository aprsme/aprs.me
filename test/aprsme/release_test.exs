defmodule Aprsme.ReleaseTest do
  # Mutates DEPLOYED_AT env var and :aprsme, :deployed_at — can't run in parallel.
  use ExUnit.Case, async: false

  import ExUnit.CaptureLog

  alias Aprsme.Release
  alias Ecto.Adapters.SQL.Sandbox

  @migrate_env ["SKIP_DB_CREATE", "MIGRATION_TIMEOUT", "MIGRATION_DB_PORT"]

  setup do
    original_env = System.get_env("DEPLOYED_AT")
    original_config = Application.get_env(:aprsme, :deployed_at)
    original_migrate_env = Map.new(@migrate_env, &{&1, System.get_env(&1)})
    original_repo_config = Application.get_env(:aprsme, Aprsme.Repo)
    original_migration_repo_config = Application.get_env(:aprsme, Aprsme.MigrationRepo)

    on_exit(fn ->
      Enum.each(original_migrate_env, fn
        {name, nil} -> System.delete_env(name)
        {name, value} -> System.put_env(name, value)
      end)

      Application.put_env(:aprsme, Aprsme.Repo, original_repo_config)

      if is_nil(original_migration_repo_config) do
        Application.delete_env(:aprsme, Aprsme.MigrationRepo)
      else
        Application.put_env(:aprsme, Aprsme.MigrationRepo, original_migration_repo_config)
      end

      if is_nil(original_env) do
        System.delete_env("DEPLOYED_AT")
      else
        System.put_env("DEPLOYED_AT", original_env)
      end

      Application.put_env(:aprsme, :deployed_at, original_config)
    end)

    :ok
  end

  describe "init/0" do
    test "returns DateTime and stores it in app env when DEPLOYED_AT is unset" do
      System.delete_env("DEPLOYED_AT")
      Application.delete_env(:aprsme, :deployed_at)

      result = Release.init()
      assert %DateTime{} = result
      assert Application.get_env(:aprsme, :deployed_at) == result
    end

    test "parses valid ISO8601 DEPLOYED_AT" do
      System.put_env("DEPLOYED_AT", "2024-01-15T12:00:00Z")
      result = Release.init()
      assert DateTime.to_iso8601(result) == "2024-01-15T12:00:00Z"
    end

    test "falls back to current time for invalid DEPLOYED_AT" do
      System.put_env("DEPLOYED_AT", "not-a-timestamp")
      before = DateTime.utc_now()
      result = Release.init()
      assert %DateTime{} = result
      assert DateTime.compare(result, before) in [:gt, :eq]
    end
  end

  describe "deployed_at/0" do
    test "returns the stored value when set" do
      dt = ~U[2024-06-01 00:00:00Z]
      Application.put_env(:aprsme, :deployed_at, dt)
      assert Release.deployed_at() == dt
    end

    test "initializes to current time when unset" do
      Application.delete_env(:aprsme, :deployed_at)
      result = Release.deployed_at()
      assert %DateTime{} = result
      assert Application.get_env(:aprsme, :deployed_at) == result
    end
  end

  # The migration lock runs on Aprsme.Repo, whose sandbox pool needs an unowned session.
  defp unboxed_migrate, do: Sandbox.unboxed_run(Aprsme.Repo, &Release.migrate/0)

  describe "migrate/0" do
    setup do
      # The sandbox pool would reject the migration repo's unowned connections.
      repo_config = Application.get_env(:aprsme, Aprsme.Repo)
      Application.put_env(:aprsme, Aprsme.Repo, Keyword.put(repo_config, :pool, DBConnection.ConnectionPool))

      System.delete_env("SKIP_DB_CREATE")
      System.delete_env("MIGRATION_TIMEOUT")
      System.delete_env("MIGRATION_DB_PORT")
      :ok
    end

    test "returns :ok when every migration is already applied" do
      capture_log(fn -> assert unboxed_migrate() == :ok end)
    end

    test "creates the database when SKIP_DB_CREATE is unset" do
      log = capture_log(&unboxed_migrate/0)

      assert log =~ "Database already exists"
    end

    test "creates the database when SKIP_DB_CREATE is not exactly \"true\"" do
      System.put_env("SKIP_DB_CREATE", "false")

      log = capture_log(&unboxed_migrate/0)

      assert log =~ "Database already exists"
    end

    test "skips database creation when SKIP_DB_CREATE is \"true\"" do
      System.put_env("SKIP_DB_CREATE", "true")

      log = capture_log(&unboxed_migrate/0)

      refute log =~ "Database already exists"
    end

    test "configures the migration repo from MIGRATION_TIMEOUT" do
      System.put_env("MIGRATION_TIMEOUT", "60000")

      capture_log(&unboxed_migrate/0)

      config = Application.get_env(:aprsme, Aprsme.MigrationRepo)
      assert config[:timeout] == 60_000
      assert config[:parameters][:statement_timeout] == "60000ms"
      assert config[:priv] == "priv/repo"
    end

    test "defaults the migration timeout to two hours" do
      capture_log(&unboxed_migrate/0)

      config = Application.get_env(:aprsme, Aprsme.MigrationRepo)
      assert config[:timeout] == 7_200_000
      assert config[:parameters][:statement_timeout] == "7200000ms"
    end

    test "warns and keeps the configured endpoint when MIGRATION_DB_PORT is unset" do
      log = capture_log(&unboxed_migrate/0)

      assert log =~ "MIGRATION_DB_PORT not set"
      refute Application.get_env(:aprsme, Aprsme.MigrationRepo)[:port]
    end

    test "sets an integer port on the migration repo from MIGRATION_DB_PORT" do
      port = System.get_env("PGPORT", "5432")
      System.put_env("MIGRATION_DB_PORT", port)

      log = capture_log(&unboxed_migrate/0)

      refute log =~ "MIGRATION_DB_PORT not set"
      assert Application.get_env(:aprsme, Aprsme.MigrationRepo)[:port] == String.to_integer(port)
    end

    test "raises and logs when the database cannot be created" do
      repo_config = Application.get_env(:aprsme, Aprsme.Repo)
      Application.put_env(:aprsme, Aprsme.Repo, Keyword.put(repo_config, :port, 1))

      log =
        capture_log(fn ->
          assert_raise RuntimeError, ~r/Database creation failed/, &unboxed_migrate/0
        end)

      assert log =~ "Failed to create database"
    end
  end
end
