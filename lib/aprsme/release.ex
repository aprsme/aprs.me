defmodule Aprsme.Release do
  @moduledoc """
  Used for executing DB release tasks when run in production without Mix
  installed.
  """

  alias Ecto.Migrator

  require Logger

  @app :aprsme

  def migrate do
    # Gettext translations are automatically compiled during Mix compilation

    # Skip database creation when using PgBouncer
    # The database should already exist
    if System.get_env("SKIP_DB_CREATE") != "true" do
      create_database()
    end

    migration_timeout = String.to_integer(System.get_env("MIGRATION_TIMEOUT", "7200000"))
    configure_migration_repo(migration_timeout)

    Logger.info("Running migrations with distributed lock...")

    case Migrator.with_repo(
           Aprsme.Repo,
           &start_migration_repo(&1, migration_timeout),
           pool_size: 1
         ) do
      {:ok, :ok, _lock_started} ->
        :ok

      {:ok, {:error, reason}, _lock_started} ->
        raise "Could not start migration repository: #{inspect(reason)}"

      {:error, reason} ->
        raise "Could not start migration lock repository: #{inspect(reason)}"
    end
  end

  defp start_migration_repo(lock_repo, timeout) do
    case Migrator.with_repo(
           Aprsme.MigrationRepo,
           &run_locked_migrations(lock_repo, &1, timeout),
           pool_size: 2
         ) do
      {:ok, _migrated_versions, _started} -> :ok
      {:error, reason} -> {:error, reason}
    end
  end

  defp run_locked_migrations(lock_repo, migration_repo, timeout) do
    Aprsme.MigrationLock.with_lock(lock_repo, timeout, fn ->
      Logger.info("Running migrations with timeout: #{timeout}ms")
      Migrator.run(migration_repo, :up, all: true)
    end)
  end

  defp create_database do
    case Aprsme.Repo.__adapter__().storage_up(Aprsme.Repo.config()) do
      :ok ->
        Logger.info("Database created successfully")

      {:error, :already_up} ->
        Logger.info("Database already exists")

      {:error, error} ->
        Logger.error("Failed to create database: #{inspect(error)}")
        raise "Database creation failed: #{inspect(error)}"
    end
  end

  def rollback(repo, version) do
    _ = load_app()
    {:ok, _, _} = Migrator.with_repo(repo, &Migrator.run(&1, :down, to: version))
  end

  defp load_app do
    Application.load(@app)
  end

  @doc """
  Initialize release-specific configuration.
  This is called during application startup.
  """
  def init do
    # Check if deployment timestamp is provided via environment variable
    # This allows k8s deployments to set a persistent timestamp
    deployed_at =
      case System.get_env("DEPLOYED_AT") do
        nil ->
          # Fallback to current time for local development or non-k8s deployments
          DateTime.utc_now()

        timestamp_str ->
          # Parse the ISO8601 timestamp from environment variable
          case DateTime.from_iso8601(timestamp_str) do
            {:ok, datetime, _offset} ->
              datetime

            {:error, _} ->
              Logger.warning("Invalid DEPLOYED_AT timestamp: #{timestamp_str}, using current time")
              DateTime.utc_now()
          end
      end

    # Store in application config
    Application.put_env(:aprsme, :deployed_at, deployed_at)

    deployed_at
  end

  @doc """
  Get the deployment timestamp.
  """
  def deployed_at do
    case Application.get_env(:aprsme, :deployed_at) do
      nil ->
        # If not initialized yet, initialize now
        timestamp = DateTime.utc_now()
        Application.put_env(:aprsme, :deployed_at, timestamp)
        timestamp

      timestamp ->
        timestamp
    end
  end

  defp configure_migration_repo(timeout) do
    repo_config = put_migration_port(Aprsme.Repo.config())

    parameters =
      repo_config
      |> Keyword.get(:parameters, [])
      |> Keyword.put(:statement_timeout, "#{timeout}ms")

    migration_config =
      repo_config
      |> Keyword.put(:priv, "priv/repo")
      |> Keyword.put(:timeout, timeout)
      |> Keyword.put(:parameters, parameters)

    Application.put_env(@app, Aprsme.MigrationRepo, migration_config)
  end

  defp put_migration_port(repo_config) do
    case System.fetch_env("MIGRATION_DB_PORT") do
      {:ok, port} ->
        port = String.to_integer(port)

        case Keyword.fetch(repo_config, :url) do
          {:ok, url} ->
            url = url |> URI.parse() |> Map.put(:port, port) |> URI.to_string()
            Keyword.put(repo_config, :url, url)

          :error ->
            Keyword.put(repo_config, :port, port)
        end

      :error ->
        Logger.warning(
          "MIGRATION_DB_PORT not set; migrating through the configured endpoint, " <>
            "where a pooler may drop the statement_timeout startup parameter"
        )

        repo_config
    end
  end
end
