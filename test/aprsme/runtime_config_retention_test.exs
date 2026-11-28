defmodule Aprsme.RuntimeConfigRetentionTest do
  # Mutates OS environment variables read by config/runtime.exs, which are
  # process-global, so this must not run alongside other tests.
  use ExUnit.Case, async: false

  @required_env %{
    "DATABASE_URL" => "ecto://user:pass@localhost/aprsme_runtime_config_test",
    "SECRET_KEY_BASE" => String.duplicate("a", 64),
    "LIVE_VIEW_SIGNING_SALT" => String.duplicate("b", 32),
    "DB_SSL" => "false"
  }

  setup do
    names = ["PACKET_RETENTION_DAYS" | Map.keys(@required_env)]
    original = Map.new(names, &{&1, System.get_env(&1)})

    System.put_env(@required_env)

    on_exit(fn ->
      Enum.each(original, fn
        {name, nil} -> System.delete_env(name)
        {name, value} -> System.put_env(name, value)
      end)
    end)

    :ok
  end

  defp retention_days do
    "config/runtime.exs"
    |> Config.Reader.read!(env: :prod)
    |> Keyword.fetch!(:aprsme)
    |> Keyword.fetch!(:packet_retention_days)
  end

  test "defaults to 7 days when PACKET_RETENTION_DAYS is unset" do
    System.delete_env("PACKET_RETENTION_DAYS")
    assert retention_days() == 7
  end

  test "accepts a positive integer" do
    System.put_env("PACKET_RETENTION_DAYS", "14")
    assert retention_days() == 14
  end

  test "rejects values below 1 and non-integers at boot" do
    for value <- ["0", "-1", "abc", "7.5", " 7", ""] do
      System.put_env("PACKET_RETENTION_DAYS", value)

      assert_raise ArgumentError, ~r/PACKET_RETENTION_DAYS must be a positive integer/, fn ->
        retention_days()
      end
    end
  end
end
