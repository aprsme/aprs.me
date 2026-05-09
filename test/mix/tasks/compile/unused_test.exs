defmodule Mix.Tasks.Compile.UnusedTest do
  use ExUnit.Case, async: false

  alias Mix.Tasks.Compile.Unused

  describe "manifests/0" do
    test "returns an empty list (no manifest tracking)" do
      assert Unused.manifests() == []
    end
  end

  describe "clean/0" do
    test "returns :ok" do
      assert Unused.clean() == :ok
    end
  end

  describe "run/1" do
    test "manifests/0 and clean/0 are idempotent" do
      assert Unused.manifests() == Unused.manifests()
      assert Unused.clean() == :ok
      assert Unused.clean() == :ok
    end

    test "exercises run/1 across all severity arg variants" do
      # Each Unused.run/1 call invokes the analyzer (which scans all BEAMs
      # and is the slow part). We exercise every severity branch in a
      # single test so we only pay analyze cost a small number of times.
      arg_lists = [
        [],
        ["--severity", "error"],
        ["--severity", "warning"],
        ["--severity", "info"],
        ["--severity", "garbage"]
      ]

      ExUnit.CaptureIO.capture_io(fn ->
        for args <- arg_lists do
          result = Unused.run(args)
          assert match?({:ok, _}, result) or match?({:error, _}, result)
        end
      end)
    end
  end
end
