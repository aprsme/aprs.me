defmodule AprsmeWeb.Plugs.LogFilterTest do
  use ExUnit.Case, async: true

  import Plug.Test, only: [conn: 2]

  alias AprsmeWeb.Plugs.LogFilter

  describe "log_level/1" do
    test "skips logging for healthcheck, readiness and root probes" do
      for path <- ["/health", "/ready", "/"] do
        assert LogFilter.log_level(conn(:get, path)) == false, "expected #{path} to be skipped"
      end
    end

    test "skips logging for paths that carry a credential token" do
      assert LogFilter.log_level(conn(:get, "/users/reset_password/raw-reset-token")) == false
      assert LogFilter.log_level(conn(:get, "/users/confirm/raw-confirm-token")) == false
    end

    test "logs ordinary requests at info level" do
      assert LogFilter.log_level(conn(:get, "/packets")) == :info
      assert LogFilter.log_level(conn(:get, "/api/v1/callsign/K5ABC")) == :info
    end

    test "logs token-free account pages at info level" do
      assert LogFilter.log_level(conn(:get, "/users/reset_password")) == :info
    end
  end
end
