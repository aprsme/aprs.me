defmodule Aprsme.SensitivePathsTest do
  use ExUnit.Case, async: true

  alias Aprsme.SensitivePaths

  test "redacts the token segment on all three token routes" do
    assert SensitivePaths.redact("/users/confirm/abc123") == "/users/confirm/[FILTERED]"
    assert SensitivePaths.redact("/users/reset_password/abc123") == "/users/reset_password/[FILTERED]"

    assert SensitivePaths.redact("/users/settings/confirm_email/abc123") ==
             "/users/settings/confirm_email/[FILTERED]"
  end

  test "leaves the bare routes without a token untouched" do
    assert SensitivePaths.redact("/users/confirm") == "/users/confirm"
    assert SensitivePaths.redact("/users/reset_password") == "/users/reset_password"
    assert SensitivePaths.redact("/users/settings") == "/users/settings"
  end

  test "redacts the token segment even when a suffix follows it" do
    # A trailing slash still routes to the token page, so it must be redacted.
    assert SensitivePaths.redact("/users/reset_password/abc/") == "/users/reset_password/[FILTERED]/"
    assert SensitivePaths.redact("/users/confirm/abc/extra") == "/users/confirm/[FILTERED]/extra"
  end

  test "redacts the token segment when separators are doubled" do
    # Plug drops empty segments when routing, so these still reach the token page.
    assert SensitivePaths.redact("/users/reset_password//s3cr3t") == "/users/reset_password/[FILTERED]"
    assert SensitivePaths.redact("//users//confirm///s3cr3t//") == "/users/confirm/[FILTERED]/"

    assert SensitivePaths.redact("/users/settings//confirm_email/s3cr3t") ==
             "/users/settings/confirm_email/[FILTERED]"
  end

  test "leaves unrelated paths untouched" do
    assert SensitivePaths.redact("/") == "/"
    assert SensitivePaths.redact("/users/log_in") == "/users/log_in"
    assert SensitivePaths.redact("/packets/K1ABC") == "/packets/K1ABC"
    assert SensitivePaths.redact("/users/confirm/") == "/users/confirm/"
    assert SensitivePaths.redact("/users/confirm//") == "/users/confirm//"
    assert SensitivePaths.redact("/other/users/confirm/abc") == "/other/users/confirm/abc"
  end
end
