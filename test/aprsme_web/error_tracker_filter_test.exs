defmodule AprsmeWeb.ErrorTrackerFilterTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.ErrorTrackerFilter

  describe "sanitize/1" do
    test "redacts sensitive keys in request params" do
      context = %{
        "request" => %{
          "params" => %{
            "user" => %{"email" => "a@b.c", "password" => "secret", "password_confirmation" => "secret"}
          }
        }
      }

      sanitized = ErrorTrackerFilter.sanitize(context)
      user = sanitized["request"]["params"]["user"]
      assert user["email"] == "a@b.c"
      assert user["password"] == "[FILTERED]"
      assert user["password_confirmation"] == "[FILTERED]"
    end

    test "redacts sensitive keys in LiveView event params" do
      context = %{
        live_view: %{
          event_params: %{
            "form" => %{"current_password" => "old", "password" => "new", "token" => "abc"}
          }
        }
      }

      sanitized = ErrorTrackerFilter.sanitize(context)
      params = sanitized.live_view.event_params
      assert params["form"]["current_password"] == "[FILTERED]"
      assert params["form"]["password"] == "[FILTERED]"
      assert params["form"]["token"] == "[FILTERED]"
    end

    test "redacts at any depth including lists" do
      context = %{a: [%{b: [%{"token" => "x"}]}]}

      assert %{a: [%{b: [%{"token" => "[FILTERED]"}]}]} = ErrorTrackerFilter.sanitize(context)
    end

    test "leaves non-sensitive values and non-map contexts alone" do
      assert ErrorTrackerFilter.sanitize(%{"path" => "/login", "method" => "POST"}) ==
               %{"path" => "/login", "method" => "POST"}

      assert ErrorTrackerFilter.sanitize("not a map") == "not a map"
    end

    test "redacts the wider credential key set" do
      context = %{
        "live_view.event_params" => %{
          "_csrf_token" => "csrf",
          "passcode" => "passcode",
          "api_key" => "api-key",
          "auth_token" => "auth-token",
          "session_token" => "session-token",
          "secret" => "secret"
        }
      }

      params = ErrorTrackerFilter.sanitize(context)["live_view.event_params"]

      for key <- ~w(_csrf_token passcode api_key auth_token session_token secret) do
        assert params[key] == "[FILTERED]"
      end
    end

    test "scrubs credential tokens carried in request and LiveView URLs" do
      context = %{
        "request.path" => "/users/reset_password/raw-reset-token",
        "live_view.uri" => "https://aprs.me/users/reset_password/raw-reset-token?foo=bar#baz",
        "other" => "/users/reset_password"
      }

      sanitized = ErrorTrackerFilter.sanitize(context)

      assert sanitized["request.path"] == "/users/reset_password/[FILTERED]"
      assert sanitized["live_view.uri"] == "https://aprs.me/users/reset_password/[FILTERED]?foo=bar#baz"
      assert sanitized["other"] == "/users/reset_password"
    end

    test "scrubs confirmation tokens carried in URLs" do
      context = %{
        "request.path" => "/users/confirm/raw-confirm-token",
        "live_view.uri" => "https://aprs.me/users/settings/confirm_email/raw-email-token"
      }

      sanitized = ErrorTrackerFilter.sanitize(context)

      assert sanitized["request.path"] == "/users/confirm/[FILTERED]"
      assert sanitized["live_view.uri"] == "https://aprs.me/users/settings/confirm_email/[FILTERED]"
    end

    test "scrubs tokens behind doubled separators in request and LiveView URLs" do
      context = %{
        "request.path" => "/users/reset_password//raw-reset-token",
        "live_view.uri" => "https://aprs.me/users//confirm//raw-confirm-token?x=1"
      }

      sanitized = ErrorTrackerFilter.sanitize(context)

      assert sanitized["request.path"] == "/users/reset_password/[FILTERED]"
      assert sanitized["live_view.uri"] == "https://aprs.me/users/confirm/[FILTERED]?x=1"
    end

    test "scrubs the token route param stored as LiveView params" do
      context = %{
        "live_view.params" => %{"token" => "raw-reset-token"},
        "request.params" => %{"token" => "raw-reset-token", "email" => "a@b.c"}
      }

      sanitized = ErrorTrackerFilter.sanitize(context)

      assert sanitized["live_view.params"] == %{"token" => "[FILTERED]"}
      assert sanitized["request.params"] == %{"token" => "[FILTERED]", "email" => "a@b.c"}
    end

    test "leaves unrelated paths and bare token routes unchanged" do
      context = %{"request.path" => "/packets/K1ABC", "live_view.uri" => "https://aprs.me/users/confirm"}

      assert ErrorTrackerFilter.sanitize(context) == context
    end

    test "leaves structs in context untouched instead of raising" do
      uri = URI.parse("https://aprs.me/users/reset_password/raw-token")
      context = %{"request.params" => %{"upload" => uri}}

      assert ErrorTrackerFilter.sanitize(context) == context
    end

    test "does not scrub token-looking paths under keys that are not URL keys" do
      context = %{"other.path" => "/users/reset_password/raw-reset-token"}

      assert ErrorTrackerFilter.sanitize(context) == context
    end

    test "recurses into a URL key whose value is not a string" do
      context = %{"request.path" => %{"token" => "raw-reset-token", "id" => 7}}

      assert ErrorTrackerFilter.sanitize(context) == %{"request.path" => %{"token" => "[FILTERED]", "id" => 7}}
    end

    test "returns a URL without a token exactly as given, without re-serializing it" do
      context = %{"live_view.uri" => "HTTPS://aprs.me:443/packets/K1ABC"}

      assert ErrorTrackerFilter.sanitize(context) == context
    end
  end
end
