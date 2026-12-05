defmodule AprsmeWeb.RouterTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.Router

  defp route(method, path), do: Phoenix.Router.route_info(Router, method, path, "localhost")

  defp live_view(info), do: info |> Map.fetch!(:phoenix_live_view) |> elem(0)

  describe "admin routes" do
    test "/badpackets is a LiveView behind the authenticated and admin pipelines" do
      info = route("GET", "/badpackets")

      assert live_view(info) == AprsmeWeb.BadPacketsLive.Index
      assert info.pipe_through == [:browser, :require_authenticated_user, :require_admin_user]
    end
  end

  describe "account routes outside the login redirect" do
    test "DELETE /users/log_out is handled by the session controller" do
      info = route("DELETE", "/users/log_out")

      assert info.plug == AprsmeWeb.UserSessionController
      assert info.plug_opts == :delete
    end

    test "confirmation routes are LiveViews on the browser pipeline" do
      token_info = route("GET", "/users/confirm/some-token")
      instructions_info = route("GET", "/users/confirm")

      assert live_view(token_info) == AprsmeWeb.UserConfirmationLive
      assert token_info.path_params == %{"token" => "some-token"}
      assert live_view(instructions_info) == AprsmeWeb.UserConfirmationInstructionsLive
      assert token_info.pipe_through == [:browser]
    end
  end

  describe "status and discovery endpoints" do
    test "GET /status.json is rate limited by its own limiter" do
      info = route("GET", "/status.json")

      assert info.plug == AprsmeWeb.PageController
      assert info.plug_opts == :status_json
      assert info.pipe_through == [:accepts_json, :status_limiter]
    end

    test "GET /sitemap.xml is served by the page controller" do
      info = route("GET", "/sitemap.xml")

      assert info.plug == AprsmeWeb.PageController
      assert info.plug_opts == :sitemap
    end

    test "GET /.well-known/api-catalog is served by the page controller" do
      info = route("GET", "/.well-known/api-catalog")

      assert info.plug == AprsmeWeb.PageController
      assert info.plug_opts == :api_catalog
    end
  end

  describe "public pages" do
    test "each page maps to its LiveView" do
      expected = %{
        "/status" => AprsmeWeb.StatusLive.Index,
        "/packets" => AprsmeWeb.PacketsLive.Index,
        "/packets/W5ISP-9" => AprsmeWeb.PacketsLive.CallsignView,
        "/weather/W5ISP-9" => AprsmeWeb.WeatherLive.CallsignView,
        "/about" => AprsmeWeb.AboutLive,
        "/api" => AprsmeWeb.ApiDocsLive,
        "/info/W5ISP-9" => AprsmeWeb.InfoLive.Show,
        "/" => AprsmeWeb.MapLive.Index,
        "/W5ISP-9" => AprsmeWeb.MapLive.Index
      }

      for {path, view} <- expected do
        assert live_view(route("GET", path)) == view, "unexpected view for #{path}"
      end
    end

    test "the bare-callsign route captures the callsign" do
      assert route("GET", "/W5ISP-9").path_params == %{"callsign" => "W5ISP-9"}
    end
  end

  describe "API v1" do
    test "GET /api/v1/callsign/:callsign is served by the callsign controller on the api pipeline" do
      info = route("GET", "/api/v1/callsign/W5ISP-9")

      assert info.plug == AprsmeWeb.Api.V1.CallsignController
      assert info.plug_opts == :show
      assert info.path_params == %{"callsign" => "W5ISP-9"}
      assert info.pipe_through == [:api]
    end

    test "GET /api/v1/weather/nearby is served by the weather controller on the api pipeline" do
      info = route("GET", "/api/v1/weather/nearby")

      assert info.plug == AprsmeWeb.Api.V1.WeatherController
      assert info.plug_opts == :nearby
      assert info.pipe_through == [:api]
    end
  end
end
