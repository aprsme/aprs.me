defmodule AprsmeWeb.MapLive.ComponentsTest do
  use ExUnit.Case, async: true

  import Phoenix.LiveViewTest

  alias AprsmeWeb.MapLive.Components

  describe "map_container/1" do
    test "renders aprs-map div with encoded center and zoom" do
      html =
        render_component(&Components.map_container/1,
          map_center: %{lat: 40.0, lng: -100.0},
          map_zoom: 5,
          slideover_open: false
        )

      assert html =~ ~s(id="aprs-map")
      assert html =~ ~s(phx-hook="APRSMap")
      assert html =~ "data-zoom=\"5\""
      assert html =~ "40.0"
      assert html =~ "-100.0"
    end

    test "adds slideover-open class when panel is open" do
      html =
        render_component(&Components.map_container/1,
          map_center: %{lat: 0.0, lng: 0.0},
          map_zoom: 5,
          slideover_open: true
        )

      assert html =~ "slideover-open"
    end

    test "adds slideover-closed class when panel is closed" do
      html =
        render_component(&Components.map_container/1,
          map_center: %{lat: 0.0, lng: 0.0},
          map_zoom: 5,
          slideover_open: false
        )

      assert html =~ "slideover-closed"
    end
  end

  describe "map_styles/1" do
    test "renders a <style> block" do
      html = render_component(&Components.map_styles/1, %{})
      assert html =~ "<style>"
      assert html =~ "#aprs-map"
      assert html =~ ".slideover-panel"
    end

    test "ties dark slideover styling to the app theme, not the OS preference" do
      html = render_component(&Components.map_styles/1, %{})

      assert html =~ ~s([data-theme="dark"] .slideover-panel {)
      refute html =~ "prefers-color-scheme"
    end
  end
end
