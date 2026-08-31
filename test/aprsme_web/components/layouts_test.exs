defmodule AprsmeWeb.LayoutsTest do
  use ExUnit.Case, async: true

  import Phoenix.LiveViewTest

  alias AprsmeWeb.Layouts

  describe "app/1 template" do
    test "renders the site header and inner content" do
      html =
        render_component(&Layouts.app/1, %{
          current_user: nil,
          flash: %{},
          map_page: false,
          inner_content: Phoenix.HTML.raw("<p>inner-content-marker</p>")
        })

      assert html =~ "aprs.me"
      assert html =~ "inner-content-marker"
      # Default map_page is false, so data-map-page="false" is emitted.
      assert html =~ ~s(data-map-page="false")
    end

    test "emits data-map-page=\"true\" for map pages" do
      html =
        render_component(&Layouts.app/1, %{
          current_user: nil,
          flash: %{},
          map_page: true,
          inner_content: Phoenix.HTML.raw("")
        })

      assert html =~ ~s(data-map-page="true")
    end

    test "offers a skip link that targets the main landmark" do
      html =
        render_component(&Layouts.app/1, %{
          flash: %{},
          current_user: nil,
          inner_content: {:safe, "inner-content-marker"}
        })

      assert html =~ ~s(href="#main-content")
      assert html =~ ~s(id="main-content")
      assert html =~ ~s(tabindex="-1")
    end
  end

  describe "root/1 template" do
    test "renders the root layout with the inner content" do
      html =
        render_component(&Layouts.root/1, %{
          current_user: nil,
          inner_content: Phoenix.HTML.raw("<main>root-layout-marker</main>"),
          conn: %Plug.Conn{},
          page_title: nil
        })

      assert html =~ "root-layout-marker"
      assert html =~ "<html"
      assert html =~ "</html>"
    end

    test "sets the light/dark-aware body class" do
      html =
        render_component(&Layouts.root/1, %{
          current_user: nil,
          inner_content: Phoenix.HTML.raw(""),
          conn: %Plug.Conn{},
          page_title: nil
        })

      assert html =~ "bg-white"
      assert html =~ "dark:bg-gray-900"
      assert html =~ "text-gray-900"
      assert html =~ "dark:text-white"
      assert html =~ "antialiased"
    end

    test "falls back to <html lang=\"en\"> for a blank locale" do
      original_locale = Gettext.get_locale(AprsmeWeb.Gettext)
      on_exit(fn -> Gettext.put_locale(AprsmeWeb.Gettext, original_locale) end)
      Gettext.put_locale(AprsmeWeb.Gettext, "")

      html =
        render_component(&Layouts.root/1, %{
          current_user: nil,
          inner_content: Phoenix.HTML.raw(""),
          conn: %Plug.Conn{},
          page_title: nil
        })

      assert html =~ ~s(lang="en")
    end

    test "sets <html lang> from the active Gettext locale" do
      original_locale = Gettext.get_locale(AprsmeWeb.Gettext)
      on_exit(fn -> Gettext.put_locale(AprsmeWeb.Gettext, original_locale) end)
      Gettext.put_locale(AprsmeWeb.Gettext, "es")

      html =
        render_component(&Layouts.root/1, %{
          current_user: nil,
          inner_content: Phoenix.HTML.raw(""),
          conn: %Plug.Conn{},
          page_title: nil
        })

      assert html =~ ~s(lang="es")
      refute html =~ ~s(lang="en")
    end
  end
end
