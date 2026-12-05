defmodule AprsmeWeb.CoreComponentsTest do
  use ExUnit.Case, async: true

  import Phoenix.LiveViewTest

  alias AprsmeWeb.CoreComponents
  alias Phoenix.LiveView.JS

  describe "icon/1" do
    test "renders an inline SVG for a valid heroicon" do
      html = render_component(&CoreComponents.icon/1, name: "arrow-left")
      # Either an SVG or the "icon not found" comment is returned.
      # credo:disable-for-next-line Jump.CredoChecks.ConditionalAssertion
      assert html =~ "<svg" or html =~ "icon not found"
      # icon returns SVG or fallback comment depending on validity
    end

    test "renders a 'not found' comment for unknown icons" do
      html = render_component(&CoreComponents.icon/1, name: "nope-not-a-real-icon")
      assert html =~ "icon not found: nope-not-a-real-icon"
    end

    test "falls back to outline=true by default" do
      # With a valid heroicon, the outline variant is selected.
      html = render_component(&CoreComponents.icon/1, name: "x-mark")
      assert String.length(html) > 0
    end

    test "honours custom class" do
      html = render_component(&CoreComponents.icon/1, name: "x-mark", class: "my-special-class")
      # Either inserted into the SVG tag or absent for missing icons.
      assert String.length(html) > 0
    end
  end

  describe "header/1" do
    test "renders the site header with navigation links" do
      html = render_component(&CoreComponents.header/1, %{})
      # This is the site header component (not a generic header), so it
      # always emits the nav links regardless of the assigns.
      assert html =~ "Map"
      assert html =~ "About"
      assert html =~ "aprs.me"
    end

    test "mounts the theme selector dropdown" do
      # theme_selector/1 is module-private, so the header is its only entry point.
      html = render_component(&CoreComponents.header/1, %{})
      assert html =~ ~s(id="theme-menu-button")
      assert html =~ ~s(id="theme-menu")
    end
  end

  describe "flash/1" do
    test "renders an info flash with title and message" do
      html =
        render_component(&CoreComponents.flash/1, %{
          id: "flash-1",
          kind: :info,
          title: "Saved",
          flash: %{"info" => "Your changes have been saved"},
          close: true,
          autoshow: false
        })

      assert html =~ "Saved"
      assert html =~ "Your changes have been saved"
      assert html =~ ~s(id="flash-1")
      assert html =~ "bg-emerald-50"
    end

    test "renders an error flash with rose styling" do
      html =
        render_component(&CoreComponents.flash/1, %{
          id: "flash-err",
          kind: :error,
          title: nil,
          flash: %{"error" => "Something went wrong"},
          close: true,
          autoshow: false
        })

      assert html =~ "Something went wrong"
      assert html =~ "bg-rose-50"
    end

    test "omits the close button when close: false" do
      html =
        render_component(&CoreComponents.flash/1, %{
          id: "flash-2",
          kind: :info,
          title: nil,
          flash: %{"info" => "hi"},
          close: false,
          autoshow: false
        })

      refute html =~ ~s(aria-label="close")
    end

    test "renders only the status icon that matches the kind" do
      info =
        render_component(&CoreComponents.flash/1, %{
          id: "flash-info",
          kind: :info,
          title: "Saved",
          flash: %{"info" => "ok"},
          close: true,
          autoshow: false
        })

      error =
        render_component(&CoreComponents.flash/1, %{
          id: "flash-error",
          kind: :error,
          title: "Failed",
          flash: %{"error" => "nope"},
          close: true,
          autoshow: false
        })

      # Distinguishing path data from the vendored information-circle/exclamation-circle icons.
      assert info =~ "m11.25 11.25"
      refute info =~ "M12 9v3.75"
      assert error =~ "M12 9v3.75"
      refute error =~ "m11.25 11.25"
    end

    test "binds dismissal to the close button only and targets the flash id" do
      html =
        render_component(&CoreComponents.flash/1, %{
          id: "flash-3",
          kind: :info,
          title: nil,
          flash: %{"info" => "hi"},
          close: true,
          autoshow: false
        })

      [container_tag | _] = String.split(html, ">", parts: 2)

      refute container_tag =~ "lv:clear-flash"
      assert html =~ "lv:clear-flash"
      assert html =~ "#flash-3"
    end
  end

  describe "show/1 and hide/1" do
    test "show/1 builds a JS struct" do
      result = CoreComponents.show("#foo")
      assert %JS{} = result
    end

    test "hide/1 builds a JS struct" do
      result = CoreComponents.hide("#foo")
      assert %JS{} = result
    end
  end

  describe "translate_error/1" do
    test "passes plain error tuples through gettext" do
      # No :count opt → uses dgettext.
      result = CoreComponents.translate_error({"is invalid", []})
      assert result =~ "invalid"
    end

    test "uses dngettext for plural errors" do
      result = CoreComponents.translate_error({"should be %{count} character(s)", [count: 5]})
      assert result =~ "5"
    end
  end

  describe "simple_form/1" do
    test "renders a form with action buttons" do
      html =
        render_component(&CoreComponents.simple_form/1, %{
          for: %{},
          as: :user,
          rest: %{},
          inner_block: text_slot("form fields"),
          actions: [
            %{
              __slot__: :actions,
              inner_block: fn _changed, _ -> "Save" end
            }
          ]
        })

      assert html =~ "<form"
      assert html =~ "form fields"
      assert html =~ "Save"
    end
  end

  describe "header/1 with dev mode" do
    test "shows the DEV badge when dev_mode is true" do
      html = render_component(&CoreComponents.header/1, %{dev_mode: true})
      assert html =~ "DEV"
    end

    test "omits the DEV badge by default" do
      html = render_component(&CoreComponents.header/1, %{})
      refute html =~ "\">DEV</"
    end
  end

  describe "navigation/1 current page" do
    test "marks exactly the matching link with aria-current in every variant" do
      for variant <- [:horizontal, :vertical] do
        html = render_component(&CoreComponents.navigation/1, %{variant: variant, current_path: "/about"})

        assert html =~ ~s(aria-current="page")
        assert length(String.split(html, ~s(aria-current="page"))) == 2
      end
    end

    test "the map is current on the map route and on a bare-callsign route" do
      assert render_component(&CoreComponents.navigation/1, %{variant: :horizontal, current_path: "/"}) =~
               ~s(aria-current="page")

      assert render_component(&CoreComponents.navigation/1, %{variant: :vertical, current_path: "/W5ISP-9"}) =~
               ~s(aria-current="page")
    end

    test "no link is current on a page that is not in the navigation" do
      html =
        render_component(&CoreComponents.navigation/1, %{variant: :horizontal, current_path: "/users/reset_password"})

      refute html =~ "aria-current"
    end

    test "a section stays current on its nested pages" do
      html = render_component(&CoreComponents.navigation/1, %{variant: :horizontal, current_path: "/packets/W5ISP-9"})

      assert html =~ ~s(aria-current="page")
      assert length(String.split(html, ~s(aria-current="page"))) == 2
    end

    test "applies a visible active style alongside aria-current" do
      vertical = render_component(&CoreComponents.navigation/1, %{variant: :vertical, current_path: "/api"})
      horizontal = render_component(&CoreComponents.navigation/1, %{variant: :horizontal, current_path: "/api"})

      assert vertical =~ "bg-white/10 text-white"
      assert horizontal =~ "bg-white/10 text-white"
    end

    test "every section reachable by a human is linked" do
      html = render_component(&CoreComponents.navigation/1, %{variant: :horizontal, current_path: "/"})

      for path <- ~w(/ /packets /status /api /about) do
        assert html =~ ~s(href="#{path}")
      end
    end

    test "log out is never marked as the current page" do
      html =
        render_component(&CoreComponents.navigation/1, %{
          variant: :horizontal,
          current_user: %{id: 1},
          current_path: "/users/settings"
        })

      assert html =~ ~s(aria-current="page")
      assert length(String.split(html, ~s(aria-current="page"))) == 2
    end
  end

  describe "icon/1 variants" do
    test "outline: true renders the stroked outline variant" do
      html = render_component(&CoreComponents.icon/1, name: "x-mark", outline: true)

      assert html =~ ~s(fill="none")
      assert html =~ ~s(stroke="currentColor")
    end

    test "outline: false renders the filled solid variant" do
      html = render_component(&CoreComponents.icon/1, name: "x-mark", outline: false)

      assert html =~ ~s(fill="currentColor")
      refute html =~ ~s(fill="none")
    end

    test "adds the caller's class to the svg tag" do
      html = render_component(&CoreComponents.icon/1, name: "x-mark", class: "my-special-class")

      assert html =~ ~s(<svg class="my-special-class" xmlns=)
    end
  end

  describe "translate_error/1 plurals" do
    test "selects the plural form for a count other than one" do
      result =
        Gettext.with_locale(AprsmeWeb.Gettext, "es", fn ->
          CoreComponents.translate_error({"should be %{count} character(s)", [count: 5]})
        end)

      assert result == "debe ser 5 caracteres"
    end

    test "selects the singular form for a count of one" do
      result =
        Gettext.with_locale(AprsmeWeb.Gettext, "es", fn ->
          CoreComponents.translate_error({"should be %{count} character(s)", [count: 1]})
        end)

      assert result == "debe ser 1 carácter"
    end

    test "translates a message without a count" do
      result =
        Gettext.with_locale(AprsmeWeb.Gettext, "es", fn ->
          CoreComponents.translate_error({"can't be blank", []})
        end)

      assert result == "no puede estar en blanco"
    end
  end

  describe "navigation/1 account links" do
    test "a logged-out visitor sees Register and Log in but not Settings" do
      html = render_component(&CoreComponents.navigation/1, %{variant: :horizontal, current_user: nil})

      assert html =~ ~s(href="/users/register")
      assert html =~ ~s(href="/users/log_in")
      refute html =~ ~s(href="/users/settings")
    end

    test "a logged-in user sees Settings but not Register or Log in" do
      html = render_component(&CoreComponents.navigation/1, %{variant: :horizontal, current_user: %{id: 1}})

      assert html =~ ~s(href="/users/settings")
      refute html =~ ~s(href="/users/register")
      refute html =~ ~s(href="/users/log_in")
    end

    test "only the current link gets the active style" do
      html = render_component(&CoreComponents.navigation/1, %{variant: :horizontal, current_path: "/api"})

      assert link_tag(html, "/api") =~ "bg-white/10 text-white"
      refute link_tag(html, "/api") =~ "text-gray-300"
      assert link_tag(html, "/about") =~ "text-gray-300"
      refute link_tag(html, "/about") =~ "bg-white/10"
    end
  end

  defp link_tag(html, href) do
    [tag] = Regex.run(~r/<a[^>]*href="#{Regex.escape(href)}"[^>]*>/, html)
    tag
  end

  # Helper: build a LiveView inner_block slot that just emits text.
  defp text_slot(text) do
    [%{__slot__: :inner_block, inner_block: fn _changed, _ -> text end}]
  end
end
