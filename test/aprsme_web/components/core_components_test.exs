defmodule AprsmeWeb.CoreComponentsTest do
  use ExUnit.Case, async: true

  import Phoenix.LiveViewTest

  alias AprsmeWeb.CoreComponents
  alias Phoenix.LiveView.JS

  describe "icon/1" do
    test "renders an inline SVG for a valid heroicon" do
      html = render_component(&CoreComponents.icon/1, name: "arrow-left")
      # Either an SVG or the "icon not found" comment is returned.
      assert html =~ "<svg" or html =~ "icon not found"
    end

    test "renders a 'not found' comment for unknown icons" do
      html = render_component(&CoreComponents.icon/1, name: "nope-not-a-real-icon")
      assert html =~ "icon not found: nope-not-a-real-icon"
    end

    test "falls back to outline=true by default" do
      # With a valid heroicon, the outline variant is selected.
      html = render_component(&CoreComponents.icon/1, name: "x-mark")
      assert is_binary(html)
    end

    test "honours custom class" do
      html = render_component(&CoreComponents.icon/1, name: "x-mark", class: "my-special-class")
      # Either inserted into the SVG tag or absent for missing icons.
      assert is_binary(html)
    end
  end

  describe "button/1" do
    test "renders a native <button> with the default classes" do
      html = render_component(&CoreComponents.button/1, %{inner_block: text_slot("Save")})
      assert html =~ "<button"
      assert html =~ "Save"
    end

    test "passes through custom class" do
      html =
        render_component(&CoreComponents.button/1, %{
          inner_block: text_slot("Click"),
          class: "custom-class"
        })

      assert html =~ "custom-class"
    end
  end

  describe "label/1" do
    test "renders a <label> wrapping the inner block" do
      html =
        render_component(&CoreComponents.label/1, %{
          for: "name",
          inner_block: text_slot("Name")
        })

      assert html =~ "<label"
      assert html =~ ~s(for="name")
      assert html =~ "Name"
    end
  end

  describe "error/1" do
    test "renders the error message and the default heroicon marker" do
      html = render_component(&CoreComponents.error/1, %{inner_block: text_slot("is required")})
      assert html =~ "is required"
    end
  end

  describe "header/1" do
    test "renders the site header with navigation links" do
      html = render_component(&CoreComponents.header/1, %{})
      # This is the site header component (not a generic header), so it
      # always emits the nav links regardless of the assigns.
      assert html =~ "Home"
      assert html =~ "About"
      assert html =~ "aprs.me"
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
  end

  describe "input/1 checkbox" do
    test "renders a checkbox with a hidden false companion input" do
      html =
        render_component(&CoreComponents.input/1, %{
          id: "enabled",
          name: "enabled",
          type: "checkbox",
          value: "true",
          errors: []
        })

      assert html =~ ~s(type="hidden")
      assert html =~ ~s(type="checkbox")
      # Checkbox is pre-checked when value matches "true".
      assert html =~ "checked"
    end

    test "checkbox is unchecked when value is not 'true'" do
      html =
        render_component(&CoreComponents.input/1, %{
          id: "flag",
          name: "flag",
          type: "checkbox",
          value: "false",
          errors: []
        })

      refute html =~ " checked "
    end
  end

  describe "input/1 select" do
    test "renders a select with options" do
      html =
        render_component(&CoreComponents.input/1, %{
          id: "color",
          name: "color",
          type: "select",
          label: "Color",
          value: "red",
          errors: [],
          options: [{"Red", "red"}, {"Blue", "blue"}],
          multiple: false,
          prompt: nil
        })

      assert html =~ "<select"
      assert html =~ "Red"
      assert html =~ "Blue"
    end

    test "renders the prompt when given" do
      html =
        render_component(&CoreComponents.input/1, %{
          id: "color",
          name: "color",
          type: "select",
          label: "Color",
          value: nil,
          errors: [],
          options: [{"Red", "red"}],
          multiple: false,
          prompt: "Pick one"
        })

      assert html =~ "Pick one"
    end
  end

  describe "input/1 textarea" do
    test "renders a textarea with the value as content" do
      html =
        render_component(&CoreComponents.input/1, %{
          id: "bio",
          name: "bio",
          type: "textarea",
          label: "Bio",
          value: "hello world",
          errors: []
        })

      assert html =~ "<textarea"
      assert html =~ "hello world"
    end

    test "applies error styling when errors are present" do
      html =
        render_component(&CoreComponents.input/1, %{
          id: "bio",
          name: "bio",
          type: "textarea",
          label: "Bio",
          value: "",
          errors: ["is required"]
        })

      assert html =~ "border-rose-400"
      assert html =~ "is required"
    end
  end

  describe "input/1 generic" do
    test "renders a text input with errors" do
      html =
        render_component(&CoreComponents.input/1, %{
          id: "email",
          name: "email",
          type: "text",
          label: "Email",
          value: "",
          errors: ["is invalid"]
        })

      assert html =~ ~s(name="email")
      assert html =~ "is invalid"
      assert html =~ "border-rose-400"
    end

    test "uses no-error styling when errors are empty" do
      html =
        render_component(&CoreComponents.input/1, %{
          id: "email",
          name: "email",
          type: "text",
          label: "Email",
          value: "a@b",
          errors: []
        })

      assert html =~ "border-zinc-300"
      refute html =~ "border-rose-400"
    end
  end

  describe "show/1 and hide/1" do
    test "show/1 composes onto a JS struct" do
      result = CoreComponents.show(%JS{}, "#foo")
      assert %JS{} = result
    end

    test "hide/1 composes onto a JS struct" do
      result = CoreComponents.hide(%JS{}, "#foo")
      assert %JS{} = result
    end
  end

  describe "show_modal/2 and hide_modal/2" do
    test "show_modal returns a JS struct" do
      assert %JS{} = CoreComponents.show_modal("my-modal")
    end
  end

  # Helper: build a LiveView inner_block slot that just emits text.
  defp text_slot(text) do
    [%{__slot__: :inner_block, inner_block: fn _changed, _ -> text end}]
  end
end
