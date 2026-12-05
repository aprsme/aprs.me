defmodule AprsmeWeb.AprsSymbolTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.AprsSymbol

  doctest AprsSymbol

  describe "overlay symbol rendering" do
    test "D& should show black diamond background from table 1" do
      # Test the get_sprite_info for overlay symbol D&
      sprite_info = AprsSymbol.get_sprite_info("D", "&")

      # Should use table 1 for the diamond background (alternate table)
      assert sprite_info.sprite_file == "/aprs-symbols/aprs-symbols-128-1@2x.png"

      # Calculate expected position for & (ASCII 38)
      # index = 38 - 33 = 5
      # column = 5 % 16 = 5
      # row = 5 / 16 = 0
      # x = -5 * 128 = -640
      # y = -0 * 128 = 0
      # scaled: x/4 = -160, y/4 = 0
      assert sprite_info.background_position == "-160.0px 0.0px"
    end

    test "N# should show green star background from table 1" do
      # Test the get_sprite_info for overlay symbol N#
      sprite_info = AprsSymbol.get_sprite_info("N", "#")

      # Should use table 1 for the green star background
      assert sprite_info.sprite_file == "/aprs-symbols/aprs-symbols-128-1@2x.png"

      # Calculate expected position for # (ASCII 35)
      # index = 35 - 33 = 2
      # column = 2 % 16 = 2
      # row = 2 / 16 = 0
      # x = -2 * 128 = -256
      # y = -0 * 128 = 0
      # scaled: x/4 = -64, y/4 = 0
      assert sprite_info.background_position == "-64.0px 0.0px"
    end

    test "overlay character sprite info for D" do
      # Test getting the overlay character sprite for letter D
      overlay_info = AprsSymbol.get_overlay_character_sprite_info("D")

      # Should use table 2 for overlay characters
      assert overlay_info.sprite_file == "/aprs-symbols/aprs-symbols-128-2@2x.png"

      # Calculate expected position for D (ASCII 68)
      # index = 68 - 33 = 35
      # column = 35 % 16 = 3
      # row = 35 / 16 = 2
      # x = -3 * 128 = -384
      # y = -2 * 128 = -256
      # scaled: x/4 = -96, y/4 = -64
      assert overlay_info.background_position == "-96.0px -64.0px"
    end

    test "overlay character sprite info for N" do
      # Test getting the overlay character sprite for letter N
      overlay_info = AprsSymbol.get_overlay_character_sprite_info("N")

      # Should use table 2 for overlay characters
      assert overlay_info.sprite_file == "/aprs-symbols/aprs-symbols-128-2@2x.png"

      # Calculate expected position for N (ASCII 78)
      # index = 78 - 33 = 45
      # column = 45 % 16 = 13
      # row = 45 / 16 = 2
      # x = -13 * 128 = -1664
      # y = -2 * 128 = -256
      # scaled: x/4 = -416, y/4 = -64
      assert overlay_info.background_position == "-416.0px -64.0px"
    end

    test "render_marker_html for overlay symbol D&" do
      html = AprsSymbol.render_marker_html("D", "&", "W5MRC-15", 32)

      # Should contain both background images (overlay first from table 2, base from table 1)
      assert html =~
               "background-image: url(/aprs-symbols/aprs-symbols-128-2@2x.png), url(/aprs-symbols/aprs-symbols-128-1@2x.png)"

      # Should have both background positions (overlay first, then base)
      assert html =~ "background-position: -96.0px -64.0px, -160.0px 0.0px"

      # Should include the callsign
      assert html =~ "W5MRC-15"
    end

    test "render_marker_html for overlay symbol N#" do
      html = AprsSymbol.render_marker_html("N", "#", "TEST-1", 32)

      # Should contain both background images (overlay first from table 2, base from table 1)
      assert html =~
               "background-image: url(/aprs-symbols/aprs-symbols-128-2@2x.png), url(/aprs-symbols/aprs-symbols-128-1@2x.png)"

      # Should have both background positions (overlay first, then base)
      assert html =~ "background-position: -416.0px -64.0px, -64.0px 0.0px"

      # Should include the callsign
      assert html =~ "TEST-1"
    end

    test "normal symbol /_" do
      # Test a normal symbol from primary table
      sprite_info = AprsSymbol.get_sprite_info("/", "_")

      assert sprite_info.sprite_file == "/aprs-symbols/aprs-symbols-128-0@2x.png"

      # Calculate expected position for _ (ASCII 95)
      # index = 95 - 33 = 62
      # column = 62 % 16 = 14
      # row = 62 / 16 = 3
      # x = -14 * 128 = -1792
      # y = -3 * 128 = -384
      # scaled: x/4 = -448, y/4 = -96
      assert sprite_info.background_position == "-448.0px -96.0px"
    end

    test "alternate table symbol \\#" do
      # Test a symbol from alternate table
      sprite_info = AprsSymbol.get_sprite_info("\\", "#")

      assert sprite_info.sprite_file == "/aprs-symbols/aprs-symbols-128-1@2x.png"

      # Calculate expected position for # (ASCII 35)
      # index = 35 - 33 = 2
      # column = 2 % 16 = 2
      # row = 2 / 16 = 0
      # x = -2 * 128 = -256
      # y = -0 * 128 = 0
      # scaled: x/4 = -64, y/4 = 0
      assert sprite_info.background_position == "-64.0px 0.0px"
    end

    test "overlay base symbols all resolve to the alternate sprite table" do
      # Overlay tables (A-Z, 0-9) always draw their base symbol from table 1 per
      # the APRS specification: green star, diamond, black square, arrows, and
      # the unknown-symbol fallback.
      for base_code <- ["#", "&", "i", ">", "^", "?"] do
        sprite_info = AprsSymbol.get_sprite_info("D", base_code)
        assert sprite_info.sprite_file == "/aprs-symbols/aprs-symbols-128-1@2x.png"
      end
    end
  end

  describe "render_marker_html/4 default arg coverage" do
    test "renders without callsign or size args (uses defaults)" do
      html = AprsSymbol.render_marker_html("/", ">")
      assert html =~ "background-image"
    end

    test "renders without callsign with explicit size" do
      html = AprsSymbol.render_marker_html("/", ">", nil, 32)
      assert String.length(html) > 0
    end

    test "renders an overlay marker without callsign" do
      html = AprsSymbol.render_marker_html("A", ">", nil)
      assert String.length(html) > 0
    end
  end

  describe "render_style/3 default arg coverage" do
    test "renders an inline style string with default size" do
      style = AprsSymbol.render_style("/", ">")
      assert style =~ "background-image"
    end

    test "renders an inline style string with explicit size" do
      style = AprsSymbol.render_style("/", ">", 64)
      assert style =~ "64px"
    end
  end

  describe "get_symbol_code_ord fallback via get_sprite_info" do
    test "non-binary symbol_code yields default ord (?)" do
      # nil/integer symbol_code lands on the catch-all in get_symbol_code_ord/1
      info = AprsSymbol.get_sprite_info("/", nil)
      assert String.length(info.sprite_file) > 0
    end
  end

  describe "normalize helpers" do
    test "normalize_symbol_table maps overlay characters to ']' table" do
      # Single alphanumeric → overlay table
      assert AprsSymbol.normalize_symbol_table("A") == "]"
      assert AprsSymbol.normalize_symbol_table("9") == "]"
      # Non-alphanumeric falls back to "/"
      assert AprsSymbol.normalize_symbol_table("##") == "/"
      # nil/non-binary fallback
      assert AprsSymbol.normalize_symbol_table(nil) == "/"
      assert AprsSymbol.normalize_symbol_table(123) == "/"
    end

    test "normalize_symbol_code defaults nil and empty string to '>'" do
      assert AprsSymbol.normalize_symbol_code(nil) == ">"
      assert AprsSymbol.normalize_symbol_code("") == ">"
      assert AprsSymbol.normalize_symbol_code("_") == "_"
    end

    test "symbol tables map to the primary, alternate, and overlay sprite files" do
      assert AprsSymbol.get_sprite_info("/", ">").sprite_file == "/aprs-symbols/aprs-symbols-128-0@2x.png"
      assert AprsSymbol.get_sprite_info("\\", ">").sprite_file == "/aprs-symbols/aprs-symbols-128-1@2x.png"
      assert AprsSymbol.get_sprite_info("]", ">").sprite_file == "/aprs-symbols/aprs-symbols-128-2@2x.png"
      # Unknown tables normalize to the primary table.
      assert AprsSymbol.get_sprite_info("anything-else", ">").sprite_file ==
               "/aprs-symbols/aprs-symbols-128-0@2x.png"
    end
  end

  describe "render_marker_html/4 markup" do
    test "non-overlay table renders a single background image" do
      html = AprsSymbol.render_marker_html("/", "_", "W1AW", 32)

      assert html =~ "background-image: url(/aprs-symbols/aprs-symbols-128-0@2x.png);"
      refute html =~ "no-repeat, no-repeat"
    end

    test "nil symbol table with a callsign renders the primary table symbol" do
      html = AprsSymbol.render_marker_html(nil, ">", "W1AW", 32)

      assert html =~ "background-image: url(/aprs-symbols/aprs-symbols-128-0@2x.png);"
    end

    test "overlay table renders both background images" do
      html = AprsSymbol.render_marker_html("D", "&", "W1AW", 32)

      assert html =~ "no-repeat, no-repeat"
    end

    test "callsign wraps the symbol in a labeled container" do
      html = AprsSymbol.render_marker_html("/", "_", "W1AW", 32)

      assert html =~ "display: flex; align-items: center;"
      assert html =~ "z-index: 1000;"
      assert html =~ ">W1AW</div>"
    end

    test "no callsign renders only the symbol div" do
      html = AprsSymbol.render_marker_html("/", "_", nil, 32)

      refute html =~ "z-index: 1000;"
      refute html =~ "display: flex"
    end

    test "callsign label is offset by the symbol size plus 4 pixels" do
      assert AprsSymbol.render_marker_html("/", "_", "W1AW", 32) =~ "left: 36px;"
      assert AprsSymbol.render_marker_html("/", "_", "W1AW", 16) =~ "left: 20px;"
    end
  end

  describe "extract_from_packet/1 data_extended handling" do
    test "reads symbol fields from data_extended" do
      packet = %{data_extended: %{symbol_table_id: "\\", symbol_code: "k"}}

      assert AprsSymbol.extract_from_packet(packet) == {"\\", "k"}
    end

    test "reads symbol fields from string-keyed data_extended" do
      packet = %{"data_extended" => %{"symbol_code" => "j"}}

      assert AprsSymbol.extract_from_packet(packet) == {"/", "j"}
    end

    test "nil data_extended falls back to defaults" do
      assert AprsSymbol.extract_from_packet(%{data_extended: nil}) == {"/", ">"}
    end
  end
end
