defmodule AprsmeWeb.Live.Shared.ParamUtilsTest do
  use ExUnit.Case, async: true
  use ExUnitProperties

  alias AprsmeWeb.Live.Shared.ParamUtils

  describe "parse_float_in_range/4" do
    test "parses valid float inside range" do
      assert ParamUtils.parse_float_in_range("30.5", 0.0, -90.0, 90.0) == 30.5
    end

    test "returns default when input is outside range" do
      assert ParamUtils.parse_float_in_range("200", 0.0, -90.0, 90.0) == 0.0
      assert ParamUtils.parse_float_in_range("-200", 0.0, -90.0, 90.0) == 0.0
    end

    test "returns default for unparseable input" do
      assert ParamUtils.parse_float_in_range("abc", 0.0, -90.0, 90.0) == 0.0
      assert ParamUtils.parse_float_in_range("", 0.0, -90.0, 90.0) == 0.0
    end

    test "returns default for non-binary input" do
      assert ParamUtils.parse_float_in_range(nil, 1.5, -90.0, 90.0) == 1.5
      assert ParamUtils.parse_float_in_range(42, 1.5, -90.0, 90.0) == 1.5
    end

    test "accepts negative values in range" do
      assert ParamUtils.parse_float_in_range("-45.25", 0.0, -90.0, 90.0) == -45.25
    end

    test "accepts values at exact range boundaries" do
      assert ParamUtils.parse_float_in_range("90.0", 0.0, -90.0, 90.0) == 90.0
      assert ParamUtils.parse_float_in_range("-90.0", 0.0, -90.0, 90.0) == -90.0
    end

    test "accepts input with trailing non-numeric characters if still in range" do
      # This mirrors documented behavior in the implementation.
      assert ParamUtils.parse_float_in_range("30.5abc", 0.0, -90.0, 90.0) == 30.5
    end
  end

  describe "parse_int_in_range/4" do
    test "parses valid integer inside range" do
      assert ParamUtils.parse_int_in_range("10", 5, 1, 20) == 10
    end

    test "returns default for out-of-range value" do
      assert ParamUtils.parse_int_in_range("100", 5, 1, 20) == 5
      assert ParamUtils.parse_int_in_range("0", 5, 1, 20) == 5
    end

    test "returns default for unparseable value" do
      assert ParamUtils.parse_int_in_range("foo", 5, 1, 20) == 5
      assert ParamUtils.parse_int_in_range(nil, 5, 1, 20) == 5
    end

    test "accepts boundary values" do
      assert ParamUtils.parse_int_in_range("1", 5, 1, 20) == 1
      assert ParamUtils.parse_int_in_range("20", 5, 1, 20) == 20
    end
  end

  describe "numeric sanitization via parse_float_in_range/4" do
    test "trims whitespace" do
      assert ParamUtils.parse_float_in_range("  42  ", 0.0, -90.0, 90.0) == 42.0
    end

    test "strips script tags" do
      assert ParamUtils.parse_float_in_range("1<script>2", 0.0, -90.0, 90.0) == 12.0
    end

    test "injected markup falls back to default" do
      assert ParamUtils.parse_float_in_range("<script>alert(1)</script>", 0.0, -90.0, 90.0) == 0.0
    end

    test "keeps scientific notation characters" do
      # Stripping E/- would turn "1.5E-3" into "1.53" (== 1.53); it must survive as 1.5e-3.
      assert ParamUtils.parse_float_in_range("1.5E-3", 0.0, -90.0, 90.0) == 1.5e-3
      # Stripping e would turn "1e5" into "15" (== 15.0, in range); kept, it is out of range -> default.
      assert ParamUtils.parse_float_in_range("1e5", 0.0, -90.0, 90.0) == 0.0
    end

    test "keeps decimals and signs" do
      assert ParamUtils.parse_float_in_range("-3.14", 0.0, -90.0, 90.0) == -3.14
    end

    test "limits length to 20 bytes" do
      # 21 bytes; the trailing "1" is truncated, leaving "0.000000000000000000" == 0.0.
      # Untruncated it would parse as 1.0e-19 (in range), not the 5.0 default.
      overlong = "0." <> String.duplicate("0", 18) <> "1"
      assert byte_size(overlong) == 21
      assert ParamUtils.parse_float_in_range(overlong, 5.0, -90.0, 90.0) == 0.0
    end
  end

  describe "string length limiting via public entry points" do
    test "truncates overlong path strings at the 200-byte cap" do
      assert byte_size(ParamUtils.sanitize_path_string(String.duplicate("A", 300))) == 200
    end

    test "passes under-limit strings through" do
      assert ParamUtils.sanitize_path_string("hi") == "hi"
    end

    test "passes strings exactly at the 200-byte cap through" do
      exact = String.duplicate("A", 200)
      assert ParamUtils.sanitize_path_string(exact) == exact
    end

    test "passes numeric strings exactly at the 20-byte cap through" do
      exact = "1.234567890123456789"
      assert byte_size(exact) == 20
      assert ParamUtils.parse_float_in_range(exact, 0.0, -90.0, 90.0) == 1.234567890123456789
    end
  end

  describe "finite float acceptance via parse_float_in_range/4" do
    test "accepts finite floats" do
      assert ParamUtils.parse_float_in_range("1.0", 0.0, -90.0, 90.0) == 1.0
      assert ParamUtils.parse_float_in_range("-999.9", 0.0, -1000.0, 1000.0) == -999.9
      assert ParamUtils.parse_float_in_range("0.0", 0.0, -90.0, 90.0) == 0.0
    end
  end

  describe "safe_parse_coordinate/4" do
    test "parses strings and clamps" do
      assert ParamUtils.safe_parse_coordinate("45.0", 0.0, -90.0, 90.0) == 45.0
    end

    test "passes through numbers in range" do
      assert ParamUtils.safe_parse_coordinate(12.5, 0.0, -90.0, 90.0) == 12.5
    end

    test "clamps numbers above max" do
      assert ParamUtils.safe_parse_coordinate(500, 0.0, -90.0, 90.0) == 90.0
    end

    test "clamps numbers below min" do
      assert ParamUtils.safe_parse_coordinate(-500, 0.0, -90.0, 90.0) == -90.0
    end

    test "returns default for invalid string (out-of-range)" do
      assert ParamUtils.safe_parse_coordinate("200", 1.5, -90.0, 90.0) == 1.5
    end

    test "returns default for non-string, non-number input" do
      assert ParamUtils.safe_parse_coordinate(nil, 1.5, -90.0, 90.0) == 1.5
      assert ParamUtils.safe_parse_coordinate(%{}, 1.5, -90.0, 90.0) == 1.5
    end
  end

  describe "coordinate clamping via safe_parse_coordinate/4" do
    test "keeps values in range" do
      assert ParamUtils.safe_parse_coordinate(45.0, 0.0, -90.0, 90.0) == 45.0
    end

    test "clamps above max" do
      assert ParamUtils.safe_parse_coordinate(91.0, 0.0, -90.0, 90.0) == 90.0
    end

    test "clamps below min" do
      assert ParamUtils.safe_parse_coordinate(-91.0, 0.0, -90.0, 90.0) == -90.0
    end
  end

  describe "clamp_zoom/1" do
    test "parses binary zoom" do
      assert ParamUtils.clamp_zoom("10") == 10
    end

    test "clamps integer outside range" do
      assert ParamUtils.clamp_zoom(50) == 20
      assert ParamUtils.clamp_zoom(-5) == 1
    end

    test "truncates float" do
      assert ParamUtils.clamp_zoom(8.9) == 8
    end

    test "returns default for invalid input" do
      assert ParamUtils.clamp_zoom(nil) == 5
      assert ParamUtils.clamp_zoom(%{}) == 5
      assert ParamUtils.clamp_zoom("garbage") == 5
    end
  end

  describe "valid_callsign?/1" do
    test "accepts standard callsigns" do
      assert ParamUtils.valid_callsign?("K5ABC")
      assert ParamUtils.valid_callsign?("W1XYZ-9")
    end

    test "rejects lowercase? actually the regex is case-insensitive" do
      assert ParamUtils.valid_callsign?("k5abc")
    end

    test "rejects obvious garbage" do
      refute ParamUtils.valid_callsign?("")
      refute ParamUtils.valid_callsign?("HELLO WORLD")
      refute ParamUtils.valid_callsign?("K5ABC#")
    end

    test "rejects non-binary input" do
      refute ParamUtils.valid_callsign?(nil)
      refute ParamUtils.valid_callsign?(123)
    end
  end

  describe "routable_callsign?/1" do
    test "accepts an ordinary callsign with an SSID" do
      assert ParamUtils.routable_callsign?("W5ISP-9")
    end

    test "rejects the empty string" do
      refute ParamUtils.routable_callsign?("")
    end

    test "rejects every character that breaks a URL path segment" do
      for char <- ["/", "?", "#", "%"] do
        refute ParamUtils.routable_callsign?("W5#{char}ISP"), "expected #{inspect(char)} to be rejected"
      end
    end

    test "rejects control characters" do
      refute ParamUtils.routable_callsign?("W5ISP\n")
      refute ParamUtils.routable_callsign?("W5\0ISP")
      refute ParamUtils.routable_callsign?("\x1fW5ISP")
    end

    test "rejects non-binary input" do
      refute ParamUtils.routable_callsign?(nil)
      refute ParamUtils.routable_callsign?(:w5isp)
    end
  end

  describe "to_float/1" do
    test "converts integers and numeric strings to floats" do
      assert ParamUtils.to_float(3) === 3.0
      assert ParamUtils.to_float("2.5") === 2.5
      assert ParamUtils.to_float(7.25) === 7.25
    end

    test "converts a Decimal" do
      assert ParamUtils.to_float(Decimal.new("1.5")) === 1.5
    end

    test "returns 0.0 for nil and non-numeric input" do
      assert ParamUtils.to_float(nil) === 0.0
      assert ParamUtils.to_float("abc") === 0.0
      assert ParamUtils.to_float(:atom) === 0.0
    end
  end

  describe "sanitize_path_string/1" do
    test "keeps allowed characters" do
      assert ParamUtils.sanitize_path_string("WIDE1-1,WIDE2-2*") == "WIDE1-1,WIDE2-2*"
    end

    test "strips disallowed characters" do
      assert ParamUtils.sanitize_path_string("A<script>B") == "AscriptB"
    end

    test "trims whitespace" do
      assert ParamUtils.sanitize_path_string("  ABC  ") == "ABC"
    end

    test "limits length" do
      long = String.duplicate("A", 300)
      assert byte_size(ParamUtils.sanitize_path_string(long)) == 200
    end

    test "returns empty for non-binary" do
      assert ParamUtils.sanitize_path_string(nil) == ""
    end
  end

  describe "property: parse_float_in_range never returns a value outside the range when input was valid" do
    property "result is always default or within [min, max]" do
      check all(
              value <- float(min: -1000.0, max: 1000.0),
              min <- float(min: -500.0, max: 0.0),
              max <- float(min: 0.0, max: 500.0),
              min < max
            ) do
        default = min
        result = ParamUtils.parse_float_in_range(to_string(value), default, min, max)
        # credo:disable-for-next-line Jump.CredoChecks.ConditionalAssertion
        assert result == default or (result >= min and result <= max)
        # parse_float_in_range returns default on parse failure or clamped value
      end
    end
  end

  describe "property: coordinate clamping never exceeds bounds" do
    property "safe_parse_coordinate(v, default, min, max) is always in [min, max]" do
      check all(
              v <- one_of([float(), integer()]),
              min <- float(min: -1000.0, max: 0.0),
              max <- float(min: 0.0, max: 1000.0),
              min < max
            ) do
        result = ParamUtils.safe_parse_coordinate(v, min, min, max)
        assert result >= min and result <= max
      end
    end
  end

  describe "property: clamp_zoom always returns an integer in [1, 20]" do
    property "clamp_zoom enforces invariants" do
      check all(zoom <- one_of([integer(), float(), string(:alphanumeric), constant(nil)])) do
        result = ParamUtils.clamp_zoom(zoom)
        assert is_integer(result)
        assert result >= 1 and result <= 20
      end
    end
  end

  describe "property: arbitrary printable input is sanitized and parsed safely" do
    property "parse_float_in_range never raises and returns default or in-range float" do
      check all(s <- string(:printable)) do
        result = ParamUtils.parse_float_in_range(s, 0.0, -90.0, 90.0)
        assert is_float(result)
        # credo:disable-for-next-line Jump.CredoChecks.ConditionalAssertion
        assert result == 0.0 or (result >= -90.0 and result <= 90.0)
      end
    end
  end
end
