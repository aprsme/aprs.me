defmodule Aprsme.EncodingTest do
  use ExUnit.Case, async: true

  alias Aprsme.Encoding

  describe "sanitize_string/1 fast-path for clean strings" do
    test "returns clean ASCII string unchanged" do
      input = "VALID1>APRS,WIDE1-1:Test packet"
      assert Encoding.sanitize_string(input) == input
    end

    test "returns clean ASCII string with allowed whitespace unchanged" do
      input = "Hello\tWorld\nNew line\r\nCRLF"
      result = Encoding.sanitize_string(input)
      assert result == input
    end

    test "still cleans strings with control characters" do
      # String with null byte (control character that should be removed)
      input = "Hello\x00World"
      result = Encoding.sanitize_string(input)
      assert result == "HelloWorld"
    end

    test "still cleans strings with DEL character" do
      input = "Hello\x7FWorld"
      result = Encoding.sanitize_string(input)
      assert result == "HelloWorld"
    end

    test "handles empty string" do
      assert Encoding.sanitize_string("") == ""
    end

    test "handles non-binary input" do
      assert Encoding.sanitize_string(nil) == ""
      assert Encoding.sanitize_string(123) == ""
    end

    test "handles valid UTF-8 multi-byte characters" do
      input = "Café résumé"
      result = Encoding.sanitize_string(input)
      assert String.valid?(result)
      assert String.contains?(result, "Caf")
    end

    test "handles latin1 encoded binary" do
      # Latin1 bytes for accented characters (>= 160, valid Latin1 printable)
      invalid_binary = <<85, 78, 73, 211, 78, 32, 80, 65, 78, 65, 77, 69, 209, 65>>
      result = Encoding.sanitize_string(invalid_binary)
      assert String.valid?(result)
      # 211 = Ó, 209 = Ñ — both above 159, so they convert to real characters
      assert result == "UNIÓN PANAMEÑA"
    end
  end

  describe "sanitize_string/1 strings made only of control characters" do
    test "strips a lone low control character" do
      assert Encoding.sanitize_string(<<1>>) == ""
    end

    test "strips a lone DEL character" do
      assert Encoding.sanitize_string(<<127>>) == ""
    end

    test "strips a lone C1 control character encoded as UTF-8" do
      assert Encoding.sanitize_string("\u0090") == ""
    end

    test "keeps tilde, the last printable ASCII character" do
      assert Encoding.sanitize_string("~") == "~"
    end
  end

  describe "sanitize_string/1 C1 control range (128-159)" do
    test "latin1 bytes 128-159 become replacement characters instead of being silently deleted" do
      input = <<72, 101, 108, 108, 111, 130>>
      result = Encoding.sanitize_string(input)
      assert String.valid?(result)
      assert String.contains?(result, "\uFFFD")
    end

    test "latin1 byte 128 becomes replacement character" do
      input = <<65, 128, 66>>
      result = Encoding.sanitize_string(input)
      assert String.valid?(result)
      assert result == "A\uFFFDB"
    end

    test "latin1 byte 159 becomes replacement character" do
      input = <<65, 159, 66>>
      result = Encoding.sanitize_string(input)
      assert String.valid?(result)
      assert result == "A\uFFFDB"
    end

    test "latin1 bytes above 159 still convert to proper characters" do
      input = <<67, 97, 102, 233>>
      result = Encoding.sanitize_string(input)
      assert String.valid?(result)
      assert result == "Café"
    end
  end

  describe "valid_codepoint? branches via the slow grapheme path" do
    test "tab byte (9) survives sanitization in mixed-content strings" do
      # 9 (tab) + 130 (C1 control) forces the slow path; tab survives.
      input = <<72, 9, 130, 73>>
      result = Encoding.sanitize_string(input)
      assert String.valid?(result)
      assert String.contains?(result, "\t")
    end

    test "newline byte (10) survives sanitization in mixed-content strings" do
      input = <<72, 10, 130, 73>>
      result = Encoding.sanitize_string(input)
      assert String.valid?(result)
      assert String.contains?(result, "\n")
    end

    test "carriage return byte (13) survives sanitization in mixed-content strings" do
      input = <<72, 13, 130, 73>>
      result = Encoding.sanitize_string(input)
      assert String.valid?(result)
      assert String.contains?(result, "\r")
    end

    test "other C0 control bytes are stripped in slow path" do
      # Byte 1 is a C0 control + byte 130 to trigger slow path.
      input = <<72, 1, 130, 73>>
      result = Encoding.sanitize_string(input)
      assert String.valid?(result)
      refute String.contains?(result, <<1>>)
    end
  end

  describe "to_float_safe/1" do
    test "parses valid numeric string" do
      assert Encoding.to_float_safe("3.14") == {:ok, 3.14}
      assert Encoding.to_float_safe("42") == {:ok, 42.0}
    end

    test "trims whitespace" do
      assert Encoding.to_float_safe("  3.14  ") == {:ok, 3.14}
    end

    test "truncates strings longer than 30 characters" do
      # "1.0" padded with trailing zeros — valid after truncation
      long = "1." <> String.duplicate("0", 40)
      assert Encoding.to_float_safe(long) == {:ok, 1.0}
    end

    test "returns nil for out-of-range float" do
      assert is_nil(Encoding.to_float_safe("9.1e15"))
      assert is_nil(Encoding.to_float_safe("-9.1e15"))
    end

    test "returns nil at exactly the lower and upper bounds" do
      assert is_nil(Encoding.to_float_safe("-9000000000000000.0"))
      assert is_nil(Encoding.to_float_safe("9000000000000000.0"))
    end

    test "returns value just inside the bounds" do
      assert {:ok, -8_999_999_999_999_998.0} = Encoding.to_float_safe("-8999999999999998.0")
      assert {:ok, 8_999_999_999_999_998.0} = Encoding.to_float_safe("8999999999999998.0")
    end

    test "returns value for in-range float" do
      assert {:ok, f} = Encoding.to_float_safe("1000000.0")
      assert f == 1_000_000.0
    end

    test "returns nil for invalid string" do
      assert is_nil(Encoding.to_float_safe("abc"))
      assert is_nil(Encoding.to_float_safe(""))
    end

    test "returns nil for non-binary input" do
      assert is_nil(Encoding.to_float_safe(nil))
      assert is_nil(Encoding.to_float_safe(123))
      assert is_nil(Encoding.to_float_safe(:atom))
    end

    test "handles scientific notation" do
      assert {:ok, f} = Encoding.to_float_safe("1.5e3")
      assert f == 1500.0
    end

    test "handles zero" do
      assert Encoding.to_float_safe("0") == {:ok, 0.0}
      assert Encoding.to_float_safe("0.0") == {:ok, 0.0}
    end
  end

  describe "strip_mice_telemetry/1" do
    test "removes Mic-E telemetry prefix from comment" do
      assert Encoding.strip_mice_telemetry("!w>`!Clb=6.4m/s t=-66.7C") == "Clb=6.4m/s t=-66.7C"
      assert Encoding.strip_mice_telemetry("!w_'!Clb=4.6m/s t=-3.8C") == "Clb=4.6m/s t=-3.8C"
      assert Encoding.strip_mice_telemetry("!w_P!Clb=4.8m/s t=-65.7C") == "Clb=4.8m/s t=-65.7C"
      assert Encoding.strip_mice_telemetry("!w;i!Clb=2.5m/s t=-66.4C") == "Clb=2.5m/s t=-66.4C"
      assert Encoding.strip_mice_telemetry("!w;D!Clb=2.8m/s t=-65.3C") == "Clb=2.8m/s t=-65.3C"
    end

    test "removes multiple consecutive Mic-E telemetry sequences" do
      assert Encoding.strip_mice_telemetry("!w>`!!abc!Normal comment") == "Normal comment"
    end

    test "does not remove exclamation marks from middle of comment" do
      assert Encoding.strip_mice_telemetry("Normal! comment!") == "Normal! comment!"
    end

    test "leaves normal comments unchanged" do
      assert Encoding.strip_mice_telemetry("Normal comment") == "Normal comment"
      assert Encoding.strip_mice_telemetry("Hello World") == "Hello World"
      assert Encoding.strip_mice_telemetry("") == ""
    end

    test "handles nil input" do
      assert Encoding.strip_mice_telemetry(nil) == nil
    end

    test "handles non-binary input" do
      assert Encoding.strip_mice_telemetry(123) == 123
    end
  end
end
