defmodule Aprsme.ConvertTest do
  use ExUnit.Case, async: true
  use ExUnitProperties

  alias Aprsme.Convert

  describe "f_to_c/1" do
    test "converts freezing point" do
      assert Convert.f_to_c(32) == 0.0
    end

    test "converts boiling point" do
      assert_in_delta Convert.f_to_c(212), 100.0, 0.0001
    end

    test "-40 is the same in both scales" do
      assert_in_delta Convert.f_to_c(-40), -40.0, 0.0001
    end

    property "is monotonic and linear in Fahrenheit" do
      check all(f <- float(min: -200.0, max: 300.0)) do
        assert_in_delta Convert.f_to_c(f), (f - 32) * 5 / 9, 0.0001
      end
    end
  end

  describe "mph_to_kph/1 and kph_to_mph/1" do
    test "converts known value" do
      assert_in_delta Convert.mph_to_kph(1), 1.60934, 0.0001
      assert_in_delta Convert.kph_to_mph(1), 0.6214, 0.001
    end

    test "zero stays zero" do
      assert Convert.mph_to_kph(0) == 0.0
      assert Convert.kph_to_mph(0) == 0.0
    end

    property "mph_to_kph and kph_to_mph are inverses" do
      check all(v <- float(min: 0.0, max: 1000.0)) do
        assert_in_delta Convert.kph_to_mph(Convert.mph_to_kph(v)), v, 0.0001
      end
    end
  end

  describe "inches_to_mm/1" do
    test "one inch is 25.4 mm" do
      assert Convert.inches_to_mm(1) == 25.4
    end

    test "zero stays zero" do
      assert Convert.inches_to_mm(0) == 0.0
    end

    property "scales linearly" do
      check all(v <- float(min: 0.0, max: 1000.0)) do
        assert_in_delta Convert.inches_to_mm(v), v * 25.4, 0.0001
      end
    end
  end
end
