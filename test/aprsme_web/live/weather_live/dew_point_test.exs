defmodule AprsmeWeb.WeatherLive.DewPointTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.WeatherLive.CallsignView

  describe "calc_dew_point/2" do
    test "dry air: 100 F at 20% RH is about 51.8 F" do
      assert_in_delta CallsignView.calc_dew_point(100, 20), 51.8, 1.0
    end

    test "moderate humidity: 86 F at 30% RH is about 51.0 F" do
      assert_in_delta CallsignView.calc_dew_point(86, 30), 51.0, 1.0
    end

    test "humid air stays close to the old linear rule: 70 F at 90% RH" do
      assert_in_delta CallsignView.calc_dew_point(70, 90), 67.0, 1.0
    end

    test "100% RH returns the temperature itself" do
      assert_in_delta CallsignView.calc_dew_point(75, 100), 75.0, 0.5
    end

    test "non-numeric and missing inputs return nil" do
      assert CallsignView.calc_dew_point(nil, 50) == nil
      assert CallsignView.calc_dew_point(70, nil) == nil
      assert CallsignView.calc_dew_point(70, 0) == nil
    end
  end
end
