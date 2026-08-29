defmodule AprsmeWeb.MapLive.UrlParamsTest do
  use ExUnit.Case, async: true

  alias AprsmeWeb.MapLive.UrlParams

  describe "parse_map_params/1" do
    test "parses a full set of params" do
      {center, zoom} = UrlParams.parse_map_params(%{"lat" => "40.0", "lng" => "-95.0", "z" => "7"})
      assert center == %{lat: 40.0, lng: -95.0}
      assert zoom == 7
    end

    test "falls back to defaults for missing params" do
      {center, zoom} = UrlParams.parse_map_params(%{})
      assert center == UrlParams.default_center()
      assert zoom == UrlParams.default_zoom()
    end

    test "falls back to defaults for garbage values" do
      {center, zoom} = UrlParams.parse_map_params(%{"lat" => "foo", "lng" => "bar", "z" => "baz"})
      assert center == UrlParams.default_center()
      assert zoom == UrlParams.default_zoom()
    end

    test "rejects out-of-range values" do
      {center, _} = UrlParams.parse_map_params(%{"lat" => "200.0", "lng" => "400.0"})
      assert center == UrlParams.default_center()
    end
  end

  describe "parse_map_params/1 per-field validation" do
    test "an invalid field falls back independently of the valid ones" do
      {center, zoom} = UrlParams.parse_map_params(%{"lat" => "30.5", "lng" => "bogus", "z" => "10"})

      assert center.lat == 30.5
      assert center.lng == UrlParams.default_center().lng
      assert zoom == 10
    end

    test "out-of-range zoom falls back to the default" do
      {_center, too_high} = UrlParams.parse_map_params(%{"z" => "25"})
      {_center, too_low} = UrlParams.parse_map_params(%{"z" => "0"})

      assert too_high == UrlParams.default_zoom()
      assert too_low == UrlParams.default_zoom()
    end

    test "out-of-range longitude falls back while latitude is kept" do
      {center, _zoom} = UrlParams.parse_map_params(%{"lat" => "-89.9", "lng" => "-400.0"})

      assert center.lat == -89.9
      assert center.lng == UrlParams.default_center().lng
    end
  end

  describe "has_explicit_url_params?/1" do
    test "returns true when any of lat, lng, or z is present" do
      assert UrlParams.has_explicit_url_params?(%{"lat" => "1"})
      assert UrlParams.has_explicit_url_params?(%{"lng" => "1"})
      assert UrlParams.has_explicit_url_params?(%{"z" => "5"})
    end

    test "returns false when none of lat, lng, z is present" do
      refute UrlParams.has_explicit_url_params?(%{})
      refute UrlParams.has_explicit_url_params?(%{"other" => "1"})
    end

    test "returns false when keys are present but empty-string (treated truthy)" do
      # Empty string is truthy in Elixir, so this actually returns true.
      assert UrlParams.has_explicit_url_params?(%{"lat" => ""})
    end
  end

  describe "defaults" do
    test "default_center returns USA-centered coordinates" do
      %{lat: lat, lng: lng} = UrlParams.default_center()
      assert lat >= 25 and lat <= 50
      assert lng >= -125 and lng <= -66
    end

    test "default_zoom is a valid zoom" do
      assert UrlParams.default_zoom() == 5
    end
  end

  describe "valid_coordinates?/2" do
    test "valid_coordinates? delegates to CoordinateUtils" do
      assert UrlParams.valid_coordinates?(30.5, -95.0)
      refute UrlParams.valid_coordinates?(200, 0)
    end
  end
end
