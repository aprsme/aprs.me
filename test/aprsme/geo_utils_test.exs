defmodule Aprsme.GeoUtilsTest do
  use ExUnit.Case, async: true
  use ExUnitProperties

  alias Aprsme.GeoUtils

  doctest GeoUtils

  describe "bogus_position?/2" do
    test "flags the D-STAR/Fusion no-GPS-fix default position" do
      assert GeoUtils.bogus_position?(50.0, -3.0)
    end

    test "flags null island" do
      assert GeoUtils.bogus_position?(0.0, 0.0)
    end

    test "accepts Decimal coordinates" do
      assert GeoUtils.bogus_position?(Decimal.new("50.0"), Decimal.new("-3.0"))
    end

    test "does not flag real positions, even nearby ones" do
      refute GeoUtils.bogus_position?(50.001, -3.001)
      refute GeoUtils.bogus_position?(33.17, -96.49)
      refute GeoUtils.bogus_position?(0.0, -3.0)
      refute GeoUtils.bogus_position?(50.0, 0.0)
    end

    test "honors additional positions from application config" do
      on_exit(fn -> Application.delete_env(:aprsme, :bogus_positions) end)

      Application.put_env(:aprsme, :bogus_positions, [{50.0, -3.0}, {0.0, 0.0}, {36.0, 138.0}])

      assert GeoUtils.bogus_position?(36.0, 138.0)
      assert GeoUtils.bogus_position?(50.0, -3.0)
    end
  end

  describe "bogus_position?/2 with unusable coordinates" do
    test "is false when the latitude is not a number" do
      refute GeoUtils.bogus_position?(nil, 0.0)
    end

    test "is false when the longitude is not a number" do
      refute GeoUtils.bogus_position?(0.0, nil)
    end
  end

  describe "haversine_distance/4" do
    test "calculates zero distance for same point" do
      assert GeoUtils.haversine_distance(33.16961, -96.4921, 33.16961, -96.4921) == 0.0
    end

    test "calculates small distances accurately" do
      # About 1.1 meters north
      distance = GeoUtils.haversine_distance(33.16961, -96.4921, 33.16962, -96.4921)
      assert_in_delta distance, 1.11, 0.1
    end

    test "calculates GPS drift-like distances" do
      # Typical GPS drift of ~5 meters
      distance = GeoUtils.haversine_distance(33.16961, -96.4921, 33.169655, -96.4921)
      assert_in_delta distance, 5.0, 0.5
    end

    test "calculates larger distances" do
      # About 100 meters
      distance = GeoUtils.haversine_distance(33.16961, -96.4921, 33.17061, -96.4921)
      assert_in_delta distance, 111.2, 1.0
    end

    test "handles nil inputs" do
      assert GeoUtils.haversine_distance(nil, -96.4921, 33.16962, -96.4921) == nil
      assert GeoUtils.haversine_distance(33.16961, nil, 33.16962, -96.4921) == nil
      assert GeoUtils.haversine_distance(33.16961, -96.4921, nil, -96.4921) == nil
      assert GeoUtils.haversine_distance(33.16961, -96.4921, 33.16962, nil) == nil
    end

    test "handles non-numeric inputs" do
      assert GeoUtils.haversine_distance("33.16961", -96.4921, 33.16962, -96.4921) == nil
      assert GeoUtils.haversine_distance(33.16961, "invalid", 33.16962, -96.4921) == nil
    end
  end

  describe "significant_movement?/5" do
    test "returns false for no movement" do
      refute GeoUtils.significant_movement?(33.16961, -96.4921, 33.16961, -96.4921)
    end

    test "returns false for GPS drift under default threshold" do
      # About 5 meters - typical GPS drift
      refute GeoUtils.significant_movement?(33.16961, -96.4921, 33.169655, -96.4921)
    end

    test "returns true for movement over default threshold" do
      # About 55 meters movement (over 50m default threshold)
      assert GeoUtils.significant_movement?(33.16961, -96.4921, 33.1701, -96.4921)
    end

    test "respects custom threshold" do
      # About 5 meters movement
      lat1 = 33.16961
      lon1 = -96.4921
      lat2 = 33.169655
      lon2 = -96.4921

      # With 3 meter threshold, should be significant
      assert GeoUtils.significant_movement?(lat1, lon1, lat2, lon2, 3)

      # With 10 meter threshold (default), should not be significant
      refute GeoUtils.significant_movement?(lat1, lon1, lat2, lon2, 10)

      # With 20 meter threshold, definitely not significant
      refute GeoUtils.significant_movement?(lat1, lon1, lat2, lon2, 20)
    end

    test "handles nil inputs" do
      refute GeoUtils.significant_movement?(nil, -96.4921, 33.16962, -96.4921)
      refute GeoUtils.significant_movement?(33.16961, nil, 33.16962, -96.4921)
      refute GeoUtils.significant_movement?(33.16961, -96.4921, nil, -96.4921)
      refute GeoUtils.significant_movement?(33.16961, -96.4921, 33.16962, nil)
    end
  end

  describe "significant_movement?/5 at the threshold" do
    test "is false when the distance equals the threshold" do
      refute GeoUtils.significant_movement?(33.0, -96.0, 33.0, -96.0, 0)
    end
  end

  describe "radius_envelope/3 exact box" do
    test "returns a symmetric box around the centre when it stays inside the longitude range" do
      {west, south, east, north} = GeoUtils.radius_envelope(0.0, 10.0, 11_000)

      # 11_000 m / 110_000 m per degree = 0.1 degree of latitude.
      assert_in_delta south, -0.1, 1.0e-9
      assert_in_delta north, 0.1, 1.0e-9
      assert_in_delta west, 10.0 - 0.1 / :math.cos(0.1 * :math.pi() / 180), 1.0e-9
      assert_in_delta east, 10.0 + 0.1 / :math.cos(0.1 * :math.pi() / 180), 1.0e-9
    end

    test "rejects a non-numeric latitude" do
      assert_raise FunctionClauseError, ~r/radius_envelope\/3/, fn ->
        GeoUtils.radius_envelope(unset(), 0.0, 1_000)
      end
    end

    test "rejects a non-numeric longitude" do
      assert_raise FunctionClauseError, ~r/radius_envelope\/3/, fn ->
        GeoUtils.radius_envelope(0.0, unset(), 1_000)
      end
    end

    test "rejects a non-numeric radius" do
      assert_raise FunctionClauseError, ~r/radius_envelope\/3/, fn ->
        GeoUtils.radius_envelope(0.0, 0.0, unset())
      end
    end
  end

  describe "radius_envelope/3" do
    test "brackets the centre point" do
      {west, south, east, north} = GeoUtils.radius_envelope(33.0, -96.0, 50_000)

      assert west < -96.0
      assert east > -96.0
      assert south < 33.0
      assert north > 33.0
    end

    test "widens longitude faster than latitude away from the equator" do
      {west, south, east, north} = GeoUtils.radius_envelope(60.0, 0.0, 50_000)

      assert east - west > north - south
    end

    test "clamps latitude at the poles" do
      {west, south, east, north} = GeoUtils.radius_envelope(89.9, 10.0, 100_000)

      assert north == 90.0
      assert south > 88.0
      # Every meridian is within the circle once the box touches the pole.
      assert {west, east} == {-180.0, 180.0}
    end

    test "returns the full longitude range when the box would cross the antimeridian" do
      assert {-180.0, _, 180.0, _} = GeoUtils.radius_envelope(0.0, 179.99, 10_000)
      assert {-180.0, _, 180.0, _} = GeoUtils.radius_envelope(0.0, -179.99, 10_000)
    end

    test "returns the full longitude range when the radius spans more than a hemisphere" do
      assert {-180.0, _, 180.0, _} = GeoUtils.radius_envelope(0.0, 0.0, 25_000_000)
    end
  end

  describe "property: radius_envelope" do
    # The envelope is only sound as an `ST_DWithin` prefilter if it is a strict
    # superset of the geodesic circle. Both edges of the box must therefore sit
    # at least `radius` away from the centre.
    property "every edge is at least the radius away from the centre" do
      check all(
              lat <- float(min: -80.0, max: 80.0),
              lon <- float(min: -150.0, max: 150.0),
              radius <- integer(1_000..200_000)
            ) do
        {west, south, east, north} = GeoUtils.radius_envelope(lat, lon, radius)

        assert GeoUtils.haversine_distance(lat, lon, north, lon) >= radius
        assert GeoUtils.haversine_distance(lat, lon, south, lon) >= radius
        assert GeoUtils.haversine_distance(lat, lon, lat, east) >= radius
        assert GeoUtils.haversine_distance(lat, lon, lat, west) >= radius
      end
    end
  end

  describe "property: haversine_distance" do
    property "is always non-negative for numeric inputs" do
      check all(
              lat1 <- float(min: -89.0, max: 89.0),
              lon1 <- float(min: -179.0, max: 179.0),
              lat2 <- float(min: -89.0, max: 89.0),
              lon2 <- float(min: -179.0, max: 179.0)
            ) do
        assert GeoUtils.haversine_distance(lat1, lon1, lat2, lon2) >= 0
      end
    end

    property "is symmetric: d(a,b) == d(b,a)" do
      check all(
              lat1 <- float(min: -89.0, max: 89.0),
              lon1 <- float(min: -179.0, max: 179.0),
              lat2 <- float(min: -89.0, max: 89.0),
              lon2 <- float(min: -179.0, max: 179.0)
            ) do
        a = GeoUtils.haversine_distance(lat1, lon1, lat2, lon2)
        b = GeoUtils.haversine_distance(lat2, lon2, lat1, lon1)
        assert_in_delta a, b, 0.01
      end
    end

    property "d(p, p) == 0" do
      check all(
              lat <- float(min: -89.0, max: 89.0),
              lon <- float(min: -179.0, max: 179.0)
            ) do
        assert GeoUtils.haversine_distance(lat, lon, lat, lon) == 0.0
      end
    end
  end

  describe "property: significant_movement?" do
    property "agrees with the haversine + threshold check" do
      check all(
              lat1 <- float(min: -89.0, max: 89.0),
              lon1 <- float(min: -179.0, max: 179.0),
              lat2 <- float(min: -89.0, max: 89.0),
              lon2 <- float(min: -179.0, max: 179.0),
              threshold <- integer(1..1000)
            ) do
        d = GeoUtils.haversine_distance(lat1, lon1, lat2, lon2)
        assert GeoUtils.significant_movement?(lat1, lon1, lat2, lon2, threshold) == d > threshold
      end
    end
  end

  # A value the type checker cannot prove is nil, for exercising guard clauses with bad input.
  defp unset, do: Process.get(:__never_set__)
end
