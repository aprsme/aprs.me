defmodule Aprsme.GeometryTest do
  use Aprsme.DataCase, async: true

  alias Geo.PostGIS.Geometry

  describe "Geo.PostGIS.Geometry casting" do
    test "cast works with Point" do
      point = %Geo.Point{coordinates: {-96.7970, 32.7767}, srid: 4326}

      assert {:ok, ^point} = Geometry.cast(point)
    end

    test "cast works with coordinate tuple" do
      coords = {-96.7970, 32.7767}

      point = %Geo.Point{coordinates: coords, srid: 4326}
      assert {:ok, ^point} = Geometry.cast(point)
    end
  end
end
