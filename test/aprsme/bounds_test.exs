defmodule Aprsme.BoundsTest do
  use ExUnit.Case, async: true

  alias Aprsme.Bounds

  describe "Aprsme.Bounds.normalize_longitude/1" do
    test "leaves an in-range longitude bit-for-bit unchanged" do
      assert Bounds.normalize_longitude(-96.7) == -96.7
    end

    test "maps -180.0 to -180.0 and 180.0 to -180.0" do
      assert Bounds.normalize_longitude(-180.0) == -180.0
      assert Bounds.normalize_longitude(180.0) == -180.0
    end

    test "wraps values beyond 180 and below -180" do
      assert Bounds.normalize_longitude(190.0) == -170.0
      assert Bounds.normalize_longitude(-190.0) == 170.0
    end
  end

  describe "Aprsme.Bounds.area/1" do
    test "multiplies latitude and longitude spans" do
      assert Bounds.area(%{north: 50.0, south: 40.0, east: 10.0, west: 0.0}) == 100.0
    end

    test "adds 360 to the longitude span when the viewport crosses the date line" do
      assert Bounds.area(%{north: 10.0, south: 0.0, east: -170.0, west: 170.0}) == 200.0
    end

    test "returns 0.0 when north is not a number" do
      assert Bounds.area(%{north: "x", south: 0.0, east: 10.0, west: 0.0}) == 0.0
    end

    test "returns 0.0 when south is not a number" do
      assert Bounds.area(%{north: 10.0, south: "x", east: 10.0, west: 0.0}) == 0.0
    end

    test "returns 0.0 when east is not a number" do
      assert Bounds.area(%{north: 10.0, south: 0.0, east: "x", west: 0.0}) == 0.0
    end

    test "returns 0.0 when west is not a number" do
      assert Bounds.area(%{north: 10.0, south: 0.0, east: 10.0, west: "x"}) == 0.0
    end

    test "returns 0.0 for non-map input" do
      assert Bounds.area(nil) == 0.0
    end
  end

  describe "Aprsme.Bounds.grid_cells/1" do
    test "multiplies latitude and longitude cell spans" do
      assert Bounds.grid_cells(%{north: 50.0, south: 40.0, east: 10.0, west: 0.0}) == 100
    end

    test "counts zero cells when west equals east" do
      assert Bounds.grid_cells(%{north: 50.0, south: 40.0, east: 10.0, west: 10.0}) == 0
    end

    test "counts both sides of the date line when west is greater than east" do
      assert Bounds.grid_cells(%{north: 10.0, south: 0.0, east: -170.0, west: 170.0}) == 200
    end

    test "measures the whole globe as the max grid cells" do
      globe = %{north: 90.0, south: -90.0, east: 180.0, west: -180.0}

      assert Bounds.grid_cells(globe) == Bounds.max_grid_cells()
    end
  end

  describe "Aprsme.Bounds.point_in_bounds?/3" do
    @bounds %{north: 50.0, south: 40.0, east: 10.0, west: 0.0}

    test "includes a point exactly on the south edge" do
      assert Bounds.point_in_bounds?(40.0, 5.0, @bounds)
    end

    test "includes a point exactly on the north edge" do
      assert Bounds.point_in_bounds?(50.0, 5.0, @bounds)
    end

    test "excludes a point just below the south edge" do
      refute Bounds.point_in_bounds?(39.999, 5.0, @bounds)
    end

    test "rejects a non-numeric longitude even when the bounds cross the date line" do
      wrapped = %{north: 50.0, south: 40.0, east: -170.0, west: 170.0}

      refute Bounds.point_in_bounds?(45.0, "x", wrapped)
    end

    test "rejects a non-numeric latitude even when the bounds are non-numeric too" do
      refute Bounds.point_in_bounds?("45", 5.0, %{north: "90", south: "0", east: 10.0, west: 0.0})
    end

    test "honors the date line wrap on both sides" do
      wrapped = %{north: 50.0, south: 40.0, east: -170.0, west: 170.0}

      assert Bounds.point_in_bounds?(45.0, 175.0, wrapped)
      assert Bounds.point_in_bounds?(45.0, -175.0, wrapped)
      refute Bounds.point_in_bounds?(45.0, 0.0, wrapped)
    end
  end

  describe "Aprsme.Bounds.validate/2 with a :max_grid_cells cap" do
    @wide %{north: 50.0, south: 0.0, east: 100.0, west: 0.0}

    test "rejects a viewport over an integer cap" do
      assert Bounds.validate(@wide, max_grid_cells: 100) == {:error, :area_too_large}
    end

    test "accepts a viewport at exactly the cap" do
      assert {:ok, _} = Bounds.validate(@wide, max_grid_cells: 5000)
    end

    test "ignores a zero cap" do
      assert {:ok, _} = Bounds.validate(@wide, max_grid_cells: 0)
    end

    test "ignores a negative cap" do
      assert {:ok, _} = Bounds.validate(@wide, max_grid_cells: -1)
    end

    test "ignores a non-integer cap" do
      assert {:ok, _} = Bounds.validate(@wide, max_grid_cells: 5.5)
    end

    test "true applies the SpatialPubSub cap" do
      globe = %{north: 90.0, south: -90.0, east: 180.0, west: -180.0}

      assert {:ok, _} = Bounds.validate(globe, max_grid_cells: true)
    end
  end

  describe "Aprsme.Bounds.coerce/1" do
    test "converts integers to floats" do
      assert Bounds.coerce(5) == {:ok, 5.0}
    end

    test "passes floats through" do
      assert Bounds.coerce(-12.5) == {:ok, -12.5}
    end

    test "parses fully numeric strings" do
      assert Bounds.coerce("12.5") == {:ok, 12.5}
    end

    test "rejects partially numeric strings" do
      assert Bounds.coerce("12.5abc") == :error
    end

    test "rejects the empty string" do
      assert Bounds.coerce("") == :error
    end

    test "rejects nil and atoms" do
      assert Bounds.coerce(nil) == :error
      assert Bounds.coerce(:north) == :error
    end
  end

  describe "Aprsme.Bounds.clamp_coordinate/3" do
    test "keeps a value inside the range, coerced to a float" do
      assert Bounds.clamp_coordinate("5", 0, 10) == 5.0
    end

    test "clamps a value above the upper bound" do
      assert Bounds.clamp_coordinate(15, 0, 10) == 10.0
    end

    test "clamps a value below the lower bound" do
      assert Bounds.clamp_coordinate(-5, 0, 10) == 0.0
    end

    test "collapses unusable input to 0.0" do
      assert Bounds.clamp_coordinate(nil, 5, 10) == 0.0
    end
  end

  describe "Aprsme.Bounds.validate/2 input shape" do
    test "rejects non-map input" do
      assert Bounds.validate("bounds") == {:error, :invalid_bounds}
    end

    test "accepts atom keys and returns floats" do
      assert Bounds.validate(%{north: 50, south: 40, east: 10, west: 0}) ==
               {:ok, %{north: 50.0, south: 40.0, east: 10.0, west: 0.0}}
    end

    test "accepts string keys with numeric strings" do
      assert Bounds.validate(%{"north" => "50", "south" => "40", "east" => "10", "west" => "0"}) ==
               {:ok, %{north: 50.0, south: 40.0, east: 10.0, west: 0.0}}
    end

    test "atom key wins over the string key" do
      bounds = %{:north => 50.0, "north" => 80.0, :south => 40.0, :east => 10.0, :west => 0.0}

      assert {:ok, %{north: 50.0}} = Bounds.validate(bounds)
    end

    test "reports a missing key as non_numeric" do
      assert Bounds.validate(%{north: 50.0, south: 40.0, east: 10.0}) == {:error, :non_numeric}
    end

    test "reports a non-numeric value as non_numeric" do
      assert Bounds.validate(%{north: "abc", south: 40.0, east: 10.0, west: 0.0}) == {:error, :non_numeric}
    end
  end

  describe "Aprsme.Bounds.validate/2 latitudes" do
    test "rejects north above 90" do
      assert Bounds.validate(%{north: 91.0, south: 0.0, east: 10.0, west: 0.0}) == {:error, :latitude_out_of_range}
    end

    test "rejects south below -90" do
      assert Bounds.validate(%{north: 0.0, south: -91.0, east: 10.0, west: 0.0}) == {:error, :latitude_out_of_range}
    end

    test "rejects north below -90" do
      assert Bounds.validate(%{north: -91.0, south: -92.0, east: 10.0, west: 0.0}) == {:error, :latitude_out_of_range}
    end

    test "accepts latitudes exactly at -90 and 90" do
      assert {:ok, %{north: 90.0, south: -90.0}} = Bounds.validate(%{north: 90.0, south: -90.0, east: 10.0, west: 0.0})
    end

    test "rejects south greater than north" do
      assert Bounds.validate(%{north: 10.0, south: 20.0, east: 10.0, west: 0.0}) == {:error, :inverted}
    end

    test "accepts south equal to north" do
      assert {:ok, %{north: 10.0, south: 10.0}} = Bounds.validate(%{north: 10.0, south: 10.0, east: 10.0, west: 0.0})
    end
  end

  describe "Aprsme.Bounds.validate/2 with the :web policy" do
    test "wraps longitudes into [-180, 180)" do
      assert {:ok, %{east: -170.0, west: 100.0}} =
               Bounds.validate(%{north: 10.0, south: 0.0, east: 190.0, west: 100.0})
    end

    test "keeps a span under 360 degrees" do
      assert {:ok, %{east: 170.0, west: 171.0}} =
               Bounds.validate(%{north: 10.0, south: 0.0, east: 170.0, west: -189.0})
    end

    test "collapses a span of exactly 360 degrees to the whole world" do
      assert {:ok, %{east: 180.0, west: -180.0}} =
               Bounds.validate(%{north: 10.0, south: 0.0, east: 180.0, west: -180.0})
    end

    test "collapses a span over 360 degrees to the whole world" do
      assert {:ok, %{east: 180.0, west: -180.0}} =
               Bounds.validate(%{north: 10.0, south: 0.0, east: 300.0, west: -100.0})
    end
  end

  describe "Aprsme.Bounds.validate/2 with the :strict policy" do
    test "accepts longitudes exactly at -180 and 180" do
      assert Bounds.validate(%{north: 10.0, south: 0.0, east: 180.0, west: -180.0}, policy: :strict) ==
               {:ok, %{north: 10.0, south: 0.0, east: 180.0, west: -180.0}}
    end

    test "accepts mid-range longitudes" do
      assert {:ok, %{east: 10.0, west: -10.0}} =
               Bounds.validate(%{north: 10.0, south: 0.0, east: 10.0, west: -10.0}, policy: :strict)
    end

    test "rejects east above 180" do
      assert Bounds.validate(%{north: 10.0, south: 0.0, east: 190.0, west: 0.0}, policy: :strict) ==
               {:error, :longitude_out_of_range}
    end

    test "rejects west below -180" do
      assert Bounds.validate(%{north: 10.0, south: 0.0, east: 0.0, west: -190.0}, policy: :strict) ==
               {:error, :longitude_out_of_range}
    end

    test "rejects east below -180" do
      assert Bounds.validate(%{north: 10.0, south: 0.0, east: -190.0, west: -195.0}, policy: :strict) ==
               {:error, :longitude_out_of_range}
    end

    test "rejects west above 180" do
      assert Bounds.validate(%{north: 10.0, south: 0.0, east: 0.0, west: 190.0}, policy: :strict) ==
               {:error, :longitude_out_of_range}
    end
  end

  describe "Aprsme.Bounds.validate/2 with a :max_area cap" do
    test "accepts an area exactly at the cap" do
      assert {:ok, _} = Bounds.validate(%{north: 10.0, south: 0.0, east: 10.0, west: 0.0}, max_area: 100.0)
    end

    test "rejects an area above the cap" do
      assert Bounds.validate(%{north: 10.0, south: 0.0, east: 10.0, west: 0.0}, max_area: 99.0) ==
               {:error, :area_too_large}
    end

    test "ignores a non-numeric cap" do
      assert {:ok, _} = Bounds.validate(%{north: 10.0, south: 0.0, east: 10.0, west: 0.0}, max_area: :any)
    end
  end
end
