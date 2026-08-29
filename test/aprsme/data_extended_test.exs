defmodule Aprsme.DataExtendedTest do
  use ExUnit.Case, async: true

  alias Aprsme.DataExtended

  # DataExtended is a passive embedded schema; its contract is the field set and
  # the defaults that Aprsme.Packet's `embeds_one(:data_extended, DataExtended)`
  # relies on when a packet row round-trips through the database.

  describe "embedded schema contract" do
    test "declares every field the packet embed depends on" do
      fields = DataExtended.__schema__(:fields)

      for field <- [
            :aprs_messaging,
            :comment,
            :data_type,
            :latitude,
            :longitude,
            :symbol_code,
            :symbol_table_id,
            :timestamp,
            :speed,
            :course,
            :has_position,
            :compressed,
            :dao,
            :position_ambiguity
          ] do
        assert field in fields, "expected #{inspect(field)} in the DataExtended embed"
      end
    end

    test "types coordinates as decimals so packet lat/lon survive the round trip" do
      assert DataExtended.__schema__(:type, :latitude) == :decimal
      assert DataExtended.__schema__(:type, :longitude) == :decimal
      assert DataExtended.__schema__(:type, :speed) == :float
      assert DataExtended.__schema__(:type, :course) == :integer
    end

    test "defaults the boolean and ambiguity flags rather than leaving them nil" do
      # Drive the assertion off the declared field list: every field the schema
      # declares must default to a non-nil flag value or to nil, never be missing.
      defaults = %DataExtended{}
      flag_defaults = %{aprs_messaging: false, has_position: false, compressed: false, position_ambiguity: 0}

      for field <- DataExtended.__schema__(:fields), field != :id do
        expected = Map.get(flag_defaults, field, nil)
        assert Map.fetch!(defaults, field) == expected, "unexpected default for #{inspect(field)}"
      end
    end
  end

  describe "embedded_load/3" do
    test "loads a stored JSON embed back into a typed struct" do
      loaded =
        Ecto.embedded_load(
          DataExtended,
          %{
            "aprs_messaging" => true,
            "comment" => "Test comment",
            "data_type" => "position",
            "latitude" => "40.0",
            "longitude" => "-74.0",
            "symbol_code" => "j",
            "symbol_table_id" => "/",
            "speed" => 12.5,
            "course" => 180,
            "has_position" => true,
            "position_ambiguity" => 2
          },
          :json
        )

      assert %DataExtended{} = loaded
      assert loaded.aprs_messaging == true
      assert loaded.comment == "Test comment"
      assert loaded.data_type == "position"
      assert Decimal.equal?(loaded.latitude, Decimal.new("40.0"))
      assert Decimal.equal?(loaded.longitude, Decimal.new("-74.0"))
      assert loaded.symbol_code == "j"
      assert loaded.symbol_table_id == "/"
      assert loaded.speed == 12.5
      assert loaded.course == 180
      assert loaded.has_position == true
      assert loaded.position_ambiguity == 2
    end

    test "applies declared defaults for keys absent from the stored embed" do
      loaded = Ecto.embedded_load(DataExtended, %{"comment" => "sparse"}, :json)
      declared_defaults = %DataExtended{}

      assert loaded.comment == "sparse"

      # Every field the schema declares, other than the one actually stored, must
      # come back as its declared default rather than nil.
      for field <- DataExtended.__schema__(:fields), field not in [:id, :comment] do
        assert Map.fetch!(loaded, field) == Map.fetch!(declared_defaults, field),
               "#{inspect(field)} did not fall back to its declared default"
      end
    end
  end
end
