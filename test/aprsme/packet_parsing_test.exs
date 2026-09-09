defmodule Aprsme.PacketParsingTest do
  use Aprsme.DataCase, async: true

  alias Aprsme.Packet

  describe "packet parsing for altitude and PHG" do
    test "extracts altitude and PHG data from packet" do
      raw_packet = "W5MRC-15>APN391,qAO,KG5JPL-1:!3317.02NN09634.37W#PHG5530 Collin Cty Wide Digi /A=000680"

      {:ok, parsed} = Aprs.parse(raw_packet)

      # Create attributes for packet
      attrs = %{
        sender: parsed[:sender],
        data_extended: parsed[:data_extended]
      }

      # Extract additional data (this is where altitude and PHG are parsed from comment)
      extracted_attrs = Packet.extract_additional_data(attrs, raw_packet)

      # Verify altitude was extracted
      assert extracted_attrs[:altitude] == 680.0

      # Verify PHG data was extracted into the data map
      # PHG5 = 25W (5^2)
      assert extracted_attrs.data["phg_power"] == 25
      # PHG x5x = 320 ft
      assert extracted_attrs.data["phg_height"] == 320
      # PHG xx3 = 3 dBi
      assert extracted_attrs.data["phg_gain"] == 3
      # PHG xxx0 = 0 degrees (not 360 for omni in our implementation)
      assert extracted_attrs.data["phg_directivity"] == 0

      # Verify comment has altitude and PHG removed
      assert extracted_attrs[:comment] == "Collin Cty Wide Digi"
    end
  end
end
