defmodule Aprsme.BadPacketTest do
  use Aprsme.DataCase, async: true

  alias Aprsme.BadPacket

  describe "changeset/2" do
    test "valid changeset with all fields" do
      attrs = %{
        raw_packet: "N0CALL>APRS:>Test packet",
        error_message: "Invalid format",
        error_type: "parse_error",
        attempted_at: DateTime.utc_now()
      }

      changeset = BadPacket.changeset(%BadPacket{}, attrs)

      assert changeset.valid?
      assert get_change(changeset, :raw_packet) == attrs.raw_packet
      assert get_change(changeset, :error_message) == attrs.error_message
      assert get_change(changeset, :error_type) == attrs.error_type
      assert get_change(changeset, :attempted_at) == attrs.attempted_at
    end

    test "valid changeset with only required fields" do
      attrs = %{raw_packet: "N0CALL>APRS:>Test packet"}

      changeset = BadPacket.changeset(%BadPacket{}, attrs)

      assert changeset.valid?
      assert get_change(changeset, :raw_packet) == attrs.raw_packet
    end

    test "invalid changeset without raw_packet" do
      attrs = %{
        error_message: "Invalid format",
        error_type: "parse_error"
      }

      changeset = BadPacket.changeset(%BadPacket{}, attrs)

      refute changeset.valid?
      assert %{raw_packet: ["can't be blank"]} = errors_on(changeset)
    end

    test "invalid changeset with empty raw_packet" do
      attrs = %{raw_packet: ""}

      changeset = BadPacket.changeset(%BadPacket{}, attrs)

      refute changeset.valid?
      assert %{raw_packet: ["can't be blank"]} = errors_on(changeset)
    end

    test "invalid changeset with nil raw_packet" do
      attrs = %{raw_packet: nil}

      changeset = BadPacket.changeset(%BadPacket{}, attrs)

      refute changeset.valid?
      assert %{raw_packet: ["can't be blank"]} = errors_on(changeset)
    end

    test "truncates raw_packet to the max stored length" do
      long_raw = String.duplicate("A", 1000)

      changeset = BadPacket.changeset(%BadPacket{}, %{raw_packet: long_raw})

      assert changeset.valid?
      truncated = get_change(changeset, :raw_packet)
      assert String.length(truncated) == 512
      assert String.starts_with?(long_raw, truncated)
    end
  end
end
