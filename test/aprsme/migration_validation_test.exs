defmodule Aprsme.MigrationValidationTest do
  # async: false — creates and drops real packets partitions and asserts on table-wide
  # counts, so it needs the schema to itself.
  use Aprsme.DataCase, async: false

  @moduletag :migration

  setup do
    # Ensure counters row exists
    Repo.query!("""
    INSERT INTO packet_counters (counter_type, count, inserted_at, updated_at)
    VALUES ('total_packets', 0, NOW(), NOW())
    ON CONFLICT (counter_type) DO NOTHING
    """)

    # Ensure partitions (and their child GiST indexes) exist so the
    # pg_inherits child-index assertion is not order-dependent on prior
    # partition-dropping tests.
    for offset <- 0..2, do: create_partition!(Date.add(Date.utc_today(), offset))

    :ok
  end

  # ── 1. Geometry index (idx_packets_location) on partitions ──────────────

  describe "geometry index (idx_packets_location)" do
    test "parent table has the GiST index" do
      {:ok, %{rows: rows}} =
        Repo.query("""
        SELECT indexname
        FROM pg_indexes
        WHERE tablename = 'packets'
          AND schemaname = 'public'
          AND indexname = 'idx_packets_location'
        """)

      assert length(rows) == 1
      assert [["idx_packets_location"]] = rows
    end

    test "index is valid (indisvalid = true) on parent" do
      {:ok, %{rows: rows}} =
        Repo.query("""
        SELECT indisvalid
        FROM pg_index
        WHERE indexrelid = 'idx_packets_location'::regclass
        """)

      assert [[true]] = rows
    end

    test "parent index has child partition indexes attached via pg_inherits" do
      # The parent GiST index should have child entries in pg_inherits
      # linking it to per-partition index relations.
      {:ok, %{rows: inherited}} =
        Repo.query("""
        SELECT inhrelid::regclass::text
        FROM pg_inherits
        WHERE inhparent = 'idx_packets_location'::regclass
        """)

      # At least one child partition index must be attached
      assert inherited != []

      # Each inherited index name ends with _location_idx (Postgres auto-named)
      # or _location_gist_idx (from migration build_and_attach).
      child_names = List.flatten(inherited)

      assert Enum.any?(child_names, fn name ->
               String.ends_with?(name, "_location_idx") or String.ends_with?(name, "_location_gist_idx")
             end)
    end

    test "idx_packets_location is a GiST index on location column" do
      # Verify the index uses GiST access method on the location column
      {:ok, %{rows: [[am_name]]}} =
        Repo.query("""
        SELECT am.amname
        FROM pg_index i
        JOIN pg_class c ON c.oid = i.indexrelid
        JOIN pg_am am ON am.oid = c.relam
        WHERE i.indexrelid = 'idx_packets_location'::regclass
        """)

      assert am_name == "gist"
    end
  end

  # ── 1b. Index diet (PacketIndexDiet migration) ──────────────────────────

  @dropped_indexes ~w[
    idx_packets_base_callsign_pattern idx_packets_base_callsign_trgm idx_packets_data_gin
    idx_packets_datatype_sender_time idx_packets_device_identifier idx_packets_device_received
    idx_packets_digipeater idx_packets_has_weather idx_packets_has_weather_time
    idx_packets_location_geography idx_packets_path_pattern idx_packets_path_trgm
    idx_packets_position_time idx_packets_positioned idx_packets_received_desc
    idx_packets_region idx_packets_region_data_type idx_packets_region_position
    idx_packets_region_position_time idx_packets_region_received idx_packets_sender_position
    idx_packets_sender_received idx_packets_sender_trgm idx_packets_sender_weather_lookup
    idx_packets_spatial_temporal idx_packets_stations_heard idx_packets_symbol_time
    idx_packets_upper_base_callsign idx_packets_weather
  ]

  describe "merged sender index" do
    test "one pattern index with received_at replaces the sender and base callsign indexes" do
      %{rows: rows} =
        Repo.query!("""
        SELECT indexname, indexdef
        FROM pg_indexes
        WHERE tablename = 'packets'
          AND schemaname = 'public'
          AND indexname ~ '^idx_packets_(upper_sender|base_callsign)'
        """)

      assert [["idx_packets_upper_sender_pattern_time", definition]] = rows
      assert definition =~ "upper((sender)::text) text_pattern_ops, received_at DESC"
    end
  end

  describe "index diet" do
    test "the append-friendly unique index exists on the parent and every partition" do
      {:ok, %{rows: [[definition]]}} =
        Repo.query("""
        SELECT indexdef
        FROM pg_indexes
        WHERE tablename = 'packets'
          AND schemaname = 'public'
          AND indexname = 'packets_received_at_id_uidx'
        """)

      assert definition =~ "UNIQUE"
      assert definition =~ "(received_at, id)"

      {:ok, %{rows: partitions}} =
        Repo.query("""
        SELECT inhrelid::regclass::text
        FROM pg_inherits
        WHERE inhparent = 'packets'::regclass
        """)

      {:ok, %{rows: attached}} =
        Repo.query("""
        SELECT inhrelid::regclass::text
        FROM pg_inherits
        WHERE inhparent = 'packets_received_at_id_uidx'::regclass
        """)

      assert length(attached) == length(partitions)
    end

    test "the composite primary key is gone" do
      {:ok, %{rows: rows}} =
        Repo.query("""
        SELECT conname
        FROM pg_constraint
        WHERE conrelid = 'packets'::regclass
          AND contype = 'p'
        """)

      assert rows == []
    end

    test "id and received_at are still NOT NULL" do
      {:ok, %{rows: rows}} =
        Repo.query("""
        SELECT attname
        FROM pg_attribute
        WHERE attrelid = 'packets'::regclass
          AND attname IN ('id', 'received_at')
          AND attnotnull
        """)

      assert Enum.sort(List.flatten(rows)) == ["id", "received_at"]
    end

    test "on_conflict still infers the unique index for a duplicate (id, received_at)" do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      row = %{
        id: Ecto.UUID.generate(),
        sender: "DUPE-1",
        base_callsign: "DUPE",
        ssid: "1",
        data_type: "position",
        received_at: now
      }

      opts = [on_conflict: :nothing, conflict_target: [:id, :received_at]]

      assert {1, nil} = Repo.insert_all(Aprsme.Packet, [row], opts)
      assert {0, nil} = Repo.insert_all(Aprsme.Packet, [row], opts)
    end

    test "the nearby-weather snapshot is spatially indexed and the packet scan index is gone" do
      {:ok, %{rows: [[definition]]}} =
        Repo.query("""
        SELECT indexdef
        FROM pg_indexes
        WHERE tablename = 'weather_stations'
          AND schemaname = 'public'
          AND indexname = 'weather_stations_location_idx'
        """)

      assert definition =~ "gist (location)"

      {:ok, %{rows: rows}} =
        Repo.query("""
        SELECT indexname
        FROM pg_indexes
        WHERE tablename LIKE 'packets%'
          AND schemaname = 'public'
          AND indexdef LIKE '%has_weather%'
        """)

      assert rows == []
    end

    test "none of the dropped indexes remain" do
      {:ok, %{rows: rows}} =
        Repo.query(
          """
          SELECT indexname
          FROM pg_indexes
          WHERE tablename LIKE 'packets%'
            AND schemaname = 'public'
            AND indexname = ANY($1)
          """,
          [@dropped_indexes]
        )

      assert rows == []
    end
  end

  # ── 2. Counter reconciliation ───────────────────────────────────────────

  describe "packet counter" do
    test "counts inserted rows exactly, through the append-only delta log" do
      now = DateTime.truncate(DateTime.utc_now(), :second)
      before = packet_count()

      for i <- 1..5 do
        Repo.query!(
          """
          INSERT INTO packets (id, sender, base_callsign, ssid, destination, raw_packet,
            data_type, lat, lon, received_at)
          VALUES (gen_random_uuid(), 'RECON' || $1, 'RECON', $1::text, 'APRS',
            'RECON' || $1 || '>APRS:test', 'position', 39.0, -98.0, $2)
          """,
          ["#{i}", DateTime.shift(now, minute: -i)]
        )
      end

      assert packet_count() == before + 5
      assert packet_count() == actual_row_count()
    end

    test "a multi-row statement contributes a single delta carrying its full row count" do
      now = DateTime.truncate(DateTime.utc_now(), :second)
      before = packet_count()
      deltas_before = delta_row_count()

      Repo.query!(
        """
        INSERT INTO packets (id, sender, base_callsign, ssid, data_type, received_at, has_position)
        SELECT gen_random_uuid(), 'BULK' || i, 'BULK', '0', 'position', $1, false
        FROM generate_series(1, 25) AS i
        """,
        [now]
      )

      assert packet_count() == before + 25
      assert delta_row_count() == deltas_before + 1
    end

    test "decrements on delete" do
      now = DateTime.truncate(DateTime.utc_now(), :second)
      before = packet_count()

      {:ok, %{rows: [[inserted_id]]}} =
        Repo.query(
          """
          INSERT INTO packets (id, sender, base_callsign, ssid, destination, raw_packet,
            data_type, lat, lon, location, has_position, received_at)
          VALUES (gen_random_uuid(), 'TRIGTST', 'TRIGTST', '0', 'APRS', 'TRIGTST>APRS:test',
            'position', 39.0, -98.0, ST_SetSRID(ST_MakePoint(-98.0, 39.0), 4326), true, $1)
          RETURNING id
          """,
          [now]
        )

      assert packet_count() == before + 1

      Repo.query!("DELETE FROM packets WHERE id = $1", [inserted_id])

      assert packet_count() == before
    end

    test "rollup folds the delta log into the base row without changing the total" do
      now = DateTime.truncate(DateTime.utc_now(), :second)

      Repo.query!(
        """
        INSERT INTO packets (id, sender, base_callsign, ssid, data_type, received_at, has_position)
        SELECT gen_random_uuid(), 'ROLL' || i, 'ROLL', '0', 'position', $1, false
        FROM generate_series(1, 9) AS i
        """,
        [now]
      )

      total = packet_count()
      assert delta_row_count() > 0

      Repo.query!("SELECT rollup_packet_counters()")

      assert delta_row_count() == 0
      assert packet_count() == total
      assert base_count() == total
    end

    test "never reports a negative count when the base row drifts below the true total" do
      Repo.query!("""
      UPDATE packet_counters SET count = 0, updated_at = NOW()
      WHERE counter_type = 'total_packets'
      """)

      Repo.query!("DELETE FROM packets")

      assert packet_count() == 0
    end
  end

  defp packet_count, do: scalar("SELECT get_packet_count()")
  defp actual_row_count, do: scalar("SELECT COUNT(*) FROM packets")
  defp delta_row_count, do: scalar("SELECT COUNT(*) FROM packet_counter_deltas")

  defp base_count, do: scalar("SELECT count FROM packet_counters WHERE counter_type = 'total_packets'")

  defp scalar(sql) do
    {:ok, %{rows: [[value]]}} = Repo.query(sql)
    value
  end

  # ── 3. Partition boundary cutoff ────────────────────────────────────────

  describe "partition boundary cutoff" do
    test "FOR VALUES FROM ... TO ... uses strict < upper bound" do
      date = Date.utc_today()
      partition_name = partition_name(date)
      {from_dt, to_dt} = partition_range(date)

      # Insert packet at exact partition start (>= FROM bound)
      {:ok, %{rows: [[start_id]]}} =
        Repo.query(
          """
          INSERT INTO packets (id, sender, base_callsign, ssid, destination, raw_packet,
            data_type, received_at)
          VALUES (gen_random_uuid(), 'BDSTART', 'BDSTART', '0', 'APRS', 'BDSTART>APRS:test',
            'status', $1)
          RETURNING id
          """,
          [from_dt]
        )

      # Insert packet at exact partition end (< TO bound)
      {:ok, %{rows: [[end_id]]}} =
        Repo.query(
          """
          INSERT INTO packets (id, sender, base_callsign, ssid, destination, raw_packet,
            data_type, received_at)
          VALUES (gen_random_uuid(), 'BDEND', 'BDEND', '0', 'APRS', 'BDEND>APRS:test',
            'status', $1)
          RETURNING id
          """,
          [to_dt]
        )

      # Packet at FROM should be in this partition (>= FROM)
      {:ok, %{rows: [[start_count]]}} =
        Repo.query("SELECT COUNT(*) FROM #{partition_name} WHERE id = $1::uuid", [start_id])

      assert start_count == 1

      # Packet at TO should NOT be in this partition (< TO, strict upper bound)
      {:ok, %{rows: [[end_count]]}} =
        Repo.query("SELECT COUNT(*) FROM #{partition_name} WHERE id = $1::uuid", [end_id])

      assert end_count == 0
    end

    test "packet at boundary timestamp is findable via parent table" do
      date = Date.utc_today()
      {_from_dt, to_dt} = partition_range(date)

      {:ok, %{rows: [[end_id]]}} =
        Repo.query(
          """
          INSERT INTO packets (id, sender, base_callsign, ssid, destination, raw_packet,
            data_type, received_at)
          VALUES (gen_random_uuid(), 'ROUTABLE', 'ROUTABLE', '0', 'APRS', 'ROUTABLE>APRS:test',
            'status', $1)
          RETURNING id
          """,
          [to_dt]
        )

      # Packet should be findable via parent table query
      {:ok, %{rows: [[_]]}} =
        Repo.query("SELECT sender FROM packets WHERE id = $1::uuid", [end_id])

      # Verify it's NOT in today's partition (boundary exclusive)
      today_name = partition_name(date)

      {:ok, %{rows: [[in_today]]}} =
        Repo.query("SELECT COUNT(*) FROM #{today_name} WHERE id = $1::uuid", [end_id])

      assert in_today == 0
    end
  end

  # ── stations: heap-only (HOT) updates ───────────────────────────────────

  # Every ingest batch updates `last_seen`. An index on that column forces a
  # new index entry per update, and a full page leaves no room for the new
  # row version, so only 8.3% of 75.3 million updates were HOT on d
  # (2026-12-08) and the index grew to ten times the heap.
  describe "stations table" do
    test "no index covers last_seen" do
      %{rows: rows} =
        Repo.query!("""
        SELECT indexname
        FROM pg_indexes
        WHERE schemaname = 'public' AND tablename = 'stations' AND indexdef LIKE '%last_seen%'
        """)

      assert rows == []
    end

    test "fillfactor leaves room on each page for updated rows" do
      %{rows: [[reloptions]]} =
        Repo.query!("SELECT reloptions FROM pg_class WHERE oid = 'public.stations'::regclass")

      assert "fillfactor=70" in (reloptions || [])
    end
  end

  # PartitionManager's naming and range helpers are private. Mirror the
  # convention documented in its @moduledoc (packets_YYYYMMDD covering
  # [date 00:00, date+1 00:00) UTC).
  defp partition_name(date), do: "packets_#{Calendar.strftime(date, "%Y%m%d")}"

  defp partition_range(date) do
    {:ok, from_dt} = DateTime.new(date, ~T[00:00:00], "Etc/UTC")
    {:ok, to_dt} = DateTime.new(Date.add(date, 1), ~T[00:00:00], "Etc/UTC")
    {from_dt, to_dt}
  end

  defp create_partition!(date) do
    name = partition_name(date)
    {from_dt, to_dt} = partition_range(date)

    Repo.query!("""
    CREATE TABLE IF NOT EXISTS #{name}
    PARTITION OF packets
    FOR VALUES FROM ('#{DateTime.to_iso8601(from_dt)}') TO ('#{DateTime.to_iso8601(to_dt)}')
    """)

    name
  end
end
