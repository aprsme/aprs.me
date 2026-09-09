# Packets Context

## Overview

**Module:** `Aprsme.Packets` (`lib/aprsme/packets.ex`)
**Behaviour:** `Aprsme.PacketsBehaviour`

Core domain for APRS packet storage, retrieval, querying, and management.

## Schema: `Aprsme.Packet` (`lib/aprsme/packet.ex`)

The `packets` table is **daily-partitioned** on `received_at`. Uniqueness and `ON CONFLICT` dedup come from
`packets_received_at_id_uidx UNIQUE (received_at, id)`; there is no declared primary key, because leading with the
content-hash `id` made every insert land on a random B-tree leaf (see `20260905000000_packet_index_diet`).

### Key Field Groups

| Group | Fields |
|---|---|
| **Identity** | `id`, `sender` (callsign), `base_callsign`, `ssid`, `destination`, `path` |
| **Position** | `lat` (decimal), `lon` (decimal), `location` (PostGIS geometry), `has_position` (boolean) |
| **Movement** | `course`, `speed`, `altitude` |
| **Symbol** | `symbol_code`, `symbol_table_id` |
| **Weather** | `temperature`, `humidity`, `wind_speed`, `wind_direction`, `wind_gust`, `pressure`, `rain_1h`, `rain_24h`, `rain_since_midnight`, `snow`, `has_weather` |
| **Messaging** | `addressee`, `message_text`, `message_number` |
| **Other** | `data_type`, `comment`, `raw_packet`, `device_identifier`, `data` (JSONB) |

The APRS information field is **not** stored: `Aprsme.Packet.information_field/1` derives it from `raw_packet`
(everything after the first `:`). Equipment identification comes from the device cache keyed on
`device_identifier`, not from packet columns.

### Changeset Pipeline

The `changeset/2` function auto-computes:
- `has_position` and `has_weather` booleans
- `location` PostGIS point from lat/lon
- Symbol normalization
- Course/wind_direction normalization
- Display-only fields swept into `data` JSONB: `telemetry_seq`, `telemetry_vals`, `telemetry_bits`, `phg_power`,
  `phg_height`, `phg_gain`, `phg_directivity`, `radiorange`, `posresolution`, `position_ambiguity`, `luminosity`,
  and `rain_midnight`

## Schema: `Aprsme.BadPacket` (`lib/aprsme/bad_packet.ex`)

Failed packets stored in `badpackets` table:
- `raw_packet` — original APRS frame
- `error_message`, `error_type` — parsing/storage error details
- `attempted_at` — timestamp

## Public API

### Storage
- Packets are written by the ingest pipeline, not by this context: `Aprsme.PacketConsumer`
  batches parsed packets and `insert_all`s them (see `docs/architecture/ingestion-pipeline.md`).
- `store_bad_packet/2` — Record parse/insert failures
- `admit_bad_packet/1` — Rate-limited admission control for malformed-packet evidence

### Querying
- `get_recent_packets/1` — Cursor-paginated, latest first
- `get_recent_packets_for_map/1` — Lightweight map-optimized query (~22 columns)
- `get_latest_packet_for_callsign/1` — Single callsign latest
- `get_latest_positions_for_callsigns/1` — Batch latest positions
- `get_nearby_stations/3,4` — KNN spatial query via PostGIS `<->` operator
- `get_weather_packets/4` — Time-bound weather data
- `get_other_ssids/1` — Find SSID variants of a base callsign
- `get_total_packet_count/0` — Via PostgreSQL function

### Historical data
- `get_historical_packet_count/1` — Area packet density

### Weather
- `get_latest_weather_packet/1` — Latest weather for station
- `weather_callsigns/1` — Batch weather-presence query

### Maintenance
- `Aprsme.PartitionManager` owns rolling retention by dropping expired daily partitions.
- `get_oldest_packet_timestamp/0` — Oldest data timestamp

## Submodules

### QueryBuilder (`lib/aprsme/packets/query_builder.ex`)
Composable Ecto query helpers: `with_position/1`, `for_callsign/2`, `within_bounds/2`, `with_time_range/2`, `with_coordinates/1`, `select_map_fields/1`, `weather_packets/1`.

### PreparedQueries (`lib/aprsme/packets/prepared_queries.ex`)
High-performance prepared statements for hot paths: KNN nearby stations, nearby weather stations, batch latest-packet/position lookups, weather-callsign lookups.

### Clustering (`lib/aprsme/packets/clustering.ex`)
Grid-based heatmap clustering for low-zoom map views (zoom ≤ 8). Reduces thousands of points to manageable grid cells.

## Supporting Utilities

| Module | Purpose |
|---|---|
| `Aprsme.PacketSanitizer` | Prevents DB field overflow |
| `Aprsme.PacketFieldWhitelist` | Filters fields for `insert_all` |
| `Aprsme.Encoding` / `EncodingUtils` | String/data normalization |
| `Aprsme.Convert` | Unit conversions |
| `Aprsme.Callsign` | Callsign parsing, normalization, SSID extraction |
| `Aprsme.Maidenhead` | Maidenhead grid locator conversion |
| `Aprsme.GeoUtils` | Geographic calculations |
| `Aprsme.WeatherCache` | ETS cache for weather callsign presence (TTL 5 min) |

## Database

- `packets` table: daily-partitioned, managed by `Aprsme.PartitionManager`
- `badpackets` table: standard table for error logging
- PostGIS extensions required for spatial queries
- `get_packet_count()` PostgreSQL function for efficient counting. It returns
  `packet_counters` (the rolled-up base) plus the sum of `packet_counter_deltas`,
  an append-only log the statement-level packet triggers write to. The triggers
  used to `UPDATE` the single `packet_counters` row, which took a row lock held
  until commit and so serialized every concurrent packet writer — one
  transaction at a time across the whole `PacketConsumerPool`, and one test at a
  time under the Ecto sandbox. Appending never contends.
  `rollup_packet_counters()` folds the log into the base row in a single
  statement (so the rows it sums are exactly the rows it deletes) and is called
  from `Aprsme.PartitionManager`'s periodic maintenance.
