# aprs.me

Domain glossary for APRS packet visualization: ingesting the APRS-IS stream, storing packets in Postgres, and streaming them to map and mobile clients.

## Language

**Packet**:
A single APRS transmission received from APRS-IS — the raw text plus its parsed fields. The codebase distinguishes the *parser map* (what the `aprs` library emits), the *storage row* (the `packets` table entry), and the *view packet* (the normalized projection sent to clients); "packet" unqualified means the transmission itself.
_Avoid_: message, frame, datagram

**Positioned packet**:
A packet carrying a latitude/longitude, either directly or via a position extension.
_Avoid_: located packet, geo packet

**Weather packet**:
A packet whose weather fields (temperature, wind, humidity, pressure, …) carry values; stored rows flag this with `has_weather`.
_Avoid_: WX packet

**Callsign**:
An APRS station identifier, optionally carrying an SSID suffix (`-N`). The *base callsign* is the part before the suffix.
_Avoid_: station name

**SSID**:
The numeric suffix on a callsign identifying a secondary station on the same radio (`CALL-1` … `CALL-15`). Sibling SSIDs of a callsign are its *other SSIDs*.
_Avoid_: channel, slot

**Tracked callsign**:
The single callsign the map is currently following; its latest packet drives centering and highlighting.
_Avoid_: selected station, active callsign

**Viewport**:
The geographic bounds a client is currently viewing; clients subscribe to packets inside it.
_Avoid_: map area, visible region

**Bounds**:
A viewport's `{north, south, east, west}` rectangle. Bounds may wrap the antimeridian (`west > east` spans the date line).
_Avoid_: bbox, bounding box, extent

**Subscriber**:
A client process (map LiveView or mobile channel) registered for spatial packet delivery.
_Avoid_: client, watcher, listener

**Ingest**:
The pipeline stage that turns a parser packet into a storage row and broadcast payload: validation, normalization, and deduplication on the composite key.
_Avoid_: parse, import, load
