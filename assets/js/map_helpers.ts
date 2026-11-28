// Helper functions for map.ts to reduce code duplication

import type * as L from 'leaflet';
import type { BaseEventPayload, PushEventFunction } from './types/events';
import type { LiveSocket } from './types/map';

export interface MapState {
  lat: number;
  lng: number;
  zoom: number;
}

export interface BoundsData {
  north: number;
  south: number;
  east: number;
  west: number;
}

/**
 * Escape HTML special characters to prevent XSS when building DOM strings.
 */
/**
 * Z-index that brings a clicked marker above everything near it.
 *
 * Leaflet sets each marker's z-index to its pixel row plus its
 * zIndexOffset, so the scale is unbounded (a tall map has values above
 * 1000) and the spiderfier lifts fanned-out markers by 1e6. A fixed ladder
 * would therefore lose to an unclicked neighbour lower on the screen and
 * would drop a spiderfied marker behind its own fan. Instead go a band
 * above both the marker's own value and the last raise handed out, so the
 * newest click always wins, including over a neighbour clicked just before.
 */
export const MARKER_CLICK_RAISE = 1000;

export function clickedMarkerZIndex(currentZIndex: string | undefined, lastRaise: number | undefined): number {
  const current = Number.parseInt(currentZIndex || "0", 10) || 0;
  return Math.max(current, lastRaise || 0) + MARKER_CLICK_RAISE;
}

export function escapeHtml(str: string): string {
  return str
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;")
    .replace(/'/g, "&#39;");
}

/**
 * Parse timestamp to milliseconds
 */
export function parseTimestamp(timestamp: string | number | Date | undefined): number {
  if (!timestamp) return Date.now();
  
  if (typeof timestamp === "number") {
    return timestamp;
  } else if (typeof timestamp === "string") {
    const parsed = new Date(timestamp).getTime();
    return Number.isNaN(parsed) ? Date.now() : parsed;
  } else if (timestamp instanceof Date) {
    const parsed = timestamp.getTime();
    return Number.isNaN(parsed) ? Date.now() : parsed;
  }
  return Date.now();
}

/**
 * Get trail ID from marker data
 */
export function getTrailId(data: { callsign_group?: string; callsign?: string; id: string | number }): string {
  // Prioritize callsign_group and callsign over extracting from ID
  if (data.callsign_group) {
    return data.callsign_group;
  }
  
  if (data.callsign) {
    return data.callsign;
  }
  
  // For historical markers like "hist_CALLSIGN_123", extract the base callsign
  const id = String(data.id);
  if (id.startsWith("hist_")) {
    // Remove hist_ prefix and any trailing numeric index
    const withoutPrefix = id.replace(/^hist_/, "");
    // Remove trailing _digits pattern
    return withoutPrefix.replace(/_\d+$/, "");
  }
  
  // For regular IDs, return as string
  return String(data.id);
}

/**
 * Save map state to localStorage and send to server
 */
// PushEventFunction is now imported from types/events

export function saveMapState(map: L.Map, pushEvent: PushEventFunction) {
  if (!map || !pushEvent) {
    console.warn("saveMapState called with invalid map or pushEvent");
    return;
  }
  
  try {
    const center = map.getCenter();
    const zoom = map.getZoom();
    
    // Truncate lat/lng to 5 decimal places for URL
    const truncatedLat = Math.round(center.lat * 100000) / 100000;
    const truncatedLng = Math.round(center.lng * 100000) / 100000;
    
    // Send combined map state update to server for URL and bounds updating.
    // worldCopyJump wraps the map center but not the bounds edges, so raw
    // west/east can leave [-180, 180] (west: 170/east: 190 at the
    // antimeridian, or west < -180 when zoomed way out). Wrap the edges
    // into canonical longitude — the server normalizes too, but sending
    // canonical values keeps the URL and the subscription in sync.
    const rawBounds = map.getBounds();
    const { west, east } = normalizeBoundsEdges(rawBounds.getWest(), rawBounds.getEast());
    const payload = {
      center: { lat: truncatedLat, lng: truncatedLng },
      zoom: zoom,
      bounds: {
        north: rawBounds.getNorth(),
        south: rawBounds.getSouth(),
        east: east,
        west: west,
      }
    };
    
    // Use safePushEvent to handle disconnected state
    safePushEvent(pushEvent, "update_map_state", payload);
  } catch (error) {
    console.error("Error in saveMapState:", error);
  }
}


/**
 * Canonicalize raw Leaflet bounds edges. A viewport at least 360° wide is
 * the whole world; anything narrower has each edge wrapped into
 * [-180, 180), which turns a date-line viewport into the `west > east`
 * antimeridian form the server documents.
 *
 * wrapLongitude(lng) = ((lng + 180) mod 360, folded non-negative) - 180 —
 * the double modulo keeps JS's remainder sign out of the result.
 */
function normalizeBoundsEdges(west: number, east: number): { west: number; east: number } {
  if (east - west >= 360) {
    return { west: -180, east: 180 };
  }
  return {
    west: (((west + 180) % 360) + 360) % 360 - 180,
    east: (((east + 180) % 360) + 360) % 360 - 180,
  };
}
/**
 * Safely push event to LiveView
 */
export function safePushEvent<T extends BaseEventPayload = BaseEventPayload>(pushEvent: PushEventFunction | undefined, event: string, payload: T): boolean {
  if (!pushEvent || typeof pushEvent !== 'function') {
    return false;
  }

  // A push while the socket is down is rejected asynchronously by LiveView;
  // skip it up front and, as a fallback, swallow the rejection so it never
  // reaches the error boundary as an unhandledrejection.
  const liveSocket = getLiveSocket();
  if (
    liveSocket &&
    typeof liveSocket.isConnected === "function" &&
    !liveSocket.isConnected()
  ) {
    return false;
  }

  try {
    const result = pushEvent(event, payload) as unknown;
    if (result && typeof (result as PromiseLike<unknown>).then === "function") {
      (result as PromiseLike<unknown>).then(undefined, () => {});
    }
    return true;
  } catch (e) {
    return false;
  }
}

/**
 * Check if LiveView socket is available
 */
export function isLiveViewConnected(): boolean {
  const liveSocket = getLiveSocket();
  if (!liveSocket) {
    return false;
  }

  if (typeof liveSocket.isConnected === "function") {
    return liveSocket.isConnected();
  }

  return liveSocket.connected !== false;
}

/**
 * Get LiveView socket
 */
export function getLiveSocket(): LiveSocket | null {
  return typeof window !== 'undefined' ? window.liveSocket || null : null;
}

/**
 * Validate that a lat/lng pair is a real, in-range, finite coordinate.
 * Used everywhere we receive coordinates from the server or the DOM, so
 * NaN / Infinity / out-of-range values never reach Leaflet.
 */
export function isValidCoordinate(lat: number, lng: number): boolean {
  return (
    typeof lat === "number" &&
    typeof lng === "number" &&
    !isNaN(lat) &&
    !isNaN(lng) &&
    isFinite(lat) &&
    isFinite(lng) &&
    lat >= -90 &&
    lat <= 90 &&
    lng >= -180 &&
    lng <= 180
  );
}

/**
 * Unwrap a sequence of [lat, lng] points so a polyline that crosses the
 * antimeridian renders as a short hop instead of a line looping around the
 * world. Each point's lng is shifted by a cumulative multiple of 360 so the
 * delta between consecutive points is always the short-way difference.
 */
export function unwrapLongitudes(
  positions: [number, number][],
): [number, number][] {
  if (positions.length === 0) return [];
  const unwrapped: [number, number][] = [[positions[0][0], positions[0][1]]];
  let offset = 0;
  for (let i = 1; i < positions.length; i++) {
    const [lat, lng] = positions[i];
    const prevRawLng = positions[i - 1][1];
    const delta = lng - prevRawLng;
    if (delta > 180) offset -= 360;
    else if (delta < -180) offset += 360;
    unwrapped.push([lat, lng + offset]);
  }
  return unwrapped;
}

/** Split a trail whenever consecutive points are farther apart than maxHopKm. */
export function splitTrailAtLargeHops(
  positions: [number, number][],
  maxHopKm = 100,
): [number, number][][] {
  if (positions.length === 0) return [];

  const segments: [number, number][][] = [[positions[0]]];
  for (let i = 1; i < positions.length; i++) {
    if (haversineDistanceKm(positions[i - 1], positions[i]) > maxHopKm) {
      segments.push([positions[i]]);
    } else {
      segments[segments.length - 1].push(positions[i]);
    }
  }

  return segments.filter((segment) => segment.length >= 2);
}

function haversineDistanceKm(a: [number, number], b: [number, number]): number {
  const toRadians = (degrees: number) => degrees * Math.PI / 180;
  const latDelta = toRadians(b[0] - a[0]);
  const rawLngDelta = b[1] - a[1];
  const lngDelta = toRadians(((rawLngDelta + 540) % 360) - 180);
  const lat1 = toRadians(a[0]);
  const lat2 = toRadians(b[0]);

  const sinLat = Math.sin(latDelta / 2);
  const sinLng = Math.sin(lngDelta / 2);
  const haversine = sinLat * sinLat + Math.cos(lat1) * Math.cos(lat2) * sinLng * sinLng;

  return 6371 * 2 * Math.atan2(Math.sqrt(haversine), Math.sqrt(1 - haversine));
}

/**
 * Corner points for a server-sent viewport, safe to hand to L.latLngBounds.
 * The server wraps longitudes into [-180, 180], so a viewport across the
 * antimeridian arrives as west > east (e.g. west=170, east=-170). Leaflet
 * would take the min/max of those and build a 340 degree box, so shift east
 * by 360 to keep the box as the real 20 degree span (170..190).
 */
export function wrapAwareBoundsCorners(bounds: {
  south: number;
  west: number;
  north: number;
  east: number;
}): [[number, number], [number, number]] {
  const { south, west, north, east } = bounds;
  const adjustedEast = west > east ? east + 360 : east;
  return [
    [south, west],
    [north, adjustedEast],
  ];
}
