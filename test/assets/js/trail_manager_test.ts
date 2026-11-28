import { describe, test, expect, beforeEach } from 'vitest';
import { TrailManager } from '../../../assets/js/features/trail_manager';

// Minimal Leaflet stand-ins: trail_manager.ts uses the global L for
// polyline/latLng creation and a LayerGroup for membership checks.
class FakePolyline {
  latlngs: any[];
  on() { return this; }
  off() { return this; }
  addTo(layer: any) { layer.addLayer(this); return this; }
  setLatLngs(ll: any[]) { this.latlngs = ll; }
  getLatLngs() { return this.latlngs; }
  constructor(segments: [number, number][][]) {
    // Real Leaflet normalizes [lat, lng] tuples into LatLng objects.
    this.latlngs = segments.map((seg) => seg.map(([lat, lng]) => ({ lat, lng })));
  }
}

class FakeLayerGroup {
  layers = new Set<any>();
  addLayer(l: any) { this.layers.add(l); return this; }
  removeLayer(l: any) { this.layers.delete(l); return this; }
  hasLayer(l: any) { return this.layers.has(l); }
  bringToFront() { return this; }
}

const createdPolylines: FakePolyline[] = [];

(globalThis as any).L = {
  polyline: (segments: [number, number][][], _opts: any) => {
    const poly = new FakePolyline(segments);
    createdPolylines.push(poly);
    return poly;
  },
  latLng: (lat: number, lng: number) => ({ lat, lng }),
};

// A synchronous RAF would run the flush callback before the manager stores
// the frame id, leaving trailUpdateRafId stuck non-null and later schedules
// permanently skipped. Queue frames and flush them explicitly instead.
let rafQueue: FrameRequestCallback[] = [];
(globalThis as any).requestAnimationFrame = (cb: FrameRequestCallback) => {
  rafQueue.push(cb);
  return rafQueue.length;
};

function flushRaf() {
  const queue = rafQueue;
  rafQueue = [];
  queue.forEach((cb) => cb(0));
}

const BASE_TS = 1_700_000_000_000;

function movingStation(
  manager: TrailManager,
  callsign: string,
  ts: number,
) {
  // Two distinct locations a few hundred meters apart promote the callsign
  // from a pending sighting to a trail.
  manager.addPosition(callsign, 30.0, -97.0, ts, true);
  manager.addPosition(callsign, 30.01, -97.0, ts + 1000, true);
  flushRaf();
}

describe('TrailManager', () => {
  let layer: FakeLayerGroup;
  let manager: TrailManager;

  beforeEach(() => {
    createdPolylines.length = 0;
    layer = new FakeLayerGroup();
    manager = new TrailManager(layer as any);
  });

  test('fixed stations consume no trail slots, so 500 of them keep the first trail', () => {
    movingStation(manager, 'MOVER-0', BASE_TS);
    expect(createdPolylines).toHaveLength(1);
    const moverPolyline = createdPolylines[0];
    expect(layer.hasLayer(moverPolyline)).toBe(true);

    // 500 callsigns that each report a single fixed location would have
    // evicted the mover's trail under the old first-in/first-out cap.
    for (let i = 0; i < 500; i++) {
      manager.addPosition(`FIXED-${i}`, 40.0, -74.0, BASE_TS + i, true);
    }

    expect(layer.hasLayer(moverPolyline)).toBe(true);
    expect(createdPolylines).toHaveLength(1);
  });

  test('at the cap, eviction removes the least recently updated trail', () => {
    // 500 moving stations fill the map; OLDEST has the stalest timestamps.
    for (let i = 0; i < 500; i++) {
      movingStation(manager, `M-${i}`, BASE_TS + i * 10_000);
    }
    expect(createdPolylines).toHaveLength(500);
    const oldestPolyline = createdPolylines[0];
    const stillRecentPolyline = createdPolylines[499];
    expect(layer.hasLayer(oldestPolyline)).toBe(true);

    // The 501st trail must evict M-0 (oldest lastUpdate), keeping newer ones.
    movingStation(manager, 'NEWEST', BASE_TS + 5_000_000);

    expect(layer.hasLayer(oldestPolyline)).toBe(false);
    expect(layer.hasLayer(stillRecentPolyline)).toBe(true);
  });
});
