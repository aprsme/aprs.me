// Import type definitions
import type {
  LiveViewHookContext,
  MarkerData,
  BoundsData,
  CenterData,
  MarkerState,
  MapEventData,
} from "./types/map";
import type * as Leaflet from "leaflet";
import type {
  Map as LeafletMap,
  Marker,
  TileLayer,
  LayerGroup,
  DivIcon,
  LatLngBounds,
  Polyline,
} from "leaflet";
import type {
  LeafletTouchEvent,
  LeafletPopupEvent,
} from "./types/leaflet-events";
import type {
  HeatLayer,
  MarkerClusterGroup,
  OverlappingMarkerSpiderfier,
  OverlappingMarkerSpiderfierStatic,
  HeatLayerOptions,
  MarkerCluster,
  MarkerClusterGroupOptions,
  HeatLatLng,
} from "./types/leaflet-plugins";
import type { APRSMarker } from "./types/marker-extensions";
import type { BaseEventPayload } from "./types/events";

// Leaflet and plugins are loaded globally from vendor bundle
// We'll access window.L dynamically when needed instead of storing it at module load time

// CSS files are bundled in vendor.js

// The OverlappingMarkerSpiderfier is attached to window by the UMD module
declare global {
  interface Window {
    L: typeof Leaflet;
    OverlappingMarkerSpiderfier: OverlappingMarkerSpiderfierStatic;
  }
}

// Add plugin types to Leaflet
declare module "leaflet" {
  export function heatLayer(
    latlngs: HeatLatLng[],
    options?: HeatLayerOptions,
  ): HeatLayer;
  export function markerClusterGroup(
    options?: MarkerClusterGroupOptions,
  ): MarkerClusterGroup;
}

// Import trail management functionality
import { TrailManager } from "./features/trail_manager";
// Import helper functions
import {
  parseTimestamp,
  getTrailId,
  saveMapState,
  safePushEvent,
  getLiveSocket,
  escapeHtml,
  isValidCoordinate,
  splitTrailAtLargeHops,
  unwrapLongitudes,
  wrapAwareBoundsCorners,
  clickedMarkerZIndex,
} from "./map_helpers";

// markerStates entries also carry the packet timestamp and RF path (beyond
// the MarkerState fields the addMarker diff compares) so the highlight_packet
// fallback can rebuild a full MarkerData without minting a fresh trail point.
type StoredMarkerState = MarkerState & {
  timestamp?: number | string;
  path?: string;
};

// APRS Map Hook - handles only basic map interaction
// All data logic handled by LiveView

// Zoom level at which marker clustering is disabled and individual markers are shown.
// Trails are only visible at this zoom level and above to avoid showing trails
// for markers hidden inside cluster bubbles.
const DISABLE_CLUSTERING_AT_ZOOM = 11;

// Callsign label geometry. Stations close enough to share a screen position —
// typically several SSIDs or objects of one site, e.g. CALL-N/-B/-S — draw
// their icons and callsigns on top of each other. Each callsign drops to its
// own row until it clears the ones already placed, so every one stays readable
// without moving any marker away from the position it actually reported.
const LABEL_BASE_TOP_PX = 16;
const LABEL_ROW_HEIGHT_PX = 15;
// Past this many rows a label is too far from its icon to read as belonging
// to it, so the rest pile up on the last row instead.
const MAX_LABEL_ROWS = 6;

// Minimum on-screen separation between two position markers of the tracked
// station. Tracked-station markers never enter the cluster group — they
// would collapse the whole track into one bubble — so positions closer
// together than this are hidden instead, keeping the newest point per
// neighborhood. The full track is still drawn by the trail layer/server
// trail line; this only thins redundant markers.
const TRACKED_MIN_SEPARATION_PX = 28;

let MapAPRSMap = {
  mounted() {
    const self = this as unknown as LiveViewHookContext;
    // Initialize error tracking
    self.errors = [];
    self.initializationAttempts = 0;
    self.maxInitializationAttempts = 3;
    self.isDestroyed = false;
    self.attemptInitialization();
  },

  // On a LiveView rejoin the DOM element is reused and mounted() is NOT
  // called again — only reconnected(). The server meanwhile mounted a fresh
  // process with map_ready=false, so everything gated on the map_ready event
  // (initial historical load, replay init, URL-driven map updates) would
  // stay off until the user panned. Re-send it plus the current map state.
  reconnected() {
    const self = this as unknown as LiveViewHookContext;
    if (!self.isDestroyed && self.map && self.sendMapReadyEvents) {
      self.sendMapReadyEvents();
    }
  },

  attemptInitialization() {
    const self = this as unknown as LiveViewHookContext;
    if (self.isDestroyed) return;
    self.initializationAttempts!++;

    // Check if Leaflet is available
    if (typeof window.L === "undefined") {
      console.error("Leaflet library not loaded!");
      self.errors!.push("Leaflet library not available");

      if (self.initializationAttempts! < self.maxInitializationAttempts!) {
        self.initializationTimeout = setTimeout(
          () => self.attemptInitialization(),
          1000,
        );
        return;
      } else {
        self.handleFatalError(
          "Leaflet library failed to load after multiple attempts",
        );
        return;
      }
    }

    // Create a local reference to Leaflet for this function
    const L = window.L;

    // Initialize with URL parameters first (from data attributes)
    let initialCenter: CenterData, initialZoom: number;
    let useUrlParams = false;

    try {
      const centerData = self.el.dataset.center;
      const zoomData = self.el.dataset.zoom;

      if (!centerData || !zoomData)
        throw new Error("Missing map data attributes");
      initialCenter = JSON.parse(centerData);
      initialZoom = parseInt(zoomData);

      if (
        !initialCenter ||
        typeof initialCenter.lat !== "number" ||
        typeof initialCenter.lng !== "number"
      )
        throw new Error("Invalid center data");
      if (isNaN(initialZoom) || initialZoom < 1 || initialZoom > 20)
        throw new Error("Invalid zoom data");

      // Check if URL has explicit parameters (not default values)
      const urlParams = new URLSearchParams(window.location.search);
      useUrlParams =
        urlParams.has("lat") || urlParams.has("lng") || urlParams.has("z");
    } catch (error) {
      console.error("Error parsing map data attributes:", error);
      initialCenter = { lat: 39.8283, lng: -98.5795 };
      initialZoom = 5;
    }

    self.initializeMap(initialCenter, initialZoom);
  },

  initializeMap(initialCenter: CenterData, initialZoom: number) {
    const self = this as unknown as LiveViewHookContext;
    if (self.isDestroyed) return;

    // Check if Leaflet is still available
    if (typeof window.L === "undefined") {
      console.error("Leaflet library not loaded!");
      self.handleFatalError("Leaflet library not available");
      return;
    }

    // Create a local reference to Leaflet for this function
    const L = window.L;

    // Ensure the element and its parent exist
    if (!self.el || !self.el.parentNode) {
      console.warn("Map element or parent not found, retrying...");
      if (self.initializationAttempts! < self.maxInitializationAttempts!) {
        self.initializationTimeout = setTimeout(
          () => self.attemptInitialization(),
          500,
        );
        return;
      } else {
        self.handleFatalError("Map element structure invalid");
        return;
      }
    }

    // Check element dimensions
    const rect = self.el.getBoundingClientRect();

    // Validate element has dimensions
    if (rect.width === 0 || rect.height === 0) {
      console.warn("Map element has no dimensions, retrying...");
      self.errors!.push("Map element has zero dimensions");

      // Try to force dimensions
      self.el.style.width = "100%";
      self.el.style.height = "100vh";

      if (self.initializationAttempts! < self.maxInitializationAttempts!) {
        self.initializationTimeout = setTimeout(
          () => self.attemptInitialization(),
          500,
        );
        return;
      } else {
        self.handleFatalError("Map element never gained proper dimensions");
        return;
      }
    }

    // Initialize basic map
    try {
      // Check if map is already initialized
      if (self.map) {
        console.warn("Map already exists, reinitializing...");
        self.map.remove();
        self.map = null;
      }

      // Ensure element ID is unique and not already initialized. Only drop
      // the stale Leaflet bookkeeping — never remove the element itself:
      // L.DomUtil.get(self.el.id) resolves to self.el, and removing it would
      // detach the container so L.map() below builds an invisible map.
      if (self.el._leaflet_id) {
        console.warn("Map element already has Leaflet ID, cleaning up...");
        delete self.el._leaflet_id;
      }

      // Detect if mobile device
      const isMobile =
        /Android|webOS|iPhone|iPad|iPod|BlackBerry|IEMobile|Opera Mini/i.test(
          navigator.userAgent,
        );

      self.map = L.map(self.el, {
        zoomControl: !isMobile, // Hide default zoom control on mobile, we'll add a better one
        attributionControl: true,
        closePopupOnClick: true,
        tap: true, // Enable tap events for mobile
        tapTolerance: 30, // Increase tap tolerance for mobile
        touchZoom: true,
        bounceAtZoomLimits: false, // Disable bouncing at zoom limits
        worldCopyJump: true, // Better panning behavior
        preferCanvas: isMobile, // Use canvas renderer on mobile for better performance
        zoomAnimation: !isMobile, // Disable zoom animations on mobile for performance
        fadeAnimation: !isMobile, // Disable fade animations on mobile
        markerZoomAnimation: !isMobile, // Disable marker animations on mobile
      }).setView([initialCenter.lat, initialCenter.lng], initialZoom);

      // Add mobile-friendly zoom control if on mobile
      if (isMobile) {
        L.control
          .zoom({
            position: "bottomright",
          })
          .addTo(self.map);

        // Add touch gesture handling
        self.setupMobileGestures();
      }
    } catch (error) {
      console.error("Error initializing map:", error);
      self.errors!.push(
        "Map initialization failed: " +
          (error instanceof Error ? error.message : error),
      );

      if (self.initializationAttempts! < self.maxInitializationAttempts!) {
        self.initializationTimeout = setTimeout(
          () => self.attemptInitialization(),
          1000,
        );
        return;
      } else {
        self.handleFatalError(
          "Map initialization failed after multiple attempts",
        );
        return;
      }
    }

    // Add OpenStreetMap tile layer with improved settings
    try {
      // Tile provider options
      const tileProviders = {
        osm: {
          url: "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
          attribution:
            '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors | APRS.me',
          subdomains: ["a", "b", "c"],
        },
        osmDE: {
          url: "https://{s}.tile.openstreetmap.de/{z}/{x}/{y}.png",
          attribution:
            '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors | APRS.me',
          subdomains: ["a", "b", "c"],
        },
        carto: {
          url: "https://{s}.basemaps.cartocdn.com/light_all/{z}/{x}/{y}{r}.png",
          attribution:
            '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors &copy; <a href="https://carto.com/attributions">CARTO</a> | APRS.me',
          subdomains: ["a", "b", "c", "d"],
        },
      };

      // Create raster tile layer
      const provider = tileProviders.osm;
      const tileLayer = L.tileLayer(provider.url, {
        attribution: provider.attribution,
        maxZoom: 19,
        subdomains: provider.subdomains,
        tileSize: 256,
        keepBuffer: 2,
        updateWhenZooming: false,
        updateInterval: 200,
        // Remove errorTileUrl to let Leaflet handle tile errors gracefully
        // errorTileUrl causes issues with some browsers when using data URLs
      });

      // Retry attempts are keyed per tile element (WeakMap, so entries die
      // with the tile). Keying on src never worked: each retry mutates src
      // with a fresh _retry param, so every subsequent failure looked like a
      // new tile and the cap was never reached.
      const retryCount = new WeakMap<HTMLImageElement, number>();
      tileLayer.on("tileerror", function (error: { tile: HTMLImageElement }) {
        const tile = error.tile;
        const count = retryCount.get(tile) || 0;

        if (count < 3) {
          console.warn(`Tile load error (attempt ${count + 1}/3):`, tile.src);
          retryCount.set(tile, count + 1);

          // Exponential backoff. Detached tiles (pruned by Leaflet while the
          // timer was pending) are not revived.
          setTimeout(
            () => {
              if (!tile.isConnected) return;
              const base = tile.src.replace(/([?&])_retry=\d+/g, "");
              tile.src =
                base + (base.includes("?") ? "&" : "?") + "_retry=" + Date.now();
            },
            Math.pow(2, count) * 500,
          );
        } else {
          console.error("Tile failed after 3 attempts:", tile.src);
          retryCount.delete(tile);
        }
      });

      tileLayer.addTo(self.map);
    } catch (error) {
      self.errors!.push(
        "Tile layer failed: " +
          (error instanceof Error ? error.message : error),
      );
    }

    // Store markers for management
    self.markers = new Map<string, APRSMarker>();

    // Create marker cluster group for medium zoom levels (9-14)
    if (L.markerClusterGroup) {
      self.markerClusterGroup = L.markerClusterGroup({
        showCoverageOnHover: false,
        zoomToBoundsOnClick: true,
        spiderfyOnMaxZoom: true,
        removeOutsideVisibleBounds: true,
        disableClusteringAtZoom: DISABLE_CLUSTERING_AT_ZOOM,
        maxClusterRadius: 80,
        iconCreateFunction: function (cluster: MarkerCluster) {
          const count = cluster.getChildCount();
          let className = "marker-cluster-small";

          if (count > 10) {
            className = "marker-cluster-medium";
          }
          if (count > 50) {
            className = "marker-cluster-large";
          }

          return createDivIcon("<div><span>" + count + "</span></div>", {
            className: "marker-cluster " + className,
            iconSize: [40, 40],
            iconAnchor: [20, 20],
          });
        },
      });
      self.markerClusterGroup.addTo(self.map);
      self.markerLayer = self.markerClusterGroup;
    } else {
      // Fallback to regular layer group if clustering not available
      self.markerLayer = L.layerGroup().addTo(self.map);
    }

    // Tracked-station markers bypass the cluster group entirely — clustering
    // one station's position history collapses its whole track into a
    // numbered bubble. They live on a plain layer and are thinned by screen
    // distance in declutterTrackedMarkers instead.
    self.trackedMarkerLayer = L.layerGroup().addTo(self.map);

    // Create heat layer (hidden by default)
    try {
      if (L.heatLayer) {
        self.heatLayer = L.heatLayer([], {
          radius: 25,
          blur: 15,
          maxZoom: 8,
          gradient: {
            0.4: "blue",
            0.65: "lime",
            0.85: "yellow",
            1.0: "red",
          },
        });
      }
    } catch (error) {
      console.error("Error creating heat layer:", error);
    }

    // Create trail layer and manager with RF path hover callbacks
    // Only add to map if zoom is high enough (trails hidden when markers are clustered)
    // A FeatureGroup, not a LayerGroup: only FeatureGroup has bringToFront(),
    // which the zoom handler calls when the layer is re-added at zoom >= 11.
    // On a plain LayerGroup that call throws inside Leaflet's zoomend dispatch,
    // which also cancels moveend and trips the error boundary.
    const trailLayer = L.featureGroup();
    if (self.map!.getZoom() >= DISABLE_CLUSTERING_AT_ZOOM) {
      trailLayer.addTo(self.map!);
    }
    self.trailLayer = trailLayer;
    self.trailManager = new TrailManager(
      trailLayer,
      60 * 60 * 1000,
      // onTrailHover: send RF path visualization event to backend
      (lat: number, lng: number, path: string) => {
        if (
          self.pushEvent &&
          typeof self.pushEvent === "function" &&
          !self.isDestroyed
        ) {
          safePushEvent(self.pushEvent.bind(self), "marker_hover_start", {
            id: "trail_hover",
            callsign: "",
            path: path,
            lat: lat,
            lng: lng,
          });
        }
      },
      // onTrailHoverEnd: clear RF path lines
      () => {
        if (
          self.pushEvent &&
          typeof self.pushEvent === "function" &&
          !self.isDestroyed
        ) {
          safePushEvent(self.pushEvent.bind(self), "marker_hover_end", {
            id: "trail_hover",
          });
        }
      },
    );

    // Track marker states to prevent unnecessary operations
    self.markerStates = new Map<string, MarkerState>();

    // Reverse index: callsign_group → Set of marker IDs for O(1) lookup
    self.callsignIndex = new Map<string, Set<string>>();

    // Store RF path lines for hover visualization
    self.rfPathLines = [];

    // Force initial size calculation
    try {
      self.map.invalidateSize();
    } catch (error) {
      console.error("Error invalidating map size:", error);
    }

    // Helper function to send map ready events with retry
    self.sendMapReadyEvents = (retryCount = 0) => {
      if (
        self.pushEvent &&
        typeof self.pushEvent === "function" &&
        !self.isDestroyed
      ) {
        safePushEvent(self.pushEvent.bind(self), "map_ready", {});
        if (self.map) {
          saveMapState(self.map, self.pushEvent.bind(self));
        }
      } else if (retryCount < 3 && !self.isDestroyed) {
        // Retry up to 3 times
        console.warn(
          `pushEvent not available, retrying... (attempt ${retryCount + 1})`,
        );
        setTimeout(() => self.sendMapReadyEvents(retryCount + 1), 200);
      }
    };

    // Track when map is ready
    self.map!.whenReady(() => {
      if (self.isDestroyed) return;
      try {
        self.lastZoom = self.map!.getZoom();
        self.sendMapReadyEvents();

        // Process any pending markers that were queued before map was ready
        if (self.pendingMarkers && self.pendingMarkers.length > 0) {
          console.debug(
            `Processing ${self.pendingMarkers.length} pending markers`,
          );
          self.pendingMarkers.forEach((markerData: MarkerData) => {
            try {
              self.addMarker(markerData);
            } catch (error) {
              console.error("Error adding pending marker:", error, markerData);
            }
          });
          self.pendingMarkers = [];
        }
      } catch (error) {
        console.error("Error in map ready callback:", error);
      }
    });

    // Start periodic cleanup of old trail positions (every 5 minutes)
    self.cleanupInterval = setInterval(
      () => {
        if (!self.isDestroyed && self.trailManager) {
          self.trailManager.cleanupOldPositions();
        }
      },
      5 * 60 * 1000,
    );

    // Track map event handlers for cleanup
    self.mapEventHandlers = new Map();

    // Send bounds to LiveView when map moves
    const moveEndHandler = () => {
      // Skip if this is a programmatic move from the server
      if (self.programmaticMoveId) {
        return;
      }

      if (self.boundsTimer) clearTimeout(self.boundsTimer);
      self.boundsTimer = setTimeout(() => {
        if (
          self.map &&
          !self.isDestroyed &&
          self.pushEvent &&
          typeof self.pushEvent === "function"
        ) {
          saveMapState(self.map, self.pushEvent.bind(self));
        }
      }, 300);
    };
    self.map!.on("moveend", moveEndHandler);
    self.mapEventHandlers!.set("moveend", moveEndHandler);

    // Popups render "time ago" text at push time; recompute it against the
    // packet timestamp when the popup actually opens. timeAgo is English-only,
    // so on other locales keep the server's translated text instead.
    const popupOpenHandler = (e: LeafletPopupEvent) => {
      const lang = (document.documentElement.lang || "en").toLowerCase();
      if (lang !== "en" && !lang.startsWith("en-")) return;
      const el = e.popup.getElement()?.querySelector<HTMLElement>(".aprs-time-ago");
      const timestampMs = el?.dataset.timestampMs;
      if (el && timestampMs) {
        el.textContent = timeAgo(Number(timestampMs));
      }
    };
    self.map!.on("popupopen", popupOpenHandler);
    self.mapEventHandlers!.set("popupopen", popupOpenHandler);

    // Handle zoom changes with optimization for large zoom differences.
    // Runs synchronously: Leaflet fires `moveend` immediately after `zoomend`,
    // and both handlers used to share `boundsTimer`, so the move handler
    // cleared the timer armed here microseconds later and this body never ran
    // — trails stayed attached only when the page loaded already zoomed in,
    // `lastZoom` never updated and the OMS rebuild never fired. Only
    // `saveMapState` stays debounced, in `moveend`.
    const zoomEndHandler = () => {
      // No programmatic-move early return here: this body only maintains
      // local state (OMS rebuild, trail layer, viewport prune, lastZoom,
      // label restack) that must track *every* zoom change. Server-driven
      // zooms (zoom_to_location, callsign tracking) previously skipped it,
      // leaving lastZoom stale and trails hidden after a Locate from a
      // clustered zoom. Server *reporting* stays suppressed for programmatic
      // moves in the moveend handler and the programmaticMoveId timeout.
      const currentZoom = self.map!.getZoom();
      const zoomDifference = self.lastZoom ? Math.abs(currentZoom - self.lastZoom) : 0;

      // Only rebuild OMS when crossing the clustering threshold
      const wasUnclustered = self.lastZoom !== undefined && self.lastZoom >= DISABLE_CLUSTERING_AT_ZOOM;
      const isUnclustered = currentZoom >= DISABLE_CLUSTERING_AT_ZOOM;
      if (self.oms && (wasUnclustered !== isUnclustered || self.lastZoom === undefined)) {
        // Preserve spiderfied state before clearing OMS
        const spiderfiedMarkers: Marker[] = [];
        self.markers.forEach((marker) => {
          const aprsMarker = marker as APRSMarker;
          if (aprsMarker._omsData) {
            spiderfiedMarkers.push(marker);
          }
        });
        self.oms.clearMarkers();
        self.markers.forEach((marker, id) => {
          const markerState = self.markerStates.get(String(id));
          const shouldAddToOms =
            markerState?.is_most_recent_for_callsign === true ||
            (markerState?.is_most_recent_for_callsign == null &&
              !(marker as APRSMarker)._isHistorical);
          if (
            marker &&
            !(marker as APRSMarker)._isClusterMarker &&
            markerState &&
            shouldAddToOms
          ) {
            self.oms.addMarker(marker);
          }
        });
        // Re-spiderfy markers that were spiderfied before the rebuild
        if (spiderfiedMarkers.length > 0 && self.oms) {
          try { self.oms.spiderfy(); } catch (e) { /* OMS may not support programmatic spiderfy */ }
        }
      }

      // Hide trails when markers are clustered, show when unclustered
      if (self.trailLayer && self.map) {
        if (currentZoom >= DISABLE_CLUSTERING_AT_ZOOM) {
          if (!self.map.hasLayer(self.trailLayer)) {
            self.trailLayer.addTo(self.map);
            self.trailLayer.bringToFront();
          }
        } else {
          if (self.map.hasLayer(self.trailLayer)) {
            self.map.removeLayer(self.trailLayer);
          }
        }
      }

      // If zoom changed significantly (more than 2 levels), trim normal
      // markers outside the viewport locally. The server has no
      // "refresh_markers" handler — pushing that event crashed the LiveView
      // once this body started actually running.
      if (zoomDifference > 2 && self.map) {
        self.removeMarkersOutsideBounds(self.map.getBounds());
      }

      self.lastZoom = currentZoom;
      // Stations that shared a screen position at the old zoom may not at
      // the new one, and vice versa.
      self.scheduleLabelRestack();
      // Zoom changes every marker's screen position, so the tracked-station
      // declutter pass must re-run too.
      self.scheduleTrackedDeclutter();
    };
    self.map!.on("zoomend", zoomEndHandler);
    self.mapEventHandlers!.set("zoomend", zoomEndHandler);

    // Handle resize
    self.resizeHandler = () => {
      try {
        if (self.map) {
          self.map.invalidateSize();
        }
      } catch (error) {
        console.error("Error invalidating map size on resize:", error);
      }
    };
    window.addEventListener("resize", self.resizeHandler);

    // Add a delayed size check
    self.sizeCheckTimeout = setTimeout(() => {
      if (self.el && self.el.parentNode) {
        const rect = self.el.getBoundingClientRect();
        if (self.map && rect.width > 0 && rect.height > 0) {
          try {
            self.map.invalidateSize();
          } catch (error) {
            console.error("Error re-invalidating map size:", error);
          }
        }
      }
    }, 1000);

    // Queue to hold markers that arrive before map is ready
    self.pendingMarkers = [];

    // LiveView event handlers
    self.setupLiveViewHandlers();


    // Set up event delegation for popup navigation links
    self.setupPopupNavigation();

    // Only initialize OMS if clustering is not available or at high zoom levels
    if (typeof window.OverlappingMarkerSpiderfier !== "undefined") {
      self.oms = new window.OverlappingMarkerSpiderfier(self.map, {
        keepSpiderfied: true,
        // Only group markers that genuinely overlap; 65px pulled in visually
        // distinct stations and produced spiders with far too many legs.
        nearbyDistance: 20,
        circleSpiralSwitchover: 10,
        circleFootSeparation: 80,
        spiralFootSeparation: 50,
        spiralLengthStart: 30,
        spiralLengthFactor: 6,
        legWeight: 2,
        legColors: {
          usual: "#222",
          highlighted: "#f00",
        },
        // 6x fanned markers out ~500px with screen-crossing legs.
        spiderfyDistanceMultiplier: 1.5,
      });

      // Add click handler for spiderfied markers
      self.oms.addListener("click", function (marker: Marker) {
        const aprsMarker = marker as APRSMarker;
        if (aprsMarker._markerId) {
          self.userOpenedPopupMarkerId = aprsMarker._markerId;
        }
        ensureMarkerPopup(marker as APRSMarker);
        if (marker.openPopup) marker.openPopup();
      });

      // Style the spider legs
      self.oms.addListener("spiderfy", function (markers: Marker[]) {
        self.map.closePopup();
        // Spiderfied markers no longer share a position, so each label
        // belongs back on its own icon.
        self.scheduleLabelRestack();
      });

      self.oms.addListener("unspiderfy", function (markers: Marker[]) {
        // Markers return to normal positions, so they stack again.
        self.scheduleLabelRestack();
      });
    }
  },

  handleFatalError(message: string) {
    const self = this as unknown as LiveViewHookContext;
    console.error("Fatal map error:", message);
    console.error("All errors:", self.errors);

    // Display error message to user
    if (self.el) {
      self.el.innerHTML = `
        <div style="
          display: flex;
          justify-content: center;
          align-items: center;
          height: 100%;
          background: #f8f9fa;
          color: #721c24;
          font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif;
          text-align: center;
          padding: 20px;
        ">
          <div>
            <h3 style="margin: 0 0 10px 0;">Map Loading Error</h3>
            <p id="map-error-message" style="margin: 0; font-size: 14px;"></p>
            <p style="margin: 10px 0 0 0; font-size: 12px; color: #856404;">
              Please refresh the page or check the browser console for details.
            </p>
          </div>
        </div>
      `;
      const msgEl = self.el.querySelector('#map-error-message');
      if (msgEl) msgEl.textContent = message;
    }
  },

  setupMobileGestures() {
    const self = this as unknown as LiveViewHookContext;

    // Long press timer
    let longPressTimer: ReturnType<typeof setTimeout> | null = null;
    let startX = 0;
    let startY = 0;
    const longPressDuration = 750; // 750ms for long press
    const movementThreshold = 10; // pixels

    const handleLongPress = (clientX: number, clientY: number) => {
      // Touch clientX/clientY are viewport-relative; containerPointToLatLng
      // expects a point relative to the map container, so subtract the
      // container's bounding rect first.
      const containerRect = self.map!.getContainer().getBoundingClientRect();
      const latlng = self.map!.containerPointToLatLng(
        L.point(clientX - containerRect.left, clientY - containerRect.top),
      );

      // Find the nearest marker
      let nearestMarker: APRSMarker | null = null;
      let minDistance = Infinity;

      self.markers.forEach((marker) => {
        const markerLatLng = marker.getLatLng();
        const distance = latlng.distanceTo(markerLatLng);
        if (distance < minDistance && distance < 50) {
          // Within 50 meters
          minDistance = distance;
          nearestMarker = marker;
        }
      });

      if (nearestMarker) {
        const aprsMarker = nearestMarker as APRSMarker;
        if (aprsMarker._markerId) {
          self.userOpenedPopupMarkerId = aprsMarker._markerId;
        }
        ensureMarkerPopup(nearestMarker as APRSMarker);
        nearestMarker.openPopup();
      }
    };

    self.map!.on("touchstart", (e: LeafletTouchEvent) => {
      if (e.originalEvent.touches.length !== 1) return;

      const touch = e.originalEvent.touches[0];
      startX = touch.clientX;
      startY = touch.clientY;

      longPressTimer = setTimeout(() => {
        if (!self.isDestroyed && self.map) {
          handleLongPress(touch.clientX, touch.clientY);
        }
      }, longPressDuration);
    });

    self.map!.on("touchmove", (e: LeafletTouchEvent) => {
      if (!longPressTimer) return;

      const touch = e.originalEvent.touches[0];
      const deltaX = Math.abs(touch.clientX - startX);
      const deltaY = Math.abs(touch.clientY - startY);

      // Cancel long press if moved too much
      if (deltaX > movementThreshold || deltaY > movementThreshold) {
        clearTimeout(longPressTimer);
        longPressTimer = null;
      }
    });

    self.map!.on("touchend", () => {
      if (longPressTimer) {
        clearTimeout(longPressTimer);
        longPressTimer = null;
      }
    });

    self.map!.on("touchcancel", () => {
      if (longPressTimer) {
        clearTimeout(longPressTimer);
        longPressTimer = null;
      }
    });
  },

  setupPopupNavigation() {
    const self = this as unknown as LiveViewHookContext;

    // Store the event handler so we can remove it later
    self.popupNavigationHandler = (e: Event) => {
      const target = e.target;
      if (!(target instanceof Element)) {
        return;
      }

      // Check if clicked element or its parent is a LiveView navigation link
      const navLink = target.closest(".aprs-lv-link");

      if (navLink instanceof HTMLAnchorElement && navLink.href) {
        e.preventDefault();
        e.stopPropagation();

        // Use Phoenix LiveView's built-in navigation
        const liveSocket = getLiveSocket();
        if (liveSocket) {
          try {
            liveSocket.pushHistoryPatch(e, navLink.href, "push", navLink);
            return;
          } catch (error) {
            console.warn("LiveView navigation failed, falling back to full navigation", error);
          }
        }
        // Fallback to regular navigation if LiveView socket is not available or patching fails
        window.location.href = navLink.href;
      }
    };

    // Use event delegation to handle clicks on popup navigation links
    document.addEventListener("click", self.popupNavigationHandler);
  },

  setupLiveViewHandlers() {
    const self = this as unknown as LiveViewHookContext;
    // Add single marker
    self.handleEvent("add_marker", (data: MarkerData) => {
      // Check if map is ready before adding markers
      if (!self.map || !self.markerLayer) {
        console.warn("Map not ready, queueing marker for later:", data.id);
        // Queue the marker to be added when map is ready
        if (!self.pendingMarkers) {
          self.pendingMarkers = [];
        }
        self.pendingMarkers.push(data);
        return;
      }
      self.addMarker(data);
    });

    // Add multiple markers at once
    self.handleEvent("add_markers", (data: { markers: MarkerData[] }) => {
      if (data.markers && Array.isArray(data.markers)) {
        // Check if map is ready before adding markers
        if (!self.map || !self.markerLayer) {
          console.warn("Map not ready, queueing markers for later");
          // Queue the markers to be added when map is ready
          if (!self.pendingMarkers) {
            self.pendingMarkers = [];
          }
          self.pendingMarkers.push(...data.markers);
          return;
        }
        data.markers.forEach((marker) => self.addMarker(marker));
      }
    });

    // Remove marker
    // The server addresses a station by its callsign key, not by a marker id
    // ("current_<packet id>"); resolve either.
    self.handleEvent("remove_marker", (data: { id: string }) => {
      if (self.markers?.has(String(data.id))) {
        self.removeMarker(data.id);
      } else {
        self.removeMarkerByIdOrCallsign(data.id);
      }
    });

    // Remove markers in batch
    self.handleEvent("remove_markers_batch", (data: { ids: string[] }) => {
      data.ids.forEach((id) => self.removeMarkerByIdOrCallsign(id));
    });

    // Clear all markers
    self.handleEvent("clear_markers", () => {
      self.clearAllMarkers();
    });

    // Track/untrack a station: its markers move between the cluster group
    // and the dedicated unclustered layer.
    self.handleEvent(
      "set_tracked_callsign",
      (data: { callsign?: string }) => {
        self.setTrackedCallsign(data.callsign || "");
      },
    );

    // Update marker
    self.handleEvent("update_marker", (data: MarkerData) => {
      self.updateMarker(data);
    });

    // Zoom to location
    self.handleEvent(
      "zoom_to_location",
      (data: { lat: number; lng: number; zoom?: number }) => {
        if (!self.map) {
          console.error("Map not initialized, cannot zoom");
          return;
        }

        if (data.lat != null && data.lng != null) {
          const lat = parseFloat(data.lat.toString());
          const lng = parseFloat(data.lng.toString());
          const zoom = parseInt(data.zoom?.toString() || "12");

          // Validate coordinates
          if (!isValidCoordinate(lat, lng)) {
            console.error("Invalid coordinates for zoom:", lat, lng);
            return;
          }

          if (isNaN(zoom) || zoom < 1 || zoom > 20) {
            console.error("Invalid zoom level:", zoom);
            return;
          }

          try {
            // Force map size recalculation before zoom
            self.map.invalidateSize();

            // Use a slight delay to ensure map is ready
            setTimeout(() => {
              if (self.map) {
                // Generate a unique ID for this programmatic move
                const moveId = `move_${Date.now()}_${Math.random()}`;
                self.programmaticMoveId = moveId;

                // Clear any existing timeout
                if (self.programmaticMoveTimeout) {
                  clearTimeout(self.programmaticMoveTimeout);
                }

                // Set a timeout to clear the programmatic move flag
                // This ensures we don't block user interactions indefinitely
                self.programmaticMoveTimeout = setTimeout(() => {
                  if (self.programmaticMoveId === moveId) {
                    self.programmaticMoveId = undefined;
                    // moveend was suppressed for this move, so the
                    // server never learned the destination bounds. Report the
                    // final state once or the server keeps filtering packets
                    // against the pre-move viewport (e.g. no trail after
                    // tracking a callsign from an open map).
                    if (self.map && !self.isDestroyed && self.pushEvent) {
                      saveMapState(self.map, self.pushEvent.bind(self));
                    }
                  }
                }, 1500);

                self.map.setView([lat, lng], zoom, {
                  animate: true,
                  duration: 1,
                });

                // Check element dimensions after zoom
                const dimensionCheckTimeout = setTimeout(() => {
                  self.cleanupTimeouts = (self.cleanupTimeouts ?? []).filter(
                    (timeout) => timeout !== dimensionCheckTimeout,
                  );
                  // Check if map still exists and not destroyed
                  if (!self.map || self.isDestroyed) {
                    return;
                  }

                  const afterRect = self.el.getBoundingClientRect();

                  if (afterRect.width === 0 || afterRect.height === 0) {
                    console.error("Map element lost dimensions after zoom!");
                    // Try to restore dimensions
                    self.el.style.width = "100vw";
                    self.el.style.height = "100vh";
                    if (self.map) {
                      self.map.invalidateSize();
                    }
                  }
                }, 1000);

                // Store timeout for cleanup. Only the latest check matters: an
                // earlier one that is still pending is superseded by this one.
                (self.cleanupTimeouts ?? []).forEach((timeout) =>
                  clearTimeout(timeout),
                );
                self.cleanupTimeouts = [dimensionCheckTimeout];
              }
            }, 100);
          } catch (error) {
            console.error("Error during zoom operation:", error);
          }
        } else {
          console.warn("Missing lat/lng data for zoom operation:", data);
        }
      },
    );

    // Handle geolocation requests
    self.handleEvent("request_geolocation", () => {
      if ("geolocation" in navigator) {
        navigator.geolocation.getCurrentPosition(
          (position) => {
            if (
              !self.pushEvent ||
              typeof self.pushEvent !== "function" ||
              self.isDestroyed
            ) {
              return;
            }
            const { latitude, longitude } = position.coords;
            safePushEvent(self.pushEvent.bind(self), "set_location", { lat: latitude, lng: longitude });
          },
          (error) => {
            if (
              !self.pushEvent ||
              typeof self.pushEvent !== "function" ||
              self.isDestroyed
            ) {
              return;
            }
            console.warn("Geolocation error:", error.message);
            safePushEvent(self.pushEvent.bind(self), "geolocation_error", { error: error.message });
          },
        );
      } else {
        if (
          !self.pushEvent ||
          typeof self.pushEvent !== "function" ||
          self.isDestroyed
        ) {
          return;
        }
        console.warn("Geolocation not available");
        safePushEvent(self.pushEvent.bind(self), "geolocation_error", {
          error: "Geolocation not supported",
        });
      }
    });

    // Toggle trails visibility
    self.handleEvent("toggle_trails", (data: { show: boolean }) => {
      if (self.trailManager) {
        self.trailManager.setShowTrails(data.show);
      }
    });

    // Handle trail duration updates from LiveView
    self.handleEvent(
      "update_trail_duration",
      (data: { duration_hours: number }) => {
        if (self.trailManager) {
          self.trailManager.setTrailDuration(data.duration_hours);
        }
      },
    );

    // Handle new packets from LiveView
    self.handleEvent("new_packet", (data: MarkerData) => {
      try {
        // Skip if context is lost
        if (!self || !self.map || self.isDestroyed) {
          console.warn(
            "Map context not ready or destroyed, skipping new packet",
          );
          return;
        }

        // Check if map exists and has the hasLayer method
        if (!self.map.hasLayer) {
          console.warn(
            "Map hasLayer method not available, skipping new packet",
          );
          return;
        }

        // If heat layer is visible, we're in heat map mode - skip individual markers
        if (self.heatLayer && self.map.hasLayer(self.heatLayer)) {
          return;
        }

        // Check if there's already a marker for this callsign
        const incomingCallsign =
          data.callsign_group || data.callsign || data.id;

        if (incomingCallsign) {
          // Find existing live markers for this callsign using reverse index for O(1) lookup
          const markersToConvert: string[] = [];

          // Ensure markerStates exists
          if (!self.markerStates) {
            console.warn("markerStates not initialized, skipping conversion");
            return;
          }

          const existingIds = self.callsignIndex?.get(incomingCallsign);
          if (existingIds) {
            for (const id of existingIds) {
              const state = self.markerStates.get(id);
              if (
                state &&
                (!state.historical || state.is_most_recent_for_callsign) &&
                String(id) !== String(data.id)
              ) {
                markersToConvert.push(String(id));
              }
            }
          }

          // Convert existing live markers to historical dots by updating their icon
          markersToConvert.forEach((id) => {
            if (!self.markers || !self.markerStates) {
              console.warn(
                "markers or markerStates not available during conversion",
              );
              return;
            }
            const existingMarker = self.markers.get(id);
            const existingState = self.markerStates.get(id);

            if (existingMarker && existingState) {
              // Update the state to historical
              existingState.historical = true;
              existingState.is_most_recent_for_callsign = false;
              (self.historicalEvictionQueue ||= []).push(id);

              // Create new historical dot icon
              const historicalIconData = {
                id: String(id),
                lat: existingState.lat,
                lng: existingState.lng,
                callsign: existingState.callsign || incomingCallsign,
                callsign_group:
                  existingState.callsign_group || incomingCallsign,
                symbol_table_id: existingState.symbol_table,
                symbol_code: existingState.symbol_code,
                historical: true,
                is_most_recent_for_callsign: false,
                popup: existingState.popup,
              };

              // Update the marker's icon to show as a dot
              existingMarker.setIcon(self.createMarkerIcon(historicalIconData));
              // Dots sit below station icons in the shared marker pane.
              existingMarker.setZIndexOffset(-1000);

              // Mark as historical
              (existingMarker as APRSMarker)._isHistorical = true;
              self.omsRemoveMarker(existingMarker);
            }
          });
        }

        // Add the new marker as the most recent for this callsign
        // Popups open only on the explicit highlight path; absent openPopup
        // must not open — otherwise every live packet pops a popup.
        const shouldOpenPopup = data.openPopup === true;
        self.addMarker({
          ...data,
          historical: false,
          is_most_recent_for_callsign: true,
          callsign_group:
            data.callsign_group || data.callsign || incomingCallsign,
          popup: data.popup,
          openPopup: shouldOpenPopup,
        });
      } catch (error) {
        console.error("Error in new_packet handler:", error);
      }
    });

    // Handle batched new packets from LiveView (performance optimization)
    self.handleEvent(
      "new_packets",
      (payload: {
        packets: MarkerData[];
        convert_to_historical?: string[];
      }) => {
        try {
          if (!self || !self.map || self.isDestroyed) return;
          if (!self.map.hasLayer) return;
          if (self.heatLayer && self.map.hasLayer(self.heatLayer)) return;
          if (!self.markerStates || !self.markers) return;

          const packets = payload.packets;
          if (!packets || packets.length === 0) return;

          // Phase 1: Find markers to convert to historical dots.
          // If the server provides convert_to_historical callsign keys, use
          // those for a targeted lookup instead of scanning all markerStates.
          const serverConvertKeys = payload.convert_to_historical;
          let markersToConvert: string[] = [];

          // Single pass: build new IDs set and callsigns to convert
          const allNewIds = new Set<string>();
          const callsignsToConvert: Set<string> = new Set();
          if (serverConvertKeys && serverConvertKeys.length > 0) {
            for (const cs of serverConvertKeys) callsignsToConvert.add(cs);
            for (const data of packets) {
              if (data.id) allNewIds.add(String(data.id));
            }
          } else {
            for (const data of packets) {
              if (data.id) allNewIds.add(String(data.id));
              const cs = data.callsign_group || data.callsign || data.id;
              if (cs) callsignsToConvert.add(cs);
            }
          }

          // Use callsignIndex for O(1) lookup per callsign instead of scanning all markerStates
          if (self.callsignIndex) {
            for (const cs of callsignsToConvert) {
              const ids = self.callsignIndex.get(cs);
              if (!ids) continue;
              for (const id of ids) {
                if (allNewIds.has(String(id))) continue;
                const state = self.markerStates.get(id);
                if (
                  state &&
                  (!state.historical || state.is_most_recent_for_callsign)
                ) {
                  markersToConvert.push(String(id));
                }
              }
            }
          }

          // Phase 2: Convert all existing live markers to historical dots
          for (const id of markersToConvert) {
            const existingMarker = self.markers.get(id);
            const existingState = self.markerStates.get(id);
            if (existingMarker && existingState) {
              existingState.historical = true;
              existingState.is_most_recent_for_callsign = false;
              (self.historicalEvictionQueue ||= []).push(id);
              const incomingCallsign =
                existingState.callsign_group || existingState.callsign;
              const historicalIconData = {
                id: String(id),
                lat: existingState.lat,
                lng: existingState.lng,
                callsign: existingState.callsign || incomingCallsign,
                callsign_group:
                  existingState.callsign_group || incomingCallsign,
                symbol_table_id: existingState.symbol_table,
                symbol_code: existingState.symbol_code,
                historical: true,
                is_most_recent_for_callsign: false,
                popup: existingState.popup,
              };
              existingMarker.setIcon(self.createMarkerIcon(historicalIconData));
              // Dots sit below station icons in the shared marker pane.
              existingMarker.setZIndexOffset(-1000);
              (existingMarker as APRSMarker)._isHistorical = true;
              self.omsRemoveMarker(existingMarker);
            }
          }

          // Phase 3: Add all new markers
          for (const data of packets) {
            const shouldOpenPopup = data.openPopup === true;
            const incomingCallsign =
              data.callsign_group || data.callsign || data.id;
            self.addMarker({
              ...data,
              historical: false,
              is_most_recent_for_callsign: true,
              callsign_group: incomingCallsign,
              popup: data.popup,
              openPopup: shouldOpenPopup,
            });
          }
        } catch (error) {
          console.error("Error in new_packets handler:", error);
        }
      },
    );

    // Handle highlighting the latest packet (open its popup)
    self.currentPopupMarkerId = null;
    self.userOpenedPopupMarkerId = null;
    self.handleEvent("highlight_packet", (data: { id: string }) => {
      if (!data.id || !self.markers || !self.markerStates) return;
      if (self.userOpenedPopupMarkerId) return;

      // Close previous popup if open
      if (
        self.currentPopupMarkerId &&
        self.markers.has(self.currentPopupMarkerId)
      ) {
        const prevMarker = self.markers.get(self.currentPopupMarkerId);
        if (prevMarker && prevMarker.closePopup) prevMarker.closePopup();
      }
      // Try to open popup directly first if marker exists
      const marker = self.markers.get(data.id);
      if (marker && marker.openPopup) {
        ensureMarkerPopup(marker as APRSMarker);
        marker.openPopup();
      } else {
        // Fallback: re-add marker with openPopup flag if it doesn't exist.
        // markerStates stores a MarkerState, not the MarkerData addMarker
        // expects — translate the field names (symbol_table → symbol_table_id)
        // and carry the stored timestamp/path so the recreated marker renders
        // the real APRS symbol and doesn't mint a fresh trail point.
        const state = self.markerStates.get(data.id) as
          | StoredMarkerState
          | undefined;
        if (state) {
          self.addMarker({
            id: data.id,
            lat: state.lat,
            lng: state.lng,
            callsign: state.callsign,
            callsign_group: state.callsign_group,
            symbol_table_id: state.symbol_table,
            symbol_code: state.symbol_code,
            popup: state.popup,
            historical: state.historical,
            is_most_recent_for_callsign: state.is_most_recent_for_callsign,
            timestamp: state.timestamp,
            path: state.path,
            openPopup: true,
          });
        }
      }
      self.currentPopupMarkerId = data.id;
    });

    // Handle historical packets during replay
    self.handleEvent("historical_packet", (data: MarkerData) => {
      self.addMarker({
        ...data,
        historical: true,
        popup: data.popup,
      });
    });

    // Handle bulk loading of historical packets
    // Server pre-sorts by callsign group with chronological order within each group
    self.handleEvent(
      "add_historical_packets",
      (data: { packets: MarkerData[] }) => {
        if (data.packets && Array.isArray(data.packets)) {
          for (const packet of data.packets) {
            try {
              self.addMarker({
                ...packet,
                historical: true,
                popup: packet.popup,
              });
            } catch (error) {
              console.error("Error adding historical packet:", error, packet);
            }
          }
        }
      },
    );

    // Handle progressive loading of historical packets (batch processing)
    // Server pre-sorts by callsign group with chronological order within each group
    self.handleEvent(
      "add_historical_packets_batch",
      (data: { packets: MarkerData[]; batch: number; is_final: boolean }) => {
        console.debug("Received add_historical_packets_batch event:", {
          packetCount: data.packets?.length || 0,
          batch: data.batch,
          is_final: data.is_final,
        });
        try {
          if (data.packets && Array.isArray(data.packets)) {
            for (const packet of data.packets) {
              try {
                self.addMarker({
                  ...packet,
                  historical: true,
                  popup: packet.popup,
                });
              } catch (error) {
                console.error(
                  "Error adding historical packet:",
                  error,
                  packet,
                );
              }
            }
          }
        } catch (error) {
          console.error("Error processing historical packets batch:", error);
        }
      },
    );

    // Handle clearing historical packets
    self.handleEvent("clear_historical_packets", () => {
      // Remove only historical markers (preserve live markers and their trails)
      const markersToRemove: string[] = [];
      self.markers!.forEach((marker: APRSMarker, id: string) => {
        const markerState = self.markerStates!.get(String(id));
        // Only remove markers that are explicitly historical
        if (
          (marker as APRSMarker)._isHistorical ||
          (markerState && markerState.historical)
        ) {
          markersToRemove.push(String(id));
        }
      });

      // Remove historical markers without affecting trails of live markers.
      // removeMarkerWithoutTrail also drops the id from callsignIndex and
      // unregisters the marker from OMS — the inline removal used to skip
      // both, leaving ghost ids and stale OMS entries on every reload.
      markersToRemove.forEach((id) => {
        self.removeMarkerWithoutTrail(id);
      });

      // Make sure trail layer is visible and on top
      if (self.trailLayer) {
        self.trailLayer.bringToFront();
      }
    });

    // Handle drawing RF path lines when hovering over a station
    self.handleEvent(
      "draw_rf_path",
      (data: {
        station_lat: number;
        station_lng: number;
        path_stations: Array<{ callsign: string; lat: number; lng: number }>;
      }) => {
        if (!self.map || !data.path_stations || data.path_stations.length === 0)
          return;

        // Validate initial station coordinates
        if (!isFinite(data.station_lat) || !isFinite(data.station_lng)) {
          console.warn("Invalid initial station coordinates for RF path:", {
            lat: data.station_lat,
            lng: data.station_lng,
          });
          return;
        }

        // Clear any existing path lines
        if (self.rfPathLines) {
          self.rfPathLines.forEach((line) => self.map!.removeLayer(line));
        }
        self.rfPathLines = [];

        // Draw lines from station to each digipeater/igate in sequence
        let prevLat = data.station_lat;
        let prevLng = data.station_lng;

        data.path_stations.forEach((station, index) => {
          // Validate coordinates before drawing
          if (
            !isFinite(prevLat) ||
            !isFinite(prevLng) ||
            !isFinite(station.lat) ||
            !isFinite(station.lng)
          ) {
            console.warn("Invalid coordinates for RF path:", {
              prevLat,
              prevLng,
              station,
            });
            return;
          }

          // Draw line from previous position to this station
          const line = L.polyline(
            [
              [prevLat, prevLng],
              [station.lat, station.lng],
            ],
            {
              color: "#FF6B6B",
              weight: 3,
              opacity: 0.8,
              dashArray: index === 0 ? undefined : "5, 10", // Solid line for first hop, dashed for subsequent
            },
          );

          line.addTo(self.map!);
          self.rfPathLines.push(line);

          // Add a small circle marker at the digipeater/igate location
          const circle = L.circleMarker([station.lat, station.lng], {
            radius: 6,
            fillColor: "#2563eb",
            color: "#fff",
            weight: 2,
            opacity: 1,
            fillOpacity: 0.8,
          });

          circle.bindTooltip(escapeHtml(station.callsign || ""), {
            permanent: false,
            direction: "top",
            offset: [0, -10],
          });

          circle.addTo(self.map!);
          self.rfPathLines.push(circle);

          // Update prev position for next line
          prevLat = station.lat;
          prevLng = station.lng;
        });
      },
    );

    // Handle clearing RF path lines
    self.handleEvent("clear_rf_path", () => {
      self.clearRfPathLines();
    });

    // Resize map when slideover toggles (class changes handled by LiveView JS commands)
    self.mapResizeHandler = () => {
      setTimeout(() => {
        if (self.map) {
          self.map.invalidateSize();
        }
      }, 350);
    };
    self.el.addEventListener("phx:map-resize", self.mapResizeHandler);

    // Handle bounds-based marker filtering
    self.handleEvent(
      "filter_markers_by_bounds",
      (data: { bounds: BoundsData }) => {
        if (data.bounds) {
          // Create Leaflet bounds object from server data. Antimeridian
          // viewports arrive as west > east, so build them wrap-aware or
          // Leaflet collapses them into a near-world box that never prunes
          // by longitude.
          const [southWest, northEast] = wrapAwareBoundsCorners(data.bounds);
          const bounds = L.latLngBounds(southWest, northEast);
          self.removeMarkersOutsideBounds(bounds);
        }
      },
    );

    // Handle clearing all markers and reloading visible ones
    self.handleEvent("clear_and_reload_markers", () => {
      // This event is just a trigger - the server will handle clearing and adding markers
    });

    // Handle clear_all_markers event
    self.handleEvent("clear_all_markers", () => {
      // Clear trail line if present
      if (self.trailLine) {
        self.map?.removeLayer(self.trailLine);
        self.trailLine = undefined;
      }

      // Modified to preserve historical trails - only removes non-historical markers
      self.clearAllMarkers();

      // Force trail layer to front to ensure visibility
      if (self.trailLayer) {
        self.trailLayer.bringToFront();
      }
    });

    // Handle heat map data for low zoom levels
    self.handleEvent("show_heat_map", (data: { heat_points: HeatLatLng[] }) => {
      try {
        if (!self.map || self.isDestroyed) {
          console.warn("Map not ready or destroyed, skipping heat map update");
          return;
        }

        // Clear trail line if present
        if (self.trailLine) {
          self.map.removeLayer(self.trailLine);
          self.trailLine = undefined;
        }

        if (!L.heatLayer) {
          console.error("Leaflet.heat plugin not loaded!");
          return;
        }

        if (!self.heatLayer) {
          try {
            self.heatLayer = L.heatLayer([], {
              radius: 25,
              blur: 15,
              maxZoom: 8,
              gradient: {
                0.4: "blue",
                0.65: "lime",
                0.85: "yellow",
                1.0: "red",
              },
            });
          } catch (error) {
            console.error("Failed to create heat layer:", error);
            return;
          }
        }

        // Convert heat points to format expected by Leaflet.heat.
        // Server pre-normalizes intensity to [0, 1] but validate defensively
        // so malformed rows can't distort the whole heat layer.
        const heatData = data.heat_points
          .filter(
            (point) =>
              isValidCoordinate(point.lat, point.lng) &&
              typeof point.intensity === "number" &&
              isFinite(point.intensity) &&
              point.intensity >= 0 &&
              point.intensity <= 1,
          )
          .map(
            (point) =>
              [point.lat, point.lng, point.intensity] as [
                number,
                number,
                number,
              ],
          );

        // Update heat layer data
        self.heatLayer.setLatLngs(heatData);

        // Show heat layer and hide marker layer
        if (!self.map.hasLayer(self.heatLayer)) {
          self.map.addLayer(self.heatLayer);
        }
        if (self.markerLayer && self.map.hasLayer(self.markerLayer)) {
          self.map.removeLayer(self.markerLayer);
        }
        if (
          self.trackedMarkerLayer &&
          self.map.hasLayer(self.trackedMarkerLayer)
        ) {
          self.map.removeLayer(self.trackedMarkerLayer);
        }
      } catch (error) {
        console.error("Error in show_heat_map handler:", error);
      }
    });

    // Handle switching back to markers
    self.handleEvent("show_markers", () => {
      try {
        if (!self.map || self.isDestroyed) {
          console.warn("Map not ready or destroyed, skipping marker display");
          return;
        }

        // Clear trail line if present
        if (self.trailLine) {
          self.map.removeLayer(self.trailLine);
          self.trailLine = undefined;
        }

        // Hide heat layer and show marker layer
        if (self.heatLayer && self.map.hasLayer(self.heatLayer)) {
          self.map.removeLayer(self.heatLayer);
        }
        if (self.markerLayer && !self.map.hasLayer(self.markerLayer)) {
          self.map.addLayer(self.markerLayer);
        }
        if (
          self.trackedMarkerLayer &&
          !self.map.hasLayer(self.trackedMarkerLayer)
        ) {
          self.map.addLayer(self.trackedMarkerLayer);
        }
      } catch (error) {
        console.error("Error in show_markers handler:", error);
      }
    });

    // Handle trail line display for tracked callsigns at low zoom
    self.handleEvent("show_trail_line", (payload: BaseEventPayload) => {
      const data = payload as { callsign: string; points: Array<{ lat: number; lng: number; timestamp: string }> };

      if (!self.map) {
        console.warn("Map not initialized, cannot show trail line");
        return;
      }

      // Clear existing trail line if present
      if (self.trailLine) {
        self.map.removeLayer(self.trailLine);
        self.trailLine = undefined;
      }

      // Clear heat map if present (switching from heat map to trail line)
      if (self.heatLayer) {
        self.map.removeLayer(self.heatLayer);
        self.heatLayer = undefined;
      }

      // Filter out any invalid coordinates before building the polyline —
      // NaN / Infinity / out-of-range values make Leaflet render junk.
      const validPoints = data.points.filter((point) =>
        isValidCoordinate(point.lat, point.lng),
      );

      // If we have less than 2 valid points, don't draw a line
      if (validPoints.length < 2) {
        console.debug(
          `Not enough valid points for trail line: ${validPoints.length} of ${data.points.length}`,
        );
        return;
      }

      // Unwrap longitudes so a trail that crosses the antimeridian draws as a
      // short hop instead of a polyline that spans the whole world.
      const segments = splitTrailAtLargeHops(
        validPoints.map((p) => [p.lat, p.lng] as [number, number]),
      ).map(unwrapLongitudes);

      if (segments.length === 0) {
        return;
      }

      // Access Leaflet from window
      const L = window.L;

      // Create polyline
      self.trailLine = L.polyline(segments, {
        color: '#3B82F6',      // blue-500
        weight: 3,
        opacity: 0.8,
        lineCap: 'round',
        lineJoin: 'round',
        interactive: true
      });

      // Add to map
      self.trailLine.addTo(self.map);

      console.debug(`Trail line added for ${data.callsign} with ${validPoints.length} points`);
    });

    // Handle clearing trail line
    self.handleEvent("clear_trail_line", (_payload: BaseEventPayload) => {
      if (!self.map) {
        return;
      }

      // Remove trail line if present
      if (self.trailLine) {
        self.map.removeLayer(self.trailLine);
        self.trailLine = undefined;
        console.debug("Trail line cleared");
      }
    });
  },


  addMarker(data: MarkerData & { openPopup?: boolean }) {
    const self = this as unknown as LiveViewHookContext;
    const L = window.L;
    if (
      !data ||
      !data.id ||
      data.lat == null ||
      data.lng == null ||
      typeof data.lat !== "number" ||
      typeof data.lng !== "number"
    ) {
      console.warn("Invalid marker data:", data);
      return;
    }

    // Ensure maps are initialized
    if (!self.markers || !self.markerStates || !self.markerLayer) {
      console.warn("Map data structures not initialized, skipping marker add");
      return;
    }

    // Additional check to ensure map is fully ready
    if (
      !self.map ||
      !self.map.getContainer() ||
      typeof self.map.getZoom !== "function"
    ) {
      console.warn("Map not fully initialized, queueing marker:", data.id);
      if (!self.pendingMarkers) {
        self.pendingMarkers = [];
      }
      self.pendingMarkers.push(data);
      return;
    }

    // Extract coordinates - handle both direct values and nested arrays
    const lat = extractCoordinate(data.lat);
    const lng = extractCoordinate(data.lng);

    // Validate coordinates
    if (!isValidCoordinate(lat, lng)) {
      console.warn("Invalid coordinates for marker:", {
        id: data.id,
        lat,
        lng,
        callsign: data.callsign,
        rawLat: data.lat,
        rawLng: data.lng,
      });
      return;
    }

    // Check if marker already exists with same position and data
    const existingMarker = self.markers.get(data.id);
    const existingState = self.markerStates.get(data.id);

    if (existingMarker && existingState) {
      // Check if marker needs updating
      const currentPos = existingMarker.getLatLng();
      const positionChanged =
        Math.abs(currentPos.lat - lat) > 0.0001 ||
        Math.abs(currentPos.lng - lng) > 0.0001;
      const dataChanged =
        existingState.symbol_table !== data.symbol_table_id ||
        existingState.symbol_code !== data.symbol_code ||
        stripCacheBuster(existingState.popup) !== stripCacheBuster(data.popup);

      if (positionChanged && self.trailManager) {
        // Position changed, update trail
        const isHistoricalDot =
          data.historical && !data.is_most_recent_for_callsign;
        const timestamp = parseTimestamp(data.timestamp);
        // Use callsign_group for proper trail grouping
        const trailId = getTrailId(data);

        self.trailManager.addPosition(
          trailId,
          lat,
          lng,
          timestamp,
          isHistoricalDot,
          data.path,
        );
      }

      if (!positionChanged && !dataChanged) {
        // No changes needed, skip update
        // But if openPopup is requested and no user popup is locked, open it
        if (data.openPopup && existingMarker.openPopup && !self.userOpenedPopupMarkerId) {
          ensureMarkerPopup(existingMarker as APRSMarker);
          existingMarker.openPopup();
        }
        return;
      }
    }

    // Remove existing marker if it exists (without affecting trails since we're just replacing it)
    self.removeMarkerWithoutTrail(data.id);

    // When adding a "most recent" marker, convert any existing "current" markers
    // for the same callsign_group to historical dots. This prevents duplicate labels
    // when multiple senders report the same object (e.g. two stations tracking one radiosonde).
    if (data.is_most_recent_for_callsign && self.callsignIndex) {
      const csGroup = data.callsign_group || data.callsign;
      if (csGroup) {
        const existingIds = self.callsignIndex.get(csGroup);
        if (existingIds) {
          for (const eid of existingIds) {
            if (String(eid) === String(data.id)) continue;
            const eState = self.markerStates.get(eid);
            const eMarker = self.markers.get(eid);
            if (
              eState &&
              eMarker &&
              eState.is_most_recent_for_callsign
            ) {
              eState.historical = true;
              eState.is_most_recent_for_callsign = false;
              (self.historicalEvictionQueue ||= []).push(eid);
              eMarker.setIcon(
                self.createMarkerIcon({
                  id: String(eid),
                  lat: eState.lat,
                  lng: eState.lng,
                  callsign: eState.callsign || csGroup,
                  callsign_group: eState.callsign_group || csGroup,
                  symbol_table_id: eState.symbol_table,
                  symbol_code: eState.symbol_code,
                  historical: true,
                  is_most_recent_for_callsign: false,
                  popup: eState.popup,
                }),
              );
              // Dots sit below station icons in the shared marker pane.
              eMarker.setZIndexOffset(-1000);
              (eMarker as APRSMarker)._isHistorical = true;
              self.omsRemoveMarker(eMarker);
            }
          }
        }
      }
    }

    // Create marker - use simple dot for older historical positions, APRS icon for most recent
    const marker = L.marker([lat, lng], {
      icon: self.createMarkerIcon(data),
      // History dots sit below station icons in the shared marker pane; the
      // clicked-marker and spiderfier raises still work off this baseline.
      zIndexOffset: data.historical && !data.is_most_recent_for_callsign ? -1000 : 0,
    });
    (marker as APRSMarker)._markerId = data.id;
    (marker as APRSMarker)._popupData = data;

    if (data.popup) {
      marker.bindPopup(data.popup, { autoPan: false });
    }

    marker.on("popupclose", () => {
      if (self.userOpenedPopupMarkerId === data.id) {
        self.userOpenedPopupMarkerId = null;
      }
      if (
        !self.isDestroyed &&
        self.pushEvent &&
        typeof self.pushEvent === "function"
      ) {
        safePushEvent(self.pushEvent.bind(self), "popup_closed", {});
      }
    });

    // Handle marker click
    marker.on("click", () => {
      // Don't open popup if the marker is managed by OMS and there are nearby markers
      // The OMS will handle the click and open the popup after spiderfying
      if (self.oms && marker._oms && marker._omsData) {
        // Marker is currently spiderfied, allow normal popup
        self.userOpenedPopupMarkerId = data.id;
        ensureMarkerPopup(marker as APRSMarker);
        if (marker.openPopup) marker.openPopup();
      } else if (!self.oms || !marker._oms) {
        // Normal marker not managed by OMS
        self.userOpenedPopupMarkerId = data.id;
        ensureMarkerPopup(marker as APRSMarker);
        if (marker.openPopup) marker.openPopup();
      }
      // If marker._oms is true but no _omsData, let OMS handle it (will spiderfy)

      // Bring the clicked marker to front without a DOM scan: raise it from
      // its own (y-based) z-index and the last raise, see clickedMarkerZIndex.
      if (marker.getElement) {
        const element = marker.getElement();
        if (element) {
          self.markerZIndexCounter = clickedMarkerZIndex(element.style.zIndex, self.markerZIndexCounter);
          element.style.zIndex = self.markerZIndexCounter.toString();
        }
      }

      // Use bound pushEvent function to preserve context
      if (
        self.pushEvent &&
        typeof self.pushEvent === "function" &&
        !self.isDestroyed
      ) {
        safePushEvent(self.pushEvent.bind(self), "marker_clicked", {
          id: data.id,
          callsign: data.callsign,
          lat: lat,
          lng: lng,
        });
      }
    });

    // Handle marker hover for RF path visualization. Hover-start is debounced:
    // without it, sweeping the cursor across a dense cluster fires a
    // marker_hover_start (and a DB-backed path lookup) per marker crossed.
    if (data.path && data.path.trim() !== "") {
      let hoverTimer: number | null = null;
      let hoverActive = false;

      marker.on("mouseover", () => {
        clearTimeout(hoverTimer as number);
        hoverTimer = setTimeout(() => {
          hoverTimer = null;
          // Check if LiveView is still connected before sending event
          if (
            self.pushEvent &&
            typeof self.pushEvent === "function" &&
            !self.isDestroyed
          ) {
            hoverActive = safePushEvent(self.pushEvent.bind(self), "marker_hover_start", {
              id: data.id,
              callsign: data.callsign,
              path: data.path,
              lat: lat,
              lng: lng,
            });
          } else {
            console.warn("LiveView not connected, cannot send hover event");
          }
        }, 150);
      });

      marker.on("mouseout", () => {
        if (hoverTimer) {
          clearTimeout(hoverTimer);
          hoverTimer = null;
        }
        // Only send hover_end if a start actually fired.
        if (!hoverActive) return;
        hoverActive = false;
        if (
          self.pushEvent &&
          typeof self.pushEvent === "function" &&
          !self.isDestroyed
        ) {
          safePushEvent(self.pushEvent.bind(self), "marker_hover_end", {
            id: data.id,
          });
        }
      });
    }

    // Mark historical markers for identification
    if (data.historical) {
      (marker as APRSMarker)._isHistorical = true;
    }

    // Add to map and store reference. Tracked-station markers go to the
    // unclustered layer so their positions never collapse into a bubble.
    const isTracked =
      self.trackedMarkerLayer !== undefined &&
      self.isTrackedCallsign(data.callsign, data.callsign_group);
    marker.addTo(
      isTracked ? self.trackedMarkerLayer! : self.markerLayer,
    );
    self.markers.set(data.id, marker);

    // Track eviction order for historical markers: when the cap trips we
    // remove the OLDEST entries, not arbitrary Map-order ones. Stale queue
    // entries (already removed) are skipped cheaply at eviction time.
    if (data.historical && !data.is_most_recent_for_callsign) {
      (self.historicalEvictionQueue ||= []).push(data.id);
    }

    // The queue is append-only; markers removed outside the eviction path
    // below leave stale ids. Compact it (keeping first-occurrence order for
    // live ids — alive.delete doubles as a dedup) before it can grow
    // unboundedly past the cap.
    const queue = (self.historicalEvictionQueue ||= []);
    if (queue.length > 20000) {
      const alive = new Set<string>();
      for (const id of queue) {
        const st = self.markerStates.get(id);
        if (st?.historical && !st.is_most_recent_for_callsign && self.markers.has(id)) {
          alive.add(id);
        }
      }
      self.historicalEvictionQueue = queue.filter((id) => alive.delete(id));
    }

    // Cap total markers to prevent unbounded memory growth
    if (self.markers.size > 10000) {
      let removed = 0;
      while (removed < 1000 && queue.length > 0 && self.markers.size > 9000) {
        const id = queue.shift()!;
        const state = self.markerStates.get(id);
        if (state?.historical && !state.is_most_recent_for_callsign) {
          self.removeMarkerWithoutTrail(id);
          removed++;
        }
      }
    }

    // Make sure historical markers and trails stay visible. A batch pushes
    // hundreds of markers, so share one timer instead of scheduling a
    // bringToFront per added marker.
    if (data.historical || data.is_most_recent_for_callsign) {
      if (self.trailLayer && !self.trailBringToFrontTimer) {
        self.trailBringToFrontTimer = setTimeout(() => {
          self.trailBringToFrontTimer = null;
          self.trailLayer?.bringToFront();
        }, 50);
      }
    }

    // Store marker state for optimization
    const storedState: StoredMarkerState = {
      lat: lat,
      lng: lng,
      symbol_table: data.symbol_table_id || "/",
      symbol_code: data.symbol_code || ">",
      popup: stripCacheBuster(data.popup),
      historical: data.historical,
      is_most_recent_for_callsign: data.is_most_recent_for_callsign,
      callsign_group: data.callsign_group || data.callsign,
      callsign: data.callsign,
      timestamp: data.timestamp,
      path: data.path,
    };
    self.markerStates.set(data.id, storedState);

    // Update callsign reverse index
    const csGroup = data.callsign_group || data.callsign;
    if (csGroup && self.callsignIndex) {
      let ids = self.callsignIndex.get(csGroup);
      if (!ids) {
        ids = new Set<string>();
        self.callsignIndex.set(csGroup, ids);
      }
      ids.add(data.id);
    }

    if (data.is_most_recent_for_callsign) {
      self.scheduleLabelRestack();
    }

    if (isTracked) {
      self.scheduleTrackedDeclutter();
    }

    // Initialize trail for new marker - always add to trail for line drawing
    if (self.trailManager) {
      const isHistoricalDot =
        data.historical && !data.is_most_recent_for_callsign;
      const timestamp = parseTimestamp(data.timestamp);
      // Use callsign_group for proper trail grouping
      const trailId = getTrailId(data);

      self.trailManager.addPosition(
        trailId,
        lat,
        lng,
        timestamp,
        isHistoricalDot,
        data.path,
      );
    }

    // Open popup if requested and no user popup is locked
    if (data.openPopup && marker.openPopup && !self.userOpenedPopupMarkerId) {
      ensureMarkerPopup(marker as APRSMarker);
      marker.openPopup();
    }

    // Add to OMS for overlapping marker handling (only most recent packets with icons)
    // Fallback: if is_most_recent_for_callsign is undefined, exclude historical markers as before
    const shouldAddToOms =
      data.is_most_recent_for_callsign === true ||
      (data.is_most_recent_for_callsign == null &&
        !(marker as APRSMarker)._isHistorical);
    if (
      self.oms &&
      marker &&
      self.map &&
      !marker._isClusterMarker &&
      shouldAddToOms
    ) {
      self.oms.addMarker(marker);
    }
  },

  // A marker that stopped being its callsign's current position is now a trail
  // dot. OMS must only hold current markers: a dot left registered gets
  // spiderfied together with the current marker it sits next to.
  omsRemoveMarker(marker: Marker) {
    const self = this as unknown as LiveViewHookContext;
    if (!self.oms) return;
    try {
      self.oms.removeMarker(marker);
    } catch (e) {
      console.debug("Error removing marker from OMS:", e);
    }
  },

  removeMarker(id: string) {
    const self = this as unknown as LiveViewHookContext;
    // Ensure id is a string
    const markerId = typeof id === "string" ? id : String(id);

    const marker = self.markers!.get(markerId);
    const markerState = self.markerStates!.get(markerId);

    if (marker) {
      try {
        // Remove marker from appropriate layer with safety checks.
        // markercluster's removeLayer handles an off-map group (queues the
        // removal for onAdd), so remove unconditionally — skipping removal
        // while the group is detached (heat-map mode) left permanent ghost
        // markers that reappeared when the layer came back.
        if (
          self.markerClusterGroup &&
          self.markerClusterGroup.hasLayer(marker)
        ) {
          self.markerClusterGroup.removeLayer(marker);
        } else if (self.markerLayer && self.markerLayer.hasLayer(marker)) {
          self.markerLayer.removeLayer(marker);
        }
        if (
          self.trackedMarkerLayer &&
          self.trackedMarkerLayer.hasLayer(marker)
        ) {
          self.trackedMarkerLayer.removeLayer(marker);
        }

        self.markers!.delete(markerId);
        self.markerStates!.delete(markerId);
      } catch (error) {
        console.error("Error removing marker:", markerId, error);
        // Still clean up tracking maps even if layer removal failed
        self.markers!.delete(markerId);
        self.markerStates!.delete(markerId);
      }
    }

    // Update callsign reverse index
    if (markerState && self.callsignIndex) {
      const csGroup = markerState.callsign_group || markerState.callsign;
      if (csGroup) {
        const ids = self.callsignIndex.get(csGroup);
        if (ids) {
          ids.delete(markerId);
          if (ids.size === 0) self.callsignIndex.delete(csGroup);
        }
      }
    }

    // Remove trail - use callsign_group for proper trail identification
    if (self.trailManager) {
      const trailId =
        markerState?.callsign_group || markerState?.callsign || markerId;
      self.trailManager.removeTrail(trailId);
    }

    if (self.oms && marker) {
      try {
        self.oms.removeMarker(marker);
      } catch (e) {
        console.debug("Error removing marker from OMS:", e);
      }
    }

    // Close the gap this marker left in any label stack it belonged to.
    if (markerState?.is_most_recent_for_callsign) {
      self.scheduleLabelRestack();
    }
  },

  updateMarker(data: MarkerData) {
    const self = this as unknown as LiveViewHookContext;
    if (!data.id) return;

    // The server mints a fresh id for every live payload, so an update for a
    // station that did not move carries an id no marker has. Resolve it to the
    // station's current marker instead of adding a duplicate, which would
    // demote the real marker and close its open popup.
    const markerId = self.markers!.has(data.id)
      ? data.id
      : (self.findCurrentMarkerId(data.callsign_group || data.callsign) ?? data.id);

    const existingMarker = self.markers!.get(markerId);
    if (existingMarker) {
      // Keep markerStates in sync with every mutation below — addMarker diffs
      // incoming data against this entry, so a stale entry makes the next
      // addMarker destroy and recreate a marker that is already correct.
      const existingState = self.markerStates!.get(markerId);

      // Update position if provided
      if (data.lat != null && data.lng != null) {
        const lat = parseFloat(data.lat.toString());
        const lng = parseFloat(data.lng.toString());
        if (isValidCoordinate(lat, lng)) {
          const currentPos = existingMarker.getLatLng();
          const positionChanged =
            Math.abs(currentPos.lat - lat) > 0.0001 ||
            Math.abs(currentPos.lng - lng) > 0.0001;

          if (positionChanged) {
            existingMarker.setLatLng([lat, lng]);
            if (existingState) {
              existingState.lat = lat;
              existingState.lng = lng;
            }
            if (self.trailManager) {
              const isHistoricalDot =
                data.historical && !data.is_most_recent_for_callsign;
              const timestamp = parseTimestamp(data.timestamp);
              // Use callsign_group for proper trail grouping
              const trailId = getTrailId(data);
              self.trailManager.addPosition(
                trailId,
                lat,
                lng,
                timestamp,
                isHistoricalDot,
                data.path,
              );
            }
          }
        }
      }

      // Update popup if provided — rebind only when one isn't already bound,
      // otherwise update content in place (rebinding churns DOM listeners).
      if (data.popup) {
        if (existingMarker.getPopup && existingMarker.getPopup()) {
          existingMarker.setPopupContent(data.popup);
        } else {
          existingMarker.bindPopup(data.popup, { autoPan: false });
        }
        if (existingState) {
          existingState.popup = stripCacheBuster(data.popup);
        }
      }

      // Sync the symbol fields the addMarker diff compares
      if (existingState) {
        if (data.symbol_table_id !== undefined) {
          existingState.symbol_table = data.symbol_table_id;
        }
        if (data.symbol_code !== undefined) {
          existingState.symbol_code = data.symbol_code;
        }
      }
    } else {
      // Marker doesn't exist, create it
      self.addMarker(data);
    }
  },

  clearAllMarkers() {
    const self = this as unknown as LiveViewHookContext;

    // Clear any RF path lines first
    self.clearRfPathLines();

    // Instead of clearing all markers, only remove non-historical and non-current markers
    const markersToPreserve = new Map();
    const statesToPreserve = new Map();

    // Identify historical markers and most recent markers to preserve
    self.markers!.forEach((marker, id) => {
      const markerState = self.markerStates!.get(String(id));
      const isHistorical =
        (marker as APRSMarker)._isHistorical ||
        (markerState && markerState.historical);
      const isMostRecent =
        markerState && markerState.is_most_recent_for_callsign;

      // Keep historical markers and current position markers
      if (isHistorical || isMostRecent) {
        markersToPreserve.set(String(id), marker);
        if (markerState) {
          statesToPreserve.set(String(id), markerState);
        }
      } else {
        // Remove only non-historical, non-current markers
        self.markerLayer!.removeLayer(marker);
        if (self.trackedMarkerLayer) {
          self.trackedMarkerLayer.removeLayer(marker);
        }
      }
    });

    // Replace the markers and states with just the preserved ones
    self.markers!.clear();
    self.markerStates!.clear();
    if (self.callsignIndex) self.callsignIndex.clear();

    markersToPreserve.forEach((marker, id) => {
      self.markers!.set(id, marker);
    });

    statesToPreserve.forEach((state, id) => {
      self.markerStates!.set(id, state);

      // Rebuild callsign index from preserved markers
      if (self.callsignIndex) {
        const csGroup = state.callsign_group || state.callsign;
        if (csGroup) {
          let ids = self.callsignIndex.get(csGroup);
          if (!ids) {
            ids = new Set<string>();
            self.callsignIndex.set(csGroup, ids);
          }
          ids.add(id);
        }
      }
    });

    // Rebuild OMS with preserved markers
    if (self.oms) {
      markersToPreserve.forEach((marker, id) => {
        const state = self.markerStates!.get(String(id));
        const shouldAddToOms =
          state?.is_most_recent_for_callsign === true ||
          (state?.is_most_recent_for_callsign == null &&
            !(marker as APRSMarker)._isHistorical);
        if (!(marker as APRSMarker)._isClusterMarker && shouldAddToOms) {
          try { self.oms!.addMarker(marker); } catch (e) { /* ignore */ }
        }
      });
    }

    // Don't clear trails - keep them visible
    // if (self.trailManager) {
    //   self.trailManager.clearAllTrails();
    // }

    // Make sure trail layer is on top
    if (self.trailLayer) {
      setTimeout(() => self.trailLayer?.bringToFront(), 100);
    }
  },

  removeMarkersOutsideBounds(bounds: L.LatLngBounds) {
    const self = this as unknown as LiveViewHookContext;
    if (!bounds || !self.markers) return;

    // Hysteresis margin: only prune markers well outside the viewport so
    // stations near the edge don't flicker during small pans. Without any
    // pruning of most-recent markers, panning across the map accumulated
    // hundreds of stale off-screen markers until the periodic cleanup.
    const expanded = bounds.pad(0.5);

    const markersToRemove: string[] = [];

    self.markers!.forEach((marker: L.Marker, id: string) => {
      const markerState = self.markerStates!.get(String(id));

      // Tracked-station markers live outside the cluster group and must
      // survive pans so the full track stays drawn. Untracked historical
      // markers get pruned with everything else.
      if (
        self.isTrackedCallsign(
          markerState?.callsign,
          markerState?.callsign_group,
        )
      ) {
        return;
      }

      const position = marker.getLatLng();
      const lat = position.lat;
      const lng = position.lng;

      // Check latitude bounds (straightforward)
      const latOutOfBounds =
        lat < expanded.getSouth() || lat > expanded.getNorth();

      // Check longitude bounds. With worldCopyJump, getBounds() can return
      // east > 180 (e.g. west=170, east=210), and pad() widens it further —
      // so instead of branching on whether the bounds "cross" the
      // antimeridian, wrap the marker's longitude into the bounds' own
      // [west, west+360) range and compare against east directly. A marker
      // at lng=-170 inside a 170..210 viewport wraps to 190 and survives.
      const west = expanded.getWest();
      const east = expanded.getEast();
      const lngSpan = east - west;
      const wrappedLng = lngSpan >= 360 ? lng : lng - 360 * Math.floor((lng - west) / 360);
      const lngOutOfBounds = lngSpan >= 360 ? false : wrappedLng > east;

      // Check if marker is outside the expanded bounds
      if (latOutOfBounds || lngOutOfBounds) {
        markersToRemove.push(id);
      }
    });

    // Remove out-of-bounds markers without affecting trails
    markersToRemove.forEach((id) => self.removeMarkerWithoutTrail(String(id)));
  },

  clearRfPathLines() {
    const self = this as unknown as LiveViewHookContext;
    if (self.rfPathLines && self.rfPathLines.length > 0) {
      self.rfPathLines.forEach((line) => {
        try {
          if (self.map && self.map.hasLayer(line)) {
            self.map.removeLayer(line);
          }
        } catch (e) {
          console.debug("Error removing RF path line:", e);
        }
      });
      self.rfPathLines = [];
    }
  },

  // True when a marker's callsign or callsign_group belongs to the tracked
  // station. Both fields are checked: for objects, callsign_group is the
  // object name while callsign stays the sending station. Matching goes
  // both directions across the SSID boundary — tracking "W5ISP" unclusters
  // every "W5ISP-*" marker, and tracking "W5ISP-9" also unclusters markers
  // whose callsign_group is the base "W5ISP" (which is how
  // build_packet_data groups same-base SSIDs).
  isTrackedCallsign(callsign: string | undefined | null, callsignGroup?: string | undefined | null) {
    const self = this as unknown as LiveViewHookContext;
    const tracked = self.trackedCallsign;
    if (!tracked) return false;
    const matches = (value: string | undefined | null) => {
      if (!value) return false;
      const cs = value.toUpperCase();
      return (
        cs === tracked ||
        cs.startsWith(tracked + "-") ||
        tracked.startsWith(cs + "-")
      );
    };
    return matches(callsign) || matches(callsignGroup);
  },

  // Show or hide a marker without touching layer/OMS/trail bookkeeping.
  // Hidden tracked markers keep their map position and trail contribution.
  setMarkerHidden(marker: Marker, hidden: boolean) {
    const el = marker.getElement ? marker.getElement() : null;
    if (el) el.style.display = hidden ? "none" : "";
  },

  // Server tells us which station is being tracked; re-home its markers.
  setTrackedCallsign(callsign: string) {
    const self = this as unknown as LiveViewHookContext;
    const normalized = callsign.trim().toUpperCase();
    if (normalized === (self.trackedCallsign || "")) return;

    self.trackedCallsign = normalized;

    // Move every existing marker to the right layer. Markers returning to
    // the cluster group must be unhidden first — a display:none element
    // stays hidden inside a cluster too.
    self.markers!.forEach((marker, id) => {
      const state = self.markerStates!.get(String(id));
      const tracked = self.isTrackedCallsign(
        state?.callsign,
        state?.callsign_group,
      );
      if (tracked) {
        if (!self.trackedMarkerLayer!.hasLayer(marker)) {
          self.markerLayer!.removeLayer(marker);
          self.trackedMarkerLayer!.addLayer(marker);
        }
      } else if (
        self.trackedMarkerLayer &&
        self.trackedMarkerLayer.hasLayer(marker)
      ) {
        self.trackedMarkerLayer.removeLayer(marker);
        self.setMarkerHidden(marker, false);
        self.markerLayer!.addLayer(marker);
      }
    });

    self.scheduleTrackedDeclutter();
    self.scheduleLabelRestack();
  },

  // Coalesce declutter passes so a batch of marker adds costs one pass.
  scheduleTrackedDeclutter() {
    const self = this as unknown as LiveViewHookContext;
    if (self.declutterScheduled) return;
    self.declutterScheduled = true;
    requestAnimationFrame(() => {
      self.declutterScheduled = false;
      if (!self.isDestroyed) self.declutterTrackedMarkers();
    });
  },

  // Thin tracked-station markers that overlap on screen. Markers are
  // hidden, never removed — trails, OMS state, and re-showing on zoom-out
  // all keep working. Keep the newest position per neighborhood so the
  // track head is always visible.
  declutterTrackedMarkers() {
    const self = this as unknown as LiveViewHookContext;
    if (!self.map || !self.markers || !self.markerStates) return;
    if (!self.trackedCallsign || !self.trackedMarkerLayer) return;

    // Collect tracked markers with their screen positions and timestamps.
    const candidates: {
      marker: Marker;
      x: number;
      y: number;
      ts: number;
    }[] = [];
    self.markers.forEach((marker, id) => {
      const state = self.markerStates!.get(String(id));
      if (!self.isTrackedCallsign(state?.callsign, state?.callsign_group)) {
        return;
      }
      const pt = self.map!.latLngToLayerPoint(marker.getLatLng());
      candidates.push({
        marker,
        x: pt.x,
        y: pt.y,
        ts: parseTimestamp(state?.timestamp),
      });
    });

    if (candidates.length === 0) return;

    // Newest first: the most recent position always survives.
    candidates.sort((a, b) => b.ts - a.ts);

    // Greedy minimum-distance thinning: keep a candidate unless a kept
    // marker is already within TRACKED_MIN_SEPARATION_PX. A spatial grid
    // bounds the neighbor checks to 3x3 cells.
    const cell = TRACKED_MIN_SEPARATION_PX;
    const kept: Record<string, { x: number; y: number }[]> = {};
    const cellKey = (x: number, y: number) =>
      `${Math.floor(x / cell)},${Math.floor(y / cell)}`;

    for (const c of candidates) {
      const cx = Math.floor(c.x / cell);
      const cy = Math.floor(c.y / cell);
      let hidden = false;
      for (let gx = cx - 1; gx <= cx + 1 && !hidden; gx++) {
        for (let gy = cy - 1; gy <= cy + 1 && !hidden; gy++) {
          const list = kept[`${gx},${gy}`];
          if (!list) continue;
          for (const k of list) {
            const dx = c.x - k.x;
            const dy = c.y - k.y;
            if (dx * dx + dy * dy < cell * cell) {
              hidden = true;
              break;
            }
          }
        }
      }
      if (hidden) {
        self.setMarkerHidden(c.marker, true);
      } else {
        self.setMarkerHidden(c.marker, false);
        const key = cellKey(c.x, c.y);
        const list = kept[key];
        if (list) {
          list.push({ x: c.x, y: c.y });
        } else {
          kept[key] = [{ x: c.x, y: c.y }];
        }
      }
    }
  },

  // Coalesce restacks so a burst of marker updates costs one pass per frame.
  scheduleLabelRestack() {
    const self = this as unknown as LiveViewHookContext;
    if (self.labelRestackScheduled) return;
    self.labelRestackScheduled = true;
    requestAnimationFrame(() => {
      self.labelRestackScheduled = false;
      if (!self.isDestroyed) self.restackOverlappingLabels();
    });
  },

  // Move each callsign down a row until it no longer covers one already
  // placed. Markers keep their true coordinates; only the label moves.
  restackOverlappingLabels() {
    const self = this as unknown as LiveViewHookContext;
    if (!self.map || !self.markers || !self.markerStates) return;

    const labels: HTMLElement[] = [];
    self.markerStates.forEach((state, id) => {
      // Only the most recent packet per callsign carries a label.
      if (!state.is_most_recent_for_callsign) return;
      const marker = self.markers!.get(id);
      const el = marker && marker.getElement ? marker.getElement() : null;
      if (!el) return;
      const label = el.querySelector(
        ".aprs-marker-label",
      ) as HTMLElement | null;
      if (label) labels.push(label);
    });
    if (labels.length === 0) return;

    // Reset only labels moved by a previous pass, then read all boxes in one
    // batch to keep this to a single layout pass.
    for (const label of labels) {
      if (label.style.top !== `${LABEL_BASE_TOP_PX}px`) {
        label.style.top = `${LABEL_BASE_TOP_PX}px`;
      }
    }
    const boxes = labels.map((label) => {
      const rect = label.getBoundingClientRect();
      return {
        label,
        text: label.textContent || "",
        x: rect.x,
        y: rect.y,
        w: rect.width,
      };
    });

    // Place in callsign order so a station keeps the same row from pass to
    // pass rather than shuffling as packets arrive.
    boxes.sort((a, b) => a.text.localeCompare(b.text));

    // Placed boxes are bucketed into bands one row tall, so a candidate only
    // has to be compared against the three bands it can possibly touch.
    const bands = new Map<number, { x: number; y: number; w: number }[]>();
    const collides = (x: number, y: number, w: number) => {
      const band = Math.floor(y / LABEL_ROW_HEIGHT_PX);
      for (let b = band - 1; b <= band + 1; b++) {
        const placed = bands.get(b);
        if (!placed) continue;
        for (const other of placed) {
          if (
            x < other.x + other.w &&
            other.x < x + w &&
            Math.abs(y - other.y) < LABEL_ROW_HEIGHT_PX
          ) {
            return true;
          }
        }
      }
      return false;
    };

    for (const box of boxes) {
      let row = 0;
      while (
        row < MAX_LABEL_ROWS - 1 &&
        collides(box.x, box.y + row * LABEL_ROW_HEIGHT_PX, box.w)
      ) {
        row++;
      }
      const y = box.y + row * LABEL_ROW_HEIGHT_PX;
      const band = Math.floor(y / LABEL_ROW_HEIGHT_PX);
      const placed = bands.get(band);
      if (placed) {
        placed.push({ x: box.x, y, w: box.w });
      } else {
        bands.set(band, [{ x: box.x, y, w: box.w }]);
      }
      if (row > 0) {
        box.label.style.top = `${LABEL_BASE_TOP_PX + row * LABEL_ROW_HEIGHT_PX}px`;
      }
    }
  },

  removeMarkerWithoutTrail(id: string) {
    const self = this as unknown as LiveViewHookContext;
    // Ensure id is a string
    const markerId = typeof id === "string" ? id : String(id);

    const marker = self.markers!.get(markerId);

    if (marker) {
      // Get state before deletion for index cleanup
      const state = self.markerStates!.get(markerId);

      try {
        // Remove marker from appropriate layer with safety checks.
        // markercluster's removeLayer handles an off-map group, so remove
        // unconditionally — see removeMarker above.
        if (
          self.markerClusterGroup &&
          self.markerClusterGroup.hasLayer(marker)
        ) {
          self.markerClusterGroup.removeLayer(marker);
        } else if (self.markerLayer && self.markerLayer.hasLayer(marker)) {
          self.markerLayer.removeLayer(marker);
        }
        if (
          self.trackedMarkerLayer &&
          self.trackedMarkerLayer.hasLayer(marker)
        ) {
          self.trackedMarkerLayer.removeLayer(marker);
        }

        // Always clean up the tracking maps
        self.markers!.delete(markerId);
        self.markerStates!.delete(markerId);
        // Note: We intentionally don't remove trails here
      } catch (error) {
        console.error("Error removing marker:", markerId, error);
        // Still clean up tracking maps even if layer removal failed
        self.markers!.delete(markerId);
        self.markerStates!.delete(markerId);
      }

      // Update callsign reverse index
      if (state && self.callsignIndex) {
        const csGroup = state.callsign_group || state.callsign;
        if (csGroup) {
          const ids = self.callsignIndex.get(csGroup);
          if (ids) {
            ids.delete(markerId);
            if (ids.size === 0) self.callsignIndex.delete(csGroup);
          }
        }
      }

      // Unregister from OMS like removeMarker does — otherwise removed
      // markers accumulate in oms.markers, show up as ghosts in spiderfy,
      // and block re-registration when the marker is re-created.
      if (self.oms) {
        try {
          self.oms.removeMarker(marker);
        } catch (e) {
          console.debug("Error removing marker from OMS:", e);
        }
      }
    }
  },

  // Id of the marker currently shown as the station icon for a callsign
  // group, or undefined when the group has none.
  findCurrentMarkerId(callsignGroup: string | undefined): string | undefined {
    const self = this as unknown as LiveViewHookContext;
    if (!callsignGroup) return undefined;

    const ids = self.callsignIndex?.get(callsignGroup);
    if (!ids) return undefined;

    for (const id of ids) {
      if (self.markerStates?.get(String(id))?.is_most_recent_for_callsign && self.markers?.has(String(id))) {
        return String(id);
      }
    }
    return undefined;
  },

  removeMarkerByIdOrCallsign(idOrCallsign: string) {
    const self = this as unknown as LiveViewHookContext;
    const key = String(idOrCallsign);

    if (self.markers?.has(key)) {
      self.removeMarkerWithoutTrail(key);
      return;
    }

    const markerIds = self.callsignIndex?.get(key);
    if (!markerIds) return;

    for (const markerId of Array.from(markerIds)) {
      const markerState = self.markerStates?.get(markerId);
      const isHistoricalTrailDot = markerState?.historical && !markerState.is_most_recent_for_callsign;
      if (!isHistoricalTrailDot) {
        self.removeMarkerWithoutTrail(markerId);
      }
    }
  },

  createMarkerIcon(data: MarkerData): L.DivIcon {
    const self = this as unknown as LiveViewHookContext;
    const L = window.L;
    // If this is the most recent for the callsign, always show the APRS icon
    if (data.is_most_recent_for_callsign) {
      // Remove any historical dot at the same position for this callsign
      // Use callsignIndex for O(1) lookup instead of scanning all markers
      if (self.markers && self.markerStates && self.callsignIndex && data.callsign_group) {
        const ids = self.callsignIndex.get(data.callsign_group);
        if (ids) {
          for (const id of ids) {
            const state = self.markerStates.get(String(id));
            if (
              state &&
              state.historical &&
              Math.abs(state.lat - data.lat) < 0.00001 &&
              Math.abs(state.lng - data.lng) < 0.00001
            ) {
              self.removeMarkerWithoutTrail(String(id));
            }
          }
        }
      }
      // Use server-generated symbol HTML if available
      if (data.symbol_table_id || data.symbol_code) {
        return createDivIcon(createSafeAprsSymbolHtml(data, true), {
          className: "aprs-station-marker",
          iconSize: [120, 32], // Increased width to accommodate callsign label
          iconAnchor: [16, 16],
        });
      }
    }

    // For historical packets that are not the most recent for their callsign,
    // show a simple dot instead of the full APRS symbol
    if (data.historical && !data.is_most_recent_for_callsign) {
      // Always show a red dot for historical positions
      const iconHtml = `<div style="
        width: 8px;
        height: 8px;
        background-color: #FF6B6B;
        border: 2px solid #FFFFFF;
        border-radius: 50%;
        opacity: 0.8;
        box-shadow: 0 0 2px rgba(0,0,0,0.3);
      " title="Historical position for ${escapeHtml(data.callsign || "")}"></div>`;

      return createDivIcon(iconHtml, {
        className: "historical-dot-marker",
        iconSize: [12, 12],
        iconAnchor: [6, 6],
      });
    }

    // Fallback: Use server-generated symbol HTML if available
    if (data.symbol_table_id || data.symbol_code) {
      return createDivIcon(createSafeAprsSymbolHtml(data, false));
    }

    // Final fallback: Simple dot
    const iconHtml = `<div style="
      width: 8px;
      height: 8px;
      background-color: #2563eb;
      border: 2px solid #FFFFFF;
      border-radius: 50%;
      opacity: 0.8;
      box-shadow: 0 0 2px rgba(0,0,0,0.3);
    " title="APRS Station: ${escapeHtml(data.callsign || "")}"></div>`;

    return createDivIcon(iconHtml, {
      iconSize: [12, 12],
      iconAnchor: [6, 6],
    });
  },

  destroyed() {
    const self = this as unknown as LiveViewHookContext;

    // Mark as destroyed immediately
    self.isDestroyed = true;

    // Disable pushEvent to prevent any events from being sent during cleanup
    const originalPushEvent = self.pushEvent;
    self.pushEvent = () => {}; // No-op function

    // Clear interval timer
    if (self.cleanupInterval !== undefined) {
      clearInterval(self.cleanupInterval);
      self.cleanupInterval = undefined;
    }

    // Clear programmatic move timeout
    if (self.programmaticMoveTimeout !== undefined) {
      clearTimeout(self.programmaticMoveTimeout);
      self.programmaticMoveTimeout = undefined;
    }

    // Clear size check timeout
    if (self.sizeCheckTimeout !== undefined) {
      clearTimeout(self.sizeCheckTimeout);
      self.sizeCheckTimeout = undefined;
    }

    // Clear initialization timeout
    if (self.initializationTimeout !== undefined) {
      clearTimeout(self.initializationTimeout);
      self.initializationTimeout = undefined;
    }

    // Clear any dimension check timeouts
    if (self.cleanupTimeouts !== undefined) {
      self.cleanupTimeouts.forEach((timeout: number) => {
        clearTimeout(timeout);
      });
      self.cleanupTimeouts = [];
    }

    // Clean up trail manager
    if (self.trailManager) {
      self.trailManager.destroy();
    }

    // Remove popup navigation event listener
    if (self.popupNavigationHandler) {
      document.removeEventListener("click", self.popupNavigationHandler);
      self.popupNavigationHandler = undefined;
    }

    // Close any open popups before cleanup
    if (self.map !== undefined) {
      try {
        self.map.closePopup();
      } catch (e) {
        console.debug("Error closing popup during cleanup:", e);
      }
    }

    if (self.boundsTimer !== undefined) {
      clearTimeout(self.boundsTimer);
      self.boundsTimer = undefined;
    }
    if (self.resizeHandler !== undefined) {
      window.removeEventListener("resize", self.resizeHandler);
      self.resizeHandler = undefined;
    }
    if (self.mapResizeHandler !== undefined) {
      self.el.removeEventListener("phx:map-resize", self.mapResizeHandler);
      self.mapResizeHandler = undefined;
    }

    // Remove map event handlers
    if (self.map !== undefined && self.mapEventHandlers !== undefined) {
      self.mapEventHandlers.forEach((handler, event) => {
        try {
          self.map.off(event, handler);
        } catch (e) {
          console.debug(`Error removing ${event} handler:`, e);
        }
      });
      self.mapEventHandlers.clear();
    }

    // Clear any RF path lines
    self.clearRfPathLines();

    // Remove all event listeners from markers before clearing layers
    if (self.markers !== undefined) {
      self.markers.forEach((marker: APRSMarker) => {
        try {
          marker.off(); // Remove all event listeners
          if (marker.getPopup()) {
            marker.unbindPopup(); // Unbind popup to prevent events
          }
        } catch (e) {
          console.debug(`Error cleaning up marker:`, e);
        }
      });
    }

    // Clean up OMS (OverlappingMarkerSpiderfier)
    if (self.oms !== undefined) {
      try {
        self.oms.clearMarkers();
        self.oms.clearListeners("click");
        self.oms.clearListeners("spiderfy");
        self.oms.clearListeners("unspiderfy");
        self.oms = undefined;
      } catch (e) {
        console.debug("Error cleaning up OMS:", e);
      }
    }

    // Clean up heat layer
    if (self.heatLayer !== undefined && self.map !== undefined) {
      try {
        if (self.map.hasLayer(self.heatLayer)) {
          self.map.removeLayer(self.heatLayer);
        }
        self.heatLayer = undefined;
      } catch (e) {
        console.debug("Error removing heat layer:", e);
      }
    }

    if (self.markerLayer !== undefined) {
      self.markerLayer!.clearLayers();
      // If it's a cluster group, remove it from the map
      if (self.markerClusterGroup !== undefined && self.map !== undefined) {
        try {
          self.map.removeLayer(self.markerClusterGroup);
          self.markerClusterGroup = undefined;
        } catch (e) {
          console.debug("Error removing cluster group:", e);
        }
      }
    }
    if (self.trackedMarkerLayer !== undefined) {
      try {
        self.trackedMarkerLayer.clearLayers();
        if (self.map !== undefined && self.map.hasLayer(self.trackedMarkerLayer)) {
          self.map.removeLayer(self.trackedMarkerLayer);
        }
        self.trackedMarkerLayer = undefined;
      } catch (e) {
        console.debug("Error removing tracked marker layer:", e);
      }
    }
    if (self.markers !== undefined) {
      self.markers!.clear();
    }
    if (self.markerStates !== undefined) {
      self.markerStates!.clear();
    }
    if (self.callsignIndex !== undefined) {
      self.callsignIndex!.clear();
    }
    if (self.map !== undefined) {
      self.map!.remove();
      self.map = undefined;
    }

    // Restore original pushEvent (though it won't be used since we're destroyed)
    self.pushEvent = originalPushEvent;
  },
};

// Strip the server-rendered cache-buster attribute (PopupComponent's
// `data-timestamp={@cache_buster}`, see data_builder.ex) from popup HTML
// before comparing/storing marker state, so a cache-buster-only diff isn't
// mistaken for a real content change. The raw `data.popup` (with the
// cache-buster intact) is still what's bound to Leaflet, since a fresh
// timestamp is what forces the popup DOM to actually refresh on reopen.
function stripCacheBuster(popupHtml: string | undefined): string {
  if (!popupHtml) return "";
  return popupHtml.replace(/\sdata-timestamp="\d+"/, "");
}

function ensureMarkerPopup(marker: APRSMarker): void {
  const markerWithPopup = marker as APRSMarker & { getPopup?: () => unknown };
  if (markerWithPopup.getPopup && markerWithPopup.getPopup()) return;

  const data = marker._popupData;
  if (!data) return;

  const popupHtml = data.popup || buildLazyPopupHtml(data);
  if (popupHtml) {
    marker.bindPopup(popupHtml, { autoPan: false });
  }
}

function buildLazyPopupHtml(data: MarkerData): string {
  const callsign = data.callsign || data.callsign_group || "";
  const encodedCallsign = encodeURIComponent(callsign);
  const timestampHtml = buildTimestampHtml(data.timestamp);
  const weatherLink = data.weather_link
    ? `<a href="/weather/${encodedCallsign}" class="aprs-info-link aprs-lv-link">weather charts</a>`
    : "";
  const commentHtml =
    !data.weather && data.comment
      ? `<div class="aprs-comment">${escapeHtml(String(data.comment))}</div>`
      : "";
  const weatherHtml = data.weather ? buildWeatherPopupHtml(data) : "";

  return `<div class="aprs-popup" data-timestamp="${Date.now()}">
      <div class="aprs-callsign">
        <strong><a href="/?call=${encodedCallsign}" class="aprs-lv-link">${escapeHtml(callsign)}</a></strong>
        <a href="/info/${encodedCallsign}" class="aprs-info-link aprs-lv-link">info</a>
        ${weatherLink}
      </div>
      ${data.weather ? '<div class="aprs-comment">Weather Report</div>' : commentHtml}
      ${timestampHtml}
      ${weatherHtml}
    </div>`;
}

function buildTimestampHtml(timestamp: MarkerData["timestamp"]): string {
  if (!timestamp) return "";

  const timestampMs = parseTimestamp(timestamp);
  const date = new Date(timestampMs);
  if (Number.isNaN(date.getTime())) return "";

  const utcTimestamp = date.toISOString().replace("T", " ").replace(/\.\d{3}Z$/, " UTC");
  return `<div class="aprs-timestamp">
      <div class="aprs-time-ago" data-timestamp-ms="${timestampMs}">${escapeHtml(timeAgo(timestampMs))}</div>
      <div class="text-slate-400">${escapeHtml(utcTimestamp)}</div>
    </div>`;
}

function timeAgo(timestampMs: number): string {
  const seconds = Math.max(0, Math.floor((Date.now() - timestampMs) / 1000));
  if (seconds < 60) return "less than a minute ago";

  const minutes = Math.floor(seconds / 60);
  if (minutes < 60) return `${minutes} minute${minutes === 1 ? "" : "s"} ago`;

  const hours = Math.floor(minutes / 60);
  if (hours < 24) return `${hours} hour${hours === 1 ? "" : "s"} ago`;

  const days = Math.floor(hours / 24);
  return `${days} day${days === 1 ? "" : "s"} ago`;
}

function buildWeatherPopupHtml(data: MarkerData): string {
  return `<hr style="margin-top: 4px; margin-bottom: 4px;" />
        Temperature: ${popupValue(data.temperature)}${popupValue(data.temp_unit)}<br />
        Humidity: ${popupValue(data.humidity)}%<br />
        Wind: ${popupValue(data.wind_direction)}° at ${popupValue(data.wind_speed)} ${popupValue(data.wind_unit)}, gusts to ${popupValue(data.wind_gust)} ${popupValue(data.gust_unit)}<br />
        Pressure: ${popupValue(data.pressure)} hPa<br />
        Rain (1h): ${popupValue(data.rain_1h)} ${popupValue(data.rain_1h_unit)}<br />
        Rain (24h): ${popupValue(data.rain_24h)} ${popupValue(data.rain_24h_unit)}<br />
        Rain (since midnight): ${popupValue(data.rain_since_midnight)} ${popupValue(data.rain_since_midnight_unit)}<br />`;
}

function popupValue(value: unknown): string {
  if (value === null || value === undefined || value === "") return "N/A";
  return escapeHtml(String(value));
}

// Helper to extract coordinate from various formats (number, string, or nested array)
function extractCoordinate(value: unknown): number {
  // Handle null/undefined
  if (value === null || value === undefined) {
    return NaN;
  }

  // Handle arrays (sometimes coordinates come as nested arrays)
  if (Array.isArray(value)) {
    // Recursively extract from first element if it's an array
    return extractCoordinate(value[0]);
  }

  // Handle numbers
  if (typeof value === "number") {
    return value;
  }

  // Handle strings
  if (typeof value === "string") {
    return parseFloat(value);
  }

  return NaN;
}


// Helper to create divIcon with common defaults
function createDivIcon(
  html: string,
  options: Partial<{
    className: string;
    iconSize: [number, number];
    iconAnchor: [number, number];
  }> = {},
) {
  return L.divIcon({
    html,
    className: options.className || "",
    iconSize: options.iconSize || [32, 32],
    iconAnchor: options.iconAnchor || [16, 16],
  });
}

// Build marker markup exclusively from validated APRS fields. Packet-derived
// strings are escaped before entering Leaflet's HTML-based divIcon API.
function createSafeAprsSymbolHtml(
  data: { callsign?: string; symbol_table_id?: string; symbol_code?: string },
  includeLabel: boolean,
): string {
  const rawTable = data.symbol_table_id || "/";
  const isOverlay = /^[A-Z0-9]$/.test(rawTable);
  // Sprite sheets: 0 = primary table "/", 1 = alternate table "\" (also the
  // base for overlay tables), 2 = overlay glyphs indexed by overlay character.
  const baseTable = rawTable === "/" ? "/" : "\\";
  const code = getValidSymbolCode(data.symbol_code, baseTable);
  const tableId = baseTable === "/" ? "0" : "1";
  const index = Math.max(0, Math.min(93, code.charCodeAt(0) - 33));
  const position = `${-(index % 16) * 32}px ${-Math.floor(index / 16) * 32}px`;
  const title = escapeHtml(`${rawTable}${code}`);
  const label = includeLabel
    ? `<span class="aprs-marker-label">${escapeHtml(data.callsign || "")}</span>`
    : "";

  const spriteStyle = (pos: string, sheet: string) =>
    `background-image:url('/aprs-symbols/aprs-symbols-128-${sheet}@2x.png');background-position:${pos};background-size:512px 192px;background-repeat:no-repeat;image-rendering:pixelated`;

  let overlayHtml = "";
  if (isOverlay) {
    const overlayIndex = Math.max(0, Math.min(93, rawTable.charCodeAt(0) - 33));
    const overlayPosition = `${-(overlayIndex % 16) * 32}px ${-Math.floor(overlayIndex / 16) * 32}px`;
    overlayHtml = `<div style="position:absolute;top:0;left:0;width:32px;height:32px;${spriteStyle(overlayPosition, "2")}"></div>`;
  }

  return `<div class="aprs-marker-symbol" title="${title}" style="position:relative;width:32px;height:32px;${spriteStyle(position, tableId)}">${overlayHtml}</div>${label}`;
}

// Helper to validate and fall back to a default symbol code
function getValidSymbolCode(
  symbolCode: string | undefined,
  symbolTableId: string | undefined,
): string {
  if (!symbolCode || symbolCode.length !== 1) {
    return symbolTableId === "\\" ? "O" : ">";
  }
  const code = symbolCode.charCodeAt(0);
  if (code < 33 || code > 126) {
    return symbolTableId === "\\" ? "O" : ">";
  }
  return symbolCode;
}

export default MapAPRSMap;
