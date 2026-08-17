// Type definitions for extended marker properties used in APRS.me

import type { Marker } from 'leaflet';
import type { MarkerData } from './map';

// Extended marker interface with APRS-specific properties
export interface APRSMarker extends Marker {
  _isHistorical?: boolean;
  _markerId?: string;
  _isClusterMarker?: boolean;
  _oms?: boolean;
  _omsData?: unknown;
  _popupData?: MarkerData;
}