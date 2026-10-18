defmodule AprsmeWeb.MapLive.Components do
  @moduledoc """
  Reusable function components for the Map LiveView.
  Extracted to improve maintainability and reduce the main LiveView module size.
  """
  use AprsmeWeb, :html

  attr :flash, :map, default: %{}
  attr :slideover_open, :boolean, default: false
  attr :map_center, :map, required: true
  attr :map_zoom, :integer, required: true
  attr :rest, :global

  def map_container(assigns) do
    ~H"""
    <div
      id="aprs-map"
      phx-update="ignore"
      phx-hook="APRSMap"
      data-center={Jason.encode!(@map_center)}
      data-zoom={@map_zoom}
      class={[
        @slideover_open && "slideover-open",
        !@slideover_open && "slideover-closed"
      ]}
    >
    </div>
    """
  end

  # Style component for better organization
  def map_styles(assigns) do
    ~H"""
    <style>
      /*
       * The map fills its positioned ancestor (`main`), which the app layout
       * sizes to everything below the site header. Anchoring to `main` rather
       * than the viewport keeps the header visible and clickable.
       */
      #aprs-map {
        position: absolute;
        top: 0;
        left: 0;
        right: 0;
        bottom: 0;
        z-index: 1;
        transition: right 0.3s ease-in-out;
      }

      /* Desktop styles - default to sidebar open */
      @media (min-width: 1024px) {
        #aprs-map {
          right: 352px;
        }

        #aprs-map.slideover-closed {
          right: 0;
        }
      }

      /* Mobile: map always full-width */
      @media (max-width: 1023px) {
        #aprs-map {
          right: 0 !important;
        }
      }

      .locate-button {
        position: absolute;
        left: 12px;
        top: 100px;
        z-index: 1000;
        background: white;
        border: 2px solid rgba(0,0,0,0.2);
        border-radius: 4px;
        padding: 5px;
        cursor: pointer;
        color: #333;
      }

      .locate-button:hover {
        background: #f4f4f4;
      }

      /* Mobile: larger touch targets push zoom controls taller */
      @media (max-width: 1023px) {
        .locate-button {
          top: 110px;
          width: 44px;
          height: 44px;
          display: flex;
          align-items: center;
          justify-content: center;
        }
      }

      .aprs-marker {
        background: transparent !important;
        border: none !important;
      }

      .historical-marker {
        opacity: 0.7;
      }

      .aprs-popup {
        font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif;
        font-size: 12px;
        line-height: 1.4;
        max-width: 200px;
      }

      .aprs-callsign {
        font-size: 14px;
        font-weight: bold;
        color: #1e40af;
        margin-bottom: 4px;
      }

      .aprs-info-link {
        font-size: 11px;
        color: #007cba;
        text-decoration: none;
        font-weight: normal;
        margin-left: 8px;
        padding: 2px 4px;
        border-radius: 3px;
        transition: background-color 0.2s;
      }

      .aprs-info-link:hover {
        background-color: rgba(0, 124, 186, 0.1);
        text-decoration: none;
      }

      .aprs-comment {
        color: #374151;
        margin-bottom: 4px;
        word-wrap: break-word;
      }

      .aprs-coords {
        color: #6b7280;
        font-size: 11px;
        font-family: monospace;
      }

      .aprs-timestamp {
        color: #6b7280;
        font-size: 11px;
        font-family: monospace;
        padding-top: 4px;
      }

      /* Leaflet popup improvements for APRS data */
      .leaflet-popup-content-wrapper {
        border-radius: 8px;
      }

      .leaflet-popup-content {
        margin: 8px 12px;
      }

      /* Slideover panel styles */
      .slideover-panel {
        position: absolute;
        top: 0;
        right: 0;
        height: 100%;
        background: white;
        box-shadow: -4px 0 16px rgba(0, 0, 0, 0.1);
        z-index: 1000;
        display: flex;
        flex-direction: column;
        transition: transform 0.3s ease-in-out;
        overflow: hidden;
        box-sizing: border-box;
      }

      [data-theme="dark"] .slideover-panel {
        background: rgb(17 24 39); /* gray-900 — matches body dark surface */
        box-shadow: -4px 0 16px rgba(0, 0, 0, 0.3);
      }

      [data-theme="dark"] .locate-button,
      [data-theme="dark"] .slideover-toggle {
        background: rgb(31 41 55); /* gray-800 */
        color: #e5e7eb;
        border-color: rgba(255, 255, 255, 0.1);
      }

      [data-theme="dark"] .locate-button:hover,
      [data-theme="dark"] .slideover-toggle:hover {
        background: rgb(55 65 81); /* gray-700 */
      }

      /* Ensure proper box-sizing for all children */
      .slideover-panel * {
        box-sizing: border-box;
      }

      /* Desktop styles */
      @media (min-width: 1024px) {
        .slideover-panel {
          width: 352px;
          transform: translateX(0);
        }

        .slideover-panel.slideover-closed {
          transform: translateX(100%);
        }
      }

      /* Mobile styles - override the desktop styles */
      @media (max-width: 1023px) {
        .slideover-panel {
          width: 90vw !important;
          max-width: 400px;
        }

        .slideover-panel.slideover-closed {
          transform: translateX(100%);
        }

        .slideover-panel.slideover-open {
          transform: translateX(0);
        }
      }

      /* Slideover toggle button */
      .slideover-toggle {
        position: absolute;
        top: 50%;
        transform: translateY(-50%);
        z-index: 999;
        background: white;
        color: #374151;
        border: 2px solid rgba(0, 0, 0, 0.1);
        border-radius: 8px 0 0 8px;
        padding: 12px 8px;
        cursor: pointer;
        transition: all 0.3s ease-in-out;
        box-shadow: -2px 0 8px rgba(0, 0, 0, 0.1);
      }

      .slideover-toggle.slideover-open {
        right: 352px;
      }

      .slideover-toggle.slideover-closed {
        right: 0;
        border-right: none;
      }

      @media (max-width: 1023px) {
        .slideover-toggle.slideover-open {
          display: none;
        }
      }

      .slideover-toggle:hover {
        background: #f3f4f6;
      }

      /* Loading spinner animation */
      @keyframes spin {
        to { transform: rotate(360deg); }
      }

      .animate-spin {
        animation: spin 1s linear infinite;
      }

      /* Custom scrollbar for packet list */
      #packets::-webkit-scrollbar {
        width: 6px;
      }

      #packets::-webkit-scrollbar-track {
        background: #f1f1f1;
      }

      #packets::-webkit-scrollbar-thumb {
        background: #888;
        border-radius: 3px;
      }

      #packets::-webkit-scrollbar-thumb:hover {
        background: #555;
      }
    </style>
    """
  end
end
