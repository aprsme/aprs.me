defmodule AprsmeWeb.Plugs.ContentSecurityPolicy do
  @moduledoc """
  Sets Content-Security-Policy headers with per-request nonces for script-src.

  Generates a cryptographically random nonce for each request, stores it in
  `conn.private[:csp_nonce]` so templates can apply it to inline `<script>` tags,
  and emits a `Content-Security-Policy` response header.

  External sources are limited to what the application actually uses:
  - Map tiles (OpenStreetMap, CARTO)
  - Plausible analytics (self-hosted)
  - Neatstats page view analytics (neatstats.net)

  Leaflet and its plugins are fetched at build time into the local vendor
  bundle (`scripts/build-vendor-bundle.js`), so no open CDN serves scripts at
  runtime: unpkg/jsDelivr/cdnjs host arbitrary npm packages, so allow-listing
  any of them would let a single HTML-injection bug become script execution —
  and packet comments/object names are attacker-controlled by anyone with a
  radio.

  `style-src` keeps `'unsafe-inline'` on purpose: symbol-table sprites, chart
  sizing and marker positioning are per-item inline `style` attributes with
  runtime-computed values, which cannot be hashed or nonce'd. Splitting the
  directive into nonce'd `style-src` + `style-src-attr 'unsafe-inline'` would
  additionally require conn access from LiveView components and is left as a
  follow-up.
  """

  import Plug.Conn

  @external_script_sources ["https://a.w5isp.com", "https://neatstats.net"]

  @external_connect_sources [
    "wss:",
    "https://nominatim.openstreetmap.org",
    "https://tile.openstreetmap.org",
    "https://*.tile.openstreetmap.org",
    "https://*.tile.openstreetmap.de",
    "https://*.basemaps.cartocdn.com",
    "https://a.w5isp.com",
    "https://neatstats.net"
  ]

  @nonce_bytes 16

  @doc false
  def init(opts), do: opts

  @doc false
  def call(conn, _opts) do
    nonce = generate_nonce()
    # The assign is for the admin dashboards (LiveDashboard, ErrorTracker),
    # which take their nonce from a conn assign rather than conn.private.
    conn = conn |> put_private(:csp_nonce, nonce) |> assign(:csp_nonce, nonce)

    csp = build_csp(nonce)

    conn
    |> delete_resp_header("content-security-policy")
    |> put_resp_header("content-security-policy", csp)
  end

  defp generate_nonce do
    @nonce_bytes
    |> :crypto.strong_rand_bytes()
    |> Base.encode64()
  end

  defp build_csp(nonce) do
    Enum.join(
      [
        "default-src 'self'",
        "script-src 'self' 'nonce-#{nonce}' #{Enum.join(@external_script_sources, " ")}",
        "style-src 'self' 'unsafe-inline'",
        "img-src 'self' data: https: http: blob:",
        "font-src 'self' data:",
        "connect-src 'self' #{Enum.join(@external_connect_sources, " ")}",
        "media-src 'self'",
        "object-src 'none'",
        "frame-ancestors 'none'",
        "base-uri 'self'",
        "form-action 'self'",
        "frame-src 'self'",
        "manifest-src 'self'",
        "worker-src 'self' blob:"
      ],
      "; "
    )
  end
end
