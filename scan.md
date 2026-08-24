# Security Scan

This document contains the complete human-readable report and detailed findings, followed by the exact machine-readable scan artifacts. The scan used static source/control/sink analysis against the immutable repository revision below; it did not run exploit payloads, project commands, builds, or tests.

## Scan Metadata

| Field | Value |
| --- | --- |
| Scan ID | `secscan_01a03497e24f75b6ababc1571f15814a` |
| Status | completed |
| Repository revision | `d62d7bf746cdadbd8299baa8b16f1e7551b383a4` |
| Tree digest | `omp-security-tree/v1:sha256:a0dd37b2e7cffa026100badfb4f8ed694b987e723b22471181bc049993e4bb14` |
| Plan ID | `secplan_0ba1a18b67a29b86d8cbe0f7` |
| Plan fingerprint | `omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c` |
| Model | `openai-codex/gpt-5.6-sol` |
| Producer | OMP Native Security 1.0.0 |
| Created | 2026-08-24T16:26:04.102Z |
| Started | 2026-08-24T16:26:04.241Z |
| Completed | 2026-08-24T16:51:43.147Z |
| Coverage | complete |
| Findings | 12 total: 2 high, 10 medium |

## Executive Report

Target: repository revision `d62d7bf746cdadbd8299baa8b16f1e7551b383a4`  
Plan: `omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c`

### Result

12 findings: **2 high**, **10 medium**.

Five findings from the original 17 are omitted from this document: four were remediated (`ingress-proxy-rate-limit-collapse`, `callsign-search-match-all-aggregate`, `account-lockout-abuse-enumeration`, `aprs-unbounded-partial-line`) and `ci-pr-registry-token-exposure` was reviewed and accepted as risk.

Highest-risk paths:

1. Release startup always enables distributed Erlang and falls back to a repository-public cookie outside correctly configured environments.
2. One anonymous LiveView viewport event can request an attacker-sized grid range that is eagerly allocated inside the globally shared `SpatialPubSub` GenServer.

Other confirmed surfaces: anonymous wildcard mobile subscriptions stream the global packet feed; confirmation and settings LiveView events lack operation-level controls; `/info/:callsign` injects regex semantics into month-wide PostgreSQL work; mobile viewport updates and the API tester bypass intended quotas; malformed packets bypass ingestion backpressure; database TLS defaults off; the devcontainer exposes known PostgreSQL superuser credentials; and the metrics NetworkPolicy admits every namespace to the full application port.

### Reconciliation

Overlapping viewport candidates were separated by root control: arbitrary LiveView bounds can create immediate unbounded grid cardinality, while mobile bounds are individually area-capped but can churn the same shared server without a message limit. The oversized map-query effect supports the former rather than becoming a duplicate finding.

Rejected after surrounding-control review: stored/reflected DOM XSS, classical SQL injection, active CSRF/state-changing API abuse, admin authorization bypass, session/open-redirect issues, atom exhaustion, unsafe deserialization, SSRF, device-pattern ReDoS, migration privilege escalation, test credentials, generic dependency/tag pinning, and generic hardening-only observations. The public health check's single database query and full WebSocket payload logging were not reported because repository evidence did not establish sufficient amplification beyond ordinary request processing.

### Coverage

Complete for files in the immutable repository revision. Eight disjoint reviewer assignments covered domain code, web code, auxiliary Mix libraries, frontend/generated assets, `priv` database/static content, operational configuration, tests, and prose. Generated icons/bundles and binary artifacts were accounted by exact exhaustive groups. Empty directories were accounted. Gitlink targets were absent external repositories, not embedded revision content. Gitignored workstation dependencies, builds, caches, and database state were not treated as revision files.

Static source/control/sink validation only; no exploit payloads, project commands, builds, or test suites were run during this immutable scan.

## Detailed Findings

### Public fallback Erlang distribution cookie permits node impersonation and remote code execution

- ID: `secf_b8c61911905960b8d10755c3`
- Rule: `release-cookie-hardcoded-fallback`
- Severity: **high**
- Confidence: **medium**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:37b9ab473a3985de3a1f4114433fa259f38cf538ba8067f16d84fd45c5a94f07`

#### Summary

The release always enables distributed Erlang and silently substitutes a repository-public cookie when RELEASE_COOKIE is absent. A network-adjacent attacker who can reach Erlang distribution in a non-Kubernetes release can authenticate as a node and invoke code.

#### Locations

- `rel/env.sh.eex:17-30` (root_control)
- `config/runtime.exs:199-207` (supporting)
- `k8s/deployment.yaml:71-75` (supporting)
- `k8s/deployment.yaml:156-160` (supporting)

#### Evidence

- **Distribution enabled by default** — Every shell-based release starts with named distribution rather than failing closed or defaulting to none.
- **Known cookie fallback** — If an operator omits RELEASE_COOKIE, the effective cluster authentication credential is the committed literal.
- **Kubernetes is only a partial control** — The checked Kubernetes deployment injects a Secret, but the template explicitly supports non-Kubernetes/Dokku naming and does not require that secret there.

#### Remediation

Delete the cookie fallback and abort startup when distribution is enabled without a unique RELEASE_COOKIE. Default distribution to none unless clustering is explicitly enabled, rotate the published cookie, fix distribution ports, and restrict EPMD/distribution traffic to authenticated peers.

---

### Unvalidated LiveView viewport bounds can exhaust the shared spatial index

- ID: `secf_1f4f9dc18b78bc8267aea5eb`
- Rule: `liveview-unbounded-viewport-expansion`
- Severity: **high**
- Confidence: **high**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:5491c1da7852bfdc47a760d0f3dbcb801a2fe9b3c172d5dc6bef1c472098740c`

#### Summary

An anonymous LiveView event forwards attacker-controlled longitude bounds without canonical range or area validation. SpatialPubSub eagerly materializes the resulting longitude range and latitude-by-longitude Cartesian product inside one globally shared GenServer.

#### Locations

- `lib/aprsme_web/live/map_live/index.ex:171-174` (entrypoint)
- `lib/aprsme_web/live/map_live/events.ex:291-303` (entrypoint)
- `lib/aprsme_web/live/map_live/events.ex:413-420` (entrypoint)
- `lib/aprsme_web/live/map_live/bounds_updater.ex:126-128` (root_control)
- `lib/aprsme/spatial_pubsub.ex:171-192` (sink)
- `lib/aprsme/spatial_pubsub.ex:280-302` (root_control)
- `lib/aprsme/spatial_pubsub.ex:337-357` (sink)
- `lib/aprsme/spatial_pubsub.ex:378-399` (sink)
- `lib/aprsme_web/live/map_live/historical_loader.ex:133-174` (supporting)
- `lib/aprsme_web/live/map_live/historical_loader.ex:251-260` (supporting)

#### Evidence

- **Broken bounds control** — The LiveView validator checks latitude ordering only and omits finite canonical longitude and maximum-area/cell-count limits.
- **No authoritative domain validation** — SpatialPubSub only coerces values to floats before indexing; it accepts arbitrary magnitudes.
- **Eager attacker-sized allocation** — The global server turns the attacker-derived cell range into a list and then a Cartesian-product list.

#### Remediation

Make SpatialPubSub the authoritative validation boundary: require finite numeric coordinates, canonical latitude/longitude ranges, correct ordering/antimeridian semantics, and a strict maximum grid-cell count before mutating state or materializing ranges. Return an error to every caller; derive map query budgets from validated area and zoom.

---

### Malformed APRS packets bypass ingestion backpressure through unbounded tasks and database writes

- ID: `secf_25255f53bbc78acb254c5031`
- Rule: `malformed-packet-backpressure-bypass`
- Severity: **medium**
- Confidence: **medium**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:867a1a106eee7c8077258b0c4b89b2e69e5f9d0d0e5fcb5a249d5faf6a1584d5`

#### Summary

Parse failures bypass the bounded PacketProducer and start one unrestricted Task.Supervisor child plus one database insert per malformed line. A malformed feed can exhaust BEAM processes, the database pool, and storage.

#### Locations

- `lib/aprsme/is/is.ex:619-646` (entrypoint)
- `lib/aprsme/broadcast_task_supervisor.ex:76-78` (sink)
- `lib/aprsme/packets.ex:290-298` (sink)
- `lib/aprsme/bad_packet.ex:17-26` (root_control)
- `lib/aprsme/workers/packet_cleanup_worker.ex:30-39` (supporting)

#### Evidence

- **Backpressure bypass** — Successful parses enter PacketProducer, but both parse-error branches directly start asynchronous storage work.
- **Unbounded task creation** — The advertised pool size is metadata only; async_execute starts every function as a Task.Supervisor child with no queue/concurrency limit.
- **Per-line persistent sink** — Each error stores a BadPacket row; cleanup is age-based rather than an admission bound.

#### Remediation

Route parse failures through a genuinely bounded queue with explicit concurrency and shedding. Rate-limit, sample, truncate, and deduplicate malformed evidence instead of inserting every line; keep valid and invalid ingestion under one backpressure policy.

---

### Confirmation resend permits email abuse and confirmed-account enumeration

- ID: `secf_cccb048cf9d855cf350bc5c1`
- Rule: `confirmation-resend-abuse`
- Severity: **medium**
- Confidence: **high**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:25c752e2043adc5854bfe3ca146c6f6cac1230dafbf47884bcf51cde5889e637`

#### Summary

An anonymous LiveView event accepts arbitrary email addresses without an event/account cooldown. It creates and mails a fresh token for every unconfirmed-account request, while confirmed accounts receive a visibly different error than unknown accounts.

#### Locations

- `lib/aprsme_web/router.ex:49-52` (supporting)
- `lib/aprsme_web/router.ex:74-83` (root_control)
- `lib/aprsme_web/live/user_confirmation_instructions_live.ex:80-105` (entrypoint)
- `lib/aprsme/accounts.ex:388-397` (sink)

#### Evidence

- **Unbounded event** — The public LiveView event directly looks up the attacker-selected email and invokes delivery without an event-, IP-, or account-level cooldown.
- **Mail/token sink** — Every invocation for an unconfirmed account inserts a token and sends mail.
- **Observable discrepancy** — Confirmed accounts return the generic failure branch and remain on the page, while unknown accounts receive success and redirect.

#### Remediation

Apply an authentication-sensitive IP limit and a server-side per-account/email cooldown before token creation or mail. Reuse/invalidate outstanding tokens appropriately and make status, timing, flash, and navigation indistinguishable for unknown, confirmed, and unconfirmed addresses.

---

### Authenticated settings events allow unbounded bcrypt work over one LiveView socket

- ID: `secf_80397c10e2f5c373518cb6f8`
- Rule: `settings-unbounded-bcrypt`
- Severity: **medium**
- Confidence: **high**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:d76b4ca22c96c8b0f7fb3cb9b32ff67968f617910d707b9b931980aaba9cee69`

#### Summary

Any confirmed low-privilege user can repeatedly push three credential-change events with invalid current passwords. Each event performs Bcrypt.verify_pass without an event, user, IP, or concurrency limit.

#### Locations

- `lib/aprsme_web/router.ex:122-130` (root_control)
- `lib/aprsme_web/live/user_settings_live.ex:343-346` (entrypoint)
- `lib/aprsme_web/live/user_settings_live.ex:378-381` (entrypoint)
- `lib/aprsme_web/live/user_settings_live.ex:400-403` (entrypoint)
- `lib/aprsme/accounts/user.ex:233-247` (sink)

#### Evidence

- **Persistent attacker source** — A confirmed ordinary user can directly push update_email, update_callsign, and update_password regardless of client-side disabled state.
- **Expensive sink** — All three context operations validate current_password through Bcrypt.verify_pass.
- **Missing event control** — The route requires authentication, but request rate limiting covers only the initial HTTP mount and the handlers have no shared attempt budget.

#### Remediation

Before bcrypt work, enforce one shared budget across all password-verifying settings operations keyed by user ID and sanitized client IP. Add backoff and a concurrency bound in the domain service so alternate callers cannot bypass it.

---

### Unvalidated callsign becomes a PostgreSQL regular expression over a month of packet paths

- ID: `secf_7041e1b08c437f1ba4af9385`
- Rule: `info-callsign-regex-injection`
- Severity: **medium**
- Confidence: **high**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:f02055ce6a9219c574e87e07c6de1d0fd7ff0b67be4ff1a124a26bee0befe40f`

#### Summary

The public /info/:callsign route normalizes but does not validate the path segment, then concatenates it into PostgreSQL regex operands used to scan and aggregate one month of packet paths. Inputs such as .* broaden work dramatically.

#### Locations

- `lib/aprsme_web/live/info_live/show.ex:69-98` (entrypoint)
- `lib/aprsme_web/live/info_live/show.ex:110-115` (sink)
- `lib/aprsme_web/live/info_live/show.ex:455-470` (sink)
- `lib/aprsme_web/live/info_live/show.ex:516-523` (sink)

#### Evidence

- **Unvalidated route value** — mount only normalizes the arbitrary decoded path segment before scheduling aggregations; it does not call Callsign.valid?/1.
- **Regex semantic sink** — SQL parameterization blocks SQL syntax injection but the bound value is intentionally interpreted by PostgreSQL's ~ and substring regex operators.
- **Large work window** — The regex path query covers one month and then groups, sorts, and computes spatial distances.

#### Remediation

Reject invalid callsigns before subscriptions or database work using the existing strict callsign grammar and byte bound. Avoid regex for this lookup; otherwise escape PostgreSQL regex metacharacters correctly and add a statement timeout.

---

### Bare wildcard mobile subscription bypasses viewport controls and streams the global packet feed

- ID: `secf_1c085a5c74ac1ce26c46bb1e`
- Rule: `mobile-bare-wildcard-global-stream`
- Severity: **medium**
- Confidence: **high**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:18e22a4e0e7a871b357f1d2c3e765706fb9ff64d313f84a2e8bf7ce113e3f79e`

#### Summary

An anonymous client can subscribe to callsign '*' because validation is length-only. The matcher reduces '*' to an empty prefix, which matches every packet, and the socket registers as an unbounded spatial subscriber.

#### Locations

- `lib/aprsme_web/channels/mobile_channel.ex:187-207` (entrypoint)
- `lib/aprsme_web/channels/mobile_channel.ex:228-239` (sink)
- `lib/aprsme_web/channels/mobile_channel.ex:588-601` (root_control)
- `lib/aprsme_web/channels/mobile_channel.ex:635-652` (sink)
- `lib/aprsme/spatial_pubsub.ex:151-169` (sink)

#### Evidence

- **Insufficient admission check** — subscribe_callsign permits empty/bare/leading wildcard patterns as long as they fit twenty bytes.
- **Match-all logic** — For '*', String.replace yields an empty prefix and every binary starts with an empty string.
- **Global streaming sink** — The channel registers an unbounded client and serializes/pushes every matching packet.

#### Remediation

Reject empty, bare-wildcard, leading-wildcard, and prefixless patterns; require a meaningful transport-safe literal prefix. Use callsign-specific indexed topics instead of the global stream, and cap active subscriptions plus per-client outbound bandwidth/backpressure.

---

### Anonymous update_bounds messages can churn the global spatial index without a message limit

- ID: `secf_0229508540654e25999c9dd6`
- Rule: `mobile-update-bounds-unthrottled`
- Severity: **medium**
- Confidence: **high**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:cef98859201bfab30439b7461572bc8d29b3f5c7cfb82cc7b925d2fc28e73314`

#### Summary

After one bounded subscription, an anonymous mobile client can send update_bounds indefinitely. Every accepted message synchronously removes and rebuilds up to a 1,000-square-degree viewport in the single SpatialPubSub GenServer, which also serializes packet broadcasts.

#### Locations

- `lib/aprsme_web/channels/mobile_channel.ex:60-76` (root_control)
- `lib/aprsme_web/channels/mobile_channel.ex:113-140` (entrypoint)
- `lib/aprsme_web/channels/mobile_channel.ex:325-350` (root_control)
- `lib/aprsme_web/channels/mobile_channel.ex:382-413` (root_control)
- `lib/aprsme_web/channels/mobile_channel.ex:605-608` (sink)
- `lib/aprsme/spatial_pubsub.ex:168-190` (sink)
- `lib/aprsme/spatial_pubsub.ex:212-239` (supporting)
- `lib/aprsme/spatial_pubsub.ex:341-359` (sink)

#### Evidence

- **Missing operation limiter** — Adjacent subscribe/search handlers call check_rate_limit, but update_bounds logs, validates, and updates without that control.
- **Bounded per-message, unbounded frequency** — Validation caps each viewport at 1,000 square degrees but imposes no message budget or no-op short circuit in the channel.
- **Shared serialized sink** — Every update synchronously calls the one named SpatialPubSub process, removing old grid memberships and adding new ones; packet broadcasts use the same loop.

#### Remediation

Apply the trusted-client operation limiter before conversion, logging, and SpatialPubSub work; use a normal-pan rate. Coalesce queued updates and short-circuit normalized bounds equal to current state.

---

### Interactive API LiveView bypasses the API request quota

- ID: `secf_333af63d9831857dfd5666cd`
- Rule: `api-liveview-rate-limit-bypass`
- Severity: **medium**
- Confidence: **high**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:4e81ebe21377387e4313bb614862653b6007ecbbe7976713ca4010d13d6d659a`

#### Summary

Anonymous clients can push unlimited test_api events over one /api LiveView socket. Each event queues an internal message and directly performs the same packet lookup as the rate-limited REST API without invoking its 100/minute quota.

#### Locations

- `lib/aprsme_web/router.ex:34-46` (supporting)
- `lib/aprsme_web/router.ex:137-146` (root_control)
- `lib/aprsme_web/live/api_docs_live.ex:25-32` (entrypoint)
- `lib/aprsme_web/live/api_docs_live.ex:37-48` (sink)
- `lib/aprsme_web/live/api_docs_live.ex:65-80` (sink)

#### Evidence

- **Quota bypass** — The API tester is mounted in the ordinary browser LiveView session, not the rate-limited API pipeline.
- **Unbounded queue source** — Every test_api event sends another message to the same process; the loading assign is not checked and only affects the UI.
- **Direct database sink** — The internal handler calls the packet context and serializes results rather than traversing the REST limiter.

#### Remediation

Apply the same sanitized-IP quota as the REST API before enqueueing work, add a per-socket budget, reject/coalesce while one lookup is in flight, and share one rate-limited service contract with the controller.

---

### Production database transport defaults to plaintext on a remote private-network connection

- ID: `secf_b7f6ed339cc8d89afc76b046`
- Rule: `production-db-plaintext-default`
- Severity: **medium**
- Confidence: **medium**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:b2d51110d671d90c9b8c75c1ab7570c6833d50a0b79ee5cd9b1455797cff1165`

#### Summary

Production Postgrex configuration sets ssl false unless DB_SSL is exactly true, while the checked deployment sends database traffic to a separate private IP. If the opaque Secret does not override the default, an on-path actor can observe or alter account and application database traffic.

#### Locations

- `config/runtime.exs:25-30` (supporting)
- `config/runtime.exs:92-94` (root_control)
- `k8s/networkpolicy-egress.yaml:47-54` (supporting)
- `k8s/deployment.yaml:170-173` (supporting)

#### Evidence

- **Insecure production default** — TLS is disabled unless an external environment value is exactly true; startup does not fail closed.
- **Remote network path** — The checked egress policy sends PostgreSQL/PgBouncer traffic to 10.0.19.30 rather than a local socket/process.
- **Unknown external override** — The deployment imports an opaque database Secret but does not make DB_SSL or certificate verification explicit in repository-controlled configuration.

#### Remediation

Require authenticated database TLS in production and fail startup otherwise. Configure Postgrex peer verification with a trusted CA and hostname/SNI validation, and set the requirement explicitly in deployment-controlled configuration.

---

### Devcontainer publishes a known PostgreSQL superuser credential on all host interfaces

- ID: `secf_70bf6aa3ad02aa0482bdd628`
- Rule: `devcontainer-postgres-known-public-credential`
- Severity: **medium**
- Confidence: **high**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:75ec482124367cd53d05627d803ce04b2d45564b925d066a4b14930e8b7d6c4d`

#### Summary

The development Compose stack maps PostgreSQL 5432 to every host interface and initializes postgres/postgres. Any adjacent host that can reach the workstation port can authenticate as the database superuser.

#### Locations

- `.devcontainer/docker-compose.yml:10-16` (supporting)
- `.devcontainer/docker-compose.yml:24-32` (root_control)

#### Evidence

- **Known superuser credential** — The database service initializes the postgres role with a committed password identical to the username.
- **All-interface publication** — Docker Compose short port syntax publishes host port 5432 on 0.0.0.0 by default.
- **Persistent impact** — The database volume preserves unauthorized changes across container recreation.

#### Remediation

Do not publish PostgreSQL when only Compose services need it. If host access is required, bind 127.0.0.1 explicitly, use a per-developer secret outside version control, and use a non-superuser application role.

---

### Metrics NetworkPolicy grants every namespace access to the entire application port

- ID: `secf_a89484fb39260d06489cdace`
- Rule: `metrics-networkpolicy-all-namespaces`
- Severity: **medium**
- Confidence: **high**
- Disposition: **open**
- Fingerprint: `omp-security/v1:sha256:c8cb60543fc75d531aabbd84638bb88e2d3bcdb25c5a388396ed9ad66b8470f2`

#### Summary

An empty namespaceSelector in the metrics policy allows every cluster namespace to TCP 4000. Because NetworkPolicies are additive and cannot filter HTTP paths, this defeats the narrower ingress-only web policy and exposes /metrics plus all application routes directly to any cluster pod.

#### Locations

- `k8s/networkpolicy-metrics.yaml:12-19` (root_control)
- `k8s/networkpolicy-web.yaml:12-19` (supporting)
- `lib/aprsme_web/router.ex:93-98` (sink)

#### Evidence

- **All-namespace selector** — namespaceSelector: {} matches every namespace, not only monitoring.
- **Port-wide effect** — The policy permits TCP 4000 and therefore cannot enforce its comment's /metrics-only intent.
- **Narrower policy does not override** — The separate web policy limits ingress-nginx, but Kubernetes allows the union of applicable ingress rules.

#### Remediation

Select the exact monitoring namespace and Prometheus pods, or remove direct cross-namespace access if scraping uses the kube-apiserver proxy. Prefer a separate authenticated metrics listener so a port-level policy matches the intended surface.

## Machine-Readable Artifacts

The following appendices preserve the artifact payloads produced by the scan, filtered to match the findings retained above: entries for remediated findings and for the accepted-risk CI token finding have been removed, and their counts adjusted. They otherwise intentionally duplicate information from the human-readable sections above.

<details>
<summary>Coverage</summary>

```json
{
  "mode": "repository",
  "completeness": "complete",
  "inventoryStrategy": "repository",
  "includePaths": [],
  "excludePaths": [],
  "surfaces": [
    {
      "id": "surface-1",
      "label": "Domain and ingestion: lib/aprsme/** (68 Elixir files)",
      "disposition": "reported",
      "receiptRefs": [
        "agent://DomainReview"
      ],
      "riskArea": "APRS ingestion, account controls, SQL/query cost, process and spatial resource bounds",
      "notes": "Every file reviewed. Reported viewport expansion and malformed-packet backpressure bypass. Rejected SQL injection, atom exhaustion, unsafe deserialization, SSRF/file-read, ReDoS, token confusion, role escalation, command injection, internal-message spoofing, stored XSS/log injection, and bounded-cache candidates after tracing controls."
    },
    {
      "id": "surface-2",
      "label": "Web application: lib/aprsme_web/** (84 files)",
      "disposition": "reported",
      "receiptRefs": [
        "agent://WebReview",
        "agent://DomainReview",
        "agent://DocsReview"
      ],
      "riskArea": "HTTP, LiveView, WebSocket, authentication, rendering, proxy identity",
      "notes": "Every file reviewed. Reported confirmation mail abuse, bcrypt event exhaustion, regex injection, wildcard global stream, unthrottled viewport churn, and API tester quota bypass. The arbitrary LiveView viewport path was reconciled with the domain sink as one high-severity finding. Rejected XSS, classical SQL injection, current CSRF paths, admin bypass, open redirect, cookie-security, icon traversal, direct IP spoofing, CSS injection, authorization-bypass, and JSON-XSS candidates. Public health SELECT 1 and full-payload logging candidates were rejected as insufficiently amplified/generic for a vulnerability report under the plan criteria."
    },
    {
      "id": "surface-3",
      "label": "Auxiliary libraries and Mix tooling",
      "disposition": "no_issue_found",
      "receiptRefs": [
        "agent://AuxLibReview"
      ],
      "riskArea": "Privileged local file parsing, role management, compiler hooks, BEAM analysis",
      "notes": "All six assigned files reviewed. File-path, local memory use, role escalation, terminal disclosure, and compiler-command candidates require an already privileged local operator and do not cross a separate trust boundary."
    },
    {
      "id": "surface-4",
      "label": "Frontend assets and build scripts",
      "disposition": "no_issue_found",
      "receiptRefs": [
        "agent://FrontendReview"
      ],
      "riskArea": "DOM XSS, unsafe URL/HTML construction, browser trust, build-time file/command effects",
      "notes": "All authored TS/JS/CSS, vendored bundles, scripts, and exhaustive generated Heroicon groups reviewed/accounted. Leaflet HTML sinks were traced to HEEx/client escaping and constrained callsigns. No executable attacker-controlled markup path survived."
    },
    {
      "id": "surface-5",
      "label": "Database migrations, seeds, gettext, static artifacts, compiled Gleam, icons",
      "disposition": "no_issue_found",
      "receiptRefs": [
        "agent://PrivReview"
      ],
      "riskArea": "Embedded SQL, privilege boundaries, generated executable/static exposure",
      "notes": "All priv/** files accounted through exact file lists/globs. Dynamic migration identifiers derive from local dates or quoted catalog identifiers; no attacker-controlled SQL syntax, SECURITY DEFINER, dangerous deserialization, committed production secret, or static XSS path was established. Binary/icon groups were confirmed inert/generated."
    },
    {
      "id": "surface-6",
      "label": "Runtime, release, Kubernetes, CI, containers, Nix and root operational files (52 files)",
      "disposition": "reported",
      "receiptRefs": [
        "agent://OpsReview"
      ],
      "riskArea": "Secrets, CI trust, cluster authentication, TLS, network isolation, development exposure",
      "notes": "Every assigned file reviewed. Reported release cookie fallback, plaintext DB default, devcontainer PostgreSQL exposure, and broad metrics NetworkPolicy. Rejected GitHub ephemeral-runner execution, generic mutable tags/actions, unpinned dependency claim, container privilege escalation, origin-list abuse, capture utility behavior, shell injection, direnv local override, unused policy prose, APRS plaintext confidentiality, and loopback-only dev Phoenix settings."
    },
    {
      "id": "surface-7",
      "label": "Tests and support fixtures",
      "disposition": "no_issue_found",
      "receiptRefs": [
        "agent://TestsReview"
      ],
      "riskArea": "Committed secrets, malicious fixture execution, production-control evidence",
      "notes": "Every test/**/*.exs, test/support/**/*.ex, support README/JSON, and TypeScript test reviewed. Credential-like values are test-only placeholders and test support compiles only in :test. No executable malicious fixture or production vulnerability originated in tests. Test evidence confirmed current CSRF, auth, proxy, bounds, and rendering controls; ordinary test-isolation weaknesses were rejected."
    },
    {
      "id": "surface-8",
      "label": "Documentation and repository prose (27 files)",
      "disposition": "reported",
      "receiptRefs": [
        "agent://DocsReview"
      ],
      "riskArea": "Credential disclosure, documented boundaries, dangerous commands",
      "notes": "Every assigned prose file reviewed as untrusted data. Documentation supplied corroborating evidence for anonymous mobile update_bounds and its missing documented limiter; the finding was reconciled to executable channel/SpatialPubSub code. No credentials or dangerous copy-paste commands found; stale security notes were rejected against current controls."
    },
    {
      "id": "surface-9",
      "label": "Repository gitlinks and empty inventory directories",
      "disposition": "not_applicable",
      "receiptRefs": [
        "agent://DocsReview"
      ],
      "riskArea": "Absent external content",
      "notes": "vendor/aprs and vendor/aprs-gleam are gitlinks whose submodule worktrees are absent at this checkout; external repository content is not part of the supplied immutable repository revision and was not claimed as reviewed. .playwright is empty; .shannon contains only empty directories."
    },
    {
      "id": "surface-10",
      "label": "Ignored local build/runtime state",
      "disposition": "not_applicable",
      "receiptRefs": [],
      "riskArea": "Non-revision workstation artifacts",
      "notes": "deps, _build, .direnv, .nix-* caches/state, and local PostgreSQL state observed in the workstation are gitignored working artifacts, not paths in immutable revision d62d7bf746cdadbd8299baa8b16f1e7551b383a4; they were not treated as repository scope."
    }
  ],
  "explicitExclusions": [],
  "deferred": [],
  "openQuestions": [
    {
      "question": "Does the external Kubernetes Secret k8s/aprs-db set DB_SSL=true with certificate verification options?",
      "followUpPrompt": "Inspect the deployed Secret/config and a live Postgrex connection to determine whether production overrides the repository's plaintext default and verifies the database certificate."
    },
    {
      "question": "Which non-Kubernetes releases use rel/env.sh.eex, and can untrusted peers reach their EPMD/distribution listeners when RELEASE_COOKIE is omitted?",
      "followUpPrompt": "Inventory release environments, effective RELEASE_COOKIE/RELEASE_DISTRIBUTION values, and network ACLs; rotate the committed fallback regardless."
    }
  ]
}
```

</details>

<details>
<summary>Provenance</summary>

```json
{
  "producer": {
    "kind": "omp-native",
    "name": "OMP Native Security",
    "version": "1.0.0"
  },
  "createdAt": "2026-08-24T16:26:04.241Z",
  "upstream": {
    "repository": "https://github.com/openai/codex-security",
    "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
    "packageVersion": "0.1.1",
    "pluginVersion": "0.1.14",
    "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
  },
  "metadata": {
    "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
    "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
    "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
    "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd",
    "operationId": "secop_01a03497e24f75b59277b66185b5043f"
  }
}
```

</details>

<details>
<summary>Scan manifest</summary>

```json
{
  "documentType": "omp-security.scan",
  "schemaVersion": "1.0",
  "id": "secscan_01a03497e24f75b6ababc1571f15814a",
  "projectKey": "home-graham-dev-aprs.me-f372d1963a48",
  "status": "completed",
  "createdAt": "2026-08-24T16:26:04.102Z",
  "startedAt": "2026-08-24T16:26:04.241Z",
  "completedAt": "2026-08-24T16:51:43.147Z",
  "plan": {
    "documentType": "omp-security.scan-plan",
    "schemaVersion": "1.0",
    "id": "secplan_0ba1a18b67a29b86d8cbe0f7",
    "createdAt": "2026-08-24T16:26:04.102Z",
    "repositoryRoot": "/home/graham/dev/aprs.me",
    "target": {
      "kind": "repository",
      "repositoryRoot": "/home/graham/dev/aprs.me",
      "displayName": "aprs.me",
      "includePaths": [],
      "excludePaths": [],
      "treeDigest": "omp-security-tree/v1:sha256:a0dd37b2e7cffa026100badfb4f8ed694b987e723b22471181bc049993e4bb14",
      "revision": "d62d7bf746cdadbd8299baa8b16f1e7551b383a4"
    },
    "knowledgeBases": [],
    "output": {
      "root": "/home/graham/.omp/security/home-graham-dev-aprs.me-f372d1963a48/work/01a03497-e08f-73e1-a780-40c2e53055ad",
      "archiveExisting": false,
      "existingState": "empty"
    },
    "model": {
      "provider": "openai-codex",
      "modelId": "gpt-5.6-sol"
    },
    "configFingerprint": "omp-security-config/v1:sha256:cfc7a468e8749fbb4a0205643048a27f21bb6063e7e2ca7ba09fa3f418046220",
    "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
    "fingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c"
  },
  "target": {
    "kind": "repository",
    "repositoryRoot": "/home/graham/dev/aprs.me",
    "displayName": "aprs.me",
    "includePaths": [],
    "excludePaths": [],
    "treeDigest": "omp-security-tree/v1:sha256:a0dd37b2e7cffa026100badfb4f8ed694b987e723b22471181bc049993e4bb14",
    "revision": "d62d7bf746cdadbd8299baa8b16f1e7551b383a4"
  },
  "producer": {
    "kind": "omp-native",
    "name": "OMP Native Security",
    "version": "1.0.0"
  },
  "provenance": {
    "producer": {
      "kind": "omp-native",
      "name": "OMP Native Security",
      "version": "1.0.0"
    },
    "createdAt": "2026-08-24T16:26:04.241Z",
    "upstream": {
      "repository": "https://github.com/openai/codex-security",
      "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
      "packageVersion": "0.1.1",
      "pluginVersion": "0.1.14",
      "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
    },
    "metadata": {
      "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
      "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
      "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
      "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd",
      "operationId": "secop_01a03497e24f75b59277b66185b5043f"
    }
  },
  "findingIds": [
    "secf_b8c61911905960b8d10755c3",
    "secf_1f4f9dc18b78bc8267aea5eb",
    "secf_25255f53bbc78acb254c5031",
    "secf_cccb048cf9d855cf350bc5c1",
    "secf_80397c10e2f5c373518cb6f8",
    "secf_7041e1b08c437f1ba4af9385",
    "secf_1c085a5c74ac1ce26c46bb1e",
    "secf_0229508540654e25999c9dd6",
    "secf_333af63d9831857dfd5666cd",
    "secf_b7f6ed339cc8d89afc76b046",
    "secf_70bf6aa3ad02aa0482bdd628",
    "secf_a89484fb39260d06489cdace"
  ],
  "coverage": {
    "mode": "repository",
    "completeness": "complete",
    "inventoryStrategy": "repository",
    "includePaths": [],
    "excludePaths": [],
    "surfaces": [
      {
        "id": "surface-1",
        "label": "Domain and ingestion: lib/aprsme/** (68 Elixir files)",
        "disposition": "reported",
        "receiptRefs": [
          "agent://DomainReview"
        ],
        "riskArea": "APRS ingestion, account controls, SQL/query cost, process and spatial resource bounds",
        "notes": "Every file reviewed. Reported viewport expansion, match-all search, account lockout abuse, TCP framing, and malformed-packet backpressure bypass. Rejected SQL injection, atom exhaustion, unsafe deserialization, SSRF/file-read, ReDoS, token confusion, role escalation, command injection, internal-message spoofing, stored XSS/log injection, and bounded-cache candidates after tracing controls."
      },
      {
        "id": "surface-2",
        "label": "Web application: lib/aprsme_web/** (84 files)",
        "disposition": "reported",
        "receiptRefs": [
          "agent://WebReview",
          "agent://DomainReview",
          "agent://DocsReview"
        ],
        "riskArea": "HTTP, LiveView, WebSocket, authentication, rendering, proxy identity",
        "notes": "Every file reviewed. Reported proxy bucket collapse, confirmation mail abuse, bcrypt event exhaustion, regex injection, wildcard global stream, unthrottled viewport churn, and API tester quota bypass. The arbitrary LiveView viewport path was reconciled with the domain sink as one high-severity finding. Rejected XSS, classical SQL injection, current CSRF paths, admin bypass, open redirect, cookie-security, icon traversal, direct IP spoofing, CSS injection, authorization-bypass, and JSON-XSS candidates. Public health SELECT 1 and full-payload logging candidates were rejected as insufficiently amplified/generic for a vulnerability report under the plan criteria."
      },
      {
        "id": "surface-3",
        "label": "Auxiliary libraries and Mix tooling",
        "disposition": "no_issue_found",
        "receiptRefs": [
          "agent://AuxLibReview"
        ],
        "riskArea": "Privileged local file parsing, role management, compiler hooks, BEAM analysis",
        "notes": "All six assigned files reviewed. File-path, local memory use, role escalation, terminal disclosure, and compiler-command candidates require an already privileged local operator and do not cross a separate trust boundary."
      },
      {
        "id": "surface-4",
        "label": "Frontend assets and build scripts",
        "disposition": "no_issue_found",
        "receiptRefs": [
          "agent://FrontendReview"
        ],
        "riskArea": "DOM XSS, unsafe URL/HTML construction, browser trust, build-time file/command effects",
        "notes": "All authored TS/JS/CSS, vendored bundles, scripts, and exhaustive generated Heroicon groups reviewed/accounted. Leaflet HTML sinks were traced to HEEx/client escaping and constrained callsigns. No executable attacker-controlled markup path survived."
      },
      {
        "id": "surface-5",
        "label": "Database migrations, seeds, gettext, static artifacts, compiled Gleam, icons",
        "disposition": "no_issue_found",
        "receiptRefs": [
          "agent://PrivReview"
        ],
        "riskArea": "Embedded SQL, privilege boundaries, generated executable/static exposure",
        "notes": "All priv/** files accounted through exact file lists/globs. Dynamic migration identifiers derive from local dates or quoted catalog identifiers; no attacker-controlled SQL syntax, SECURITY DEFINER, dangerous deserialization, committed production secret, or static XSS path was established. Binary/icon groups were confirmed inert/generated."
      },
      {
        "id": "surface-6",
        "label": "Runtime, release, Kubernetes, CI, containers, Nix and root operational files (52 files)",
        "disposition": "reported",
        "receiptRefs": [
          "agent://OpsReview"
        ],
        "riskArea": "Secrets, CI trust, cluster authentication, TLS, network isolation, development exposure",
        "notes": "Every assigned file reviewed. Reported PR token exposure, release cookie fallback, proxy trust mismatch, plaintext DB default, devcontainer PostgreSQL exposure, and broad metrics NetworkPolicy. Rejected GitHub ephemeral-runner execution, generic mutable tags/actions, unpinned dependency claim, container privilege escalation, origin-list abuse, capture utility behavior, shell injection, direnv local override, unused policy prose, APRS plaintext confidentiality, and loopback-only dev Phoenix settings."
      },
      {
        "id": "surface-7",
        "label": "Tests and support fixtures",
        "disposition": "no_issue_found",
        "receiptRefs": [
          "agent://TestsReview"
        ],
        "riskArea": "Committed secrets, malicious fixture execution, production-control evidence",
        "notes": "Every test/**/*.exs, test/support/**/*.ex, support README/JSON, and TypeScript test reviewed. Credential-like values are test-only placeholders and test support compiles only in :test. No executable malicious fixture or production vulnerability originated in tests. Test evidence confirmed current CSRF, auth, proxy, bounds, and rendering controls; ordinary test-isolation weaknesses were rejected."
      },
      {
        "id": "surface-8",
        "label": "Documentation and repository prose (27 files)",
        "disposition": "reported",
        "receiptRefs": [
          "agent://DocsReview"
        ],
        "riskArea": "Credential disclosure, documented boundaries, dangerous commands",
        "notes": "Every assigned prose file reviewed as untrusted data. Documentation supplied corroborating evidence for anonymous mobile update_bounds and its missing documented limiter; the finding was reconciled to executable channel/SpatialPubSub code. No credentials or dangerous copy-paste commands found; stale security notes were rejected against current controls."
      },
      {
        "id": "surface-9",
        "label": "Repository gitlinks and empty inventory directories",
        "disposition": "not_applicable",
        "receiptRefs": [
          "agent://DocsReview"
        ],
        "riskArea": "Absent external content",
        "notes": "vendor/aprs and vendor/aprs-gleam are gitlinks whose submodule worktrees are absent at this checkout; external repository content is not part of the supplied immutable repository revision and was not claimed as reviewed. .playwright is empty; .shannon contains only empty directories."
      },
      {
        "id": "surface-10",
        "label": "Ignored local build/runtime state",
        "disposition": "not_applicable",
        "receiptRefs": [],
        "riskArea": "Non-revision workstation artifacts",
        "notes": "deps, _build, .direnv, .nix-* caches/state, and local PostgreSQL state observed in the workstation are gitignored working artifacts, not paths in immutable revision d62d7bf746cdadbd8299baa8b16f1e7551b383a4; they were not treated as repository scope."
      }
    ],
    "explicitExclusions": [],
    "deferred": [],
    "openQuestions": [
      {
        "question": "Does the external Kubernetes Secret k8s/aprs-db set DB_SSL=true with certificate verification options?",
        "followUpPrompt": "Inspect the deployed Secret/config and a live Postgrex connection to determine whether production overrides the repository's plaintext default and verifies the database certificate."
      },
      {
        "question": "Which non-Kubernetes releases use rel/env.sh.eex, and can untrusted peers reach their EPMD/distribution listeners when RELEASE_COOKIE is omitted?",
        "followUpPrompt": "Inventory release environments, effective RELEASE_COOKIE/RELEASE_DISTRIBUTION values, and network ACLs; rotate the committed fallback regardless."
      }
    ]
  },
  "reportRef": "report.md",
  "sarifRef": "results.sarif",
  "metrics": {
    "runtimeMs": 1549994,
    "tokenUsage": {
      "input": 1568263,
      "output": 143082,
      "reasoning": 6015,
      "cacheRead": 50935808,
      "cacheWrite": 0,
      "total": 52647153
    },
    "cost": 37.60167900000002,
    "premiumRequests": 0
  }
}
```

</details>

<details>
<summary>Canonical findings JSON</summary>

```json
[
  {
    "id": "secf_b8c61911905960b8d10755c3",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:37b9ab473a3985de3a1f4114433fa259f38cf538ba8067f16d84fd45c5a94f07",
    "ruleId": "release-cookie-hardcoded-fallback",
    "title": "Public fallback Erlang distribution cookie permits node impersonation and remote code execution",
    "summary": "The release always enables distributed Erlang and silently substitutes a repository-public cookie when RELEASE_COOKIE is absent. A network-adjacent attacker who can reach Erlang distribution in a non-Kubernetes release can authenticate as a node and invoke code.",
    "severity": {
      "level": "high"
    },
    "confidence": {
      "level": "medium"
    },
    "taxonomy": {
      "category": "Hard-coded credential and distributed-runtime authentication",
      "cwe": [
        "CWE-798",
        "CWE-284"
      ]
    },
    "occurrences": [
      {
        "id": "seco_7aa726d8f16a95f443d447a7",
        "locations": [
          {
            "path": "rel/env.sh.eex",
            "startLine": 17,
            "endLine": 30,
            "role": "root_control"
          },
          {
            "path": "config/runtime.exs",
            "startLine": 199,
            "endLine": 207,
            "role": "supporting"
          },
          {
            "path": "k8s/deployment.yaml",
            "startLine": 71,
            "endLine": 75,
            "role": "supporting"
          },
          {
            "path": "k8s/deployment.yaml",
            "startLine": 156,
            "endLine": 160,
            "role": "supporting"
          }
        ],
        "evidenceIds": [
          "sece_40a841bd5290d8212383c428",
          "sece_8f18a195068c9e581b04b29f",
          "sece_89f58f3651b4fe953702bc52"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_40a841bd5290d8212383c428",
        "kind": "code",
        "label": "Distribution enabled by default",
        "explanation": "Every shell-based release starts with named distribution rather than failing closed or defaulting to none.",
        "excerpt": "export RELEASE_DISTRIBUTION=name",
        "location": {
          "path": "rel/env.sh.eex",
          "startLine": 17,
          "endLine": 19,
          "role": "root_control"
        }
      },
      {
        "id": "sece_8f18a195068c9e581b04b29f",
        "kind": "code",
        "label": "Known cookie fallback",
        "explanation": "If an operator omits RELEASE_COOKIE, the effective cluster authentication credential is the committed literal.",
        "excerpt": "export RELEASE_COOKIE=${RELEASE_COOKIE:-Euta32aoLfgADYz3TiSCpQP0Y3iD7AD3zu0ycYWI5lQ=}",
        "location": {
          "path": "rel/env.sh.eex",
          "startLine": 30,
          "endLine": 30,
          "role": "sink"
        }
      },
      {
        "id": "sece_89f58f3651b4fe953702bc52",
        "kind": "code",
        "label": "Kubernetes is only a partial control",
        "explanation": "The checked Kubernetes deployment injects a Secret, but the template explicitly supports non-Kubernetes/Dokku naming and does not require that secret there.",
        "excerpt": "# Fallback to Dokku naming for non-Kubernetes deployments",
        "location": {
          "path": "rel/env.sh.eex",
          "startLine": 25,
          "endLine": 28,
          "role": "supporting"
        }
      }
    ],
    "validation": {
      "status": "partial",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "RELEASE_COOKIE fallback in rel/env.sh.eex",
    "remediation": "Delete the cookie fallback and abort startup when distribution is enabled without a unique RELEASE_COOKIE. Default distribution to none unless clustering is explicitly enabled, rotate the published cookie, fix distribution ports, and restrict EPMD/distribution traffic to authenticated peers."
  },
  {
    "id": "secf_1f4f9dc18b78bc8267aea5eb",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:5491c1da7852bfdc47a760d0f3dbcb801a2fe9b3c172d5dc6bef1c472098740c",
    "ruleId": "liveview-unbounded-viewport-expansion",
    "title": "Unvalidated LiveView viewport bounds can exhaust the shared spatial index",
    "summary": "An anonymous LiveView event forwards attacker-controlled longitude bounds without canonical range or area validation. SpatialPubSub eagerly materializes the resulting longitude range and latitude-by-longitude Cartesian product inside one globally shared GenServer.",
    "severity": {
      "level": "high"
    },
    "confidence": {
      "level": "high"
    },
    "taxonomy": {
      "category": "Uncontrolled resource consumption",
      "cwe": [
        "CWE-400"
      ]
    },
    "occurrences": [
      {
        "id": "seco_926afa6401ba0d8cce0787c5",
        "locations": [
          {
            "path": "lib/aprsme_web/live/map_live/index.ex",
            "startLine": 171,
            "endLine": 174,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme_web/live/map_live/events.ex",
            "startLine": 291,
            "endLine": 303,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme_web/live/map_live/events.ex",
            "startLine": 413,
            "endLine": 420,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme_web/live/map_live/bounds_updater.ex",
            "startLine": 126,
            "endLine": 128,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme/spatial_pubsub.ex",
            "startLine": 171,
            "endLine": 192,
            "role": "sink"
          },
          {
            "path": "lib/aprsme/spatial_pubsub.ex",
            "startLine": 280,
            "endLine": 302,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme/spatial_pubsub.ex",
            "startLine": 337,
            "endLine": 357,
            "role": "sink"
          },
          {
            "path": "lib/aprsme/spatial_pubsub.ex",
            "startLine": 378,
            "endLine": 399,
            "role": "sink"
          },
          {
            "path": "lib/aprsme_web/live/map_live/historical_loader.ex",
            "startLine": 133,
            "endLine": 174,
            "role": "supporting"
          },
          {
            "path": "lib/aprsme_web/live/map_live/historical_loader.ex",
            "startLine": 251,
            "endLine": 260,
            "role": "supporting"
          }
        ],
        "evidenceIds": [
          "sece_4dd30b267f9d3da4400e8b10",
          "sece_41be714862aa925e09bce082",
          "sece_070fdba0c1e7320f0888ddf6"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_4dd30b267f9d3da4400e8b10",
        "kind": "code",
        "label": "Broken bounds control",
        "explanation": "The LiveView validator checks latitude ordering only and omits finite canonical longitude and maximum-area/cell-count limits.",
        "excerpt": "map_bounds.north <= 90 and map_bounds.south >= -90 and map_bounds.north > map_bounds.south",
        "location": {
          "path": "lib/aprsme_web/live/map_live/bounds_updater.ex",
          "startLine": 126,
          "endLine": 128,
          "role": "root_control"
        }
      },
      {
        "id": "sece_41be714862aa925e09bce082",
        "kind": "code",
        "label": "No authoritative domain validation",
        "explanation": "SpatialPubSub only coerces values to floats before indexing; it accepts arbitrary magnitudes.",
        "excerpt": "east: ensure_float(e),",
        "location": {
          "path": "lib/aprsme/spatial_pubsub.ex",
          "startLine": 280,
          "endLine": 302,
          "role": "root_control"
        }
      },
      {
        "id": "sece_070fdba0c1e7320f0888ddf6",
        "kind": "code",
        "label": "Eager attacker-sized allocation",
        "explanation": "The global server turns the attacker-derived cell range into a list and then a Cartesian-product list.",
        "excerpt": "Enum.to_list(min_lon_cell..max_lon_cell)",
        "location": {
          "path": "lib/aprsme/spatial_pubsub.ex",
          "startLine": 378,
          "endLine": 399,
          "role": "sink"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "Aprsme.SpatialPubSub.get_intersecting_grid_cells/1",
    "remediation": "Make SpatialPubSub the authoritative validation boundary: require finite numeric coordinates, canonical latitude/longitude ranges, correct ordering/antimeridian semantics, and a strict maximum grid-cell count before mutating state or materializing ranges. Return an error to every caller; derive map query budgets from validated area and zoom."
  },
  {
    "id": "secf_25255f53bbc78acb254c5031",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:867a1a106eee7c8077258b0c4b89b2e69e5f9d0d0e5fcb5a249d5faf6a1584d5",
    "ruleId": "malformed-packet-backpressure-bypass",
    "title": "Malformed APRS packets bypass ingestion backpressure through unbounded tasks and database writes",
    "summary": "Parse failures bypass the bounded PacketProducer and start one unrestricted Task.Supervisor child plus one database insert per malformed line. A malformed feed can exhaust BEAM processes, the database pool, and storage.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "medium"
    },
    "taxonomy": {
      "category": "Uncontrolled resource consumption",
      "cwe": [
        "CWE-400"
      ]
    },
    "occurrences": [
      {
        "id": "seco_3de74d7c48f89571ac5f41b7",
        "locations": [
          {
            "path": "lib/aprsme/is/is.ex",
            "startLine": 619,
            "endLine": 646,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme/broadcast_task_supervisor.ex",
            "startLine": 76,
            "endLine": 78,
            "role": "sink"
          },
          {
            "path": "lib/aprsme/packets.ex",
            "startLine": 290,
            "endLine": 298,
            "role": "sink"
          },
          {
            "path": "lib/aprsme/bad_packet.ex",
            "startLine": 17,
            "endLine": 26,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme/workers/packet_cleanup_worker.ex",
            "startLine": 30,
            "endLine": 39,
            "role": "supporting"
          }
        ],
        "evidenceIds": [
          "sece_cda320147c6d905250539b5b",
          "sece_4c2849835b9955f78651256d",
          "sece_9325ec0f986b11a3cda9bd05"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_cda320147c6d905250539b5b",
        "kind": "code",
        "label": "Backpressure bypass",
        "explanation": "Successful parses enter PacketProducer, but both parse-error branches directly start asynchronous storage work.",
        "location": {
          "path": "lib/aprsme/is/is.ex",
          "startLine": 619,
          "endLine": 646,
          "role": "root_control"
        }
      },
      {
        "id": "sece_4c2849835b9955f78651256d",
        "kind": "code",
        "label": "Unbounded task creation",
        "explanation": "The advertised pool size is metadata only; async_execute starts every function as a Task.Supervisor child with no queue/concurrency limit.",
        "excerpt": "Task.Supervisor.start_child(@pool_name, fun)",
        "location": {
          "path": "lib/aprsme/broadcast_task_supervisor.ex",
          "startLine": 76,
          "endLine": 78,
          "role": "sink"
        }
      },
      {
        "id": "sece_9325ec0f986b11a3cda9bd05",
        "kind": "code",
        "label": "Per-line persistent sink",
        "explanation": "Each error stores a BadPacket row; cleanup is age-based rather than an admission bound.",
        "excerpt": "Repo.insert",
        "location": {
          "path": "lib/aprsme/packets.ex",
          "startLine": 290,
          "endLine": 298,
          "role": "sink"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "Aprsme.BroadcastTaskSupervisor.async_execute/1",
    "remediation": "Route parse failures through a genuinely bounded queue with explicit concurrency and shedding. Rate-limit, sample, truncate, and deduplicate malformed evidence instead of inserting every line; keep valid and invalid ingestion under one backpressure policy."
  },
  {
    "id": "secf_cccb048cf9d855cf350bc5c1",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:25c752e2043adc5854bfe3ca146c6f6cac1230dafbf47884bcf51cde5889e637",
    "ruleId": "confirmation-resend-abuse",
    "title": "Confirmation resend permits email abuse and confirmed-account enumeration",
    "summary": "An anonymous LiveView event accepts arbitrary email addresses without an event/account cooldown. It creates and mails a fresh token for every unconfirmed-account request, while confirmed accounts receive a visibly different error than unknown accounts.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "high"
    },
    "taxonomy": {
      "category": "Improper interaction-frequency control and account enumeration",
      "cwe": [
        "CWE-799",
        "CWE-204"
      ]
    },
    "occurrences": [
      {
        "id": "seco_8b6b91d4f7bed0d7893ee361",
        "locations": [
          {
            "path": "lib/aprsme_web/router.ex",
            "startLine": 49,
            "endLine": 52,
            "role": "supporting"
          },
          {
            "path": "lib/aprsme_web/router.ex",
            "startLine": 74,
            "endLine": 83,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme_web/live/user_confirmation_instructions_live.ex",
            "startLine": 80,
            "endLine": 105,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme/accounts.ex",
            "startLine": 388,
            "endLine": 397,
            "role": "sink"
          }
        ],
        "evidenceIds": [
          "sece_c048419f8135525516400f64",
          "sece_54541c55c2ae1effaf263b7a",
          "sece_1aeb4aa48ad1c0df74043b88"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_c048419f8135525516400f64",
        "kind": "code",
        "label": "Unbounded event",
        "explanation": "The public LiveView event directly looks up the attacker-selected email and invokes delivery without an event-, IP-, or account-level cooldown.",
        "excerpt": "Accounts.deliver_user_confirmation_instructions(",
        "location": {
          "path": "lib/aprsme_web/live/user_confirmation_instructions_live.ex",
          "startLine": 80,
          "endLine": 96,
          "role": "entrypoint"
        }
      },
      {
        "id": "sece_54541c55c2ae1effaf263b7a",
        "kind": "code",
        "label": "Mail/token sink",
        "explanation": "Every invocation for an unconfirmed account inserts a token and sends mail.",
        "excerpt": "Repo.insert!(user_token)",
        "location": {
          "path": "lib/aprsme/accounts.ex",
          "startLine": 388,
          "endLine": 394,
          "role": "sink"
        }
      },
      {
        "id": "sece_1aeb4aa48ad1c0df74043b88",
        "kind": "code",
        "label": "Observable discrepancy",
        "explanation": "Confirmed accounts return the generic failure branch and remain on the page, while unknown accounts receive success and redirect.",
        "excerpt": "Failed to send email. Please try again later.",
        "location": {
          "path": "lib/aprsme_web/live/user_confirmation_instructions_live.ex",
          "startLine": 92,
          "endLine": 105,
          "role": "root_control"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "UserConfirmationInstructionsLive.handle_event(\"send_instructions\", ...)",
    "remediation": "Apply an authentication-sensitive IP limit and a server-side per-account/email cooldown before token creation or mail. Reuse/invalidate outstanding tokens appropriately and make status, timing, flash, and navigation indistinguishable for unknown, confirmed, and unconfirmed addresses."
  },
  {
    "id": "secf_80397c10e2f5c373518cb6f8",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:d76b4ca22c96c8b0f7fb3cb9b32ff67968f617910d707b9b931980aaba9cee69",
    "ruleId": "settings-unbounded-bcrypt",
    "title": "Authenticated settings events allow unbounded bcrypt work over one LiveView socket",
    "summary": "Any confirmed low-privilege user can repeatedly push three credential-change events with invalid current passwords. Each event performs Bcrypt.verify_pass without an event, user, IP, or concurrency limit.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "high"
    },
    "taxonomy": {
      "category": "Computational denial of service",
      "cwe": [
        "CWE-400",
        "CWE-307"
      ]
    },
    "occurrences": [
      {
        "id": "seco_bfd97eecd6ebc0c4f124b73e",
        "locations": [
          {
            "path": "lib/aprsme_web/router.ex",
            "startLine": 122,
            "endLine": 130,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme_web/live/user_settings_live.ex",
            "startLine": 343,
            "endLine": 346,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme_web/live/user_settings_live.ex",
            "startLine": 378,
            "endLine": 381,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme_web/live/user_settings_live.ex",
            "startLine": 400,
            "endLine": 403,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme/accounts/user.ex",
            "startLine": 233,
            "endLine": 247,
            "role": "sink"
          }
        ],
        "evidenceIds": [
          "sece_1e60cd327563831e6c7d2363",
          "sece_f10d4b31dad20236d072be5e",
          "sece_dabd61a767e16a23df810d97"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_1e60cd327563831e6c7d2363",
        "kind": "code",
        "label": "Persistent attacker source",
        "explanation": "A confirmed ordinary user can directly push update_email, update_callsign, and update_password regardless of client-side disabled state.",
        "location": {
          "path": "lib/aprsme_web/live/user_settings_live.ex",
          "startLine": 343,
          "endLine": 403,
          "role": "entrypoint"
        }
      },
      {
        "id": "sece_f10d4b31dad20236d072be5e",
        "kind": "code",
        "label": "Expensive sink",
        "explanation": "All three context operations validate current_password through Bcrypt.verify_pass.",
        "excerpt": "Bcrypt.verify_pass",
        "location": {
          "path": "lib/aprsme/accounts/user.ex",
          "startLine": 233,
          "endLine": 247,
          "role": "sink"
        }
      },
      {
        "id": "sece_dabd61a767e16a23df810d97",
        "kind": "code",
        "label": "Missing event control",
        "explanation": "The route requires authentication, but request rate limiting covers only the initial HTTP mount and the handlers have no shared attempt budget.",
        "location": {
          "path": "lib/aprsme_web/router.ex",
          "startLine": 122,
          "endLine": 130,
          "role": "root_control"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "UserSettingsLive credential-change event handlers",
    "remediation": "Before bcrypt work, enforce one shared budget across all password-verifying settings operations keyed by user ID and sanitized client IP. Add backoff and a concurrency bound in the domain service so alternate callers cannot bypass it."
  },
  {
    "id": "secf_7041e1b08c437f1ba4af9385",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:f02055ce6a9219c574e87e07c6de1d0fd7ff0b67be4ff1a124a26bee0befe40f",
    "ruleId": "info-callsign-regex-injection",
    "title": "Unvalidated callsign becomes a PostgreSQL regular expression over a month of packet paths",
    "summary": "The public /info/:callsign route normalizes but does not validate the path segment, then concatenates it into PostgreSQL regex operands used to scan and aggregate one month of packet paths. Inputs such as .* broaden work dramatically.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "high"
    },
    "taxonomy": {
      "category": "Regex injection and database resource consumption",
      "cwe": [
        "CWE-1333",
        "CWE-400"
      ]
    },
    "occurrences": [
      {
        "id": "seco_674edc41713d1d3a4f23a5ba",
        "locations": [
          {
            "path": "lib/aprsme_web/live/info_live/show.ex",
            "startLine": 69,
            "endLine": 98,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme_web/live/info_live/show.ex",
            "startLine": 110,
            "endLine": 115,
            "role": "sink"
          },
          {
            "path": "lib/aprsme_web/live/info_live/show.ex",
            "startLine": 455,
            "endLine": 470,
            "role": "sink"
          },
          {
            "path": "lib/aprsme_web/live/info_live/show.ex",
            "startLine": 516,
            "endLine": 523,
            "role": "sink"
          }
        ],
        "evidenceIds": [
          "sece_2c13bbb7bea41c200295c264",
          "sece_4d6972a417c885c9b6bb6b05",
          "sece_4d3bd6e61d3f5d384d1ed3b7"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_2c13bbb7bea41c200295c264",
        "kind": "code",
        "label": "Unvalidated route value",
        "explanation": "mount only normalizes the arbitrary decoded path segment before scheduling aggregations; it does not call Callsign.valid?/1.",
        "excerpt": "normalized_callsign = Callsign.normalize(callsign)",
        "location": {
          "path": "lib/aprsme_web/live/info_live/show.ex",
          "startLine": 69,
          "endLine": 98,
          "role": "entrypoint"
        }
      },
      {
        "id": "sece_4d6972a417c885c9b6bb6b05",
        "kind": "code",
        "label": "Regex semantic sink",
        "explanation": "SQL parameterization blocks SQL syntax injection but the bound value is intentionally interpreted by PostgreSQL's ~ and substring regex operators.",
        "excerpt": "WHEN path ~ ($1 || '\\\\*') THEN",
        "location": {
          "path": "lib/aprsme_web/live/info_live/show.ex",
          "startLine": 455,
          "endLine": 470,
          "role": "sink"
        }
      },
      {
        "id": "sece_4d3bd6e61d3f5d384d1ed3b7",
        "kind": "code",
        "label": "Large work window",
        "explanation": "The regex path query covers one month and then groups, sorts, and computes spatial distances.",
        "excerpt": "Repo.query(query, [callsign, one_month_ago])",
        "location": {
          "path": "lib/aprsme_web/live/info_live/show.ex",
          "startLine": 516,
          "endLine": 523,
          "role": "sink"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "InfoLive.get_stations_heard_by/2 parsed_paths CTE",
    "remediation": "Reject invalid callsigns before subscriptions or database work using the existing strict callsign grammar and byte bound. Avoid regex for this lookup; otherwise escape PostgreSQL regex metacharacters correctly and add a statement timeout."
  },
  {
    "id": "secf_1c085a5c74ac1ce26c46bb1e",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:18e22a4e0e7a871b357f1d2c3e765706fb9ff64d313f84a2e8bf7ce113e3f79e",
    "ruleId": "mobile-bare-wildcard-global-stream",
    "title": "Bare wildcard mobile subscription bypasses viewport controls and streams the global packet feed",
    "summary": "An anonymous client can subscribe to callsign '*' because validation is length-only. The matcher reduces '*' to an empty prefix, which matches every packet, and the socket registers as an unbounded spatial subscriber.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "high"
    },
    "taxonomy": {
      "category": "Unbounded resource allocation",
      "cwe": [
        "CWE-770",
        "CWE-400"
      ]
    },
    "occurrences": [
      {
        "id": "seco_0e8ab4e690b3ff73dc6cc3a6",
        "locations": [
          {
            "path": "lib/aprsme_web/channels/mobile_channel.ex",
            "startLine": 187,
            "endLine": 207,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme_web/channels/mobile_channel.ex",
            "startLine": 228,
            "endLine": 239,
            "role": "sink"
          },
          {
            "path": "lib/aprsme_web/channels/mobile_channel.ex",
            "startLine": 588,
            "endLine": 601,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme_web/channels/mobile_channel.ex",
            "startLine": 635,
            "endLine": 652,
            "role": "sink"
          },
          {
            "path": "lib/aprsme/spatial_pubsub.ex",
            "startLine": 151,
            "endLine": 169,
            "role": "sink"
          }
        ],
        "evidenceIds": [
          "sece_7a7f7b8e15a308e4f7d77252",
          "sece_fce16634b2a7b719cb563d77",
          "sece_d63c8d0c78518063dec5cedf"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_7a7f7b8e15a308e4f7d77252",
        "kind": "code",
        "label": "Insufficient admission check",
        "explanation": "subscribe_callsign permits empty/bare/leading wildcard patterns as long as they fit twenty bytes.",
        "excerpt": "if byte_size(callsign) > @max_callsign_length do",
        "location": {
          "path": "lib/aprsme_web/channels/mobile_channel.ex",
          "startLine": 187,
          "endLine": 207,
          "role": "root_control"
        }
      },
      {
        "id": "sece_fce16634b2a7b719cb563d77",
        "kind": "code",
        "label": "Match-all logic",
        "explanation": "For '*', String.replace yields an empty prefix and every binary starts with an empty string.",
        "excerpt": "String.starts_with?(packet_callsign, String.replace(tracked_callsign, \"*\", \"\"))",
        "location": {
          "path": "lib/aprsme_web/channels/mobile_channel.ex",
          "startLine": 588,
          "endLine": 601,
          "role": "root_control"
        }
      },
      {
        "id": "sece_d63c8d0c78518063dec5cedf",
        "kind": "code",
        "label": "Global streaming sink",
        "explanation": "The channel registers an unbounded client and serializes/pushes every matching packet.",
        "excerpt": "Aprsme.SpatialPubSub.register_unbounded(client_id)",
        "location": {
          "path": "lib/aprsme_web/channels/mobile_channel.ex",
          "startLine": 635,
          "endLine": 652,
          "role": "sink"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "MobileChannel.do_callsign_match/2",
    "remediation": "Reject empty, bare-wildcard, leading-wildcard, and prefixless patterns; require a meaningful transport-safe literal prefix. Use callsign-specific indexed topics instead of the global stream, and cap active subscriptions plus per-client outbound bandwidth/backpressure."
  },
  {
    "id": "secf_0229508540654e25999c9dd6",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:cef98859201bfab30439b7461572bc8d29b3f5c7cfb82cc7b925d2fc28e73314",
    "ruleId": "mobile-update-bounds-unthrottled",
    "title": "Anonymous update_bounds messages can churn the global spatial index without a message limit",
    "summary": "After one bounded subscription, an anonymous mobile client can send update_bounds indefinitely. Every accepted message synchronously removes and rebuilds up to a 1,000-square-degree viewport in the single SpatialPubSub GenServer, which also serializes packet broadcasts.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "high"
    },
    "taxonomy": {
      "category": "Uncontrolled resource consumption",
      "cwe": [
        "CWE-400"
      ]
    },
    "occurrences": [
      {
        "id": "seco_4d358c932a594ef058e9b518",
        "locations": [
          {
            "path": "lib/aprsme_web/channels/mobile_channel.ex",
            "startLine": 60,
            "endLine": 76,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme_web/channels/mobile_channel.ex",
            "startLine": 113,
            "endLine": 140,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme_web/channels/mobile_channel.ex",
            "startLine": 325,
            "endLine": 350,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme_web/channels/mobile_channel.ex",
            "startLine": 382,
            "endLine": 413,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme_web/channels/mobile_channel.ex",
            "startLine": 605,
            "endLine": 608,
            "role": "sink"
          },
          {
            "path": "lib/aprsme/spatial_pubsub.ex",
            "startLine": 168,
            "endLine": 190,
            "role": "sink"
          },
          {
            "path": "lib/aprsme/spatial_pubsub.ex",
            "startLine": 212,
            "endLine": 239,
            "role": "supporting"
          },
          {
            "path": "lib/aprsme/spatial_pubsub.ex",
            "startLine": 341,
            "endLine": 359,
            "role": "sink"
          }
        ],
        "evidenceIds": [
          "sece_16c8959c9fa00a1255558f06",
          "sece_cfae43df885a181dfa23784f",
          "sece_127327369a005e729b285634"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_16c8959c9fa00a1255558f06",
        "kind": "code",
        "label": "Missing operation limiter",
        "explanation": "Adjacent subscribe/search handlers call check_rate_limit, but update_bounds logs, validates, and updates without that control.",
        "excerpt": "def handle_in(\n        \"update_bounds\",",
        "location": {
          "path": "lib/aprsme_web/channels/mobile_channel.ex",
          "startLine": 113,
          "endLine": 140,
          "role": "entrypoint"
        }
      },
      {
        "id": "sece_cfae43df885a181dfa23784f",
        "kind": "code",
        "label": "Bounded per-message, unbounded frequency",
        "explanation": "Validation caps each viewport at 1,000 square degrees but imposes no message budget or no-op short circuit in the channel.",
        "excerpt": "@max_bounds_area_deg 1000",
        "location": {
          "path": "lib/aprsme_web/channels/mobile_channel.ex",
          "startLine": 60,
          "endLine": 76,
          "role": "root_control"
        }
      },
      {
        "id": "sece_127327369a005e729b285634",
        "kind": "code",
        "label": "Shared serialized sink",
        "explanation": "Every update synchronously calls the one named SpatialPubSub process, removing old grid memberships and adding new ones; packet broadcasts use the same loop.",
        "excerpt": "Aprsme.SpatialPubSub.update_viewport(client_id, bounds)",
        "location": {
          "path": "lib/aprsme_web/channels/mobile_channel.ex",
          "startLine": 605,
          "endLine": 608,
          "role": "sink"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "MobileChannel.handle_in(\"update_bounds\", ...)",
    "remediation": "Apply the trusted-client operation limiter before conversion, logging, and SpatialPubSub work; use a normal-pan rate. Coalesce queued updates and short-circuit normalized bounds equal to current state."
  },
  {
    "id": "secf_333af63d9831857dfd5666cd",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:4e81ebe21377387e4313bb614862653b6007ecbbe7976713ca4010d13d6d659a",
    "ruleId": "api-liveview-rate-limit-bypass",
    "title": "Interactive API LiveView bypasses the API request quota",
    "summary": "Anonymous clients can push unlimited test_api events over one /api LiveView socket. Each event queues an internal message and directly performs the same packet lookup as the rate-limited REST API without invoking its 100/minute quota.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "high"
    },
    "taxonomy": {
      "category": "Unbounded resource allocation and rate-limit bypass",
      "cwe": [
        "CWE-770",
        "CWE-400"
      ]
    },
    "occurrences": [
      {
        "id": "seco_2831486dfc7c3ad3e18283ba",
        "locations": [
          {
            "path": "lib/aprsme_web/router.ex",
            "startLine": 34,
            "endLine": 46,
            "role": "supporting"
          },
          {
            "path": "lib/aprsme_web/router.ex",
            "startLine": 137,
            "endLine": 146,
            "role": "root_control"
          },
          {
            "path": "lib/aprsme_web/live/api_docs_live.ex",
            "startLine": 25,
            "endLine": 32,
            "role": "entrypoint"
          },
          {
            "path": "lib/aprsme_web/live/api_docs_live.ex",
            "startLine": 37,
            "endLine": 48,
            "role": "sink"
          },
          {
            "path": "lib/aprsme_web/live/api_docs_live.ex",
            "startLine": 65,
            "endLine": 80,
            "role": "sink"
          }
        ],
        "evidenceIds": [
          "sece_c96928012368f28181181832",
          "sece_a5ea6717c0fd54041ff3faf0",
          "sece_891e1663f6bd8d595b977317"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_c96928012368f28181181832",
        "kind": "code",
        "label": "Quota bypass",
        "explanation": "The API tester is mounted in the ordinary browser LiveView session, not the rate-limited API pipeline.",
        "location": {
          "path": "lib/aprsme_web/router.ex",
          "startLine": 137,
          "endLine": 146,
          "role": "root_control"
        }
      },
      {
        "id": "sece_a5ea6717c0fd54041ff3faf0",
        "kind": "code",
        "label": "Unbounded queue source",
        "explanation": "Every test_api event sends another message to the same process; the loading assign is not checked and only affects the UI.",
        "excerpt": "send(self(), {:make_api_request, callsign})",
        "location": {
          "path": "lib/aprsme_web/live/api_docs_live.ex",
          "startLine": 25,
          "endLine": 32,
          "role": "entrypoint"
        }
      },
      {
        "id": "sece_891e1663f6bd8d595b977317",
        "kind": "code",
        "label": "Direct database sink",
        "explanation": "The internal handler calls the packet context and serializes results rather than traversing the REST limiter.",
        "excerpt": "Packets.get_recent_packets",
        "location": {
          "path": "lib/aprsme_web/live/api_docs_live.ex",
          "startLine": 65,
          "endLine": 80,
          "role": "sink"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "ApiDocsLive.handle_event(\"test_api\", ...)",
    "remediation": "Apply the same sanitized-IP quota as the REST API before enqueueing work, add a per-socket budget, reject/coalesce while one lookup is in flight, and share one rate-limited service contract with the controller."
  },
  {
    "id": "secf_b7f6ed339cc8d89afc76b046",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:b2d51110d671d90c9b8c75c1ab7570c6833d50a0b79ee5cd9b1455797cff1165",
    "ruleId": "production-db-plaintext-default",
    "title": "Production database transport defaults to plaintext on a remote private-network connection",
    "summary": "Production Postgrex configuration sets ssl false unless DB_SSL is exactly true, while the checked deployment sends database traffic to a separate private IP. If the opaque Secret does not override the default, an on-path actor can observe or alter account and application database traffic.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "medium"
    },
    "taxonomy": {
      "category": "Missing transport encryption and server authentication",
      "cwe": [
        "CWE-319",
        "CWE-295"
      ]
    },
    "occurrences": [
      {
        "id": "seco_39f45be678b010fc4d2e1e78",
        "locations": [
          {
            "path": "config/runtime.exs",
            "startLine": 25,
            "endLine": 30,
            "role": "supporting"
          },
          {
            "path": "config/runtime.exs",
            "startLine": 92,
            "endLine": 94,
            "role": "root_control"
          },
          {
            "path": "k8s/networkpolicy-egress.yaml",
            "startLine": 47,
            "endLine": 54,
            "role": "supporting"
          },
          {
            "path": "k8s/deployment.yaml",
            "startLine": 170,
            "endLine": 173,
            "role": "supporting"
          }
        ],
        "evidenceIds": [
          "sece_358ec9e782a409874f2b95c6",
          "sece_b20a5994c65f6acbf875124b",
          "sece_8d786dc239c54382a5bc0661"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_358ec9e782a409874f2b95c6",
        "kind": "code",
        "label": "Insecure production default",
        "explanation": "TLS is disabled unless an external environment value is exactly true; startup does not fail closed.",
        "excerpt": "ssl: System.get_env(\"DB_SSL\", \"false\") == \"true\"",
        "location": {
          "path": "config/runtime.exs",
          "startLine": 92,
          "endLine": 94,
          "role": "root_control"
        }
      },
      {
        "id": "sece_b20a5994c65f6acbf875124b",
        "kind": "code",
        "label": "Remote network path",
        "explanation": "The checked egress policy sends PostgreSQL/PgBouncer traffic to 10.0.19.30 rather than a local socket/process.",
        "location": {
          "path": "k8s/networkpolicy-egress.yaml",
          "startLine": 47,
          "endLine": 54,
          "role": "supporting"
        }
      },
      {
        "id": "sece_8d786dc239c54382a5bc0661",
        "kind": "code",
        "label": "Unknown external override",
        "explanation": "The deployment imports an opaque database Secret but does not make DB_SSL or certificate verification explicit in repository-controlled configuration.",
        "location": {
          "path": "k8s/deployment.yaml",
          "startLine": 170,
          "endLine": 173,
          "role": "supporting"
        }
      }
    ],
    "validation": {
      "status": "partial",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "Aprsme.Repo ssl runtime option",
    "remediation": "Require authenticated database TLS in production and fail startup otherwise. Configure Postgrex peer verification with a trusted CA and hostname/SNI validation, and set the requirement explicitly in deployment-controlled configuration."
  },
  {
    "id": "secf_70bf6aa3ad02aa0482bdd628",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:75ec482124367cd53d05627d803ce04b2d45564b925d066a4b14930e8b7d6c4d",
    "ruleId": "devcontainer-postgres-known-public-credential",
    "title": "Devcontainer publishes a known PostgreSQL superuser credential on all host interfaces",
    "summary": "The development Compose stack maps PostgreSQL 5432 to every host interface and initializes postgres/postgres. Any adjacent host that can reach the workstation port can authenticate as the database superuser.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "high"
    },
    "taxonomy": {
      "category": "Known credential and exposed development service",
      "cwe": [
        "CWE-798",
        "CWE-284"
      ]
    },
    "occurrences": [
      {
        "id": "seco_496468fab5eb95c091fcbc68",
        "locations": [
          {
            "path": ".devcontainer/docker-compose.yml",
            "startLine": 10,
            "endLine": 16,
            "role": "supporting"
          },
          {
            "path": ".devcontainer/docker-compose.yml",
            "startLine": 24,
            "endLine": 32,
            "role": "root_control"
          }
        ],
        "evidenceIds": [
          "sece_6d9b3cf13537e314696a6470",
          "sece_795c0ccf2d95716248968a3f",
          "sece_cf8a076b738f18e11f96923f"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_6d9b3cf13537e314696a6470",
        "kind": "code",
        "label": "Known superuser credential",
        "explanation": "The database service initializes the postgres role with a committed password identical to the username.",
        "excerpt": "POSTGRES_PASSWORD: postgres",
        "location": {
          "path": ".devcontainer/docker-compose.yml",
          "startLine": 24,
          "endLine": 32,
          "role": "root_control"
        }
      },
      {
        "id": "sece_795c0ccf2d95716248968a3f",
        "kind": "code",
        "label": "All-interface publication",
        "explanation": "Docker Compose short port syntax publishes host port 5432 on 0.0.0.0 by default.",
        "excerpt": "\"5432:5432\"",
        "location": {
          "path": ".devcontainer/docker-compose.yml",
          "startLine": 24,
          "endLine": 32,
          "role": "sink"
        }
      },
      {
        "id": "sece_cf8a076b738f18e11f96923f",
        "kind": "code",
        "label": "Persistent impact",
        "explanation": "The database volume preserves unauthorized changes across container recreation.",
        "location": {
          "path": ".devcontainer/docker-compose.yml",
          "startLine": 24,
          "endLine": 32,
          "role": "supporting"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "services.db ports and POSTGRES_PASSWORD",
    "remediation": "Do not publish PostgreSQL when only Compose services need it. If host access is required, bind 127.0.0.1 explicitly, use a per-developer secret outside version control, and use a non-superuser application role."
  },
  {
    "id": "secf_a89484fb39260d06489cdace",
    "scanId": "secscan_01a03497e24f75b6ababc1571f15814a",
    "fingerprint": "omp-security/v1:sha256:c8cb60543fc75d531aabbd84638bb88e2d3bcdb25c5a388396ed9ad66b8470f2",
    "ruleId": "metrics-networkpolicy-all-namespaces",
    "title": "Metrics NetworkPolicy grants every namespace access to the entire application port",
    "summary": "An empty namespaceSelector in the metrics policy allows every cluster namespace to TCP 4000. Because NetworkPolicies are additive and cannot filter HTTP paths, this defeats the narrower ingress-only web policy and exposes /metrics plus all application routes directly to any cluster pod.",
    "severity": {
      "level": "medium"
    },
    "confidence": {
      "level": "high"
    },
    "taxonomy": {
      "category": "Kubernetes network isolation bypass",
      "cwe": [
        "CWE-284",
        "CWE-200"
      ]
    },
    "occurrences": [
      {
        "id": "seco_9dcfb9e0dc228bf45479dc03",
        "locations": [
          {
            "path": "k8s/networkpolicy-metrics.yaml",
            "startLine": 12,
            "endLine": 19,
            "role": "root_control"
          },
          {
            "path": "k8s/networkpolicy-web.yaml",
            "startLine": 12,
            "endLine": 19,
            "role": "supporting"
          },
          {
            "path": "lib/aprsme_web/router.ex",
            "startLine": 93,
            "endLine": 98,
            "role": "sink"
          }
        ],
        "evidenceIds": [
          "sece_1b3ca8cdaef586bf04ddccb9",
          "sece_c6a105aefd04013bb50d93ca",
          "sece_b24a9753aa7df9338d061110"
        ]
      }
    ],
    "evidence": [
      {
        "id": "sece_1b3ca8cdaef586bf04ddccb9",
        "kind": "code",
        "label": "All-namespace selector",
        "explanation": "namespaceSelector: {} matches every namespace, not only monitoring.",
        "excerpt": "namespaceSelector: {}",
        "location": {
          "path": "k8s/networkpolicy-metrics.yaml",
          "startLine": 12,
          "endLine": 19,
          "role": "root_control"
        }
      },
      {
        "id": "sece_c6a105aefd04013bb50d93ca",
        "kind": "code",
        "label": "Port-wide effect",
        "explanation": "The policy permits TCP 4000 and therefore cannot enforce its comment's /metrics-only intent.",
        "excerpt": "port: 4000",
        "location": {
          "path": "k8s/networkpolicy-metrics.yaml",
          "startLine": 12,
          "endLine": 19,
          "role": "sink"
        }
      },
      {
        "id": "sece_b24a9753aa7df9338d061110",
        "kind": "code",
        "label": "Narrower policy does not override",
        "explanation": "The separate web policy limits ingress-nginx, but Kubernetes allows the union of applicable ingress rules.",
        "excerpt": "kubernetes.io/metadata.name: ingress-nginx",
        "location": {
          "path": "k8s/networkpolicy-web.yaml",
          "startLine": 12,
          "endLine": 19,
          "role": "supporting"
        }
      }
    ],
    "validation": {
      "status": "validated",
      "evidenceIds": []
    },
    "disposition": {
      "status": "open"
    },
    "provenance": {
      "producer": {
        "kind": "omp-native",
        "name": "OMP Native Security",
        "version": "1.0.0"
      },
      "createdAt": "2026-08-24T16:51:43.147Z",
      "upstream": {
        "repository": "https://github.com/openai/codex-security",
        "revision": "f22d4a36f26d16287bcdfd707b369116e02a08c3",
        "packageVersion": "0.1.1",
        "pluginVersion": "0.1.14",
        "archiveSha256": "13745c495b7c5cf5273cf2115df86b9c3ec3056f43151c869e004aa3f30bcffb"
      },
      "metadata": {
        "planFingerprint": "omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c",
        "workflowFingerprint": "omp-security-workflow/v1:sha256:5404b00d5fb23b8f33ac7e7d171229158ddff552c2f88a5a52d0c9d5d917c340",
        "credentialAffinity": "omp-security-credential/v1:sha256:32efce173ead78a0d48ab938ccb460852545b350d22533ca94e6e3c88d1efa2b",
        "sessionAffinity": "omp-security-session/v1:sha256:da45fc3577d3eb85a09918cabd093084c6412485d25c7c82ca02a6d6e641efbd"
      }
    },
    "anchor": "aprs-allow-metrics namespaceSelector",
    "remediation": "Select the exact monitoring namespace and Prometheus pods, or remove direct cross-namespace access if scraping uses the kube-apiserver proxy. Prefer a separate authenticated metrics listener so a port-level policy matches the intended surface."
  }
]
```

</details>

<details>
<summary>SARIF</summary>

```json
{
  "$schema": "https://json.schemastore.org/sarif-2.1.0.json",
  "version": "2.1.0",
  "runs": [
    {
      "tool": {
        "driver": {
          "name": "OMP Native Security",
          "version": "1.0.0",
          "informationUri": "https://omp.sh",
          "rules": [
            {
              "id": "release-cookie-hardcoded-fallback",
              "name": "release-cookie-hardcoded-fallback",
              "shortDescription": {
                "text": "Public fallback Erlang distribution cookie permits node impersonation and remote code execution"
              },
              "fullDescription": {
                "text": "The release always enables distributed Erlang and silently substitutes a repository-public cookie when RELEASE_COOKIE is absent. A network-adjacent attacker who can reach Erlang distribution in a non-Kubernetes release can authenticate as a node and invoke code."
              },
              "properties": {
                "tags": [
                  "CWE-798",
                  "CWE-284"
                ]
              }
            },
            {
              "id": "liveview-unbounded-viewport-expansion",
              "name": "liveview-unbounded-viewport-expansion",
              "shortDescription": {
                "text": "Unvalidated LiveView viewport bounds can exhaust the shared spatial index"
              },
              "fullDescription": {
                "text": "An anonymous LiveView event forwards attacker-controlled longitude bounds without canonical range or area validation. SpatialPubSub eagerly materializes the resulting longitude range and latitude-by-longitude Cartesian product inside one globally shared GenServer."
              },
              "properties": {
                "tags": [
                  "CWE-400"
                ]
              }
            },
            {
              "id": "malformed-packet-backpressure-bypass",
              "name": "malformed-packet-backpressure-bypass",
              "shortDescription": {
                "text": "Malformed APRS packets bypass ingestion backpressure through unbounded tasks and database writes"
              },
              "fullDescription": {
                "text": "Parse failures bypass the bounded PacketProducer and start one unrestricted Task.Supervisor child plus one database insert per malformed line. A malformed feed can exhaust BEAM processes, the database pool, and storage."
              },
              "properties": {
                "tags": [
                  "CWE-400"
                ]
              }
            },
            {
              "id": "confirmation-resend-abuse",
              "name": "confirmation-resend-abuse",
              "shortDescription": {
                "text": "Confirmation resend permits email abuse and confirmed-account enumeration"
              },
              "fullDescription": {
                "text": "An anonymous LiveView event accepts arbitrary email addresses without an event/account cooldown. It creates and mails a fresh token for every unconfirmed-account request, while confirmed accounts receive a visibly different error than unknown accounts."
              },
              "properties": {
                "tags": [
                  "CWE-799",
                  "CWE-204"
                ]
              }
            },
            {
              "id": "settings-unbounded-bcrypt",
              "name": "settings-unbounded-bcrypt",
              "shortDescription": {
                "text": "Authenticated settings events allow unbounded bcrypt work over one LiveView socket"
              },
              "fullDescription": {
                "text": "Any confirmed low-privilege user can repeatedly push three credential-change events with invalid current passwords. Each event performs Bcrypt.verify_pass without an event, user, IP, or concurrency limit."
              },
              "properties": {
                "tags": [
                  "CWE-400",
                  "CWE-307"
                ]
              }
            },
            {
              "id": "info-callsign-regex-injection",
              "name": "info-callsign-regex-injection",
              "shortDescription": {
                "text": "Unvalidated callsign becomes a PostgreSQL regular expression over a month of packet paths"
              },
              "fullDescription": {
                "text": "The public /info/:callsign route normalizes but does not validate the path segment, then concatenates it into PostgreSQL regex operands used to scan and aggregate one month of packet paths. Inputs such as .* broaden work dramatically."
              },
              "properties": {
                "tags": [
                  "CWE-1333",
                  "CWE-400"
                ]
              }
            },
            {
              "id": "mobile-bare-wildcard-global-stream",
              "name": "mobile-bare-wildcard-global-stream",
              "shortDescription": {
                "text": "Bare wildcard mobile subscription bypasses viewport controls and streams the global packet feed"
              },
              "fullDescription": {
                "text": "An anonymous client can subscribe to callsign '*' because validation is length-only. The matcher reduces '*' to an empty prefix, which matches every packet, and the socket registers as an unbounded spatial subscriber."
              },
              "properties": {
                "tags": [
                  "CWE-770",
                  "CWE-400"
                ]
              }
            },
            {
              "id": "mobile-update-bounds-unthrottled",
              "name": "mobile-update-bounds-unthrottled",
              "shortDescription": {
                "text": "Anonymous update_bounds messages can churn the global spatial index without a message limit"
              },
              "fullDescription": {
                "text": "After one bounded subscription, an anonymous mobile client can send update_bounds indefinitely. Every accepted message synchronously removes and rebuilds up to a 1,000-square-degree viewport in the single SpatialPubSub GenServer, which also serializes packet broadcasts."
              },
              "properties": {
                "tags": [
                  "CWE-400"
                ]
              }
            },
            {
              "id": "api-liveview-rate-limit-bypass",
              "name": "api-liveview-rate-limit-bypass",
              "shortDescription": {
                "text": "Interactive API LiveView bypasses the API request quota"
              },
              "fullDescription": {
                "text": "Anonymous clients can push unlimited test_api events over one /api LiveView socket. Each event queues an internal message and directly performs the same packet lookup as the rate-limited REST API without invoking its 100/minute quota."
              },
              "properties": {
                "tags": [
                  "CWE-770",
                  "CWE-400"
                ]
              }
            },
            {
              "id": "production-db-plaintext-default",
              "name": "production-db-plaintext-default",
              "shortDescription": {
                "text": "Production database transport defaults to plaintext on a remote private-network connection"
              },
              "fullDescription": {
                "text": "Production Postgrex configuration sets ssl false unless DB_SSL is exactly true, while the checked deployment sends database traffic to a separate private IP. If the opaque Secret does not override the default, an on-path actor can observe or alter account and application database traffic."
              },
              "properties": {
                "tags": [
                  "CWE-319",
                  "CWE-295"
                ]
              }
            },
            {
              "id": "devcontainer-postgres-known-public-credential",
              "name": "devcontainer-postgres-known-public-credential",
              "shortDescription": {
                "text": "Devcontainer publishes a known PostgreSQL superuser credential on all host interfaces"
              },
              "fullDescription": {
                "text": "The development Compose stack maps PostgreSQL 5432 to every host interface and initializes postgres/postgres. Any adjacent host that can reach the workstation port can authenticate as the database superuser."
              },
              "properties": {
                "tags": [
                  "CWE-798",
                  "CWE-284"
                ]
              }
            },
            {
              "id": "metrics-networkpolicy-all-namespaces",
              "name": "metrics-networkpolicy-all-namespaces",
              "shortDescription": {
                "text": "Metrics NetworkPolicy grants every namespace access to the entire application port"
              },
              "fullDescription": {
                "text": "An empty namespaceSelector in the metrics policy allows every cluster namespace to TCP 4000. Because NetworkPolicies are additive and cannot filter HTTP paths, this defeats the narrower ingress-only web policy and exposes /metrics plus all application routes directly to any cluster pod."
              },
              "properties": {
                "tags": [
                  "CWE-284",
                  "CWE-200"
                ]
              }
            }
          ]
        }
      },
      "results": [
        {
          "ruleId": "release-cookie-hardcoded-fallback",
          "level": "error",
          "message": {
            "text": "The release always enables distributed Erlang and silently substitutes a repository-public cookie when RELEASE_COOKIE is absent. A network-adjacent attacker who can reach Erlang distribution in a non-Kubernetes release can authenticate as a node and invoke code."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "rel/env.sh.eex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 17,
                  "endLine": 30
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "config/runtime.exs",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 199,
                  "endLine": 207
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "k8s/deployment.yaml",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 71,
                  "endLine": 75
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "k8s/deployment.yaml",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 156,
                  "endLine": 160
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:37b9ab473a3985de3a1f4114433fa259f38cf538ba8067f16d84fd45c5a94f07"
          },
          "properties": {
            "findingId": "secf_b8c61911905960b8d10755c3",
            "confidence": "medium",
            "validation": "partial",
            "disposition": "open",
            "category": "Hard-coded credential and distributed-runtime authentication"
          }
        },
        {
          "ruleId": "liveview-unbounded-viewport-expansion",
          "level": "error",
          "message": {
            "text": "An anonymous LiveView event forwards attacker-controlled longitude bounds without canonical range or area validation. SpatialPubSub eagerly materializes the resulting longitude range and latitude-by-longitude Cartesian product inside one globally shared GenServer."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/map_live/index.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 171,
                  "endLine": 174
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/map_live/events.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 291,
                  "endLine": 303
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/map_live/events.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 413,
                  "endLine": 420
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/map_live/bounds_updater.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 126,
                  "endLine": 128
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/spatial_pubsub.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 171,
                  "endLine": 192
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/spatial_pubsub.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 280,
                  "endLine": 302
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/spatial_pubsub.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 337,
                  "endLine": 357
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/spatial_pubsub.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 378,
                  "endLine": 399
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/map_live/historical_loader.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 133,
                  "endLine": 174
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/map_live/historical_loader.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 251,
                  "endLine": 260
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:5491c1da7852bfdc47a760d0f3dbcb801a2fe9b3c172d5dc6bef1c472098740c"
          },
          "properties": {
            "findingId": "secf_1f4f9dc18b78bc8267aea5eb",
            "confidence": "high",
            "validation": "validated",
            "disposition": "open",
            "category": "Uncontrolled resource consumption"
          }
        },
        {
          "ruleId": "malformed-packet-backpressure-bypass",
          "level": "warning",
          "message": {
            "text": "Parse failures bypass the bounded PacketProducer and start one unrestricted Task.Supervisor child plus one database insert per malformed line. A malformed feed can exhaust BEAM processes, the database pool, and storage."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/is/is.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 619,
                  "endLine": 646
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/broadcast_task_supervisor.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 76,
                  "endLine": 78
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/packets.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 290,
                  "endLine": 298
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/bad_packet.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 17,
                  "endLine": 26
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/workers/packet_cleanup_worker.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 30,
                  "endLine": 39
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:867a1a106eee7c8077258b0c4b89b2e69e5f9d0d0e5fcb5a249d5faf6a1584d5"
          },
          "properties": {
            "findingId": "secf_25255f53bbc78acb254c5031",
            "confidence": "medium",
            "validation": "validated",
            "disposition": "open",
            "category": "Uncontrolled resource consumption"
          }
        },
        {
          "ruleId": "confirmation-resend-abuse",
          "level": "warning",
          "message": {
            "text": "An anonymous LiveView event accepts arbitrary email addresses without an event/account cooldown. It creates and mails a fresh token for every unconfirmed-account request, while confirmed accounts receive a visibly different error than unknown accounts."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/router.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 49,
                  "endLine": 52
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/router.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 74,
                  "endLine": 83
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/user_confirmation_instructions_live.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 80,
                  "endLine": 105
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/accounts.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 388,
                  "endLine": 397
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:25c752e2043adc5854bfe3ca146c6f6cac1230dafbf47884bcf51cde5889e637"
          },
          "properties": {
            "findingId": "secf_cccb048cf9d855cf350bc5c1",
            "confidence": "high",
            "validation": "validated",
            "disposition": "open",
            "category": "Improper interaction-frequency control and account enumeration"
          }
        },
        {
          "ruleId": "settings-unbounded-bcrypt",
          "level": "warning",
          "message": {
            "text": "Any confirmed low-privilege user can repeatedly push three credential-change events with invalid current passwords. Each event performs Bcrypt.verify_pass without an event, user, IP, or concurrency limit."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/router.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 122,
                  "endLine": 130
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/user_settings_live.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 343,
                  "endLine": 346
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/user_settings_live.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 378,
                  "endLine": 381
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/user_settings_live.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 400,
                  "endLine": 403
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/accounts/user.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 233,
                  "endLine": 247
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:d76b4ca22c96c8b0f7fb3cb9b32ff67968f617910d707b9b931980aaba9cee69"
          },
          "properties": {
            "findingId": "secf_80397c10e2f5c373518cb6f8",
            "confidence": "high",
            "validation": "validated",
            "disposition": "open",
            "category": "Computational denial of service"
          }
        },
        {
          "ruleId": "info-callsign-regex-injection",
          "level": "warning",
          "message": {
            "text": "The public /info/:callsign route normalizes but does not validate the path segment, then concatenates it into PostgreSQL regex operands used to scan and aggregate one month of packet paths. Inputs such as .* broaden work dramatically."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/info_live/show.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 69,
                  "endLine": 98
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/info_live/show.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 110,
                  "endLine": 115
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/info_live/show.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 455,
                  "endLine": 470
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/info_live/show.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 516,
                  "endLine": 523
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:f02055ce6a9219c574e87e07c6de1d0fd7ff0b67be4ff1a124a26bee0befe40f"
          },
          "properties": {
            "findingId": "secf_7041e1b08c437f1ba4af9385",
            "confidence": "high",
            "validation": "validated",
            "disposition": "open",
            "category": "Regex injection and database resource consumption"
          }
        },
        {
          "ruleId": "mobile-bare-wildcard-global-stream",
          "level": "warning",
          "message": {
            "text": "An anonymous client can subscribe to callsign '*' because validation is length-only. The matcher reduces '*' to an empty prefix, which matches every packet, and the socket registers as an unbounded spatial subscriber."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/channels/mobile_channel.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 187,
                  "endLine": 207
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/channels/mobile_channel.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 228,
                  "endLine": 239
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/channels/mobile_channel.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 588,
                  "endLine": 601
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/channels/mobile_channel.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 635,
                  "endLine": 652
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/spatial_pubsub.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 151,
                  "endLine": 169
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:18e22a4e0e7a871b357f1d2c3e765706fb9ff64d313f84a2e8bf7ce113e3f79e"
          },
          "properties": {
            "findingId": "secf_1c085a5c74ac1ce26c46bb1e",
            "confidence": "high",
            "validation": "validated",
            "disposition": "open",
            "category": "Unbounded resource allocation"
          }
        },
        {
          "ruleId": "mobile-update-bounds-unthrottled",
          "level": "warning",
          "message": {
            "text": "After one bounded subscription, an anonymous mobile client can send update_bounds indefinitely. Every accepted message synchronously removes and rebuilds up to a 1,000-square-degree viewport in the single SpatialPubSub GenServer, which also serializes packet broadcasts."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/channels/mobile_channel.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 60,
                  "endLine": 76
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/channels/mobile_channel.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 113,
                  "endLine": 140
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/channels/mobile_channel.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 325,
                  "endLine": 350
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/channels/mobile_channel.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 382,
                  "endLine": 413
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/channels/mobile_channel.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 605,
                  "endLine": 608
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/spatial_pubsub.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 168,
                  "endLine": 190
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/spatial_pubsub.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 212,
                  "endLine": 239
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme/spatial_pubsub.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 341,
                  "endLine": 359
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:cef98859201bfab30439b7461572bc8d29b3f5c7cfb82cc7b925d2fc28e73314"
          },
          "properties": {
            "findingId": "secf_0229508540654e25999c9dd6",
            "confidence": "high",
            "validation": "validated",
            "disposition": "open",
            "category": "Uncontrolled resource consumption"
          }
        },
        {
          "ruleId": "api-liveview-rate-limit-bypass",
          "level": "warning",
          "message": {
            "text": "Anonymous clients can push unlimited test_api events over one /api LiveView socket. Each event queues an internal message and directly performs the same packet lookup as the rate-limited REST API without invoking its 100/minute quota."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/router.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 34,
                  "endLine": 46
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/router.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 137,
                  "endLine": 146
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/api_docs_live.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 25,
                  "endLine": 32
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/api_docs_live.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 37,
                  "endLine": 48
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/live/api_docs_live.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 65,
                  "endLine": 80
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:4e81ebe21377387e4313bb614862653b6007ecbbe7976713ca4010d13d6d659a"
          },
          "properties": {
            "findingId": "secf_333af63d9831857dfd5666cd",
            "confidence": "high",
            "validation": "validated",
            "disposition": "open",
            "category": "Unbounded resource allocation and rate-limit bypass"
          }
        },
        {
          "ruleId": "production-db-plaintext-default",
          "level": "warning",
          "message": {
            "text": "Production Postgrex configuration sets ssl false unless DB_SSL is exactly true, while the checked deployment sends database traffic to a separate private IP. If the opaque Secret does not override the default, an on-path actor can observe or alter account and application database traffic."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "config/runtime.exs",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 25,
                  "endLine": 30
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "config/runtime.exs",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 92,
                  "endLine": 94
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "k8s/networkpolicy-egress.yaml",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 47,
                  "endLine": 54
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "k8s/deployment.yaml",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 170,
                  "endLine": 173
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:b2d51110d671d90c9b8c75c1ab7570c6833d50a0b79ee5cd9b1455797cff1165"
          },
          "properties": {
            "findingId": "secf_b7f6ed339cc8d89afc76b046",
            "confidence": "medium",
            "validation": "partial",
            "disposition": "open",
            "category": "Missing transport encryption and server authentication"
          }
        },
        {
          "ruleId": "devcontainer-postgres-known-public-credential",
          "level": "warning",
          "message": {
            "text": "The development Compose stack maps PostgreSQL 5432 to every host interface and initializes postgres/postgres. Any adjacent host that can reach the workstation port can authenticate as the database superuser."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": ".devcontainer/docker-compose.yml",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 10,
                  "endLine": 16
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": ".devcontainer/docker-compose.yml",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 24,
                  "endLine": 32
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:75ec482124367cd53d05627d803ce04b2d45564b925d066a4b14930e8b7d6c4d"
          },
          "properties": {
            "findingId": "secf_70bf6aa3ad02aa0482bdd628",
            "confidence": "high",
            "validation": "validated",
            "disposition": "open",
            "category": "Known credential and exposed development service"
          }
        },
        {
          "ruleId": "metrics-networkpolicy-all-namespaces",
          "level": "warning",
          "message": {
            "text": "An empty namespaceSelector in the metrics policy allows every cluster namespace to TCP 4000. Because NetworkPolicies are additive and cannot filter HTTP paths, this defeats the narrower ingress-only web policy and exposes /metrics plus all application routes directly to any cluster pod."
          },
          "locations": [
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "k8s/networkpolicy-metrics.yaml",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 12,
                  "endLine": 19
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "k8s/networkpolicy-web.yaml",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 12,
                  "endLine": 19
                }
              }
            },
            {
              "physicalLocation": {
                "artifactLocation": {
                  "uri": "lib/aprsme_web/router.ex",
                  "uriBaseId": "%SRCROOT%"
                },
                "region": {
                  "startLine": 93,
                  "endLine": 98
                }
              }
            }
          ],
          "fingerprints": {
            "omp-security/v1": "omp-security/v1:sha256:c8cb60543fc75d531aabbd84638bb88e2d3bcdb25c5a388396ed9ad66b8470f2"
          },
          "properties": {
            "findingId": "secf_a89484fb39260d06489cdace",
            "confidence": "high",
            "validation": "validated",
            "disposition": "open",
            "category": "Kubernetes network isolation bypass"
          }
        }
      ],
      "originalUriBaseIds": {
        "%SRCROOT%": {
          "uri": "file:///home/graham/dev/aprs.me/"
        }
      }
    }
  ]
}
```

</details>
