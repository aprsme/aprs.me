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
| Findings | 0 open (17 reported: 15 remediated, 2 accepted as risk) |

## Executive Report

Target: repository revision `d62d7bf746cdadbd8299baa8b16f1e7551b383a4`  
Plan: `omp-security-plan/v1:sha256:d93616b358cf91b788d7bece2c876b442c5472f555294b49f7b07f0822e5d55c`

### Result

**0 open findings.** All 17 reported findings are closed out.

Of the 17 findings originally reported, 15 were remediated and 2 were reviewed and accepted as risk without remediation.

**Remediated** — `aprs-unbounded-partial-line`, `ingress-proxy-rate-limit-collapse`, `callsign-search-match-all-aggregate`, `account-lockout-abuse-enumeration`, `liveview-unbounded-viewport-expansion`, `malformed-packet-backpressure-bypass`, `confirmation-resend-abuse`, `settings-unbounded-bcrypt`, `info-callsign-regex-injection`, `mobile-bare-wildcard-global-stream`, `mobile-update-bounds-unthrottled`, `api-liveview-rate-limit-bypass`, `production-db-plaintext-default`, `devcontainer-postgres-known-public-credential`, `metrics-networkpolicy-all-namespaces`.

**Accepted as risk** (still present in the code) — `ci-pr-registry-token-exposure` (pull-request jobs expose a registry-write token to contributor-controlled Mix code) and `release-cookie-hardcoded-fallback` (`rel/env.sh.eex` still carries a repository-public RELEASE_COOKIE fallback and enables distributed Erlang unconditionally).

The per-finding detail for closed items is preserved in git history rather than here.

The surfaces this scan flagged — anonymous viewport and wildcard subscription cost, credential-event and confirmation-mail abuse, regex-driven query cost, quota bypass on the API tester, malformed-packet backpressure, database TLS, devcontainer credentials and the metrics NetworkPolicy — now carry explicit controls. See git history for the change per finding.

### Reconciliation

Overlapping viewport candidates were separated by root control: arbitrary LiveView bounds can create immediate unbounded grid cardinality, while mobile bounds are individually area-capped but can churn the same shared server without a message limit. The oversized map-query effect supports the former rather than becoming a duplicate finding.

Rejected after surrounding-control review: stored/reflected DOM XSS, classical SQL injection, active CSRF/state-changing API abuse, admin authorization bypass, session/open-redirect issues, atom exhaustion, unsafe deserialization, SSRF, device-pattern ReDoS, migration privilege escalation, test credentials, generic dependency/tag pinning, and generic hardening-only observations. The public health check's single database query and full WebSocket payload logging were not reported because repository evidence did not establish sufficient amplification beyond ordinary request processing.

### Coverage

Complete for files in the immutable repository revision. Eight disjoint reviewer assignments covered domain code, web code, auxiliary Mix libraries, frontend/generated assets, `priv` database/static content, operational configuration, tests, and prose. Generated icons/bundles and binary artifacts were accounted by exact exhaustive groups. Empty directories were accounted. Gitlink targets were absent external repositories, not embedded revision content. Gitignored workstation dependencies, builds, caches, and database state were not treated as revision files.

Static source/control/sink validation only; no exploit payloads, project commands, builds, or test suites were run during this immutable scan.

## Detailed Findings

No open findings. Every finding this scan reported has been either remediated
or explicitly accepted as risk; see Result above for the disposition of each.

## Machine-Readable Artifacts

The following appendices preserve the scan's artifact payload shape with the finding lists emptied, matching the closed-out state above. Coverage, provenance and manifest metadata are unchanged apart from the finding references.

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
      "notes": "Every file reviewed. Reported viewport expansion and malformed-packet backpressure bypass (both since remediated). Rejected SQL injection, atom exhaustion, unsafe deserialization, SSRF/file-read, ReDoS, token confusion, role escalation, command injection, internal-message spoofing, stored XSS/log injection, and bounded-cache candidates after tracing controls."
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
      "notes": "Every file reviewed. Reported confirmation mail abuse, bcrypt event exhaustion, regex injection, wildcard global stream, unthrottled viewport churn, and API tester quota bypass (all since remediated). The arbitrary LiveView viewport path was reconciled with the domain sink as one high-severity finding. Rejected XSS, classical SQL injection, current CSRF paths, admin bypass, open redirect, cookie-security, icon traversal, direct IP spoofing, CSS injection, authorization-bypass, and JSON-XSS candidates. Public health SELECT 1 and full-payload logging candidates were rejected as insufficiently amplified/generic for a vulnerability report under the plan criteria."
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
      "notes": "Every assigned file reviewed. Reported plaintext DB default, devcontainer PostgreSQL exposure, and broad metrics NetworkPolicy (all since remediated). Rejected GitHub ephemeral-runner execution, generic mutable tags/actions, unpinned dependency claim, container privilege escalation, origin-list abuse, capture utility behavior, shell injection, direnv local override, unused policy prose, APRS plaintext confidentiality, and loopback-only dev Phoenix settings."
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
  "findingIds": [],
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
[]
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
          "rules": []
        }
      },
      "results": [],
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
