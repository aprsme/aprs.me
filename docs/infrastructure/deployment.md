# Deployment

## Platforms

### Kubernetes (ArgoCD)

Primary production deployment target. Manifests in `k8s/`.

Production deployment is GitOps-driven. After a pull request is merged to
`main` and its merged commit passes the quality jobs, `.github/workflows/ci.yml`
pushes the release image to the Forgejo container registry, commits the new
image tag back to `k8s/deployment.yaml`, and ArgoCD rolls the cluster to that
tag. Direct pushes to `main` do not deploy. The GitHub repository needs a
`REGISTRY_TOKEN` Actions secret containing a Forgejo access token with
`write:package` scope for the `graham` registry namespace. Set it with
`gh secret set REGISTRY_TOKEN --repo aprsme/aprs.me` (or as a `production`
environment secret). The workflow's action dependencies are pinned in
`.github/workflows/actions.lock` and verified by the `actions-lock` workflow.

<!-- TODO: Document cluster topology, resource requirements, scaling strategy -->

### Docker

Multi-stage Docker build (`Dockerfile`).
- Build stage: Elixir compilation + asset bundling
- Release stage: Minimal runtime with Erlang/Elixir release

#### Cached build tooling

The CI docker build does not download the tailwind standalone binary from
GitHub on every deploy. The `Build and Push Docker Image` job provisions
`.build-bin/tailwind-linux-<arch>-<version>` once per tailwind version (cached
via the runner cache service; fetch + sha256 pinning in
`.forgejo/scripts/fetch-tailwind-bin.sh`) and the Dockerfile copies it into
the builder at the path the `tailwind` hex package resolves by default
(`default_bin_path/1` derives `tailwind-linux-<arch>-<version>` from
`system_target/1` — note the release asset is `tailwindcss-linux-<arch>`, the
stored filename has no `tailwindcss-` prefix). The provision step re-verifies
the cached binary's digest every run, so a truncated or poisoned cache entry
is re-fetched rather than used.

Version bumps (`config :tailwind, version:` in `config/config.exs`) change the
filename, hence the cache key: the next build fetches the new binary once and
must have its pinned sha256 digest updated in the workflow's provision step,
or the fetch fails loudly. When the binary is absent (local builds off a cold
cache), `mix assets.deploy` falls back to the package's built-in download.

## Release Management

### Building

```bash
MIX_ENV=prod mix assets.deploy
mix release
```

### Database Migrations

Migrations run in the `migrate` initContainer (`/app/bin/migrate`) before the
app pods start. `Aprsme.Application.migrate/0` can also run at app boot for
non-clustered deploys, but it is skipped when `cluster_enabled` is set, which
production enables.

<!-- TODO: Document migration strategy (rolling updates, advisory locks) -->

## Environment Configuration

Configuration files in `config/`:
- `config.exs` — Base configuration
- `dev.exs` — Development overrides
- `prod.exs` — Production defaults
- `runtime.exs` — Runtime configuration (from env vars)

### Key Environment Variables

<!-- TODO: Document required env vars (DATABASE_URL, SECRET_KEY_BASE, APRS_IS credentials, etc.) -->

## Development Environment

### Nix Shell

Nix-based reproducible dev environment via `flake.nix` / `shell.nix`. Provides Elixir, Erlang, PostgreSQL, and all tooling.

### Dev Containers

`.devcontainer/` configuration for VS Code / GitHub Codespaces.

## Clustering

Optional multi-node deployment via `libcluster`:
- Leader election determines which node maintains APRS-IS connection
- Packet distribution relayed across nodes
- Configuration in cluster modules under `lib/aprsme/cluster/`

## Health Checks

- `/live`, `/startup` — Kubernetes liveness, answered by the endpoint-level
  `HealthCheck` plug before the router (allocation-free; never rate-limited)
- `/ready` — cheap readiness (drain/shutdown-aware, no DB), no rate limiting
- `/health`, `/health/db` — full readiness (DB + shutdown-aware JSON), behind
  the router with a per-IP limiter (30/min)
- `/status.json` — JSON status endpoint
