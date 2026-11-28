# AGENTS.md

> **Do not create or update `CLAUDE.md`.** `AGENTS.md` is this repository's single source of agent guidance. Never create or modify `CLAUDE.md` — all agent guidance belongs here.

## Project Overview

aprs.me is an APRS packet visualization and tracking platform built with Phoenix 1.8 + LiveView, backed by PostgreSQL with PostGIS. It ingests a live packet stream from APRS-IS, stores it in a daily-partitioned `packets` table, and streams packets in real time to web and mobile clients filtered by map viewport.

Detailed docs live in `docs/` (see `docs/README.md` for the index — architecture, contexts, web layer, infrastructure).

## Commands

```bash
mix setup                    # deps.get + create/migrate DB + seeds (needs Postgres w/ PostGIS)
mix phx.server               # run locally (or: iex -S mix phx.server)
mix test                     # full suite (auto-creates/migrates the test DB)
mix test test/path/to/file_test.exs        # single file
mix test test/path/to/file_test.exs:42     # single test by line
mix test.watch               # rerun on file change
mix test.cover               # coverage (87% threshold enforced)
mix precommit                # format --check-formatted + credo --strict + deps.audit + test (mirrors CI)
# CI additionally runs: compile --warnings-as-errors, test.cover (87% threshold), hex.audit, and a dialyzer job
mix format                   # required after any Elixir change (Styler plugin, 120-char lines)
mix credo --strict
mix dialyzer
```

A Nix dev shell is available (`flake.nix` / `shell.nix`). Deployment is Kubernetes via ArgoCD (`k8s/`); the build job writes each pushed image tag back to `k8s/deployment.yaml` itself, so never hand-edit the tag there.

## Architecture

### Packet ingestion pipeline (the core data flow)

1. **`Aprsme.Is`** (`lib/aprsme/is/`) — GenServer holding the TCP connection to APRS-IS. Parsing is done by the external `aprs` library (github `aprsme/aprs`, tracked on `main`).
2. **GenStage pipeline** (`Aprsme.PacketPipelineSupervisor`) — `PacketProducer` buffers parsed packets with backpressure; `PacketConsumerPool` runs multiple `PacketConsumer`s that batch-insert into Postgres (batches of ~100, 1s timeout).
3. **Storage** — `packets` is partitioned by day (`packets_YYYYMMDD`). `Aprsme.PartitionManager` creates future partitions and drops expired ones; `Aprsme.CleanupScheduler` handles periodic cleanup. The `Aprsme.Packets` context (with `Packets.QueryBuilder` / `PreparedQueries`) is the query layer.
4. **Broadcast** — `Aprsme.SpatialPubSub` maintains a 1°-grid spatial index of client viewports and broadcasts each positioned packet only to clients whose bounds contain it (plus "unbounded" subscribers like callsign filters). This is the fan-out layer for both LiveView and mobile.

### Optional clustering

When `cluster_enabled` is set, libcluster + `Aprsme.Cluster.LeaderElection` ensure only the leader node connects to APRS-IS; `Cluster.PacketDistributor` forwards packets to other nodes. When clustering is off, `Aprsme.Is.IsSupervisor` is started directly (dev/prod only, and skipped when `disable_aprs_connection` is set).

### Web layer

- **Map** — `lib/aprsme_web/live/map_live/` is the main LiveView, deliberately split into focused modules (`state`, `events`, `subscriptions`, `historical_loader`, `packet_batcher`, `bounds_updater`, etc.) rather than one large module; follow that structure when changing it.
- **Other LiveViews** — packets, weather, status, info, bad packets, auth pages under `lib/aprsme_web/live/`.
- **REST API** — `lib/aprsme_web/controllers/api/v1/`.
- **Frontend** — TypeScript in `assets/js/` (LiveView hooks in `assets/js/hooks`, camelCase naming). Assets build as several esbuild bundles (`core_js`, `map_js`, `chart_js`) plus Tailwind.

### Startup behaviors worth knowing

- Migrations run automatically at app boot (skipped in cluster mode — see `Aprsme.Application.migrate/0`).
- Public named ETS tables are created in `Application.start/2` (`:query_cache`, `:device_cache`, `:symbol_cache`, `:weather_cache`, `:aprsme`) and used directly by caches like `Aprsme.DeviceCache` and `Aprsme.WeatherCache`.
- In `:test`, `PartitionManager` and `PacketPipelineSupervisor` are not started (Ecto sandbox ownership); tests exercise those modules directly.

## Mobile API

The application provides a real-time WebSocket API for mobile clients (iOS/Android):

- **Endpoint**: `wss://aprs.me/mobile/websocket`
- **Channel**: `mobile:packets`
- **Documentation**: See `docs/mobile-api.md` for complete API reference
- **Implementation**: `lib/aprsme_web/channels/mobile_channel.ex`

**Key Features:**
- Real-time streaming of APRS packets
- Geographic bounds filtering (only receive packets in viewport)
- Dynamic bounds updates (follow user as they pan/zoom)
- Efficient - leverages existing SpatialPubSub infrastructure

## Elixir guidelines

- Elixir lists **do not support index based access via the access syntax**

  **Never do this (invalid)**:

      i = 0
      mylist = ["blue", "green"]
      mylist[i]

  Instead, **always** use `Enum.at`, pattern matching, or `List` for index based list access, ie:

      i = 0
      mylist = ["blue", "green"]
      Enum.at(mylist, i)

- Elixir supports `if/else` but **does NOT support `if/else if` or `if/elsif`. **Never use `else if` or `elseif` in Elixir**, **always** use `cond` or `case` for multiple conditionals.

  **Never do this (invalid)**:

      <%= if condition do %>
        ...
      <% else if other_condition %>
        ...
      <% end %>

  Instead **always** do this:

      <%= cond do %>
        <% condition -> %>
          ...
        <% condition2 -> %>
          ...
        <% true -> %>
          ...
      <% end %>

- Elixir variables are immutable, but can be rebound, so for block expressions like `if`, `case`, `cond`, etc
  you *must* bind the result of the expression to a variable if you want to use it and you CANNOT rebind the result inside the expression, ie:

      # INVALID: we are rebinding inside the `if` and the result never gets assigned
      if connected?(socket) do
        socket = assign(socket, :val, val)
      end

      # VALID: we rebind the result of the `if` to a new variable
      socket =
        if connected?(socket) do
          assign(socket, :val, val)
        end

- Use `with` for chaining operations that return `{:ok, _}` or `{:error, _}`
- **Never** nest multiple modules in the same file as it can cause cyclic dependencies and compilation errors
- **Never** use map access syntax (`changeset[:field]`) on structs as they do not implement the Access behaviour by default. For regular structs, you **must** access the fields directly, such as `my_struct.field` or use higher level APIs that are available on the struct if they exist, `Ecto.Changeset.get_field/2` for changesets
- Elixir's standard library has everything necessary for date and time manipulation. Familiarize yourself with the common `Time`, `Date`, `DateTime`, and `Calendar` interfaces by accessing their documentation as necessary. **Never** install additional dependencies unless asked or for date/time parsing (which you can use the `date_time_parser` package)
- Don't use `String.to_atom/1` on user input (memory leak risk)
- Predicate function names should not start with `is_` and should end in a question mark. Names like `is_thing` should be reserved for guards
- Elixir's builtin OTP primitives like `DynamicSupervisor` and `Registry`, require names in the child spec, such as `{DynamicSupervisor, name: MyApp.MyDynamicSup}`, then you can use `DynamicSupervisor.start_child(MyApp.MyDynamicSup, child_spec)`
- Use `Task.async_stream(collection, callback, options)` for concurrent enumeration with back-pressure. The majority of times you will want to pass `timeout: :infinity` as option
- **Always run mix format after changing any Elixir files**

## Testing guidelines

- ExUnit with database sandboxing; async-friendly tests should use `async: true`
- Property-based tests use `StreamData` and live alongside unit tests
- Mocks use `Mox` (see `Aprsme.PacketsBehaviour` for the mockable packets contract)

## Browser / UI Verification

- **Always use Tidewave's `browser_eval` tool** for browser interactions and UI verification
- **Never use Puppeteer** (`mcp__puppeteer__*` tools) — Tidewave's browser is shared with the user
- Use `browser.snapshot()` to inspect the DOM, `browser.click()` and `browser.fill()` to interact

## Git Commit Guidelines

- **Never** add "Co-Authored-By: Claude" or similar AI co-authorship tags to commits
- Commits should appear as authored solely by the user (Graham)
- Keep commit messages clear and concise, describing what changed and why
- Short, imperative subjects with optional Conventional Commit prefixes (`fix:`, `perf:`, `refactor:`)

---

## Project Structure & Module Organization
Elixir application code lives in `lib/`: `lib/aprsme` holds domain contexts, `lib/aprsme_web` contains LiveView, controllers, and templates, and `lib/mix` exposes project-specific Mix tasks. Front-end assets are in `assets/` (split into `js/`, `css/`, and component bundles under `assets/`). Database artifacts sit in `priv/repo/` with migrations and seeds, while `config/` provides environment-specific settings. Tests reside in `test/` with shared helpers in `test/support/`. Supporting tooling (Docker, scripts, CI manifests) lives under `scripts/`, `rel/`, and `k8s/`.

## Build, Test, and Development Commands
Run `mix setup` once to fetch dependencies and prepare the Postgres database. Use `mix phx.server` (or `iex -S mix phx.server`) for local development. Execute `mix test` for the full ExUnit suite; `mix test.watch` keeps rerunning on file changes. For quality gates, `mix credo --strict` and `mix dialyzer` mirror CI checks. Before releases or deployments, build static assets with `MIX_ENV=prod mix assets.deploy` and create a release via `mix release`.

## Coding Style & Naming Conventions
Follow idiomatic Elixir with 2-space indentation and modules in `PascalCase`. The top-level `.formatter.exs` enforces a 120-character line limit, imports Phoenix HTML formatting, and loads the Styler plugin—always run `mix format` before committing. Keep function names in `snake_case`, LiveView hooks under `assets/js` in `camelCase`, and CSS utilities organized by Tailwind conventions. Prefer contexts for new domain modules and colocate schemas with their contexts inside `lib/aprsme`.

## Testing Guidelines
The project uses ExUnit with database sandboxing; aliases ensure `ecto.create` and `ecto.migrate` run before tests. Property-based tests live alongside unit tests using `StreamData`. Name test files `<feature>_test.exs` and ensure async-friendly tests opt in with `use ExUnit.Case, async: true`. Check coverage locally with `mix test.cover`; the 87% threshold is enforced.

## Commit & Pull Request Guidelines
Commit history favors short, imperative subjects with optional Conventional Commit prefixes (`fix:`, `refactor:`). Keep each commit focused, formatted, and passing the suite. PRs should outline the change, reference related issues, note DB or config impacts, and include screenshots or logs for UI-facing updates. Confirm that formatting, tests, and static analysis commands above complete successfully before requesting review.

## Agent skills

### Issue tracker

Issues and specs live as Forgejo issues on git.mcintire.me (repo `graham/aprs.me`), accessed via the mounted Forgejo MCP tools. See `docs/agents/issue-tracker.md`.

### Triage labels

Default canonical label vocabulary. See `docs/agents/triage-labels.md`.

### Domain docs

Single-context: `GLOSSARY.md` at the repo root. See `docs/agents/domain.md`.
