# Testing

`mix test` runs ~2,240 tests in about 4 seconds. That number is a property of a
few rules rather than of the hardware, and it degrades quickly if they are not
kept. Measure with `scripts/measure_test_suite.sh` before and after any change
that touches these.

## Parallelism is the default

ExUnit runs `async: true` **modules** concurrently up to `max_cases`
(`System.schedulers_online() * 2`, set in `test/test_helper.exs`). The wall-time
floor is therefore the slowest single *module*, not the sum of all of them —
tests inside one module still run serially, so splitting a slow module helps
more than raising `max_cases`.

- **Every test file declares `async:` explicitly.** A file with no `async:`
  option silently defaults to synchronous.
- **A file that stays `async: false` MUST carry a comment above its `use` line
  naming the concrete global resource it touches.** Without it nobody can tell
  whether the file is sync deliberately or by accident. Grep for
  `async: false —` to see the current list.
- The Ecto sandbox gives each `async: true` test its own transaction
  (`Aprsme.DataCase.setup_sandbox/1` passes `shared: not tags[:async]`), so
  database tests parallelize. `pool_size >= max_cases` is an invariant; it is
  set in `config/runtime.exs` rather than `config/test.exs` so it tracks the
  machine running the suite instead of whichever machine produced the cached
  `_build`.
- `Ecto.Adapters.SQL.Sandbox.mode(Repo, :manual)` is pinned at the top of
  `test_helper.exs`. A mode change force-checks-in every held connection, so
  letting the first case template perform the `:auto -> :manual` transition
  would kill the connections of every async test already running.

## What forces a file synchronous

These are VM-wide, so a concurrent test sees them:

- `Application.put_env/3`, `System.put_env/2`, `Logger.configure/1`
- registering a process by name (`name: __MODULE__`, `Process.register/2`,
  `:global.register_name/2`)
- `:ets.delete_all_objects/1` on a shared table, or seeding a shared cache
  (`:query_cache`, `:device_cache`) under a fixed key
- `Mox.set_mox_global/0` and `Mox.set_mox_private/0` — they switch Mox's mode
  for the whole VM. Private mode (the default) is enough: `Phoenix.LiveViewTest`
  propagates `$callers`, so a spawned LiveView resolves stubs owned by its test.
- stopping a shared supervised child (e.g. `Aprsme.SpatialPubSub`) — the restart
  comes back with empty state and silently drops other tests' registrations
- asserting on a global aggregate you do not own: a VM-wide
  `:erlang.memory(:total)`, a singleton's `clients_count`, a table-wide
  `COUNT(*)`. Scope the assertion to rows/entries the test itself created and it
  becomes both isolated and stronger.

Prefer removing the global dependency over marking the file sync. Two examples
that bought most of the parallelism here:

- `AprsmeWeb.ConnCase.build_conn/0` gives every test a unique `127.x.y.z`
  source address *and* matching `Plug.Test.put_peer_data/2`. Rate-limit buckets
  are keyed on the resolved client IP, so buckets are isolated per test and the
  ten files that used to wipe the whole `Aprsme.RateLimiter` ETS table in
  `setup` no longer need to.
- The packet counter triggers append to `packet_counter_deltas` instead of
  updating one `packet_counters` row. That row lock was held for the life of the
  sandbox transaction, so any two tests inserting a packet ran strictly one
  after another (measured: 5 ms alone, 1,425 ms for the eighth concurrent
  writer; now 4.4 ms for all eight).

## Never sleep; use a barrier

`Process.sleep/1` after triggering work is both wasted wall time on every run
and a failure waiting for a loaded machine. Removing 138 sleep sites (7.4 s of
pure waiting) was the second-largest win here. Use, in order of preference:

| Waiting for | Use |
| --- | --- |
| a LiveView to process queued messages | `render(view)` — a `GenServer.call`, so it queues behind the mailbox and raises if the view died |
| `assign_async` / `start_async` | `render_async(view)` |
| a GenServer to process a `send`/`cast` | `:sys.get_state(pid)` — also a call |
| a message to arrive | `assert_receive` (honours `assert_receive_timeout`, 500 ms) |
| a process to die | `spawn_monitor/1` + `assert_receive {:DOWN, ...}` |
| a `Process.send_after` timer inside the code under test | send that message yourself, then a barrier; or `AprsmeWeb.TestHelpers.wait_until/2` |
| genuinely elapsed time (a TTL, a debounce) | a sleep is acceptable — say so in a comment, and prefer making the interval config-driven (see `:packets_live_flush_interval_ms`) |

A local `Phoenix.PubSub.broadcast/3` dispatches to local subscribers
synchronously in the *calling* process, so the message is already in the
target's mailbox and a following `render/1` needs no sleep at all.

## Other rules

- **Unique, not random.** `System.unique_integer([:positive])` for anything
  under a unique constraint (callsigns, emails, client ids). `Enum.random/1`
  and `:rand.uniform/1` collide as soon as two tests draw the same number. Do
  not assert on sequence-derived literals; assert on the record the test made.
- **No test reaches the network.** `device_id_url` points at
  `http://127.0.0.1:9` in test config, so an unstubbed call fails instantly with
  `:econnrefused` instead of hanging and reading like a slow test.
- **Logger runs at `:debug` in test** with `capture_log: true`, so
  log-asserting tests use `capture_log/1`/`with_log/1` without reconfiguring the
  global level. Measured cost: none. Note `Logger.put_process_level/2` does
  *not* work for this — Elixir's `Logger` macros gate on the primary level.
- **Treat every flake as an order-dependence bug.** The run header prints the
  seed; `mix test --seed N` reproduces the interleaving, and
  `--repeat-until-failure` proves a fix. Rerunning until green just defers it.
  `mix test --slowest N` silently enables `--trace`, which forces
  `max_cases: 1` and runs the suite serially — so its wall time is meaningless
  and rankings must come from a separate pass. `scripts/measure_test_suite.sh`
  does both passes and appends to `tmp/test_measurements.log`.
- **CI is not partitioned.** `mix test --partitions N` with `MIX_TEST_PARTITION`
  in the database name is already wired up in `config/test.exs` if it is ever
  needed, but at ~4 s the suite is far cheaper than the per-runner compile and
  database setup that partitioning would duplicate.
