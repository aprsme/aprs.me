# Bug Audit

- [x] **Connection tests leak rate-limit state through a shared client IP.** All `ConnCase` tests use `127.0.0.1`, while Hammer counters persist in a shared ETS table. Running the full suite could therefore exhaust the auth bucket in unrelated tests; reproduced as five `UserResetPasswordLiveTest` failures returning HTTP 429 instead of mounting the LiveView. Fixed by clearing the shared limiter before each forgot/reset-password test module case, consistent with the other auth-route tests; all 28 auth pipeline tests pass together.

- [x] **Low-zoom tracked-station trails draw false lines across large location jumps.** `DisplayManager` sends every time-filtered position as one polyline, unlike the normal client-side trail manager, which splits consecutive hops over 100 km. A station moving between distant locations therefore got a misleading line spanning the intervening map. Fixed by splitting low-zoom coordinates at hops over 100 km (while preserving short antimeridian crossings) and drawing only multi-point segments; the map bundle builds successfully.

- [x] **Empty map query parameters incorrectly count as an explicit location.** `UrlParams.has_explicit_url_params?/1` treated `?lat=`, `?lng=`, or `?z=` as present because empty strings are truthy. `Navigation` then skipped session IP geolocation and fell back to the USA default, even though the URL supplied no usable location. Fixed by requiring at least one non-blank string value; all 25 URL/navigation tests pass.

- [x] **Releases silently use a repository-public Erlang distribution cookie.** `rel/env.sh.eex` always enables distributed Erlang and substituted a hard-coded cookie when `RELEASE_COOKIE` was absent. A non-Kubernetes release could therefore boot with a known cluster authentication secret instead of failing closed. Fixed by removing the fallback and making release startup fail with a clear error when the cookie is absent; the rendered shell template passes syntax validation.

## Audit coverage

The inventory above is based on the full ExUnit suite, strict Credo, Dialyzer, dependency vulnerability audit, unused-code analysis, targeted frontend/map review, runtime/release configuration review, and the repository's existing security scan. Credo, Dialyzer, dependency audit, and unused-code analysis reported no additional open code defects.
