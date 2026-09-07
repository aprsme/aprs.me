#!/usr/bin/env bash
#
# Decide whether the runner's Actions cache service is usable from inside this
# job, and export CACHE_AVAILABLE for the `if:` guarding every cache step.
#
# actions/cache reaches the service over ACTIONS_CACHE_URL, which act_runner
# fills in with an address it auto-detects on the runner host. On this runner
# that address is not routable from inside a job container: run #329 hung the
# full 20s request timeout on all six calls -- three getCacheEntry on restore,
# three reserveCache on save -- and cached nothing.
#
#   ::warning::Failed to restore: getCacheEntry failed: Request timeout:
#     /9cb735.../_apis/artifactcache/cache?keys=...
#
# The action only warns, so the job still passes; it just pays two minutes for
# the privilege, which made the Test job 395s against a 263s uncached baseline.
#
# So: probe first. If the advertised address does not answer, retry on the
# container's default gateway, which is the runner host by another name when
# act_runner runs on the host rather than inside a container of its own. If
# neither answers, turn caching off for this run -- every cache step is gated
# on CACHE_AVAILABLE and skips, costing one probe instead of six timeouts.
#
# The real fix, when the cache is wanted and the probe keeps failing, is
# runner-side: act_runner's `cache.host` and `cache.port` must advertise an
# address job containers can route to, and the host must accept connections
# from the container network on that port.
#
# Deliberately no `set -e`: a failing probe is an expected outcome, not an
# error, and this script must always emit a verdict.
set -uo pipefail

readonly PROBE_TIMEOUT_S=5

# The endpoint actions/cache actually calls, not just the service root, so a
# stray listener on the same port cannot pass for a cache service. act_runner
# answers a miss with 204.
probe() {
  local base="${1%/}" code
  code="$(curl --silent --output /dev/null --max-time "${PROBE_TIMEOUT_S}" \
    --write-out '%{http_code}' \
    "${base}/_apis/artifactcache/cache?keys=probe&version=probe" 2>/dev/null)" || return 1

  case "${code}" in
    200 | 204 | 400 | 404) return 0 ;;
    *) return 1 ;;
  esac
}

# /proc/net/route rather than `ip route`: Debian slim ships no iproute2, and
# installing it to find one address would cost more than the cache saves. The
# gateway is a little-endian hex word, hence the reversed byte order.
default_gateway() {
  local destination gateway

  while read -r _ destination gateway _; do
    [ "${destination}" = "00000000" ] || continue
    printf '%d.%d.%d.%d\n' \
      "0x${gateway:6:2}" "0x${gateway:4:2}" "0x${gateway:2:2}" "0x${gateway:0:2}"
    return 0
  done < /proc/net/route

  return 1
}

# Both channels, deliberately. GITHUB_OUTPUT is what the `if:` on every cache
# step reads, because `steps.<id>.outputs.*` is the documented cross-step path
# and works the same on GitHub Actions and act_runner. The `env` context is
# not: whether a GITHUB_ENV write made by one step is visible to a later
# step's `if:` is exactly the sort of thing act diverges on, and a divergence
# here is silent — every cache step skips, which is indistinguishable from the
# probe having said false, so the caching would never run even after the
# runner-side cache.host/cache.port fix lands.
#
# GITHUB_ENV is kept so the verdict is also readable as $CACHE_AVAILABLE from
# inside later `run:` blocks, where the env context is not in question.
emit() {
  echo "CACHE_AVAILABLE=$1" >> "${GITHUB_ENV}"
  echo "cache_available=$1" >> "${GITHUB_OUTPUT}"
}

url="${ACTIONS_CACHE_URL:-}"

if [ -z "${url}" ]; then
  echo "ACTIONS_CACHE_URL is unset: this runner exposes no cache service. Caching is off."
  emit false
  exit 0
fi

if probe "${url}"; then
  echo "cache service answered at ${url}"
  emit true
  exit 0
fi

gateway="$(default_gateway || true)"
port="$(printf '%s' "${url}" | sed -n 's#^https\?://[^/:]*:\([0-9]\{1,5\}\)/.*#\1#p')"

if [ -n "${gateway}" ] && [ -n "${port}" ]; then
  fallback="$(printf '%s' "${url}" | sed "s#//[^/]*#//${gateway}:${port}#")"

  if [ "${fallback}" != "${url}" ] && probe "${fallback}"; then
    echo "cache service unreachable at ${url}"
    echo "reached it on the default gateway instead: ${fallback}"
    echo "ACTIONS_CACHE_URL=${fallback}" >> "${GITHUB_ENV}"
    emit true
    exit 0
  fi
fi

echo "cache service unreachable at ${url}, and on the default gateway (${gateway:-none})."
echo "Caching is off for this run. See .forgejo/scripts/probe-cache-service.sh for the runner-side fix."
emit false
