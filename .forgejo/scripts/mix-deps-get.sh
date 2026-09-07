#!/usr/bin/env bash
#
# Fetch Elixir dependencies, retrying transient Hex registry failures.
#
# The CI container starts with an empty MIX_HOME, so every run re-fetches each
# package record from hex.pm. When one record times out, Hex falls back to a
# cache that isn't there and Mix reports the package as missing:
#
#   Failed to fetch record for <pkg> from registry (using cache instead)
#   :timeout
#   ** (Mix) Unknown package <pkg> in lockfile
#
# The lockfile is fine in that case — the fetch just needs another try.
set -euo pipefail

export HEX_HTTP_TIMEOUT="${HEX_HTTP_TIMEOUT:-120}"

attempts=3

for attempt in $(seq 1 "$attempts"); do
  if mix deps.get; then
    exit 0
  fi

  if [ "$attempt" -lt "$attempts" ]; then
    delay=$((attempt * 15))
    echo "mix deps.get failed (attempt ${attempt}/${attempts}); retrying in ${delay}s"
    sleep "$delay"
  fi
done

echo "mix deps.get failed after ${attempts} attempts" >&2
exit 1
