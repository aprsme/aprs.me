#!/usr/bin/env bash
#
# Provision the tailwind standalone binary for the container build.
#
#   fetch-tailwind-bin.sh resolve   Print version=/arch=/filename= lines;
#                                   the docker job feeds them to the cache key
#   fetch-tailwind-bin.sh fetch     Ensure .build-bin/<filename> exists: a cache
#                                   restore runs before this, so an existing
#                                   file is re-verified against the pinned
#                                   digest (a poisoned or truncated cache entry
#                                   is replaced by a fresh download, never used)
#
# Two names matter and they differ:
#
#   * GitHub release asset:  tailwindcss-linux-<arch>   (URL target)
#   * stored filename:       tailwind-linux-<arch>-<version>
#
# The stored filename is the contract with deps/tailwind default_bin_path/1:
# system_target/1 returns "linux-x64"/"linux-arm64" (no "tailwindcss-" prefix —
# that only exists in the download-URL template), and the hex package looks for
# tailwind-<that>-<version> under /app/_build/, where the Dockerfile copies
# .build-bin/. When the file is absent the package falls back to its own
# GitHub download. On a musl builder the package wants a "-musl" suffix
# (maybe_add_abi_suffix/2); this repo's builder is Debian/glibc, so none.
#
# The version always comes from the `config :tailwind` block of
# config/config.exs, so the cache key and the builder's lookup can never drift
# apart; a version bump changes the filename, which changes the cache key,
# which costs exactly one fetch. The pinned digests must move with that bump
# (workflow env on the provision step): a stale digest fails the check loudly
# instead of silently caching an unexpected binary.
set -euo pipefail

readonly CONFIG_FILE="config/config.exs"
readonly BIN_DIR=".build-bin"
readonly RELEASE_BASE="https://github.com/tailwindlabs/tailwindcss/releases/download"

VERSION=""
ARCH=""
URL_TARGET=""
FILENAME=""

# The `|| true` keeps a missing block from killing the substitution under
# set -e before the friendly error below can run.
resolve_vars() {
  local block
  block="$(grep -A1 '^config :tailwind' "${CONFIG_FILE}" \
    | grep -oE 'version: "[^"]+"' | head -1 || true)"
  VERSION="$(printf '%s' "${block}" | cut -d'"' -f2)"

  if [ -z "${VERSION}" ]; then
    echo "::error::Could not parse the tailwind version from ${CONFIG_FILE} (config :tailwind block)." >&2
    exit 1
  fi

  case "$(uname -m)" in
    x86_64) ARCH="x64" ;;
    aarch64 | arm64) ARCH="arm64" ;;
    *)
      echo "::error::Unsupported runner architecture: $(uname -m)" >&2
      exit 1
      ;;
  esac

  URL_TARGET="tailwindcss-linux-${ARCH}"
  FILENAME="tailwind-linux-${ARCH}-${VERSION}"
}

pinned_digest() {
  case "${ARCH}" in
    x64) printf '%s' "${TAILWIND_LINUX_X64_SHA256:-}" ;;
    arm64) printf '%s' "${TAILWIND_LINUX_ARM64_SHA256:-}" ;;
  esac
}

digest_of() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" | cut -d' ' -f1
  else
    shasum -a 256 "$1" | cut -d' ' -f1
  fi
}

case "${1:-fetch}" in
  resolve)
    resolve_vars
    printf 'version=%s\narch=%s\nfilename=%s\n' "${VERSION}" "${ARCH}" "${FILENAME}"
    ;;

  fetch)
    resolve_vars

    out_path="${BIN_DIR}/${FILENAME}"
    mkdir -p "${BIN_DIR}"

    expected="$(pinned_digest)"
    if [ -z "${expected}" ]; then
      echo "::error::No pinned sha256 digest for linux-${ARCH}. Set TAILWIND_LINUX_X64_SHA256 / TAILWIND_LINUX_ARM64_SHA256 on the provision step." >&2
      exit 1
    fi

    if [ -f "${out_path}" ]; then
      if [ "$(digest_of "${out_path}")" = "${expected}" ]; then
        echo "cache hit: ${out_path} verified"
        exit 0
      fi
      echo "::warning::cached ${FILENAME} failed its sha256 check; fetching a fresh copy"
      rm -f "${out_path}"
    fi

    url="${RELEASE_BASE}/v${VERSION}/${URL_TARGET}"
    echo "fetching ${url}"
    # Stage outside the canonical path and move in only after the digest
    # passes, so a truncated download can never sit where the Dockerfile COPY
    # (or a post-run cache save) would pick it up.
    tmp_path="${out_path}.partial"
    curl --fail --silent --show-error --location --retry 3 --retry-delay 2 \
      --output "${tmp_path}" "${url}"
    chmod 0755 "${tmp_path}"

    actual="$(digest_of "${tmp_path}")"
    if [ "${actual}" != "${expected}" ]; then
      echo "::error::sha256 mismatch for ${FILENAME}: expected ${expected}, got ${actual}" >&2
      rm -f "${tmp_path}"
      exit 1
    fi

    mv "${tmp_path}" "${out_path}"
    echo "provisioned ${FILENAME} (${VERSION} for linux-${ARCH})"
    ;;

  *)
    echo "usage: $0 {resolve|fetch}" >&2
    exit 2
    ;;
esac
