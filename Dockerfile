# syntax=docker/dockerfile:1.6
# Build arguments
ARG ELIXIR_VERSION=1.20.5
ARG OTP_VERSION=29.1.3
ARG DEBIAN_VERSION=trixie-20261123-slim

ARG BUILDER_IMAGE="hexpm/elixir:${ELIXIR_VERSION}-erlang-${OTP_VERSION}-debian-${DEBIAN_VERSION}"
ARG RUNNER_IMAGE="debian:${DEBIAN_VERSION}"

# Build stage
FROM ${BUILDER_IMAGE} AS builder

# Install build dependencies
RUN apt-get update -y && \
    apt-get install -y --no-install-recommends gcc g++ make git && \
    apt-get clean && rm -rf /var/lib/apt/lists/*

WORKDIR /app

# Install hex + rebar
RUN mix local.hex --force && \
    mix local.rebar --force

ENV MIX_ENV=prod

# Install mix dependencies
COPY mix.exs mix.lock ./
RUN mix deps.get --only $MIX_ENV && \
    mix deps.compile

# Copy config and application code, then compile
COPY config config
COPY lib lib
RUN mix compile

# Copy assets and static files, then deploy assets
COPY assets assets
COPY priv priv

# Pre-provisioned build tooling: CI caches the tailwind standalone binary in
# .build-bin/ (.forgejo/scripts/fetch-tailwind-bin.sh) and this puts it at the
# path deps/tailwind resolves by default. default_bin_path/1 builds the name
# from system_target/1 — tailwind-linux-<arch>-<version>, WITHOUT the
# "tailwindcss-" prefix that only exists in the release-asset URL — under
# /app/_build/, with the version from config :tailwind in config/config.exs.
# Present -> the package skips its GitHub download.
# Absent (local builds off a cold cache) -> mix assets.deploy falls back to
# downloading as before; the tracked .build-bin/.keep keeps this COPY valid.
COPY .build-bin/ /app/_build/
RUN chmod 0755 /app/_build/tailwind-* 2>/dev/null || true

RUN mix assets.deploy

# Copy release config and build release
COPY rel rel
RUN mix release

# Runtime stage
FROM ${RUNNER_IMAGE}


ENV DEBIAN_FRONTEND=noninteractive
RUN apt-get update -y && \
    apt-get install -y --no-install-recommends \
    libstdc++6 openssl libncurses6 locales ca-certificates libsctp1 && \
    sed -i '/en_US.UTF-8/s/^# //g' /etc/locale.gen && locale-gen && \
    apt-get clean && rm -rf /var/lib/apt/lists/* && \
    useradd -r -u 1001 -g root -s /bin/false elixir

ENV LANG=en_US.UTF-8 LANGUAGE=en_US:en LC_ALL=en_US.UTF-8

WORKDIR /app

# Ensure proper ownership
RUN chown -R elixir:root /app

COPY --from=builder --chown=elixir:root /app/_build/prod/rel/aprsme ./

# Declare the ARG as late as possible: a changed ARG value invalidates the
# cache for every subsequent RUN in this stage, so keeping it below the apt
# layer preserves the cache even though CI passes a fresh timestamp per build.
ARG BUILD_TIMESTAMP

RUN if [ -n "${BUILD_TIMESTAMP}" ]; then \
      printf '%s\n' "${BUILD_TIMESTAMP}" > /app/BUILD_TIMESTAMP; \
    else \
      date -u +"%Y-%m-%dT%H:%M:%SZ" > /app/BUILD_TIMESTAMP; \
    fi \
    && chown elixir:root /app/BUILD_TIMESTAMP

USER elixir
CMD ["/app/bin/server"]