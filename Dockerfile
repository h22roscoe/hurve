# =========================
# Dockerfile (multi-stage)
# =========================

# ---- Builder ----
# The official haskell image stops at 9.14.1, so install GHC with ghcup on
# the same Debian release as the runtime image.
FROM debian:bookworm-slim AS build

ENV DEBIAN_FRONTEND=noninteractive
RUN apt-get update && apt-get install -y --no-install-recommends \
        build-essential ca-certificates curl git libffi-dev libgmp-dev \
        libncurses-dev pkg-config zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

ENV GHCUP_INSTALL_BASE_PREFIX=/opt \
    PATH=/opt/.ghcup/bin:/root/.cabal/bin:$PATH
RUN curl -sSfL https://downloads.haskell.org/ghcup/x86_64-linux-ghcup -o /usr/local/bin/ghcup \
    && chmod +x /usr/local/bin/ghcup \
    && ghcup install ghc 9.14.2 --set \
    && ghcup install cabal 3.16.1.0 --set

# Cabal cache priming: copy only files that affect dependency planning
WORKDIR /src
COPY hurve.cabal cabal.project cabal.project.freeze ./

# Update package index & plan deps early for better caching
RUN cabal v2-update

# Pre-build deps (no sources yet -> maximizes cache)
RUN cabal v2-build --only-dependencies

# Now add the actual sources (invalidates cache only when code changes)
COPY . .

# Build & "install" the executable into a clean path
# (Using v2-install to get a single binary we can copy out)
RUN cabal v2-install \
        --installdir=/opt/bin \
        --install-method=copy \
        --overwrite-policy=always

# ---- Runtime ----
FROM debian:bookworm-slim AS runtime

# Create an unprivileged user
RUN useradd -m -U -s /usr/sbin/nologin appuser

# Minimal run deps
RUN apt-get update && apt-get install -y --no-install-recommends \
        ca-certificates \
    && rm -rf /var/lib/apt/lists/*

# App directory layout
WORKDIR /app
COPY --from=build /opt/bin/hurve /usr/local/bin/hurve
COPY --from=build /src/static ./static

# (Optional) Healthcheck – simple TCP dial
HEALTHCHECK --interval=30s --timeout=3s --start-period=15s \
    CMD bash -c 'exec 3<>/dev/tcp/127.0.0.1/${PORT:-9160} && exit 0 || exit 1'

# Environment & ports
ENV PORT=9160
EXPOSE 9160

USER appuser

# Use RTS to enable all cores by default (your cabal sets -with-rtsopts=-N too)
CMD ["hurve", "+RTS", "-N"]
