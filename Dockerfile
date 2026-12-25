# syntax=docker/dockerfile:1

# --- deps stage: the dependency build is the slow part (can be 20-40 min
# cold); kept in its own stage and triggered by only the .cabal/project
# files so source-code changes never invalidate this layer. Cabal's
# package/store directory is a BuildKit cache mount rather than a plain
# layer: if this RUN gets interrupted (Docker Desktop restart, machine
# sleep, network drop) a retry resumes from whatever was already
# downloaded/built instead of starting over from zero.
FROM haskell:9.10-bookworm AS deps
WORKDIR /build
# postgresql-simple's Setup.hs configure step shells out to pg_config /
# links against libpq, and the base image has neither. The resolved
# postgresql-libpq needs >=14.12; bookworm ships 15.
RUN apt-get update && \
    apt-get install -y --no-install-recommends libpq-dev pkg-config && \
    rm -rf /var/lib/apt/lists/*
COPY lambdaledger.cabal cabal.project ./
RUN --mount=type=cache,target=/root/.cabal \
    cabal update && \
    cabal build --only-dependencies --enable-tests -j2 --ghc-options=-j2 all

# --- build stage: compile the project itself on top of the cached deps.
# -j2 throughout, deliberately capped rather than left to use every core
# — this machine may be running other CPU-heavy work at the same time.
FROM deps AS build
COPY app ./app
COPY src ./src
COPY test ./test
RUN --mount=type=cache,target=/root/.cabal \
    cabal build --enable-tests -j2 --ghc-options=-j2 all && \
    mkdir -p /out && \
    cp "$(cabal list-bin lambdaledger)" /out/lambdaledger && \
    cp "$(cabal list-bin lambdaledger-test)" /out/lambdaledger-test

# --- runtime stage: just the server binary + the shared libs it needs
# dynamically (libpq for Postgres, libgmp for GHC's Integer), nothing
# else from the Haskell toolchain.
FROM debian:bookworm-slim AS runtime
RUN apt-get update && \
    apt-get install -y --no-install-recommends libpq5 libgmp10 ca-certificates && \
    rm -rf /var/lib/apt/lists/*
COPY --from=build /out/lambdaledger /usr/local/bin/lambdaledger
EXPOSE 8080
CMD ["lambdaledger"]
