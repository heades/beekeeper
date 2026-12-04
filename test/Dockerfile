# Builds bk and its test suite under every GHC in $GHC_VERSIONS (see
# Docker.base), then runs the suite under each.
#
# Build context is the repository root (see compose.yaml).
#
#   docker compose run --rm bk            # every GHC
#   docker compose run --rm bk 9.10.3     # just one

# `bk-base` is the image built from Docker.base. compose.yaml binds this name to
# the `base` service so it is always built first.
FROM bk-base

# The shells the integration specs run bk in (bash is already in the base image).
RUN apt-get update && \
    apt-get install -y --no-install-recommends \
        zsh \
        fish \
        && \
    rm -rf /var/lib/apt/lists/*

WORKDIR /src

# Build dependencies in their own layer so editing bk's sources doesn't
# rebuild them.
COPY bk.cabal LICENSE README.md Setup.hs ./
RUN for v in ${GHC_VERSIONS}; do \
      cabal build -w "ghc-$v" -f debug --enable-tests --only-dependencies all || exit 1; \
    done

COPY app ./app
COPY src ./src
COPY test ./test
RUN for v in ${GHC_VERSIONS}; do \
      cabal build -w "ghc-$v" -f debug --enable-tests all || exit 1; \
    done

ENTRYPOINT ["bash", "/src/test/ghcs.sh"]
