# Builds a self-contained CCBM image from the local checkout:
#
#     docker build -t ccbm .
#     docker run -it --rm -v "$PWD/mywork:/home/ccbm/work" ccbm
#
# Stage 1 compiles the Haskell model generator (rcg), stage 2 fetches boost
# (version pinned in getboost.sh). The final image carries only g++/make, the
# rcg binary and the repo tree — not GHC/cabal — which keeps it a few GB
# smaller than a single-stage haskell image. Consequence: `make` in the repo
# root does not work inside the container (rcg is prebuilt); `rc` does.
#
# src/lib/fann is copied from the checkout (see README for cloning it there);
# it is only needed for the ann-* binaries.

##### Stage 1: build the model generator (rcg) ################################
FROM haskell:9.2-slim AS rcg
WORKDIR /build
COPY RCGen/ ./
RUN cabal update \
 && cabal build exe:rcg \
 && cp "$(cabal list-bin rcg)" /rcg

##### Stage 2: fetch boost ####################################################
FROM debian:bookworm-slim AS boost
RUN apt-get update \
 && apt-get install -y --no-install-recommends ca-certificates curl bzip2 \
 && rm -rf /var/lib/apt/lists/*
WORKDIR /build
COPY getboost.sh .
RUN mkdir -p src/lib && bash getboost.sh

##### Final image ##############################################################
FROM debian:bookworm-slim

# g++/make compile the generated models; zlib1g-dev is needed because
# src/Makefile compiles boost-iostreams' gzip/zlib support and links -lz;
# libgmp10 is a runtime dependency of the GHC-built rcg.
RUN apt-get update \
 && apt-get install -y --no-install-recommends g++ make zlib1g-dev libgmp10 \
 && rm -rf /var/lib/apt/lists/*

RUN groupadd ccbm && useradd -m -g ccbm -s /bin/bash ccbm

WORKDIR /home/ccbm/CCBMpublic
COPY --chown=ccbm:ccbm . .
# Only the parts of boost the build uses: the headers, plus the iostreams
# sources that src/Makefile compiles per model.
COPY --from=boost --chown=ccbm:ccbm /build/src/lib/boost/boost src/lib/boost/boost
COPY --from=boost --chown=ccbm:ccbm /build/src/lib/boost/libs/iostreams src/lib/boost/libs/iostreams
COPY --from=rcg --chown=ccbm:ccbm /rcg RCGen/rcg

# ENV (not .bashrc) so rc is also found by non-interactive `docker run ccbm rc ...`
ENV PATH="/home/ccbm/CCBMpublic:$PATH"
RUN echo "PS1='CCBM[\\w]\\$ '" >> /home/ccbm/.bashrc

USER ccbm
CMD ["bash"]
