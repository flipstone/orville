FROM ghcr.io/flipstone/haskell-tools:debian-ghc-9.10.3-build-2026.12.15.72@sha256:cb09507180375d676379ecd2c5d15b7fce6c220021299b7e3aedb63b62cd18ba

ARG DEBIAN_FRONTEND=noninteractive
RUN apt-get update &&\
    apt-get install -qq -y --no-install-recommends libpq5 libpq-dev happy &&\
    apt-get clean
