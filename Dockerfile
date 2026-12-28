# Construye una app de examples/ como imagen mínima:  docker build --build-arg APP=hola -t hola .
ARG BASE_IMAGE=ubuntu:24.04

FROM ${BASE_IMAGE} AS build
RUN apt-get update \
 && apt-get install -y --no-install-recommends gcc gfortran git libc6-dev libmicrohttpd-dev libpq-dev libargon2-dev libssl-dev libcurl4-openssl-dev \
 && rm -rf /var/lib/apt/lists/*

# fpm se compila desde su fuente única: así la imagen sirve en amd64 y arm64 (Graviton, Apple).
ADD --checksum=sha256:a620bbb6dcb6f704badb63dd0d3b944fd437b3a8e2e4e3acd54ac23ea06bd81b \
    https://github.com/fortran-lang/fpm/releases/download/v0.14.0/fpm-0.14.0.F90 /tmp/fpm/fpm.F90
RUN cd /tmp/fpm && gfortran -O1 -fopenmp fpm.F90 -o /usr/local/bin/fpm

ARG APP=hola
COPY . /src
WORKDIR /src/examples/${APP}
# Los límites de arreglos se comprueban también en producción: un índice erróneo aborta el
# proceso (y el orquestador lo reinicia) en lugar de leer memoria ajena.
RUN fpm install --prefix /out --flag "-O2 -g -fcheck=bounds -fstack-protector-strong" \
 && mv "/out/bin/${APP}" /out/bin/app \
 && mkdir -p /out/migrations \
 && if [ -d migrations ]; then cp -r migrations/. /out/migrations/; fi

FROM ${BASE_IMAGE}
RUN apt-get update \
 && apt-get install -y --no-install-recommends libgfortran5 libmicrohttpd12t64 libpq5 libargon2-1 libssl3t64 libcurl4t64 ca-certificates \
 && rm -rf /var/lib/apt/lists/*
COPY --from=build /out/bin/app /usr/local/bin/app
# MIGRATIONS_DIR vale "migrations" por defecto, relativo a este directorio.
WORKDIR /app
COPY --from=build /out/migrations /app/migrations
# Fuentes y tema del framework, servidos en /_tf/assets (ASSETS_DIR vale "assets" por defecto).
COPY --from=build /src/assets /app/assets
USER 65532:65532
EXPOSE 8080
ENTRYPOINT ["/usr/local/bin/app"]
