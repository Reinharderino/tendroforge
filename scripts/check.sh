#!/usr/bin/env bash
# Todo lo que debe pasar antes de integrar un cambio. Lo usa también la CI.
set -euo pipefail
cd "$(dirname "$0")/.."

# Las pruebas de la capa de datos necesitan un PostgreSQL desechable; no se omiten en silencio.
if [ -z "${DATABASE_URL:-}" ]; then
  echo "Falta DATABASE_URL. Por ejemplo:" >&2
  echo "  docker run -d --rm -p 55432:5432 -e POSTGRES_PASSWORD=dev postgres:16" >&2
  echo "  export DATABASE_URL=postgresql://postgres:dev@127.0.0.1:55432/postgres" >&2
  exit 1
fi

FLAGS="-g -Wall -Wextra -Werror -fcheck=all"
fpm test --flag "$FLAGS"
cd examples/hola
fpm test --flag "$FLAGS"
rm -rf /tmp/tendroforge-check
fpm install --flag "$FLAGS" --prefix /tmp/tendroforge-check
../../scripts/e2e.py /tmp/tendroforge-check/bin/hola
