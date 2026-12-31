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

# Las fuentes y el tema que sirve el framework; los procesos que lancen las pruebas lo heredan.
export ASSETS_DIR="$PWD/assets"

FLAGS="-g -Wall -Wextra -Werror -fcheck=all"
# Bajo valgrind: gfortran tiene fugas conocidas con constructores de arreglos (ver docs/ARCHITECTURE.md),
# y un compilador nuevo podría traer otras. Mejor que lo detecte la CI y no producción.
VALGRIND="valgrind -q --leak-check=full --errors-for-leak-kinds=definite,indirect --error-exitcode=1"

# El fuzz de forge usa una copia del soporte de test/: fpm no comparte módulos entre paquetes, y deben ser iguales.
cmp test/fuzz_support.f90 tools/forge/test/fuzz_support.f90 || { echo "fuzz_support.f90 difiere entre test/ y tools/forge/test/" >&2; exit 1; }

# Los snapshots deben corresponder a sus migraciones, y los .f90 generados a su .f90f y su snapshot.
(
  cd tools/forge
  fpm test --flag "$FLAGS" --runner "$VALGRIND"
  fpm run --flag "$FLAGS" forge -- schema --check ../../examples/hola ../../test
  fpm run --flag "$FLAGS" forge -- build --check ../..
)

fpm test --flag "$FLAGS" --runner "$VALGRIND"
cd examples/hola
fpm test --flag "$FLAGS" --runner "$VALGRIND"
rm -rf /tmp/tendroforge-check
fpm install --flag "$FLAGS" --prefix /tmp/tendroforge-check

# De punta a punta, contra el binario real; el arnés también es Fortran.
cd ../../tools/e2e
fpm install --flag "$FLAGS" --prefix /tmp/tendroforge-check
/tmp/tendroforge-check/bin/e2e /tmp/tendroforge-check/bin/hola /tmp/tendroforge-check/bin/fake_oidc
