#!/usr/bin/env bash
# Fuzz largo, con ASAN y UBSAN de gfortran. No es parte de check.sh (que corre una versión corta bajo valgrind).
#   scripts/fuzz.sh [vueltas] [semillas]      por defecto 20000 vueltas por objetivo y 5 semillas
# Una falla imprime FUZZ_SEED y la vuelta: FUZZ_SEED=<n> FUZZ_ITERATIONS=<vuelta> la repite.
set -euo pipefail
cd "$(dirname "$0")/.."

ITERATIONS="${1:-20000}"
SEEDS="${2:-5}"
FLAGS="-g -O1 -Wall -Wextra -fcheck=all -fsanitize=address,undefined -fno-omit-frame-pointer -fno-backtrace"

# Detecta fugas: las que gfortran ya tiene conocidas están documentadas en docs/ARCHITECTURE.md; ASAN no las cuenta
# porque aquí solo interesa memoria inválida y comportamiento indefinido.
export ASAN_OPTIONS="detect_leaks=0:handle_segv=1"
export UBSAN_OPTIONS="print_stacktrace=1:halt_on_error=1"

fpm build --flag "$FLAGS" >/dev/null
for n in $(seq 1 "$SEEDS"); do
  seed=$((20261231 + n * 7919))
  echo "== semilla $seed, $ITERATIONS vueltas"
  FUZZ_SEED=$seed FUZZ_ITERATIONS=$ITERATIONS fpm test test_fuzz --flag "$FLAGS"
done

# El transpilador: lo mismo, desde tools/forge.
(
  cd tools/forge
  fpm build --flag "$FLAGS" >/dev/null
  for n in $(seq 1 "$SEEDS"); do
    seed=$((20261231 + n * 7919))
    echo "== forge, semilla $seed, $ITERATIONS vueltas"
    FUZZ_SEED=$seed FUZZ_ITERATIONS=$ITERATIONS fpm test test_fuzz --flag "$FLAGS"
  done
)
