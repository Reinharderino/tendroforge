#!/usr/bin/env bash
# Todo lo que debe pasar antes de integrar un cambio. Lo usa también la CI.
set -euo pipefail
cd "$(dirname "$0")/.."

FLAGS="-g -Wall -Wextra -Werror -fcheck=all"
fpm test --flag "$FLAGS"
cd examples/hola
fpm test --flag "$FLAGS"
rm -rf /tmp/tendroforge-check
fpm install --flag "$FLAGS" --prefix /tmp/tendroforge-check
../../scripts/e2e.py /tmp/tendroforge-check/bin/hola
