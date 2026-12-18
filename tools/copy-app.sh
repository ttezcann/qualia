#!/bin/zsh
set -euo pipefail
PKG="$(cd "$(dirname "$0")/.." && pwd)"
SRC="$PKG/../02-qualia"
SAMPLES="$PKG/../01-knotis-project/qualia-docs/docs/assets/0-sample-projects"
APP="$(ls "$SRC"/[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]-[0-9][0-9][0-9][0-9]-qualia.R | sort | tail -1)"
mkdir -p "$PKG/inst/app/sample"
cp "$APP" "$PKG/inst/app/app.R"
for f in grandparenthood.rds grandparenthood-simple.rds grandparenthood-collaborator.rds; do
  cp "$SAMPLES/$f" "$PKG/inst/app/sample/$f"
done
echo "app.R <- $(basename "$APP")"
echo "samples <- $SAMPLES"
