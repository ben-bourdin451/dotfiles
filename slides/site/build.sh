#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."

rm -rf dist
for deck in bluehost-main bluehost-breakout; do
  ./node_modules/.bin/slidev build "decks/$deck/slides.md" --base "/$deck/" --out "$PWD/dist/$deck"
  rm -f "dist/$deck/_redirects"

  # Slidev 52 getSlidePath prefixes the base, then the router adds it again (/deck/deck/2)
  needle="return\`/$deck/\${"
  files=$(grep -lF "$needle" "dist/$deck"/assets/*.js)
  [ "$(grep -oF "$needle" $files | wc -l | tr -d ' ')" = 1 ] || { echo "getSlidePath patch: pattern not found once in $deck" >&2; exit 1; }
  sed -i '' "s#return\`/$deck/\\\${#return\`/\\\${#" $files
done
# The speaker layout's `image: /speaker.jpg` ignores the base path
cp decks/bluehost-main/public/speaker.jpg dist/speaker.jpg
mkdir -p dist/talks
cp site/index.html dist/talks/index.html
cp site/_redirects dist/_redirects
