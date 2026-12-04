#!/usr/bin/env bash
# Download reveal.js, reveal.js-plugins (chalkboard), citation-js and KaTeX into lib/ and point index.html at them,
# so the talk works without an internet connection. Needs npm.
set -euo pipefail
cd "$(dirname "$0")"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

for pkg in reveal.js@5 reveal.js-plugins@4 citation-js@0.9 katex@0.16; do
  name=${pkg%@*}
  tgz=$(npm pack "$pkg" --pack-destination "$tmp" --silent | tail -n1)
  rm -rf "lib/$name"
  mkdir -p "lib/$name"
  tar -xzf "$tmp/$tgz" -C "lib/$name" --strip-components=1
done

# Rewrite CDN URLs, e.g. .../npm/reveal.js@5/dist/reveal.js -> lib/reveal.js/dist/reveal.js
sed -i -E 's#https://cdn\.jsdelivr\.net/npm/([^@"/]+)@[^/"]+/#lib/\1/#g' index.html
echo "Vendored into lib/; index.html now loads local copies."
