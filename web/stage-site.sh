#!/usr/bin/env bash
# Copy the files the static verifier page loads into OUT_DIR, laid out as the
# page expects them. Run after `npm run build`. CI uses it to fill the site/
# half of the site bundle (see .github/SITE-BUNDLE.md); a local run does the
# same, so `npx serve OUT_DIR` shows what benmandrew.com will serve.
#
#   web/stage-site.sh OUT_DIR
set -euo pipefail

if [ $# -ne 1 ]; then
    echo "usage: $0 OUT_DIR" >&2
    exit 2
fi

web_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo_dir="$(dirname "$web_dir")"
out_dir="$1"

# Every file index.html names with src= or href=. verifier.bc.js is built under
# dune's _build tree; serve.cjs maps it in for local development, and the
# static page needs it beside index.html.
files=(index.html app.js verify-core.js favicon.svg z3-built.js z3-built.wasm)
dist=(z3-api.js highlight.js examples.js)
verifier_bc="${repo_dir}/_build/default/web/verifier.bc.js"

for f in "${files[@]}"; do
    [ -f "${web_dir}/${f}" ] || { echo "Error: web/${f} is missing; run npm run build first" >&2; exit 1; }
done
for f in "${dist[@]}"; do
    [ -f "${web_dir}/dist/${f}" ] || { echo "Error: web/dist/${f} is missing; run npm run build first" >&2; exit 1; }
done
[ -f "$verifier_bc" ] || { echo "Error: ${verifier_bc} is missing; run npm run build first" >&2; exit 1; }

mkdir -p "${out_dir}/dist"
for f in "${files[@]}"; do
    cp "${web_dir}/${f}" "${out_dir}/${f}"
done
for f in "${dist[@]}"; do
    cp "${web_dir}/dist/${f}" "${out_dir}/dist/${f}"
done
cp "$verifier_bc" "${out_dir}/verifier.bc.js"
