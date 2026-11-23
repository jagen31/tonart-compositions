#!/usr/bin/env bash
# Render the porchfest 2026 program in both formats (html, pdf) for
# both voice cuts (treble, bass).  Output lands in pf2026-<voice>/.

set -euo pipefail

cd "$(dirname "$0")"

for voice in treble bass; do
  for fmt in html pdf; do
    dest="pf2026-${voice}"
    src="compositions/porchfest2026/program-${voice}.scrbl"
    echo ">>> scribble --${fmt} --dest ${dest} ${src}"
    scribble "--${fmt}" --dest "${dest}" "${src}"
  done
done
