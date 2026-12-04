#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"

find . \
  \( -path './.lake' -o -path './.git' -o -path './target' \) -prune \
  -o -name '*.lean' -print \
  | sort \
  | xargs -r grep -nHE '^[[:space:]]*((public|private|protected|meta)[[:space:]]+)*class([[:space:]]+(inductive|abbrev))?[[:space:]]+' \
  | sed -E 's|^\./||; s|^([^:]+:[0-9]+):[[:space:]]*|\1\t|' \
  | column -t -s $'\t' \
  || true
