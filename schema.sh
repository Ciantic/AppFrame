#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")"
lake exe test-backend --schema
