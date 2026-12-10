#!/usr/bin/env bash
# Runs the specs of every package on Go.
#
#   ./test.sh
#
# Environment: IRIS (the googoo binary, `googoo` by default), IRIS_GO (an iris-go checkout to
# build against).
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")"
"${IRIS:-googoo}" test -p mog-specs
