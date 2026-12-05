#!/usr/bin/env bash
# Run the test runner from the tests/ directory : /usr/racket/bin/racket run-tests.rkt
# (racket -f run-tests.rkt only declared the module of run-tests.rkt , without running it : no test was run)

set -euo pipefail

# Change to the script directory (so run-tests.rkt is relative to tests/)
# Keep it simple and robust for normal use.
cd "$(dirname "$0")"

#exec /usr/racket/bin/racket -f run-tests.rkt
exec /usr/racket/bin/racket run-tests.rkt
