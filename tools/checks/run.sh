#!/bin/bash
# tools/checks/run.sh [name ...] -- the checks of the Scaly server alone:
# what a request must not do, whatever the other server does. Each is a
# script beside this one that starts a server of its own (lib.sh says on
# what, and which settings choose the server, the port and the database);
# this runs all of them, or the ones named, and ends with status 1 when
# one fails. The server is built before: tools/generate.sh and
# `scaly build server/fire.scaly -o server/build/fire`.
set -u
cd "$(dirname "$0")"
if [ $# -eq 0 ]; then set -- $(ls *.sh | grep -v -e '^run\.sh$' -e '^lib\.sh$' | sed 's/\.sh$//'); fi
bad=0
for name in "$@"; do
  bash "./$name.sh" || bad=$((bad + 1))
done
if [ $bad -eq 0 ]; then echo "checks: passed -- $# scripts"; else echo "checks: FAILED -- $bad of $# scripts"; exit 1; fi
