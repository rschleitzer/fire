#!/bin/bash
# tools/checks/parameters.sh [Type[/parameter] ...] -- every search parameter
# of every active type of the model finds a resource that has what it asks
# for: tools/checks/parameters.py makes the resources from model/fhir.xml,
# stores them in ONE server and asks. What finds nothing by design is listed
# in parameters.txt, and a line of it that is no longer true fails.
#
#   parameters.sh rows <database> <database>
#                     the search tables of two databases hold the same rows:
#                     each server asked by the lines above, then compared
#   FIRE_CHECK_BASE   the base of a server that runs already, on an empty
#                     database, asked in place of one started here
here="$(cd "$(dirname "$0")" && pwd)"
if [ "${1:-}" = rows ]; then shift; exec python3 "$here/parameters.py" rows "$@"; fi
if [ -n "${FIRE_CHECK_BASE:-}" ]; then
  exec python3 "$here/parameters.py" ask "$FIRE_CHECK_BASE" "$here/../../model/fhir.xml" "$here/parameters.txt" "$@"
fi
. "$here/lib.sh"
start_server
python3 "$here/parameters.py" ask "$BASE" "$ROOT/model/fhir.xml" "$here/parameters.txt" "$@" || failed=1
stop_server
exit $failed
