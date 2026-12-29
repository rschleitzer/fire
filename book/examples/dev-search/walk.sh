#!/bin/sh
# One search followed (the Developer's Guide, "Search"): the resources of
# tools/turns/linked/ stored in a server on SQLite, one search asked, and
# the rows of the two search tables it is answered from.
# Needs sqlite3 beside sh and curl.
set -e
. "$EXAMPLES/lib.sh"
fire_start
for f in "$FIRE_ROOT"/tools/turns/linked/*.json; do
  name=$(basename "$f" .json); type=${name%%.*}; id=${name#*.}
  fire_curl -o /dev/null -X PUT -H 'Content-Type: application/fhir+json' --data-binary @"$f" "$BASE/$type/$id"
done
fire_curl "$BASE/Patient?name=brown&birthdate=ge1990&_sort=family&_count=1"
echo
sqlite3 fire.db "select 'search_name', id, resource_id, value from Patient_search_name where resource_id in ('p1', 'p3') order by resource_id, id"
sqlite3 fire.db "select 'search_birthdate', id, resource_id, value_low, value_high from Patient_search_birthdate where resource_id in ('p1', 'p3') order by resource_id"
fire_stop
