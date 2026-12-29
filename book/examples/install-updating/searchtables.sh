# The search tables of a type made anew, as after an update of the server that
# reads more of a resource than the one that stored it: here the rows of one
# table are taken away past the server, and all tables of the type are dropped
# and made again.
# Needs sqlite3 beside sh and curl.
. "$EXAMPLES/lib.sh"
set -e
fire_start
JSON='Content-Type: application/fhir+json'
HOST="http://localhost:$FIRE_PORT"
fire_curl -o /dev/null -w '%{http_code}\n' -X PUT -H "$JSON" "$BASE/MedicationRequest/mr1" \
  -d '{"resourceType":"MedicationRequest","id":"mr1","status":"active","intent":"order","subject":{"reference":"Patient/p1"},"medication":{"reference":{"reference":"Medication/m1"}}}'
count() { fire_curl "$BASE/MedicationRequest?medication=Medication/m1&_summary=count" | grep -o '"total":[0-9]*'; }
count
echo '== without its row'
sqlite3 fire.db "DELETE FROM MedicationRequest_search_medication"
count
echo '== the tables of the type made anew'
for parameter in $(fire_curl "$BASE/SearchParameter?base=MedicationRequest" | grep -o '"code":"[^"]*"' | cut -d'"' -f4); do
  fire_curl -o /dev/null -X POST "$HOST/admin/dropsearch/MedicationRequest/$parameter"
  fire_curl -o /dev/null -X POST "$HOST/admin/createsearch/MedicationRequest/$parameter"
done
count
fire_curl -o /dev/null -w '%{http_code}\n' "$BASE/MedicationRequest?patient=Patient/p1"
sqlite3 fire.db "SELECT count(*) FROM sqlite_master WHERE type = 'table' AND name LIKE 'MedicationRequest_search_%'"
fire_stop
