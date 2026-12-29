# Delete, what a delete leaves, and the same id written again.
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'

fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat1","gender":"female"}' "$BASE/Patient/pat1"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat1","gender":"male"}' "$BASE/Patient/pat1"

echo '== delete'
fire_curl -i -X DELETE "$BASE/Patient/pat1"
echo '== read what was deleted'
fire_curl -i "$BASE/Patient/pat1"
echo
echo '== its versions are still read'
fire_curl "$BASE/Patient/pat1/_history/2"
echo
echo '== delete it again'
fire_curl -i -X DELETE "$BASE/Patient/pat1"
echo
echo '== its history'
fire_curl "$BASE/Patient/pat1/_history"
echo
echo '== the id written again'
fire_curl -i -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat1","gender":"other"}' "$BASE/Patient/pat1"
echo
fire_stop
