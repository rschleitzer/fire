# The three histories: of a resource, of a type, of everything.
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'

fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat1","gender":"female"}' "$BASE/Patient/pat1"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat1","gender":"male"}' "$BASE/Patient/pat1"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat1","gender":"other"}' "$BASE/Patient/pat1"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat2","gender":"unknown"}' "$BASE/Patient/pat2"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Practitioner","id":"gp1","active":true}' "$BASE/Practitioner/gp1"

echo '== the history of a resource'
fire_curl -i "$BASE/Patient/pat1/_history"
echo
echo '== two of it'
fire_curl "$BASE/Patient/pat1/_history?_count=2"
echo
echo '== the next two'
fire_curl "$BASE/Patient/pat1/_history?_count=2&_offset=2"
echo
echo '== _since is not looked at'
fire_curl "$BASE/Patient/pat1/_history?_since=2099-01-01T00:00:00Z&_count=1"
echo
echo '== the total alone'
fire_curl "$BASE/Patient/pat1/_history?_count=0"
echo
echo '== the history of a type'
fire_curl "$BASE/Patient/_history?_count=2"
echo
echo '== the history of everything'
fire_curl "$BASE/_history?_count=2"
echo
echo '== of a resource that never was'
fire_curl -i "$BASE/Patient/nobody/_history"
echo
fire_stop
