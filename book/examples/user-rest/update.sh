# Update, create by update, and the version a client expects.
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'

echo '== an id that is not there: created'
fire_curl -i -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat1","gender":"female"}' "$BASE/Patient/pat1"
echo
echo '== the same id again: updated'
fire_curl -i -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat1","gender":"female","birthDate":"1980-01-02"}' "$BASE/Patient/pat1"
echo
echo '== If-Match with a version that is not the current one'
fire_curl -i -X PUT -H "$JSON" -H 'If-Match: W/"1"' -d '{"resourceType":"Patient","id":"pat1","gender":"male"}' "$BASE/Patient/pat1"
echo
echo '== If-Match with the current version'
fire_curl -i -X PUT -H "$JSON" -H 'If-Match: W/"2"' -d '{"resourceType":"Patient","id":"pat1","gender":"male"}' "$BASE/Patient/pat1"
echo
echo '== If-Match for an id that is not there'
fire_curl -i -X PUT -H "$JSON" -H 'If-Match: W/"3"' -d '{"resourceType":"Patient","id":"pat9"}' "$BASE/Patient/pat9"
echo
echo '== another id in the body'
fire_curl -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"other"}' "$BASE/Patient/pat1"
echo
echo '== another type in the body'
fire_curl -X PUT -H "$JSON" -d '{"resourceType":"Observation","id":"pat1"}' "$BASE/Patient/pat1"
echo
echo '== no type in the body'
fire_curl -X PUT -H "$JSON" -d '{"id":"pat1"}' "$BASE/Patient/pat1"
echo
echo '== an id no resource can have'
fire_curl -X PUT -H "$JSON" -d '{"resourceType":"Patient"}' "$BASE/Patient/pat_1"
echo
echo '== POST to a resource'
fire_curl -i -H "$JSON" -d '{"resourceType":"Patient"}' "$BASE/Patient/pat1"
echo
echo '== a Provenance with the write'
fire_curl -o /dev/null -X PUT -H "$JSON" -H 'X-Provenance: {"recorded":"2026-05-05T05:05:05Z","agent":[{"who":{"reference":"Practitioner/gp1"}}]}' -d '{"resourceType":"Patient","gender":"male"}' "$BASE/Patient/pat5"
fire_curl "$BASE/Provenance?target=Patient/pat5"
echo
fire_stop
