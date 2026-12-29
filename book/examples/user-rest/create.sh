# Create, read, read a version: the interactions on a resource the server
# names itself. (The fire Book, User's Guide, "One Resource, One Type".)
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'

echo '== create'
fire_curl -i -H "$JSON" -d '{"resourceType":"Patient","name":[{"family":"Chalmers","given":["Peter","James"]}],"gender":"male","birthDate":"1974-12-25"}' "$BASE/Patient" | tee created
echo
id="$(sed -n 's/^Location: .*\/Patient\/\([^/]*\)\/_history.*/\1/p' created)"

echo '== read'
fire_curl -i "$BASE/Patient/$id"
echo
echo '== read what the client has'
fire_curl -i -H 'If-None-Match: W/"1"' "$BASE/Patient/$id"
echo '== read a version'
fire_curl -i "$BASE/Patient/$id/_history/1"
echo
echo '== a version that is not there'
fire_curl -i "$BASE/Patient/$id/_history/2"
echo
echo '== an id that is not there'
fire_curl -i "$BASE/Patient/nobody"
echo
echo '== an id of the client in a create'
fire_curl -H "$JSON" -d '{"resourceType":"Patient","id":"mine","meta":{"versionId":"99","lastUpdated":"2000-01-01T00:00:00Z","tag":[{"code":"kept"}]},"gender":"female"}' "$BASE/Patient"
echo
echo '== Prefer: return=minimal'
fire_curl -i -H "$JSON" -H 'Prefer: return=minimal' -d '{"resourceType":"Patient","gender":"other"}' "$BASE/Patient"
echo '== Prefer: return=OperationOutcome'
fire_curl -i -H "$JSON" -H 'Prefer: return=OperationOutcome' -d '{"resourceType":"Patient","gender":"other"}' "$BASE/Patient"
echo
fire_stop
