# What the runtime answers with: the bytes of a body, the fields of a head,
# an error of a handler and one of the router, a file of the web root.
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'

echo '== a create: the head, and the body as it is stored'
fire_curl -i -H "$JSON" -d '{"resourceType":"Patient","name":[{"family":"O'"'"'Brien & Sons <+>","given":["Zo\u00eb"]}],"extension":[{"url":"http://example.org/x","valueDecimal":1.50}]}' "$BASE/Patient" > created.txt
cat created.txt; echo
ID=$(sed -n 's/.*"id":"\([^"]*\)".*/\1/p' created.txt)

echo '== the same resource as XML'
fire_curl -i -H 'Accept: application/fhir+xml' "$BASE/Patient/$ID"

echo '== a handler refuses: an OperationOutcome'
fire_curl -i "$BASE/Patient/nope"; echo
echo '== the same, _format decides alone'
fire_curl -H 'Accept: application/fhir+json' "$BASE/Patient/nope?_format=xml"

echo '== no route: the router answers, without a body'
fire_curl -i "$BASE/Nonsense/1"
echo '== a route, not this method'
fire_curl -i -X DELETE "$BASE/metadata"

echo '== a file of the web root'
fire_curl -I "http://localhost:$FIRE_PORT/css/fhir.css"
echo '== a path that leaves it, a name without an ending, a directory'
fire_curl -o /dev/null -w '%{http_code}\n' --path-as-is "http://localhost:$FIRE_PORT/css/../index.html"
fire_curl -o /dev/null -w '%{http_code}\n' "http://localhost:$FIRE_PORT/css"
fire_curl -o /dev/null -w '%{http_code}\n' "http://localhost:$FIRE_PORT/css/"
