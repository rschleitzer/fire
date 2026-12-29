# The conditional forms: create, update and delete by a search.
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'
LEVIN='{"resourceType":"Patient","identifier":[{"system":"urn:example:mrn","value":"12345"}],"name":[{"family":"Levin","given":["Henry"]}],"gender":"male"}'

echo '== conditional create: nothing matches'
fire_curl -i -H "$JSON" -H 'If-None-Exist: identifier=urn:example:mrn|12345' -d "$LEVIN" "$BASE/Patient"
echo
echo '== conditional create: one matches'
fire_curl -i -H "$JSON" -H 'If-None-Exist: identifier=urn:example:mrn|12345' -d "$LEVIN" "$BASE/Patient"
echo
echo '== conditional create: more than one matches'
fire_curl -o /dev/null -H "$JSON" -d '{"resourceType":"Patient","gender":"male"}' "$BASE/Patient"
fire_curl -i -H "$JSON" -H 'If-None-Exist: gender=male' -d "$LEVIN" "$BASE/Patient"
echo
echo '== conditional create: a parameter the type has not'
fire_curl -i -H "$JSON" -H 'If-None-Exist: nonsense=1' -d "$LEVIN" "$BASE/Patient"
echo

echo '== conditional update: one matches'
fire_curl -i -X PUT -H "$JSON" -d '{"resourceType":"Patient","identifier":[{"system":"urn:example:mrn","value":"12345"}],"name":[{"family":"Levin","given":["Henry","F."]}],"gender":"male"}' "$BASE/Patient?identifier=urn:example:mrn|12345"
echo
echo '== conditional update: one matches, and the resource names another id'
fire_curl -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"other","gender":"male"}' "$BASE/Patient?identifier=urn:example:mrn|12345" | sed "s/found ([^)]*)/found (<id>)/"
echo
echo '== conditional update: nothing matches, the resource names an id'
fire_curl -i -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"seven","identifier":[{"system":"urn:example:mrn","value":"77777"}],"gender":"female"}' "$BASE/Patient?identifier=urn:example:mrn|77777"
echo
echo '== conditional update: nothing matches, no id'
fire_curl -i -X PUT -H "$JSON" -d '{"resourceType":"Patient","identifier":[{"system":"urn:example:mrn","value":"99999"}],"gender":"female"}' "$BASE/Patient?identifier=urn:example:mrn|99999"
echo
echo '== conditional update: nothing matches, and a version is named'
fire_curl -i -X PUT -H "$JSON" -H 'If-Match: W/"2"' -d '{"resourceType":"Patient","gender":"female"}' "$BASE/Patient?identifier=urn:example:mrn|00000"
echo
echo '== conditional update: nothing matches, the resource names the id of another'
fire_curl -i -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"seven","gender":"female"}' "$BASE/Patient?identifier=urn:example:mrn|00000"
echo
echo '== conditional update: by a value nothing has'
fire_curl -i -X PUT -H "$JSON" -d '{"resourceType":"Patient","gender":"female"}' "$BASE/Patient?gender:not=unknown"
echo
echo '== conditional update: more than one matches'
fire_curl -i -X PUT -H "$JSON" -d "$LEVIN" "$BASE/Patient?gender=male"
echo
echo '== conditional update: no criteria'
fire_curl -X PUT -H "$JSON" -d "$LEVIN" "$BASE/Patient"
echo

echo '== conditional delete: everything that matches'
fire_curl -i -X DELETE "$BASE/Patient?gender=female"
fire_curl -i "$BASE/Patient/seven"
echo
echo '== conditional delete: nothing matches'
fire_curl -i -X DELETE "$BASE/Patient?gender=female"
echo '== conditional delete: no criteria'
fire_curl -X DELETE "$BASE/Patient"
echo
fire_stop
