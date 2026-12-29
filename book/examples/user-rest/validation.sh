# What the server refuses to store, and how it says so.
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'

echo '== a code the binding has not'
fire_curl -i -H "$JSON" -d '{"resourceType":"Patient","gender":"m"}' "$BASE/Patient"
echo
echo '== every rule that is broken'
fire_curl -H "$JSON" -d '{"resourceType":"Patient","gender":"m","birthDate":"1974-13-45","deceasedBoolean":true,"deceasedDateTime":"2020"}' "$BASE/Patient"
echo
echo '== members that must be there'
fire_curl -H "$JSON" -d '{"resourceType":"Observation"}' "$BASE/Observation"
echo
echo '== a value of the wrong kind'
fire_curl -H "$JSON" -d '{"resourceType":"Patient","birthDate":19741225}' "$BASE/Patient"
echo
fire_curl -H "$JSON" -d '{"resourceType":"Patient","name":{"family":"Chalmers"}}' "$BASE/Patient"
echo
fire_curl -H "$JSON" -d '{"resourceType":"Patient","active":"yes"}' "$BASE/Patient"
echo
echo '== no JSON, no object, no type, another type'
fire_curl -H "$JSON" -d '{"resourceType":"Patient"' "$BASE/Patient"
echo
fire_curl -H 'Content-Type: application/fhir+xml' -d '<Patient xmlns="http://hl7.org/fhir"><gender value="male"/></Patient>' "$BASE/Patient"
echo
fire_curl -H "$JSON" -d '{"gender":"male"}' "$BASE/Patient"
echo
fire_curl -H "$JSON" -d '{"resourceType":"Observation","status":"final","code":{"text":"x"}}' "$BASE/Patient"
echo
echo '== a member the type does not have is stored'
fire_curl -H "$JSON" -d '{"resourceType":"Patient","nonsense":"kept","name":[{"family":"Chalmers","more":1}]}' "$BASE/Patient"
echo
fire_stop
