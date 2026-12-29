# The criteria of a conditional interaction. It finds what the search of
# its criteria finds, chains among them; the parameters that shape an
# answer are no criteria; a criterion that cannot be applied, which a
# search passes over, ends it with 400 and nothing is deleted.
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'

fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"born1","birthDate":"1974-12-25"}' "$BASE/Patient/born1"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"born2","birthDate":"1980-01-02"}' "$BASE/Patient/born2"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"undated","name":[{"family":"Windsor"}]}' "$BASE/Patient/undated"

echo '== a date that is no date, as a search'
fire_curl "$BASE/Patient?birthdate=nonsense&_summary=count"
echo
echo '== the same criterion in a conditional delete'
fire_curl -i -X DELETE "$BASE/Patient?birthdate=nonsense"
echo
echo '== an empty value'
fire_curl -X DELETE "$BASE/Patient?identifier="
echo
echo '== a parameter that shapes the answer, and no criterion'
fire_curl -X DELETE "$BASE/Patient?_count=1"
echo
echo '== what is left'
fire_curl "$BASE/Patient?_summary=count"
echo

fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Observation","id":"obs1","status":"final","code":{"text":"weight"},"subject":{"reference":"Patient/undated"}}' "$BASE/Observation/obs1"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Observation","id":"obs2","status":"final","code":{"text":"height"},"subject":{"reference":"Patient/undated"}}' "$BASE/Observation/obs2"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Observation","id":"obs3","status":"final","code":{"text":"pulse"}}' "$BASE/Observation/obs3"

echo '== a chained criterion that finds two of three, as a search'
fire_curl "$BASE/Observation?subject.name=Windsor&_summary=count"
echo
echo '== a chained criterion that finds nothing, in a conditional delete'
fire_curl -i -X DELETE "$BASE/Observation?subject.name=Nobody"
fire_curl "$BASE/Observation?_summary=count"
echo
echo '== the one that finds two, with _count=1 beside it'
fire_curl -i -X DELETE "$BASE/Observation?subject.name=Windsor&_count=1"
echo '== what is left'
fire_curl "$BASE/Observation?_summary=count"
echo
fire_curl -i "$BASE/Observation/obs3" | head -1
fire_stop
