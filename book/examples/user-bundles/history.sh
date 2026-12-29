#!/bin/sh
# The history of everything: /fire/_history.
. "$EXAMPLES/lib.sh"
fire_start
json='Content-Type: application/fhir+json'

fire_curl -o /dev/null -X PUT -H "$json" \
  --data '{"resourceType":"Practitioner","name":[{"family":"Gray"}]}' "$BASE/Practitioner/dr-gray"
fire_curl -o /dev/null -X PUT -H "$json" \
  --data '{"resourceType":"Patient","name":[{"family":"Brown"}]}' "$BASE/Patient/anna"
fire_curl -o /dev/null -X PUT -H "$json" \
  --data '{"resourceType":"Patient","name":[{"family":"Green"}]}' "$BASE/Patient/ben"
fire_curl -o /dev/null -X DELETE "$BASE/Patient/ben"

echo '== the two newest of everything'
fire_curl -i "$BASE/_history?_count=2"; echo
echo '== the next two'
fire_curl "$BASE/_history?_count=2&_offset=2"; echo
