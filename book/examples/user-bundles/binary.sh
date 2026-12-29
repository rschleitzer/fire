#!/bin/sh
# A Binary stored as a FHIR resource and read both ways: as its bytes, and
# as the resource.
. "$EXAMPLES/lib.sh"
fire_start
json='Content-Type: application/fhir+json'

echo '== stored: the resource, its data in base64'
fire_curl -i -X PUT -H "$json" \
  --data '{"resourceType":"Binary","contentType":"text/plain",
           "data":"SGVsbG8sIGZpcmUhCg=="}' \
  "$BASE/Binary/hello"; echo
echo '== read: the bytes'
fire_curl -i "$BASE/Binary/hello"
echo '== read with an Accept field that says fhir: the resource'
fire_curl -i -H 'Accept: application/fhir+json' "$BASE/Binary/hello"; echo
echo '== read with _format=xml: the resource'
fire_curl "$BASE/Binary/hello?_format=xml"; echo
echo '== read with Accept: application/json: the bytes'
fire_curl -H 'Accept: application/json' "$BASE/Binary/hello"
echo '== the bytes themselves are not taken'
fire_curl -i -X POST -H 'Content-Type: text/plain' --data 'Hello, fire!' "$BASE/Binary"; echo
