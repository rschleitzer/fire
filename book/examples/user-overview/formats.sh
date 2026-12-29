# The forms of an answer: JSON, XML, a page of HTML.
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'

fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"px","extension":[{"url":"http://example.org/ext","valueString":"a < b"}],"name":[{"id":"n1","family":"Chalmers"}],"birthDate":"1974-12-25","contained":[{"resourceType":"Organization","id":"o1","name":"Org"}]}' "$BASE/Patient/px"

echo '== JSON'
fire_curl -i "$BASE/Patient/px"
echo
echo '== XML, by the Accept field'
fire_curl -i -H 'Accept: application/fhir+xml' "$BASE/Patient/px"
echo '== XML, by _format'
fire_curl -I "$BASE/Patient/px?_format=xml" | grep '^Content-Type'
echo '== _format decides, not the Accept field'
fire_curl -I -H 'Accept: application/fhir+xml' "$BASE/Patient/px?_format=json" | grep '^Content-Type'
echo '== a media type in _format: the plus sign as %2B'
fire_curl -I "$BASE/Patient/px?_format=application/fhir%2Bxml" | grep '^Content-Type'
fire_curl -I "$BASE/Patient/px?_format=application/fhir+xml" | grep '^Content-Type'
echo '== a page of HTML'
fire_curl -i -H 'Accept: text/html' "$BASE/Patient/px"
echo
echo '== an error in XML'
fire_curl -i -H 'Accept: application/fhir+xml' "$BASE/Patient/nobody"
echo '== a Bundle in XML'
fire_curl "$BASE/Patient?_id=px&_format=xml"
echo '== a Binary as its bytes'
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Binary","id":"note","contentType":"text/plain","data":"aGVsbG8="}' "$BASE/Binary/note"
fire_curl -i "$BASE/Binary/note"
echo
fire_stop
