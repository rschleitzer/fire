# The requests the bundle page and the resource page send for their
# buttons and links, sent with curl as the scripts send them. (The fire
# Book, User's Guide, "The Pages the Server Serves".)
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'
# (the two fields every request of a button has)
PAGE='Content-Type: application/json'
FHIR='Accept: application/fhir+json'
# (what a browser asks with when a link is followed)
HTML='Accept: text/html'
json() { sed -n "s/.*<div id='json'><!--\(.*\)--><\/div>.*/\1/p"; }
total() { fire_curl "$BASE/$1" | sed -n 's/.*"total":\([0-9]*\).*/\1/p'; }
make() {
  fire_curl -H "$JSON" -d '{"resourceType":"Patient","name":[{"family":"'"$1"'"}]}' "$BASE/Patient" |
    sed -n 's/.*"id":"\([^"]*\)".*/\1/p'
}
a="$(make Chalmers)"
fire_curl -o /dev/null -H "$JSON" -d '{"resourceType":"Observation","status":"final","code":{"text":"weight"},"subject":{"reference":"Patient/'"$a"'"}}' "$BASE/Observation"

echo '== the name a reference is shown with'
fire_curl "$BASE/Patient/\$autocomplete?_id=$a&_autocomplete=name"
echo
echo '== the resources that refer to this one'
fire_curl -H "$HTML" "$BASE/Observation?subject=Patient/$a&_sort=-_lastUpdated\
&_count=100&_elements=id,meta,status,code,effective,subject,device" |
  json | sed 's/.*\("total":[0-9]*\).*\("meta":{[^}]*}]}\).*/\1 ... \2/'
echo '== Save'
fire_curl -i -X PUT -H "$PAGE" -H "$FHIR" -H 'If-Match: W/"1"' "$BASE/Patient/$a" -d \
  '{"resourceType":"Patient","id":"'"$a"'","gender":"male"}' |
  sed -n '1p;/^ETag/p;/^Content-Type/p'
echo '== Save, from a page opened before the last change'
fire_curl -i -X PUT -H "$PAGE" -H "$FHIR" -H 'If-Match: W/"1"' "$BASE/Patient/$a" -d \
  '{"resourceType":"Patient","id":"'"$a"'","gender":"female"}' | sed -n '1p;$p'
echo
echo '== Save, refused'
fire_curl -X PUT -H "$PAGE" -H "$FHIR" -H 'If-Match: W/"2"' "$BASE/Patient/$a" -d \
  '{"resourceType":"Patient","id":"'"$a"'","birthDate":"yesterday"}'
echo
echo '== Save without an id'
fire_curl -i -H "$PAGE" -H "$FHIR" -d '{"resourceType":"Patient","name":[{"family":"Levin"}]}' "$BASE/Patient" > made
sed -n '1p;/^Location/p' made
b="$(sed -n 's/.*"id":"\([^"]*\)".*/\1/p' made)"
echo '== Rollback'
fire_curl -i -X POST -H "$PAGE" -H "$FHIR" "$BASE/Patient/$a/_rollback/2" |
  sed -n '1p;/^ETag/p'
echo '== Rollback of a version that is not the current one'
fire_curl -i -X POST -H "$PAGE" -H "$FHIR" "$BASE/Patient/$a/_rollback/2" | sed -n '1p;$p'
echo
echo '== Rollback of the only version'
fire_curl -i -X POST -H "$PAGE" -H "$FHIR" "$BASE/Patient/$a/_rollback/1" | sed -n '1p;$p'
echo
fire_curl -i "$BASE/Patient/$a" | sed -n 1p

c="$(make Smith)"
echo '== Delete selected'
echo "Patients: $(total Patient)"
fire_curl -i -X DELETE -H "$PAGE" -H "$FHIR" -d '' "$BASE/Patient?_id=$b,$c" |
  sed -n 1p
echo "Patients: $(total Patient)"
make One > /dev/null; make Two > /dev/null
echo '== Delete all, on a page without a criterion'
echo "Patients: $(total Patient)"
fire_curl -i -X DELETE -H "$PAGE" -H "$FHIR" -d '' "$BASE/Patient?_sort=-_lastUpdated" |
  sed -n '1p;$p'
echo
echo '== Delete all, on a page with a criterion that says nothing'
fire_curl -i -X DELETE -H "$PAGE" -H "$FHIR" -d '' "$BASE/Patient?family=" |
  sed -n '1p;$p'
echo
echo "Patients: $(total Patient)"
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Organization","name":"Acme"}' "$BASE/Organization/acme"
for name in Four Five; do
  fire_curl -o /dev/null -H "$JSON" -d '{"resourceType":"Patient","name":[{"family":"'$name'"}],"managingOrganization":{"reference":"Organization/acme"}}' "$BASE/Patient"
done
echo '== Delete all, on the first page of a search'
echo "Patients: $(total Patient), of them found by the search: $(total 'Patient?organization.name=Acme')"
fire_curl -i -X DELETE -H "$PAGE" -H "$FHIR" -d '' "$BASE/Patient?organization.name=Acme&_count=1" |
  sed -n 1p
echo "Patients: $(total Patient)"
echo '== the history of a resource that was deleted'
fire_curl -o /dev/null -X DELETE "$BASE/Patient/$a"
fire_curl -H "$HTML" "$BASE/Patient/$a/_history" | json | sed 's/.*"entry":\[\({[^}]*},"response":{[^}]*}}\).*/\1 .../'
fire_stop
