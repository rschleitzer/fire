# A line of tools/turns/queries.txt and a line of tools/turns/steps.txt,
# sent by hand as tools/measure.sh turns sends them, to the Scaly server
# alone. (The fire Book, Developer's Guide, "The Tests".)
. "$EXAMPLES/lib.sh"
fire_start
T="$FIRE_ROOT/tools/turns"

# the resources the questions are about: every file of linked/, named
# <Type>.<id>.json, is PUT under its id
for f in "$T"/linked/*.json; do
  name=$(basename "$f" .json); type=${name%%.*}; id=${name#*.}
  fire_curl -o /dev/null -X PUT -H 'Content-Type: application/fhir+json' --data-binary @"$f" "$BASE/$type/$id"
done

echo '== GET Patient?_id=p1,p2,nope'
fire_curl -o body -w '%{http_code} %{content_type}\n' -H 'Accept: application/fhir+json' "$BASE/Patient?_id=p1,p2,nope"
cat body; echo

echo '== AS text/html Patient/p1'
fire_curl -o body -w '%{http_code} %{content_type}\n' -H 'Accept: text/html' "$BASE/Patient/p1"
head -4 body

echo '== FILE /healthz'
fire_curl -o body -w '%{http_code} %{content_type}\n' "http://localhost:$FIRE_PORT/healthz"
cat body; echo

echo '== PUT Patient?identifier=urn:steps|zz{S}-cu steps/patient-cu.json'
sed 's/zz{S}/zzs/g' "$T/steps/patient-cu.json" > step.json
fire_curl -o body -w '%{http_code} %{content_type}\n' -H 'Accept: application/fhir+json' -X PUT \
  -H 'Content-Type: application/fhir+json' --data-binary @step.json "$BASE/Patient?identifier=urn:steps|zzs-cu"
cat body; echo
echo '== and what is compared of it'
sed -E 's/zz[sc]/zz?/g; s/[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}/<id>/g; s/[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:.]+(\\u002B|[+-])[0-9:]+/<time>/g' body; echo
fire_stop
