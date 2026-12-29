#!/bin/sh
# book/examples/install-starting/first-start.sh -- the first start of the
# server with SQLite: what it says, the first requests, its end, and a
# second start with the same file. Run by book/examples/run.sh.
# Needs sh, curl, grep, sed, and cat, tail, wc, tr.
. "$EXAMPLES/lib.sh"
ROOT="http://localhost:$FIRE_PORT"

echo "== the first start"
fire_start
cat fire.log

echo "== is it up, does the database answer"
fire_curl "$ROOT/healthz"; echo
fire_curl "$ROOT/readyz"; echo

echo "== the documentation"
fire_curl -o /dev/null -w '%{http_code} %{content_type}\n' "$ROOT/"
fire_curl "$ROOT/" | grep '<title>'

echo "== the capability statement"
fire_curl -o metadata.json -w '%{http_code} %{content_type}\n' "$BASE/metadata"
grep -o '"fhirVersion":"[^"]*"' metadata.json
grep -o '{"type":"[A-Za-z]*","interaction"' metadata.json | wc -l | tr -d ' '

echo "== a Patient is created"
cat > patient.json <<'END'
{"resourceType":"Patient","name":[{"family":"Chalmers","given":["Peter"]}],"birthDate":"1974-12-25"}
END
fire_curl -i -X POST -H 'Content-Type: application/fhir+json' -d @patient.json "$BASE/Patient" > created.txt
cat created.txt; echo
id=$(sed -n 's/.*"id":"\([^"]*\)".*/\1/p' created.txt)

echo "== and read"
fire_curl "$BASE/Patient/$id"; echo

echo "== and found"
fire_curl "$BASE/Patient?family=Chalmers"; echo

echo "== the end"
fire_stop
tail -n 1 fire.log

echo "== the second start"
: > fire.log
fire_start
cat fire.log
fire_curl "$BASE/Patient/$id"; echo
fire_stop
