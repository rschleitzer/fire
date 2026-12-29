#!/bin/bash
# tools/checks/limits.sh -- no request ends the server: a search with a
# great many alternatives of one parameter, or through a chain over a
# great many resources, is answered -- found, or refused with 400 -- and
# the process goes on.
. "$(dirname "$0")/lib.sh"
start_server

# n alternatives of a value, n0,n1,...
alternatives() { python3 -c "print(','.join('n%d' % i for i in range($1)))"; }
answered() { case "$1" in 200|400) echo answered ;; *) echo "$1" ;; esac; }

for n in 400 600 990 1100 2500; do
  v="$(alternatives $n)"
  is "$n alternatives of a string" answered "$(answered "$(status POST 'Patient/_search?_summary=count' --data "family=$v")")"
  is "$n alternatives of a token" answered "$(answered "$(status POST Patient/_search --data "identifier=$v")")"
  is "$n alternatives of a reference" answered "$(answered "$(status POST Patient/_search --data "general-practitioner=$v")")"
  is "$n alternatives of an id" answered "$(answered "$(status POST Patient/_search --data "_id=$v")")"
  holds "the server runs after $n alternatives" alive
  alive || break
done

# a chain over 1200 resources: every one of them matches, each is a
# reference the search of the type then asks for
if alive; then
  python3 - > "$WORK/many.json" <<'PY'
import json
entries = [{"resource": {"resourceType": "Practitioner", "id": "many%d" % i, "name": [{"family": "Crowd"}]},
            "request": {"method": "PUT", "url": "Practitioner/many%d" % i}} for i in range(1200)]
entries.append({"resource": {"resourceType": "Patient", "id": "led", "generalPractitioner": [{"reference": "Practitioner/many1199"}]},
                "request": {"method": "PUT", "url": "Patient/led"}})
print(json.dumps({"resourceType": "Bundle", "type": "batch", "entry": entries}))
PY
  is "1200 Practitioners and a Patient stored" 200 "$(status POST '' -H 'Content-Type: application/fhir+json' -H 'Expect:' --data-binary "@$WORK/many.json")"
  is "the Practitioners are there" 1200 "$(total 'Practitioner?family=Crowd&_summary=count')"
  code="$(status GET 'Patient?general-practitioner.family=Crowd')"
  is "a chain over 1200 resources" answered "$(answered "$code")"
  [ "$code" != 200 ] || is "and it finds the Patient" 1 "$(total 'Patient?general-practitioner.family=Crowd')"
  code="$(status GET 'Practitioner?_has:Patient:general-practitioner:_id=led&family=Crowd')"
  is "a reverse chain" answered "$(answered "$code")"
  holds "the server runs after the chains" alive
fi

# --- a conditional interaction never decides on a list that was cut: a
# chain or a reverse chain is resolved through at most ten thousand
# resources, and where more match, the interaction is refused -- a search
# goes on with the first ten thousand
if alive; then
  said() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["issue"][0]["diagnostics"])' "$WORK/body" 2> /dev/null; }
  json='Content-Type: application/fhir+json'
  put Organization/root '{"resourceType":"Organization","id":"root","name":"Root"}' > /dev/null
  stored=0
  for part in 0 1 2 3 4 5 6 7 8 9 10; do
    python3 - $part > "$WORK/legion.json" <<'PY'
import json, sys
part = int(sys.argv[1])
ids = range(part * 1000, min(part * 1000 + 1000, 10001))
entries = [{"resource": {"resourceType": "Organization", "id": "legion%d" % i, "name": "Legion",
                         "partOf": {"reference": "Organization/root"}},
            "request": {"method": "PUT", "url": "Organization/legion%d" % i}} for i in ids]
print(json.dumps({"resourceType": "Bundle", "type": "batch", "entry": entries}))
PY
    [ "$(status POST '' -H "$json" -H 'Expect:' --data-binary "@$WORK/legion.json")" != 200 ] || stored=$((stored + 1))
  done
  is "eleven Bundles stored" 11 "$stored"
  is "10001 Organizations of one name are there" 10001 "$(total 'Organization?name=Legion&_summary=count')"
  put Patient/kept '{"resourceType":"Patient","id":"kept","managingOrganization":{"reference":"Organization/legion10000"}}' > /dev/null
  patients="$(total 'Patient?_summary=count')"
  is "a search by a chain through them is answered" 200 "$(status GET 'Patient?organization.name=Legion')"
  is "DELETE by a chain through more than ten thousand is refused" 400 "$(status DELETE 'Patient?organization.name=Legion')"
  is "and says why" "Criterion 'organization.name' cannot be applied: more than 10000 resources match it" "$(said)"
  is "and deletes nobody" 200 "$(status GET Patient/kept)"
  is "POST If-None-Exist by such a chain is refused" 400 "$(status POST Patient -H "$json" -H 'If-None-Exist: organization.name=Legion' --data-binary '{"resourceType":"Patient","managingOrganization":{"reference":"Organization/legion10000"}}')"
  is "PUT by such a chain is refused" 400 "$(status PUT 'Patient?organization.name=Legion' -H "$json" --data-binary '{"resourceType":"Patient","managingOrganization":{"reference":"Organization/legion10000"}}')"
  is "and nobody was created" "$patients" "$(total 'Patient?_summary=count')"
  is "DELETE by a reverse chain through more than ten thousand is refused" 400 "$(status DELETE 'Organization?_has:Organization:partof:name=Legion')"
  is "and says why" "Criterion '_has:Organization:partof:name' cannot be applied: more than 10000 resources match it" "$(said)"
  is "and leaves the one they are part of" 200 "$(status GET Organization/root)"
  is "DELETE by a chain through fewer goes on" 204 "$(status DELETE 'Patient?organization.name=Root')"
  holds "the server runs after them" alive
fi
finish
