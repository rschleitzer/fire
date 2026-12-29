#!/bin/bash
# tools/checks/writes.sh -- a write stores the resource its address names:
# a version taken in (PUT Type/_history/id) and a PUT inside a Bundle are
# of the address's type and under its id; and the rollback of a resource's
# only version is refused, for it would leave nothing that says the
# resource was ever there.
. "$(dirname "$0")/lib.sh"
start_server

json='Content-Type: application/fhir+json'
diagnostics() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["issue"][0]["diagnostics"])' "$WORK/body"; }

# --- a version taken in
is "an Observation taken in as a Patient" 400 "$(put Patient/_history/x1 '{"resourceType":"Observation","id":"x1","status":"final","code":{"text":"c"}}')"
is "says so" "Resource type mismatch: expected Patient, got Observation" "$(diagnostics)"
is "and is no Patient" 404 "$(status GET Patient/x1)"
is "a version without a type" 400 "$(put Patient/_history/x1 '{"id":"x1"}')"
is "says so" "Missing required field: resourceType" "$(diagnostics)"
is "a version under another id than its own" 400 "$(put Patient/_history/x1 '{"resourceType":"Patient","id":"x2"}')"
is "says so" "Resource ID in body (x2) does not match URL ID (x1)" "$(diagnostics)"
is "a version under an id no PUT takes" 400 "$(put 'Patient/_history/bad_id!' '{"resourceType":"Patient"}')"
is "nothing was taken in" 0 "$(total 'Patient?_summary=count')"
# what is taken in is not validated: a version an older model wrote stays
# importable (gender is none of the codes; a plain PUT refuses it)
is "a plain PUT refuses an unknown code" 400 "$(put Patient/x1 '{"resourceType":"Patient","id":"x1","gender":"m"}')"
is "a version of the address's type and id is taken in, unvalidated" 200 "$(put Patient/_history/x1 '{"resourceType":"Patient","id":"x1","gender":"m"}')"
is "and is there" 200 "$(status GET Patient/x1)"
is "a version that names no id is taken in under the address's" 200 "$(put Patient/_history/x3 '{"resourceType":"Patient"}')"
is "and is there" 200 "$(status GET Patient/x3)"

# --- a PUT inside a batch and inside a transaction
entry_status() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["entry"][int(sys.argv[2])]["response"]["status"])' "$WORK/body" "$1"; }
entry_says() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["entry"][int(sys.argv[2])]["resource"]["issue"][0]["diagnostics"])' "$WORK/body" "$1"; }
status POST '' -H "$json" --data-binary '{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"PUT","url":"Patient/b1"},"resource":{"resourceType":"Observation","id":"b1","status":"final","code":{"text":"c"}}},
 {"request":{"method":"PUT","url":"Patient/b2"},"resource":{"resourceType":"Patient","id":"other"}},
 {"request":{"method":"PUT","url":"Patient/b3"},"resource":{"id":"b3"}},
 {"request":{"method":"PUT","url":"Patient/b4"},"resource":{"resourceType":"Patient","id":"b4"}},
 {"request":{"method":"PUT","url":"Patient/b5"},"resource":{"resourceType":"Patient"}}]}' > /dev/null
is "a batch PUT of another type" 400 "$(entry_status 0)"
is "says so" "Resource type mismatch: expected Patient, got Observation" "$(entry_says 0)"
is "a batch PUT under another id than its own" 400 "$(entry_status 1)"
is "says so" "Resource ID in body (other) does not match URL ID (b2)" "$(entry_says 1)"
is "a batch PUT without a type" 400 "$(entry_status 2)"
is "says so" "Missing resourceType" "$(entry_says 2)"
is "a batch PUT of the address's type and id" 201 "$(entry_status 3)"
is "a batch PUT that names no id" 201 "$(entry_status 4)"
is "no Observation was stored as a Patient" 404 "$(status GET Patient/b1)"
# an id a PUT does not take is none a Bundle lays a resource under: the
# chains join ids with commas, and no id is "nothing matches"
status POST '' -H "$json" --data-binary '{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"PUT","url":"Patient/__no_match__"},"resource":{"resourceType":"Patient"}},
 {"request":{"method":"PUT","url":"Patient/p1,p2"},"resource":{"resourceType":"Patient"}},
 {"request":{"method":"PUT","url":"Patient/"},"resource":{"resourceType":"Patient"}}]}' > /dev/null
is "a batch PUT under an id with an underscore" 400 "$(entry_status 0)"
is "says so" "Invalid resource ID format" "$(entry_says 0)"
is "a batch PUT under an id with a comma" 400 "$(entry_status 1)"
is "a batch PUT under no id" 400 "$(entry_status 2)"
# an entry names a type or a resource: more behind the id is not passed over
status PUT Patient/b9 -H "$json" --data-binary '{"resourceType":"Patient","id":"b9","name":[{"family":"Kept"}]}' > /dev/null
status POST '' -H "$json" --data-binary '{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"DELETE","url":"Patient/b9/_history/1"}},
 {"request":{"method":"PUT","url":"Patient/b9/x"},"resource":{"resourceType":"Patient","name":[{"family":"Replaced"}]}},
 {"request":{"method":"GET","url":"Patient/b9/_history"}}]}' > /dev/null
is "a batch DELETE of one version" 400 "$(entry_status 0)"
is "says so" "Invalid request URL: Patient/b9/_history/1" "$(entry_says 0)"
is "a batch PUT with more behind the id" 400 "$(entry_status 1)"
is "a batch GET with more behind the id" 400 "$(entry_status 2)"
is "the resource is there and as it was" Kept "$(curl -s "$BASE/Patient/b9" | python3 -c 'import json,sys; print(json.load(sys.stdin)["name"][0]["family"])')"
is "nothing under the other id" 404 "$(status GET Patient/other)"
is "a transaction with a PUT of another type is refused" 400 "$(status POST '' -H "$json" --data-binary '{"resourceType":"Bundle","type":"transaction","entry":[
 {"request":{"method":"PUT","url":"Patient/t0"},"resource":{"resourceType":"Patient","id":"t0"}},
 {"request":{"method":"PUT","url":"Patient/t1"},"resource":{"resourceType":"Observation","id":"t1","status":"final","code":{"text":"c"}}}]}')"
is "and wrote nothing" 404 "$(status GET Patient/t0)"

# --- the rollback
put Patient/r1 '{"resourceType":"Patient","id":"r1","name":[{"family":"First"}]}' > /dev/null
is "the rollback of an only version" 409 "$(status POST Patient/r1/_rollback/1)"
is "says so" "Patient/r1 has no earlier version to roll back to" "$(diagnostics)"
is "and the resource is there" 200 "$(status GET Patient/r1)"
is "with its history" 200 "$(status GET Patient/r1/_history)"
put Patient/r1 '{"resourceType":"Patient","id":"r1","name":[{"family":"Second"}]}' > /dev/null
is "the rollback of a second version" 200 "$(status POST Patient/r1/_rollback/2)"
is "brings the first back" First "$(curl -s "$BASE/Patient/r1" | python3 -c 'import json,sys; print(json.load(sys.stdin)["name"][0]["family"])')"
is "which is the only one again" 409 "$(status POST Patient/r1/_rollback/1)"
is "a rollback of a version that is not the current one" 404 "$(status POST Patient/r1/_rollback/7)"
finish
