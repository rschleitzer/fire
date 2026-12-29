#!/bin/bash
# tools/checks/conditional.sh -- a conditional interaction finds what the
# search of its criteria finds and nothing else: the conditional delete,
# update and create, and the conditional create and the search inside a
# Bundle, resolve chains, reverse chains and composites as the search
# does; result parameters are no criteria; and a criterion the search
# cannot apply ends the interaction with 400 -- it is never passed over,
# for what is passed over stands for every resource of the type.
. "$(dirname "$0")/lib.sh"
start_server

json='Content-Type: application/fhir+json'
patients() { total 'Patient?_summary=count'; }

# four Patients, one of them led by an organization named Acme, one
# referred to by an Observation
seed() {
  put Organization/acme '{"resourceType":"Organization","id":"acme","name":"Acme"}' > /dev/null
  put Organization/other '{"resourceType":"Organization","id":"other","name":"Other"}' > /dev/null
  put Patient/p1 '{"resourceType":"Patient","id":"p1","name":[{"family":"One"}],"birthDate":"1970-01-01","managingOrganization":{"reference":"Organization/acme"}}' > /dev/null
  put Patient/p2 '{"resourceType":"Patient","id":"p2","name":[{"family":"Two"}],"birthDate":"1980-02-02","managingOrganization":{"reference":"Organization/other"}}' > /dev/null
  put Patient/p3 '{"resourceType":"Patient","id":"p3","name":[{"family":"Three"}],"birthDate":"1990-03-03"}' > /dev/null
  put Patient/p4 '{"resourceType":"Patient","id":"p4","name":[{"family":"Four"}]}' > /dev/null
  put Observation/o1 '{"resourceType":"Observation","id":"o1","status":"final","code":{"coding":[{"system":"http://loinc.org","code":"8480-6"}]},"subject":{"reference":"Patient/p3"},"valueQuantity":{"value":120,"unit":"mmHg","system":"http://unitsofmeasure.org","code":"mm[Hg]"}}' > /dev/null
  put Observation/o2 '{"resourceType":"Observation","id":"o2","status":"final","code":{"coding":[{"system":"http://loinc.org","code":"8480-6"}]},"subject":{"reference":"Patient/p3"},"valueQuantity":{"value":90,"unit":"mmHg","system":"http://unitsofmeasure.org","code":"mm[Hg]"}}' > /dev/null
  put Observation/o3 '{"resourceType":"Observation","id":"o3","status":"final","code":{"coding":[{"system":"http://loinc.org","code":"8462-4"}]},"subject":{"reference":"Patient/p3"},"valueQuantity":{"value":120,"unit":"mmHg","system":"http://unitsofmeasure.org","code":"mm[Hg]"}}' > /dev/null
}
seed
is "four Patients to begin with" 4 "$(patients)"

# --- the conditional delete: what is no criterion deletes nothing
refused() { # refused 'what' 'Type?query' -- 400, and every Patient still there
  is "DELETE $2 is refused" 400 "$(status DELETE "$2")"
  is "and deletes nothing ($1)" 4 "$(patients)"
}
refused "a result parameter alone" 'Patient?_count=1'
refused "result parameters alone" 'Patient?_sort=family&_count=5&_offset=0&_summary=count&_elements=name&_total=none&_format=json&_pretty=true'
refused "an include alone" 'Patient?_include=Patient:organization'
refused "a date that is no date" 'Patient?birthdate=nonsense'
refused "a date with a prefix there is none of" 'Patient?birthdate=xx1970-01-01'
refused "an empty value" 'Patient?family='
refused "an unknown parameter without a value" 'Patient?nonsense='
refused "an unknown parameter" 'Patient?nonsense=1'
refused "an unknown modifier" 'Patient?family:nonsense=One'
refused "a chain whose value is empty" 'Patient?organization.name='
refused "a chain to a parameter the target has not" 'Patient?organization.nonsense=1'
refused "a reverse chain that lacks a part" 'Patient?_has:Observation=1'
refused "a reverse chain of an unknown type" 'Patient?_has:Nonsense:subject:code=1'
refused "a reverse chain by an unknown reference" 'Patient?_has:Observation:nonsense:code=8480-6'
refused "a reverse chain to an unknown parameter" 'Patient?_has:Observation:subject:nonsense=1'
refused "a :not there is no case for" 'Patient?birthdate:not=1970-01-01'
refused "a :missing of an unknown parameter" 'Patient?nonsense:missing=true'
is "a refusal says which criterion" "Criterion 'birthdate' cannot be applied" "$(status DELETE 'Patient?birthdate=nonsense' > /dev/null; python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["issue"][0]["diagnostics"])' "$WORK/body")"
is "no criterion at all is refused in its own words" "Conditional delete requires search parameters" "$(status DELETE 'Patient?_count=1' > /dev/null; python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["issue"][0]["diagnostics"])' "$WORK/body")"
is "an Observation composite without its second part" 400 "$(status DELETE 'Observation?code-value-quantity=8480-6')"
is "deletes nothing" 3 "$(total 'Observation?_summary=count')"

# --- the conditional delete deletes what the search finds
is "the chain finds one" 1 "$(total 'Patient?organization.name=Acme')"
is "DELETE by a chain" 204 "$(status DELETE 'Patient?organization.name=Acme')"
is "deleted that one" 3 "$(patients)"
is "and it is p1" 410 "$(status GET Patient/p1)"
is "the reverse chain finds one" 1 "$(total 'Patient?_has:Observation:subject:code=8480-6')"
is "DELETE by a reverse chain that finds nothing" 204 "$(status DELETE 'Patient?_has:Observation:subject:code=nothing')"
is "deleted nothing" 3 "$(patients)"
is "the composite finds one" 1 "$(total 'Observation?code-value-quantity=8480-6$120')"
is "DELETE by a composite" 204 "$(status DELETE 'Observation?code-value-quantity=8480-6$120')"
is "deleted that one of three" 2 "$(total 'Observation?_summary=count')"
is "DELETE by a reverse chain and an _id that is another's" 204 "$(status DELETE 'Patient?_has:Observation:subject:code=8480-6&_id=p2')"
is "deleted nothing: both must hold" 3 "$(patients)"
is "DELETE by a criterion beside result parameters" 204 "$(status DELETE 'Patient?family=Two&_count=1&_sort=family&_format=json')"
is "deleted the one the criterion finds" 2 "$(patients)"
is "DELETE by a date" 204 "$(status DELETE 'Patient?birthdate=1990-03-03')"
is "deleted the one born then" 1 "$(patients)"
is "DELETE of several matches deletes them all (conditionalDelete: multiple)" 204 "$(put Patient/p5 '{"resourceType":"Patient","id":"p5","name":[{"family":"Four"}]}' > /dev/null; status DELETE 'Patient?family=Four')"
is "none is left" 0 "$(patients)"
is "the capability statement says multiple" multiple "$(curl -s "$BASE/metadata" | python3 -c 'import json,sys; r=json.load(sys.stdin)["rest"][0]["resource"]; print([x for x in r if x["type"]=="Patient"][0]["conditionalDelete"])')"

# --- the conditional update
start_server
seed
body='{"resourceType":"Patient","name":[{"family":"Changed"}]}'
is "PUT by a result parameter alone" 400 "$(put 'Patient?_count=1' "$body")"
is "PUT by a date that is no date" 400 "$(put 'Patient?birthdate=nonsense' "$body")"
is "PUT by an empty value" 400 "$(put 'Patient?family=' "$body")"
is "nothing was changed or created" 4 "$(patients)"
is "and nobody is called Changed" 0 "$(total 'Patient?family=Changed')"
is "PUT by a chain that finds one replaces it" 200 "$(put 'Patient?organization.name=Acme' "$body")"
is "it is p1 that changed" Changed "$(curl -s "$BASE/Patient/p1" | python3 -c 'import json,sys; print(json.load(sys.stdin)["name"][0]["family"])')"
is "PUT of a resource that says another id than its match's" 400 "$(put 'Patient?family=Changed' '{"resourceType":"Patient","id":"p2","name":[{"family":"Other"}]}')"
is "and p1 is as it was" Changed "$(curl -s "$BASE/Patient/p1" | python3 -c 'import json,sys; print(json.load(sys.stdin)["name"][0]["family"])')"
is "PUT of a resource that says its match's id" 200 "$(put 'Patient?family=Changed' '{"resourceType":"Patient","id":"p1","name":[{"family":"Changed"}]}')"
is "PUT by a criterion that finds several" 412 "$(put 'Patient?birthdate=ge1900-01-01' "$body")"
is "PUT by a reverse chain that finds none creates" 201 "$(put 'Patient?_has:Observation:subject:code=nothing' "$body")"
is "one more Patient" 5 "$(patients)"
is "PUT without a match under an id no PUT takes" 400 "$(put 'Patient?family=Nobody' '{"resourceType":"Patient","id":"bad_id!","name":[{"family":"Nobody"}]}')"

# --- the conditional create
start_server
seed
create() { status POST Patient -H "$json" -H "If-None-Exist: $1" --data-binary '{"resourceType":"Patient","name":[{"family":"Made"}]}'; }
is "POST If-None-Exist a result parameter alone" 400 "$(create '_count=1')"
is "POST If-None-Exist a date that is no date" 400 "$(create 'birthdate=nonsense')"
is "POST If-None-Exist a chain to an unknown parameter" 400 "$(create 'organization.nonsense=1')"
is "nothing was created" 4 "$(patients)"
is "POST If-None-Exist a chain that finds one answers it" 200 "$(create 'organization.name=Acme')"
is "it is p1" p1 "$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["id"])' "$WORK/body")"
is "and nothing was created" 4 "$(patients)"
is "POST If-None-Exist without a value" 400 "$(status POST Patient -H "$json" -H 'If-None-Exist;' --data-binary '{"resourceType":"Patient","name":[{"family":"Made"}]}')"
is "still nothing was created" 4 "$(patients)"
is "POST If-None-Exist a chain that finds none creates" 201 "$(create 'organization.name=Nobody')"
is "POST If-None-Exist criteria that find several" 412 "$(create 'birthdate=ge1900-01-01')"
is "one was created in all" 5 "$(patients)"

# --- inside a Bundle
entry_status() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["entry"][int(sys.argv[2])]["response"]["status"])' "$WORK/body" "$1"; }
entry_total() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["entry"][int(sys.argv[2])]["resource"]["total"])' "$WORK/body" "$1"; }
bundle() { status POST '' -H "$json" --data-binary "$1" > /dev/null; }
bundle '{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"GET","url":"Patient?organization.name=Acme"}},
 {"request":{"method":"GET","url":"Patient?_has:Observation:subject:code=8480-6"}},
 {"request":{"method":"GET","url":"Observation?code-value-quantity=8480-6$120"}},
 {"request":{"method":"POST","url":"Patient","ifNoneExist":"organization.name=Acme"},"resource":{"resourceType":"Patient","name":[{"family":"Batch"}]}},
 {"request":{"method":"POST","url":"Patient","ifNoneExist":"_count=1"},"resource":{"resourceType":"Patient","name":[{"family":"Batch"}]}},
 {"request":{"method":"POST","url":"Patient","ifNoneExist":"birthdate=nonsense"},"resource":{"resourceType":"Patient","name":[{"family":"Batch"}]}}]}'
is "a search by a chain in a batch finds one" 1 "$(entry_total 0)"
is "a search by a reverse chain in a batch finds one" 1 "$(entry_total 1)"
is "a search by a composite in a batch finds one" 1 "$(entry_total 2)"
is "ifNoneExist by a chain that finds one answers it" 200 "$(entry_status 3)"
is "ifNoneExist a result parameter alone" 400 "$(entry_status 4)"
is "ifNoneExist a date that is no date" 400 "$(entry_status 5)"
is "the batch created nobody" 0 "$(total 'Patient?family=Batch')"
bundle '{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"POST","url":"Patient","ifNoneExist":5},"resource":{"resourceType":"Patient","name":[{"family":"Batch"}]}},
 {"request":{"method":"POST","url":"Patient","ifNoneExist":""},"resource":{"resourceType":"Patient","name":[{"family":"Batch"}]}}]}'
is "ifNoneExist that is no string" 400 "$(entry_status 0)"
is "ifNoneExist that is empty" 400 "$(entry_status 1)"
is "and again nobody was created" 0 "$(total 'Patient?family=Batch')"
bundle '{"resourceType":"Bundle","type":"transaction","entry":[
 {"request":{"method":"PUT","url":"Organization/tx"},"resource":{"resourceType":"Organization","id":"tx","name":"Within"}},
 {"request":{"method":"PUT","url":"Patient/tx"},"resource":{"resourceType":"Patient","id":"tx","managingOrganization":{"reference":"Organization/tx"}}},
 {"request":{"method":"GET","url":"Patient?organization.name=Within"}}]}'
is "a chain in a transaction sees what the transaction wrote" 1 "$(entry_total 2)"

# --- a name that is not ASCII: the criterion finds it, and its negation
# keeps it (SQLite lowers the letters of ASCII alone, and the value is
# lowered as the column is)
start_server
seed
put Patient/u1 '{"resourceType":"Patient","id":"u1","name":[{"family":"\u00d6zt\u00fcrk"}]}' > /dev/null
is "a search finds a name that begins beyond ASCII" 1 "$(total 'Patient?family=%C3%96zt%C3%BCrk')"
is "POST If-None-Exist finds it and creates nobody" 200 "$(status POST Patient -H "$json" -H 'If-None-Exist: family=%C3%96zt%C3%BCrk' --data-binary '{"resourceType":"Patient","name":[{"family":"Made"}]}')"
is "DELETE by a name that is not that one" 204 "$(status DELETE 'Patient?family:not=%C3%96zt%C3%BCrk')"
is "leaves the one of that name" 200 "$(status GET Patient/u1)"
is "and nobody else" 1 "$(patients)"

# --- a capital beyond those this program would lower itself: the pattern
# is lowered by the database, with the function that lowers the column
start_server
put Patient/s1 '{"resourceType":"Patient","id":"s1","name":[{"family":"\u0218tefan"}]}' > /dev/null
put Patient/s2 '{"resourceType":"Patient","id":"s2","name":[{"family":"Other"}]}' > /dev/null
is "a search finds a name with such a capital as it is written" 1 "$(total 'Patient?family=%C8%98tefan')"
is "POST If-None-Exist finds it and creates nobody" 200 "$(status POST Patient -H "$json" -H 'If-None-Exist: family=%C8%98tefan' --data-binary '{"resourceType":"Patient","name":[{"family":"Made"}]}')"
is "DELETE by a name that is not that one" 204 "$(status DELETE 'Patient?family:not=%C8%98tefan')"
is "leaves the one of that name" 200 "$(status GET Patient/s1)"
is "and nobody else" 1 "$(patients)"

# --- a reverse chain takes a reference for what it names: one id (a comma
# in it would name two, and is refused), of this server
start_server
seed
put Observation/x1 '{"resourceType":"Observation","id":"x1","status":"final","code":{"coding":[{"code":"x1"}]},"subject":{"reference":"Patient/p1,p2"}}' > /dev/null
put Observation/x2 '{"resourceType":"Observation","id":"x2","status":"final","code":{"coding":[{"code":"x2"}]},"subject":{"reference":"http://other.example/fhir/Patient/p4"}}' > /dev/null
put Observation/x3 '{"resourceType":"Observation","id":"x3","status":"final","code":{"coding":[{"code":"x3"}]},"subject":{"reference":"Patient/p2/_history/1"}}' > /dev/null
is "DELETE by a reverse chain over a reference with a comma is refused" 400 "$(status DELETE 'Patient?_has:Observation:subject:code=x1')"
is "and deletes nobody" 4 "$(patients)"
is "DELETE by a reverse chain over a reference to another server" 204 "$(status DELETE 'Patient?_has:Observation:subject:code=x2')"
is "deletes nobody either" 4 "$(patients)"
is "a search by the reference with a comma finds nobody" 0 "$(total 'Patient?_has:Observation:subject:code=x1')"
is "DELETE by a reverse chain over a reference to a version" 204 "$(status DELETE 'Patient?_has:Observation:subject:code=x3')"
is "deletes the one it names" 410 "$(status GET Patient/p2)"
is "and nobody else" 3 "$(patients)"
put Observation/x4 '{"resourceType":"Observation","id":"x4","status":"final","code":{"coding":[{"code":"x4"}]},"subject":{"reference":"Patient/ p4"}}' > /dev/null
is "DELETE by a reverse chain over a reference with a blank before its id is refused" 400 "$(status DELETE 'Patient?_has:Observation:subject:code=x4')"
is "and deletes nobody" 3 "$(patients)"
is "a search by it finds nobody" 0 "$(total 'Patient?_has:Observation:subject:code=x4')"

# --- a search takes _format and _pretty for what they are, and a page
# before the first is the first
is "a search with _format" 200 "$(status GET 'Patient?family=One&_format=json')"
is "a search with _pretty" 200 "$(status GET 'Patient?family=One&_pretty=true')"
is "a search from before the first" 200 "$(status GET 'Patient?_offset=-1')"
# a search goes on passing over a filter that was not set
is "a search with an empty value" 200 "$(status GET 'Patient?family=')"
finish
