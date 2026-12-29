#!/bin/bash
# tools/checks/small.sh -- what a request is at fault for is answered with
# 400 and by name, not with 500 or 503; the links of a Bundle lead where
# they say; a value of a search stands for itself; and a write that asks
# for a version, or that takes a resource its type, is not carried out.
. "$(dirname "$0")/lib.sh"
start_server

json='Content-Type: application/fhir+json'
patch='Content-Type: application/json-patch+json'
form='Content-Type: application/x-www-form-urlencoded'
body() { cat "$WORK/body"; }
says() { grep -qF -- "$1" "$WORK/body"; }           # says 'text' -- the last answer holds it
says_not() { ! grep -qF -- "$1" "$WORK/body"; }
field() { grep -i "^$1:" "$WORK/head" | tr -d '\r' | sed 's/^[^:]*: *//'; }
link() { python3 -c 'import json,sys; print(next((l["url"] for l in json.load(open(sys.argv[1]))["link"] if l["relation"] == sys.argv[2]), "none"))' "$WORK/body" "$1"; }
entries() { python3 -c 'import json,sys; print(len(json.load(open(sys.argv[1])).get("entry", [])))' "$WORK/body"; }

put Patient/p1 '{"resourceType":"Patient","id":"p1","active":true,"gender":"male","name":[{"family":"Under_score"}],"identifier":[{"system":"urn:a","value":"v1"}]}' > /dev/null
put Patient/p2 '{"resourceType":"Patient","id":"p2","gender":"female","name":[{"family":"UnderXscore"}],"identifier":[{"system":"urn:a","value":"v2"}]}' > /dev/null
put Patient/p3 '{"resourceType":"Patient","id":"p3","name":[{"family":"100% [a-z] \\ x"}]}' > /dev/null
put Observation/o1 '{"resourceType":"Observation","id":"o1","status":"final","code":{"text":"x"},"subject":{"reference":"Patient/p1"}}' > /dev/null

# --- the request is at fault
is "a boolean that is none" 400 "$(status GET 'Patient?active=yes')"
holds "says so" says "boolean search parameter"
is "one of several" 400 "$(status GET 'Patient?active=true,yes')"
is "with :not" 400 "$(status GET 'Patient?active:not=yes')"
is "a boolean in any case" 1 "$(total 'Patient?active=TRUE')"
is "a filter that is not set" 3 "$(total 'Patient?active=')"
is "a _revinclude by an unknown parameter" 400 "$(status GET 'Patient?_id=p1&_revinclude=Observation:nonsense')"
holds "names it" says 'Unknown search parameter: nonsense'
is "a _revinclude by *" 400 "$(status GET 'Patient?_id=p1&_revinclude=Observation:*')"
is "a _revinclude" 200 "$(status GET 'Patient?_id=p1&_revinclude=Observation:subject')"
is "and both resources" 2 "$(entries)"

# --- the pages of a history: a number below 0 is 0, as in a search
for path in Patient/p1/_history Patient/_history _history; do
  is "$path of -1" 200 "$(status GET "$path?_count=-1")"
  is "$path of -1 has no entry" 0 "$(entries)"
  is "$path of -1 has no next page" none "$(link next)"
  is "$path from -5" 200 "$(status GET "$path?_offset=-5&_count=1")"
  is "$path from -5 is the first page" 1 "$(entries)"
done
is "the history of a resource, none of it asked for" 200 "$(status GET 'Patient/p1/_history?_count=0')"
is "and behind its end" 200 "$(status GET 'Patient/p1/_history?_offset=9')"
is "the history of none" 404 "$(status GET 'Patient/nobody/_history?_count=0')"
status GET '_history?_count=1' > /dev/null
is "the system's history says its own address" "$BASE/_history?_count=1" "$(link self)"

# --- search tables
is "a search table of no parameter" 400 "$(status POST /admin/createsearch/Patient/nonsense)"
is "one of no parameter dropped" 400 "$(status POST /admin/dropsearch/Patient/nonsense)"
is "one of a column dropped" 400 "$(status POST /admin/dropsearch/Patient/gender)"
is "one there is already" 409 "$(status POST /admin/createsearch/Patient/family)"
is "and it finds what it found" 1 "$(total 'Patient?family=underx')"
is "dropped" 200 "$(status POST /admin/dropsearch/Patient/family)"
is "made anew" 200 "$(status POST /admin/createsearch/Patient/family)"
is "and it finds again" 1 "$(total 'Patient?family=underx')"

# --- autocomplete
is "a bar alone" 200 "$(status GET 'Patient/$autocomplete?identifier=|')"
is "is every value" '["v1","v2"]' "$(body)"
is "an offset without a count" 200 "$(status GET 'Patient/$autocomplete?identifier=v&_offset=1')"
is "is what follows" '["v2"]' "$(body)"
is "an offset below 0" 200 "$(status GET 'Patient/$autocomplete?identifier=v&_offset=-1&_count=1')"
is "is the beginning" '["v1"]' "$(body)"

# --- the links of a search
for query in '_count=0' '_summary=count' '_count=0&_offset=2'; do
  status GET "Patient?$query" > /dev/null
  is "no next page behind $query" none "$(link next)"
  is "no page before $query" none "$(link previous)"
done
is "a search by a form" 200 "$(status POST 'Patient/_search?_count=1' -H "$form" --data 'family=under&_sort=family')"
is "names what it searched for" "$BASE/Patient?family=under&_sort=family&_count=1" "$(link self)"
next="$(link next)"
is "leads on" "$BASE/Patient?family=under&_sort=family&_count=1&_offset=1" "$next"
curl -s -g -o "$WORK/body" "$next"
is "to the second of two" none "$(link next)"
holds "that the form finds" says '"UnderXscore"'

# --- a value stands for itself
is "an underscore" 1 "$(total 'Patient?family=under_')"
is "one within" 1 "$(total 'Patient?family:contains=_')"
is "a percent sign" 0 "$(total 'Patient?family=%25')"
is "one within" 1 "$(total 'Patient?family:contains=%25')"
is "a bracket" 1 "$(total 'Patient?family:contains=%5Ba-z%5D')"
is "a backslash" 1 "$(total 'Patient?family:contains=%5C')"
is "an underscore in a code" 0 "$(total 'Patient?gender:contains=_ale')"
is "all but an underscore" 2 "$(total 'Patient?family:not=under_')"
status GET 'Patient/$autocomplete?family=under_' > /dev/null
is "an underscore completed" '["Under_score"]' "$(body)"

# --- the capability statement names what the server does
status GET metadata > /dev/null
holds "the system's history" says '"history-system"'
holds "the _id of a search" says '{"name":"_id","type":"token"}'

# --- answers that say what is
is "seeding without a directory" 200 "$(status POST /admin/seed)"
holds "says that nothing was loaded" says "No seed data loaded"
is "undelete of a type there is none of" 400 "$(status POST /admin/undelete/Nonsense)"
is "a PUT without a type" 400 "$(put Patient/p1 '{"id":"p1"}')"
holds "says what is missing" says "Missing required field: resourceType"
is "a conditional PUT without one" 400 "$(put 'Patient?identifier=urn:a|v1' '{"id":"p1"}')"
holds "says it too" says "Missing required field: resourceType"
is "a conditional create with a match" 200 "$(status POST Patient -H "$json" -H 'If-None-Exist: identifier=urn:a|v1' --data-binary '{"resourceType":"Patient"}')"
is "names the match" "$BASE/Patient/p1/_history/1" "$(field Location)"
is "and its version" 'W/"1"' "$(field ETag)"

# --- writes
is "If-Match on a resource that is not there" 412 "$(status PUT Patient/absent -H "$json" -H 'If-Match: W/"3"' --data-binary '{"resourceType":"Patient","id":"absent"}')"
is "creates none" 404 "$(status GET Patient/absent)"
is "a PUT without it does" 201 "$(put Patient/absent '{"resourceType":"Patient","id":"absent"}')"
is "a patch that removes the type" 400 "$(status PATCH Patient/p1 -H "$patch" --data-binary '[{"op":"remove","path":"/resourceType"}]')"
is "one that changes it" 400 "$(status PATCH Patient/p1 -H "$patch" --data-binary '[{"op":"replace","path":"/resourceType","value":"Group"}]')"
status GET Patient/p1 > /dev/null
is "leave the resource as it was" 'W/"1"' "$(field ETag)"
is "a resource deleted" 204 "$(status DELETE Patient/p2)"
is "read in a Bundle" 200 "$(status POST '' -H "$json" --data-binary '{"resourceType":"Bundle","type":"batch","entry":[{"request":{"method":"GET","url":"Patient/p2"}},{"request":{"method":"GET","url":"Patient/nobody"}}]}')"
holds "is gone" says '"410'
holds "one that never was is not found" says '"404'
holds "the server still runs" alive

# --- U+0000 never reaches a statement: a NUL in a request is refused with
# 400, wherever it comes in, before the database is asked
start_server
nul='Invalid request: a NUL character (U+0000)'
why() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["issue"][0]["diagnostics"])' "$WORK/body" 2> /dev/null; }
entry() { python3 -c 'import json,sys; e=json.load(open(sys.argv[1]))["entry"][int(sys.argv[2])]; print(e["response"]["status"][:3], (e.get("resource") or {}).get("issue",[{}])[0].get("diagnostics",""))' "$WORK/body" "$1" 2> /dev/null; }
is "a Patient to look for" 201 "$(put Patient/n1 '{"resourceType":"Patient","id":"n1","name":[{"family":"Null"}]}')"
is "a search by a value with a NUL" 400 "$(status GET 'Patient?family=Null%00')"
is "says why" "$nul" "$(why)"
is "a search by a parameter with a NUL" 400 "$(status GET 'Patient?fam%00ily=Null')"
is "a chain" 400 "$(status GET 'Patient?organization.name=A%00')"
is "a reverse chain" 400 "$(status GET 'Patient?_has:Observation:subject:code=c%00')"
is "a composite" 400 "$(status GET 'Observation?code-value-quantity=c%00$5')"
is "_sort" 400 "$(status GET 'Patient?_sort=fam%00ily')"
is "a result parameter" 400 "$(status GET 'Patient?_count=%00')"
is "an id in the address, read" 400 "$(status GET 'Patient/n%001')"
is "its history" 400 "$(status GET 'Patient/n%001/_history')"
is "deleted" 400 "$(status DELETE 'Patient/n%001')"
is "a search sent as a form" 400 "$(status POST Patient/_search --data 'family=Null%00')"
is "says why" "$nul" "$(why)"
is "If-None-Exist" 400 "$(status POST Patient -H "$json" -H 'If-None-Exist: family=Null%00' --data-binary '{"resourceType":"Patient","name":[{"family":"Made"}]}')"
is "a conditional delete" 400 "$(status DELETE 'Patient?family=Null%00')"
is "a resource with the escape of a NUL in a string" 400 "$(put Patient/n2 '{"resourceType":"Patient","id":"n2","name":[{"family":"Nu\u0000ll"}]}')"
is "says why" "$nul" "$(why)"
is "and it is not stored" 404 "$(status GET Patient/n2)"
is "a backslash and the text u0000 are no NUL" 201 "$(put Patient/n3 '{"resourceType":"Patient","id":"n3","name":[{"family":"Nu\\u0000ll"}]}')"
is "a resource created with one" 400 "$(status POST Patient -H "$json" --data-binary '{"resourceType":"Patient","name":[{"family":"Nu\u0000ll"}]}')"
is "a resource with one under a content type that does not say JSON" 400 "$(status PUT Patient/n5 -H 'Content-Type: text/plain' --data-binary '{"resourceType":"Patient","id":"n5","name":[{"family":"Nu\u0000ll"}]}')"
is "a patch that adds one" 400 "$(status PATCH Patient/n1 -H 'Content-Type: application/json-patch+json' --data-binary '[{"op":"add","path":"/name/0/given","value":["a\u0000b"]}]')"
is "a Bundle with one in a resource" 400 "$(status POST '' -H "$json" --data-binary '{"resourceType":"Bundle","type":"batch","entry":[{"resource":{"resourceType":"Patient","id":"n4","name":[{"family":"Nu\u0000ll"}]},"request":{"method":"PUT","url":"Patient/n4"}}]}')"
is "a Bundle with %00 in an entry's address is answered" 200 "$(status POST '' -H "$json" --data-binary '{"resourceType":"Bundle","type":"batch","entry":[{"request":{"method":"GET","url":"Patient?family=Null%00"}},{"request":{"method":"GET","url":"Patient?family=Null"}},{"resource":{"resourceType":"Patient","name":[{"family":"Made"}]},"request":{"method":"POST","url":"Patient","ifNoneExist":"family=Null%00"}}]}')"
is "and that entry is refused" "400 $nul" "$(entry 0)"
is "the entry beside it is answered" "200 " "$(entry 1)"
is "an entry's ifNoneExist with %00 is refused" "400 $nul" "$(entry 2)"
is "a write with a NUL in its X-Provenance is carried out" 200 "$(status PUT Patient/n3 -H "$json" -H 'X-Provenance: {"resourceType":"Provenance","activity":{"text":"a\u0000b"}}' --data-binary '{"resourceType":"Patient","id":"n3","name":[{"family":"Again"}]}')"
is "and no Provenance is written" 0 "$(total 'Provenance?_summary=count')"
is "nobody was made on the way" 2 "$(total 'Patient?_summary=count')"
is "and the Patient is found as before" 1 "$(total 'Patient?family=Null')"
holds "the server runs after them" alive
finish
