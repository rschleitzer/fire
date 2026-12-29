#!/bin/bash
# tools/checks/origin.sh -- a change asked for by a page of another website
# is refused before anything is done. A browser says in Origin, and in
# Sec-Fetch-Site, which page a request comes from; what is no browser sends
# neither and is served as ever. An origin named in the setting Origins may.
. "$(dirname "$0")/lib.sh"

json='Content-Type: application/fhir+json'
form='Content-Type: application/x-www-form-urlencoded'
evil='Origin: http://evil.example'
own="Origin: $HOST"
says() { grep -qF -- "$1" "$WORK/body"; }
patient='{"resourceType":"Patient","name":[{"family":"Foreign"}]}'
batch='{"resourceType":"Bundle","type":"batch","entry":[{"request":{"method":"POST","url":"Patient"},"resource":{"resourceType":"Patient","name":[{"family":"Foreign"}]}}]}'
kept='{"resourceType":"Patient","id":"kept","name":[{"family":"Kept"}]}'
create() { status POST Patient -H "$json" --data-binary "$patient" "$@"; }

start_server
is "a resource written by a client that names no origin" 201 "$(put Patient/kept "$kept")"

# --- every request that changes something, from a page of another origin
refuse() {                                     # refuse METHOD path [curl arguments ...]
  is "$1 $2 from another origin" 403 "$(status "$@" -H "$evil")"
  holds "$1 $2 says why" says 'A change asked for by a page of another origin is refused. The setting Origins names the origins whose pages may change data.'
  holds "$1 $2: an OperationOutcome" says '"code":"forbidden"'
}
refuse POST Patient -H "$json" --data-binary "$patient"
# (what a page can send without asking first: a body of plain text, a form)
refuse POST Patient -H 'Content-Type: text/plain' --data-binary "$patient"
refuse POST '' -H 'Content-Type: text/plain' --data-binary "$batch"
refuse PUT Patient/kept -H "$json" --data-binary '{"resourceType":"Patient","id":"kept"}'
refuse PUT 'Patient?family=Kept' -H "$json" --data-binary "$patient"
refuse PATCH Patient/kept -H 'Content-Type: application/json-patch+json' --data-binary '[{"op":"remove","path":"/name"}]'
refuse DELETE Patient/kept
refuse DELETE 'Patient?family=Kept'
refuse POST Patient/kept/_rollback/1
refuse POST 'Patient/kept/$undelete'
refuse PUT Patient/_history/kept -H "$json" --data-binary '{"resourceType":"Patient","id":"kept"}'
for address in /admin/createsearch/Patient/family /admin/dropsearch/Patient/family /admin/undelete/Patient /admin/indexes/drop \
               /admin/indexes/create /admin/seed /admin/x/reseed/Patient /purgeschema/Patient /purgeschema/Patient?before=2099-01-01; do
  refuse POST "$address"
done
is "nothing was written" 1 "$(total 'Patient?_summary=count')"
is "a search is a POST: nothing else passes by its name" 403 "$(status PUT Patient/_search -H "$json" --data-binary "$patient" -H "$evil")"
is "asked before anything else is looked at" 403 "$(status POST 'Patient?x=%00' -H "$json" --data-binary "$patient" -H "$evil")"
is "the resource is the first version" 1 "$(curl -s "$BASE/Patient/kept" | python3 -c 'import json,sys; print(json.load(sys.stdin)["meta"]["versionId"])')"
is "and is found" 1 "$(total 'Patient?family=kept')"

# --- what a browser says of the request
is "a page of no origin (a file, a frame without one)" 403 "$(create -H 'Origin: null')"
is "Sec-Fetch-Site: cross-site" 403 "$(create -H 'Sec-Fetch-Site: cross-site')"
is "another host of the same site" 403 "$(create -H 'Sec-Fetch-Site: same-site' -H "$evil")"
is "a word that is none of these" 403 "$(create -H 'Sec-Fetch-Site: nonsense')"
is "cross-site, though the origin looks like the server's" 403 "$(create -H 'Sec-Fetch-Site: cross-site' -H "$own")"
is "another port of the same host" 403 "$(create -H "Origin: http://127.0.0.1:1")"
is "another name of the same host" 403 "$(create -H "Origin: http://localhost:$PORT")"
is "a host that begins like the server's" 403 "$(create -H "Origin: $HOST.evil.example")"
is "a host that ends like the server's" 403 "$(create -H "Origin: http://evil$HOST")"
is "an origin that is only the host" 403 "$(create -H "Origin: 127.0.0.1:$PORT")"

# --- the server's own pages, and whoever is no browser
is "the server's own page" 201 "$(create -H "$own")"
is "one that says so" 201 "$(create -H "$own" -H 'Sec-Fetch-Site: same-origin')"
is "in any case" 201 "$(create -H "Origin: HTTP://127.0.0.1:$PORT" -H 'sec-fetch-site: Same-Origin')"
is "without an origin" 201 "$(create -H 'Sec-Fetch-Site: same-origin')"
is "asked for by the user" 201 "$(create -H 'Sec-Fetch-Site: none')"
is "behind a proxy that ends TLS and hands the name on" 201 "$(create -H 'Host: fhir.example' -H 'Origin: https://fhir.example')"
is "with the port the scheme has by itself" 201 "$(create -H 'Host: fhir.example:443' -H 'Origin: https://fhir.example')"
is "http too" 201 "$(create -H 'Host: fhir.example:80' -H 'Origin: http://fhir.example')"
is "another port is another origin" 403 "$(create -H 'Host: fhir.example:443' -H 'Origin: http://fhir.example')"
is "a proxy that names itself, where the browser vouches" 201 "$(create -H 'Host: inside:80' -H 'Origin: https://fhir.example' -H 'Sec-Fetch-Site: same-origin')"
is "and where nobody does" 403 "$(create -H 'Host: inside:80' -H 'Origin: http://fhir.example')"
is "a client that names no origin" 201 "$(create)"
is "an empty origin" 201 "$(create -H 'Origin;')"
is "a field that says nothing" 201 "$(create -H 'Sec-Fetch-Site;')"
is "leaves the origin to be asked" 403 "$(create -H 'Sec-Fetch-Site;' -H "$evil")"
is "an address that changes data, from the server's own page" 200 "$(status POST /admin/indexes/create -H "$own")"
is "from a client" 200 "$(status POST /admin/indexes/create)"

# --- what only reads is not refused
is "a read" 200 "$(status GET Patient/kept -H "$evil" -H 'Sec-Fetch-Site: cross-site')"
is "a search" 200 "$(status GET 'Patient?family=kept' -H "$evil")"
is "a search by a form" 200 "$(status POST Patient/_search -H "$form" --data 'family=kept' -H "$evil" -H 'Sec-Fetch-Site: cross-site')"
# (the C# server has no HEAD: it is answered as without an origin)
is "HEAD" "$(curl -s -I -o /dev/null -w '%{http_code}' "$BASE/Patient/kept")" "$(curl -s -I -o /dev/null -w '%{http_code}' -H "$evil" "$BASE/Patient/kept")"

# --- the setting
start_server 'Origins__0=https://ui.example' 'Origins__1=http://127.0.0.1:4200'
is "an origin that is named" 201 "$(create -H 'Origin: https://ui.example' -H 'Sec-Fetch-Site: cross-site')"
is "the second" 201 "$(create -H 'Origin: http://127.0.0.1:4200')"
is "in any case" 201 "$(create -H 'Origin: HTTPS://UI.example')"
is "may use the addresses beside FHIR" 200 "$(status POST /admin/indexes/create -H 'Origin: https://ui.example')"
is "with another scheme it is another" 403 "$(create -H 'Origin: http://ui.example')"
is "and so is a longer one" 403 "$(create -H 'Origin: https://ui.example.evil.example')"
is "one that is not named" 403 "$(create -H "$evil")"
is "the server's own page still may" 201 "$(create -H "$own")"
start_server 'Origins__0=*'
is "every origin may read, none may write" 403 "$(create -H "$evil")"
is "nor by its own word" 403 "$(create -H 'Origin: *')"
is "nor beside FHIR" 403 "$(status POST /admin/indexes/drop -H "$evil")"
is "it reads" 200 "$(status GET Patient -H "$evil")"
start_server 'Origins__0=null' 'Origins__1=https://ui.example/'
is "null names nobody" 403 "$(create -H 'Origin: null')"
is "nor does an address with something behind the host" 403 "$(create -H 'Origin: https://ui.example/')"
start_server 'Origins__0=*' 'Origins__1=https://ui.example'
is "but the one that is named beside it" 201 "$(create -H 'Origin: https://ui.example')"
finish
