#!/bin/bash
# tools/checks/admin.sh -- an address outside FHIR that changes data does so
# on POST and on nothing else: a link that is followed, a page a browser
# fetches ahead or a script that only looks must not drop a search table,
# bring deleted resources back or remove them for good. Any other method is
# answered 405 with `Allow: POST` and says what the address asks for.
. "$(dirname "$0")/lib.sh"
start_server ReseedSecret=check-secret

field() { grep -i "^$1:" "$WORK/head" | tr -d '\r' | sed 's/^[^:]*: *//'; }
says() { grep -qF -- "$1" "$WORK/body"; }
# whose data: a Patient that is there, one that was deleted
put Patient/there '{"resourceType":"Patient","id":"there","name":[{"family":"There"}]}' > /dev/null
put Patient/gone '{"resourceType":"Patient","id":"gone","name":[{"family":"Gone"}]}' > /dev/null
status DELETE Patient/gone > /dev/null

addresses='/admin/createsearch/Patient/family
/admin/dropsearch/Patient/family
/admin/undelete/Patient
/admin/undelete/Nonsense
/admin/indexes/drop
/admin/indexes/create
/admin/seed
/admin/check-secret/reseed/Patient
/admin/wrong/reseed/Patient
/purgeschema/Patient
/purgeschema/Patient?before=2099-01-01'
while read -r address; do
  for method in GET PUT DELETE PATCH; do
    is "$method $address" 405 "$(status $method "$address")"
    is "$method $address names the method it takes" POST "$(field Allow)"
    holds "$method $address says why" says 'This address changes data: it answers to POST alone'
    holds "$method $address: an OperationOutcome" says '"code":"not-supported"'
  done
  is "HEAD $address" 405 "$(curl -s -g -I -o /dev/null -w '%{http_code}' "$HOST$address")"
done <<< "$addresses"

# nothing of all that was done
is "the search table is there" 1 "$(total 'Patient?family=there')"
is "what was deleted is deleted" 410 "$(status GET Patient/gone)"
is "and has its history" 200 "$(status GET Patient/gone/_history)"
is "what was there is there" 200 "$(status GET Patient/there)"

# a type the server does not store has no such address, whatever the method
for address in /admin/createsearch/Nonsense/family /admin/dropsearch/Nonsense/family /purgeschema/Nonsense; do
  is "GET $address" 404 "$(status GET "$address")"
  is "POST $address" 404 "$(status POST "$address")"
done

# the form of the answer is the one asked for
status GET /admin/seed -H 'Accept: text/html' > /dev/null
holds "a browser is shown a page" says '<!DOCTYPE html>'

# --- POST does it, with no body and with an empty one
is "POST drops the search table" 200 "$(status POST /admin/dropsearch/Patient/family)"
holds "says so" says 'dropped for Patient'
is "POST makes it anew" 200 "$(status POST /admin/createsearch/Patient/family)"
is "and it finds" 1 "$(total 'Patient?family=there')"
is "POST drops the indexes" 200 "$(status POST /admin/indexes/drop --data '')"
is "POST makes them" 200 "$(status POST /admin/indexes/create)"
is "POST seeds" 200 "$(status POST /admin/seed)"
is "POST undelete" 200 "$(status POST /admin/undelete/Patient)"
holds "brings one back" says '1 Patient resource(s) restored'
is "which is there" 200 "$(status GET Patient/gone)"
status DELETE Patient/gone > /dev/null
is "POST purges what was deleted before" 200 "$(status POST '/purgeschema/Patient?before=2000-01-01')"
holds "none of it" says 'Purge completed for Patient: 0 resource(s)'
is "POST purges" 200 "$(status POST /purgeschema/Patient)"
holds "the one" says 'Purge completed for Patient: 1 resource(s)'
is "and leaves nothing of it" 404 "$(status GET Patient/gone/_history)"
is "POST reseed by one who does not know the secret" 404 "$(status POST /admin/wrong/reseed/Patient)"
is "leaves what is there" 200 "$(status GET Patient/there)"
is "POST reseed" 200 "$(status POST /admin/check-secret/reseed/Patient)"
is "empties the type where there is no seed" 0 "$(total 'Patient?_summary=count')"
finish
