#!/bin/bash
# tools/checks/criteria.sh -- the table of criteria: for each line of
# criteria.txt a conditional delete on four Patients and an Observation
# laid anew, and what it must answer: the status, how many resources of
# the type are left, and for a refusal its words. The table is the place
# for every way somebody finds to make a criterion stand for more than
# it says: a line a case. A refused delete leaves everything, and what
# a delete that is carried out leaves is what the search of the same
# criteria does not find.
#
# A line: the request (Type?query), a tab, the status, a tab, how many
# are left, a tab, the diagnostics of a refusal (- for none). Lines that
# begin with # are comments.
. "$(dirname "$0")/lib.sh"
start_server

seed() {
  put Organization/acme '{"resourceType":"Organization","id":"acme","name":"Acme"}' > /dev/null
  put Patient/p1 '{"resourceType":"Patient","id":"p1","active":true,"gender":"male","name":[{"family":"One"}],"birthDate":"1970-01-01","managingOrganization":{"reference":"Organization/acme"}}' > /dev/null
  put Patient/p2 '{"resourceType":"Patient","id":"p2","active":true,"gender":"female","name":[{"family":"Two"}],"birthDate":"1980-02-02","identifier":[{"system":"s","value":"v"}]}' > /dev/null
  put Patient/p3 '{"resourceType":"Patient","id":"p3","gender":"male","name":[{"family":"Three"}]}' > /dev/null
  put Patient/p4 '{"resourceType":"Patient","id":"p4"}' > /dev/null
  put Observation/o1 '{"resourceType":"Observation","id":"o1","status":"final","code":{"coding":[{"system":"l","code":"c"}]},"subject":{"reference":"Patient/p3"},"issued":"2020-01-01T00:00:00Z","valueQuantity":{"value":120}}' > /dev/null
}

# Does a query name a key twice, or a chain beside its reference?
twice() {
  python3 -c 'import sys
keys = [pair.split("=")[0] for pair in sys.argv[1].split("&")]
plain = [key.split(".")[0].split(":")[0] for key in keys]
sys.exit(0 if len(set(keys)) < len(keys) or len(set(plain)) < len(plain) else 1)' "$1"
}

seed
while IFS=$'\t' read -r request expected left words; do
  case "$request" in ''|'#'*) continue ;; esac
  type="${request%%\?*}"
  # what the search of the same criteria finds, where it answers at all
  finds="$(total "$request")"
  before="$(total "$type?_summary=count")"
  got="$(status DELETE "$request")"
  said="$(python3 -c 'import json,sys
try: print(json.load(open(sys.argv[1]))["issue"][0]["diagnostics"])
except Exception: print("-")' "$WORK/body")"
  is "DELETE $request" "$expected | $left | $words" "$got | $(total "$type?_summary=count") | $said"
  # (not where an _id stands beside a reverse chain: a search lets the
  # chain's ids stand in its place, a conditional interaction keeps both)
  case "$request" in *_has:*_id=*|*_id=*_has:*) finds= ;; esac
  # (nor where a key stands twice, or a chain beside a value of its own
  # reference: the conditional interaction holds every one of them, and
  # the search of the C# server reads those as one)
  twice "${request#*\?}" && finds=
  if [ "$got" = 204 ] && [ -n "$finds" ] && [ "$finds" != None ]; then
    is "DELETE $request deletes what the search finds" "$((before - finds))" "$(total "$type?_summary=count")"
  fi
  [ "$got" = 400 ] || seed
done < "$(dirname "$0")/criteria.txt"
finish
