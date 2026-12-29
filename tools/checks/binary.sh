#!/bin/bash
# tools/checks/binary.sh -- a Binary read raw is what a client stored, in a
# type a client chose: the bytes and the type go out as they came in, with
# the header fields that let a browser show them in an origin of their own,
# without scripts; and the type writes no header field. The FHIR forms of a
# Binary are as they were, and the XML form of any resource, in which a
# narrative is markup, has the same fields.
. "$(dirname "$0")/lib.sh"

# field name -- a header field of the last answer ('' when there is none)
field() { tr -d '\r' < "$WORK/head" | awk -F': ' -v name="$1" 'tolower($1) == tolower(name) { print $2 }'; }

# binary id type file -- a Binary of the file's bytes; the type is JSON text
binary() {
  put "Binary/$1" "{\"resourceType\":\"Binary\",\"id\":\"$1\",\"contentType\":\"$2\",\"data\":\"$(base64 < "$3" | tr -d '\n')\"}"
}

# apart 'what' -- the last answer is shown in an origin of its own
apart() {
  is "$1: in an origin of its own" "sandbox" "$(field Content-Security-Policy)"
  is "$1: as the type it says" "nosniff" "$(field X-Content-Type-Options)"
}

# not_apart 'what' -- the last answer has none of the fields
not_apart() { is "$1: has none of the fields" "|" "$(field Content-Security-Policy)|$(field X-Content-Type-Options)"; }

start_server
printf '<html><body><script>alert(origin)</script></body></html>' > "$WORK/page"
printf '\000\377\r\n<b>\012' > "$WORK/bytes"

n=0
for type in text/html 'text/html; charset=utf-8' image/svg+xml application/xhtml+xml text/xml application/pdf image/png text/plain x/unknown; do
  for file in page bytes; do
    n=$((n + 1))
    is "a Binary of $type" 201 "$(binary "b$n" "$type" "$WORK/$file")"
    for path in "Binary/b$n" "Binary/b$n/_history/1" "Binary/b$n?_format=html"; do
      is "$path of $type" 200 "$(status GET "$path" -H 'Accept: text/html,application/xhtml+xml,*/*;q=0.8')"
      is "$path: its type" "$type" "$(field Content-Type)"
      holds "$path of $type: its bytes" cmp "$WORK/$file" "$WORK/body"
      apart "$path of $type"
      is "$path: it is shown, not laid into a file" "" "$(field Content-Disposition)"
    done
  done
done

# a type that is none: a line end in it would write header fields, or a body
i=0
for type in 'text/plain\r\nX-Written: yes' 'text/html\r\n\r\n<script>alert(1)</script>' 'text/plain\nX-Written: yes' 'text/pl\u00e4in' 'text/\u0001plain' 'text/html\u007f'; do
  i=$((i + 1))
  code="$(binary "t$i" "$type" "$WORK/page")"
  [ "$code" = 400 ] && { passed=$((passed + 1)); continue; }
  is "a Binary of the type $type" 201 "$code"
  is "read" 200 "$(status GET "Binary/t$i")"
  is "it writes no header field ($type)" "" "$(field X-Written)"
  is "it is bytes of no known type ($type)" "application/octet-stream" "$(field Content-Type)"
  holds "its bytes ($type)" cmp "$WORK/page" "$WORK/body"
  apart "the type $type"
done

for ask in 'Binary/b1?_format=json' 'Binary/b1/_history/1?_format=json'; do
  is "$ask" 200 "$(status GET "$ask")"
  is "$ask: its type" "application/fhir+json" "$(field Content-Type)"
  holds "$ask: the resource" python3 -c 'import base64,json,sys; r = json.load(open(sys.argv[1])); assert r["contentType"] == "text/html" and base64.b64decode(r["data"]) == open(sys.argv[2], "rb").read()' "$WORK/body" "$WORK/page"
  not_apart "$ask"
done
is "asked for as FHIR" 200 "$(status GET Binary/b1 -H 'Accept: application/fhir+json')"
is "it is the resource" "application/fhir+json" "$(field Content-Type)"
not_apart "the resource"

# a narrative is markup in the XML form
is "a Patient with a narrative" 201 "$(put Patient/p1 '{"resourceType":"Patient","id":"p1","text":{"status":"generated","div":"<div xmlns=\"http://www.w3.org/1999/xhtml\"><script>alert(1)</script></div>"}}')"
for ask in 'Patient/p1?_format=xml' 'Patient?_format=xml' 'Binary/b1?_format=xml'; do
  is "$ask" 200 "$(status GET "$ask")"
  is "$ask: its type" "application/fhir+xml" "$(field Content-Type)"
  apart "$ask"
done
is "a page" 200 "$(status GET Patient/p1 -H 'Accept: text/html')"
not_apart "a page, whose scripts must run"
holds "the server still runs" alive
finish
