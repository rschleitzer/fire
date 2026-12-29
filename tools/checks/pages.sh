#!/bin/bash
# tools/checks/pages.sh -- the HTML form of an answer: the JSON lies in a
# comment of the page, and no value of a resource and no part of a request
# ends the comment or writes markup beside it. (What the scripts make of the
# JSON is tools/pages-test.sh.) What the server writes has ">" as an escape;
# a content that came into the database another way need not: on SQLite the
# check lays one there itself.
. "$(dirname "$0")/lib.sh"

# page json-file html-file: the page is the frame every page has, and what
# its comment holds is the JSON form of the same answer
page() {
  python3 - "$1" "$2" <<'P'
import json, re, sys
plain = json.load(open(sys.argv[1], encoding='utf-8'))
html = open(sys.argv[2], encoding='utf-8').read()
# (a browser ends a comment at --!> too)
found = re.search(r"<!--(.*?)--!?>", html, re.S)
def without_time(v): return re.sub(r'http://[^"]*?/fire', '', json.dumps(v, sort_keys=True))
if without_time(json.loads(found.group(1))) != without_time(plain): sys.exit(1)
rest = html[:found.start()] + html[found.end():]
kind = plain['resourceType']
script = 'buildBundle' if kind == 'Bundle' else 'buildResource'
tags = [t.lower() for t in re.findall(r"<(/?[A-Za-z!][^\s>]*)", rest)]
frame = ['!doctype', 'html', 'head', 'title', '/title', 'meta', 'script', '/script', 'script', '/script', 'meta'] + ['link'] * 6 + \
    ['/head', 'body', 'div', '/div', 'script', '/script', '/body', '/html']
sys.exit(0 if tags == frame and f"<title>{kind}</title>" in rest and f"<script>{script}();</script>" in rest and f"/js/{kind}.js'" in rest else 1)
P
}

# both_forms 'what' status path -- the path asked as JSON and as a page
both_forms() {
  is "$1, as JSON" "$2" "$(status GET "$3" -H 'Accept: application/fhir+json')"
  cp "$WORK/body" "$WORK/plain"
  is "$1, as a page" "$2" "$(status GET "$3" -H 'Accept: text/html')"
  holds "$1: the page holds the answer and nothing beside it" page "$WORK/plain" "$WORK/body"
}

start_server
value='<img src=x onerror=alert(1)> \"><script>alert(1)</script> --><b>1</b> --!><b>2</b> -/-> <!-- <!--> ]]> </script> &amp; O'"'"'Brien \\u003E \\'
is "a Patient whose values are markup" 201 "$(put Patient/p1 '{"resourceType":"Patient","id":"p1","name":[{"family":"'"$value"'","given":["-->"]}],"text":{"status":"generated","div":"<div xmlns=\"http://www.w3.org/1999/xhtml\"><script>alert(1)</script><!--c--></div>"}}')"
is "an Observation with such a reference" 201 "$(put Observation/o1 '{"resourceType":"Observation","id":"o1","status":"final","code":{"text":"--!><script>alert(1)</script>"},"subject":{"reference":"Patient/--!><script>alert(1)</script>"}}')"

both_forms "a read" 200 Patient/p1
is "a read with _format=html" 200 "$(status GET 'Patient/p1?_format=html')"
is "is the same page" 200 "$(cp "$WORK/body" "$WORK/other"; status GET Patient/p1 -H 'Accept: text/html')"
holds "byte for byte" cmp "$WORK/body" "$WORK/other"
both_forms "a version" 200 Patient/p1/_history/1
both_forms "a history" 200 Patient/_history
both_forms "an Observation" 200 Observation/o1
both_forms "a search" 200 Observation
both_forms "a search with markup in its query" 200 'Patient?family=--!%3E%3Cb%3E%27%22'
both_forms "an unknown parameter" 400 'Patient?--!%3E%3Cb%3E=x'
both_forms "an unknown id" 404 'Patient/--!%3E%3Cb%3E'
both_forms "the capability statement" 200 metadata
if [ -z "${FIRE_CHECK_PG:-}" ]; then
  holds "a content with > as itself, laid into the database" python3 - "$WORK/fire$DATABASES.db" <<'P'
import sqlite3, sys
content = b'{"resourceType":"Patient","id":"p1","name":[{"family":"--!><script>alert(1)</script>","given":["--><b>x</b>","-/->"]}],"meta":{"versionId":"1"}}'
with sqlite3.connect(sys.argv[1], timeout=10) as db:
    assert db.execute('UPDATE "Patient" SET content = ? WHERE id = ?', (content, 'p1')).rowcount == 1
P
  both_forms "that content" 200 Patient/p1
fi
is "the script of its page" 200 "$(status GET /js/CapabilityStatement.js)"
holds "the server still runs" alive
finish
