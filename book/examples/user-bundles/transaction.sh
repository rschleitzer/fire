#!/bin/sh
# A transaction whose entries refer to each other; one that fails in the
# middle, and what is there afterwards; one that is refused before any of
# its entries runs; and a reference by urn:uuid, which stays as it was sent.
. "$EXAMPLES/lib.sh"
fire_start
json='Content-Type: application/fhir+json'

cat > practice.json <<'EOF'
{"resourceType":"Bundle","type":"transaction","entry":[
 {"request":{"method":"PUT","url":"Practitioner/dr-gray"},
  "resource":{"resourceType":"Practitioner",
   "name":[{"family":"Gray","given":["Ada"]}]}},
 {"request":{"method":"PUT","url":"Patient/anna"},
  "resource":{"resourceType":"Patient",
   "name":[{"family":"Brown","given":["Anna"]}],
   "generalPractitioner":[{"reference":"Practitioner/dr-gray"}]}},
 {"request":{"method":"POST","url":"Observation"},
  "resource":{"resourceType":"Observation","status":"final",
   "code":{"coding":[{"system":"http://loinc.org","code":"8867-4"}]},
   "subject":{"reference":"Patient/anna"},
   "valueQuantity":{"value":72,"unit":"/min"}}},
 {"request":{"method":"GET","url":"Observation?subject=Patient/anna"}}
]}
EOF
echo '== a transaction of four entries'
fire_curl -i -X POST -H "$json" --data @practice.json "$BASE"; echo

cat > changes.json <<'EOF'
{"resourceType":"Bundle","type":"transaction","entry":[
 {"request":{"method":"PUT","url":"Patient/ben"},
  "resource":{"resourceType":"Patient",
   "name":[{"family":"Green","given":["Ben"]}]}},
 {"request":{"method":"PUT","url":"Patient/anna"},
  "resource":{"resourceType":"Patient",
   "name":[{"family":"Brown-Green","given":["Anna"]}]}},
 {"request":{"method":"POST","url":"Patient"},
  "resource":{"resourceType":"Patient","gender":"unknowable"}},
 {"request":{"method":"PUT","url":"Patient/carl"},
  "resource":{"resourceType":"Patient","name":[{"family":"White"}]}}
]}
EOF
echo '== a transaction whose third entry fails'
fire_curl -i -X POST -H "$json" --data @changes.json "$BASE"; echo
echo '== what is there afterwards'
fire_curl "$BASE/Patient/ben"; echo
fire_curl "$BASE/Patient/anna"; echo

cat > refused.json <<'EOF'
{"resourceType":"Bundle","type":"transaction","entry":[
 {"request":{"method":"PUT","url":"Patient/dora"},
  "resource":{"resourceType":"Patient","name":[{"family":"Black"}]}},
 {"request":{"method":"POST","url":"Observation"},
  "resource":{"resourceType":"Observation","code":{"text":"pulse"}}}
]}
EOF
echo '== a transaction that is refused before it begins'
fire_curl -X POST -H "$json" --data @refused.json "$BASE"; echo
fire_curl "$BASE/Patient/dora"; echo

cat > urn.json <<'EOF'
{"resourceType":"Bundle","type":"transaction","entry":[
 {"fullUrl":"urn:uuid:61ebe359-bfdc-4613-8bf2-c5e300945f0a",
  "request":{"method":"POST","url":"Patient"},
  "resource":{"resourceType":"Patient","name":[{"family":"Grey"}]}},
 {"request":{"method":"POST","url":"Observation"},
  "resource":{"resourceType":"Observation","status":"final",
   "code":{"text":"pulse"},"subject":{
    "reference":"urn:uuid:61ebe359-bfdc-4613-8bf2-c5e300945f0a"}}}
]}
EOF
echo '== a reference by urn:uuid'
fire_curl -X POST -H "$json" --data @urn.json "$BASE"; echo
