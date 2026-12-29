#!/bin/sh
# A batch with an entry that fails; a batch of the other things an entry
# may ask; and a searchset posted back.
. "$EXAMPLES/lib.sh"
fire_start
json='Content-Type: application/fhir+json'

fire_curl -o /dev/null -X PUT -H "$json" "$BASE/Patient/anna" \
  --data '{"resourceType":"Patient","name":[{"family":"Brown","given":["Anna"]}]}'

cat > changes.json <<'EOF'
{"resourceType":"Bundle","type":"batch","entry":[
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
echo '== a batch whose third entry fails'
fire_curl -i -X POST -H "$json" --data @changes.json "$BASE"; echo

cat > mixed.json <<'EOF'
{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"GET","url":"Patient/nobody"}},
 {"request":{"method":"PUT","url":"Patient/anna","ifMatch":"W/\"1\""},
  "resource":{"resourceType":"Patient","name":[{"family":"Brown"}]}},
 {"request":{"method":"POST","url":"Patient","ifNoneExist":"family=White"},
  "resource":{"resourceType":"Patient","name":[{"family":"White"}]}},
 {"request":{"method":"DELETE","url":"Patient/carl"}},
 {"request":{"method":"GET","url":"Patient?family=Green"}},
 {"request":{"method":"PATCH","url":"Patient/anna"}}
]}
EOF
echo '== what else an entry may ask'
fire_curl -X POST -H "$json" --data @mixed.json "$BASE"; echo

echo '== a searchset posted back'
fire_curl "$BASE/Patient?family=Green" > found.json
fire_curl -o /dev/null -w '%{http_code}\n' -X DELETE "$BASE/Patient/ben"
fire_curl -X POST -H "$json" --data @found.json "$BASE"; echo
