#!/bin/sh
# What an entry finds and what it refuses: a chain, a reverse chain and a
# composite parameter in the search of an entry and in ifNoneExist; a PUT
# whose resource is not the one its address names.
. "$EXAMPLES/lib.sh"
fire_start
json='Content-Type: application/fhir+json'

cat > store.json <<'EOF'
{"resourceType":"Bundle","type":"transaction","entry":[
 {"request":{"method":"PUT","url":"Patient/anna"},
  "resource":{"resourceType":"Patient","name":[{"family":"Brown"}]}},
 {"request":{"method":"PUT","url":"Patient/ben"},
  "resource":{"resourceType":"Patient","name":[{"family":"Green"}]}},
 {"request":{"method":"PUT","url":"Observation/pulse"},
  "resource":{"resourceType":"Observation","status":"final",
   "code":{"coding":[{"system":"http://loinc.org","code":"8867-4"}]},
   "subject":{"reference":"Patient/anna"},
   "valueQuantity":{"value":72,"unit":"/min"}}}
]}
EOF
fire_curl -o /dev/null -w '%{http_code}\n' -X POST -H "$json" --data @store.json "$BASE"

cat > searches.json <<'EOF'
{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"GET","url":"Observation?subject.family=Green"}},
 {"request":{"method":"GET","url":"Patient?_has:Observation:subject:code=8867-4"}},
 {"request":{"method":"GET","url":"Observation?code-value-quantity=8867-4$gt100"}},
 {"request":{"method":"POST","url":"Patient",
   "ifNoneExist":"_has:Observation:subject:code=8867-4"},
  "resource":{"resourceType":"Patient","name":[{"family":"White"}]}},
 {"request":{"method":"POST","url":"Patient","ifNoneExist":"family="},
  "resource":{"resourceType":"Patient","name":[{"family":"White"}]}}
]}
EOF
echo '== searches and criteria'
fire_curl -X POST -H "$json" --data @searches.json "$BASE"; echo

cat > other.json <<'EOF'
{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"PUT","url":"Patient/anna"},
  "resource":{"resourceType":"Observation","status":"final",
   "code":{"text":"pulse"}}},
 {"request":{"method":"PUT","url":"Patient/anna"},
  "resource":{"resourceType":"Patient","id":"ben"}},
 {"request":{"method":"PUT","url":"Patient/an_id"},
  "resource":{"resourceType":"Patient"}}
]}
EOF
echo '== a resource that is not the one the address names'
fire_curl -X POST -H "$json" --data @other.json "$BASE"; echo
fire_curl "$BASE/Patient/anna"; echo

cat > version.json <<'EOF'
{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"PUT","url":"Patient/nobody","ifMatch":"W/\"3\""},
  "resource":{"resourceType":"Patient","id":"nobody"}}
]}
EOF
echo '== a version of a resource that is not there'
fire_curl -X POST -H "$json" --data @version.json "$BASE"; echo

cat > reads.json <<'EOF'
{"resourceType":"Bundle","type":"batch","entry":[
 {"request":{"method":"GET","url":"Patient/anna/_history/1"}},
 {"request":{"method":"GET","url":"Patient/ben"}},
 {"request":{"method":"GET","url":"Patient/nobody"}}
]}
EOF
fire_curl -X DELETE "$BASE/Patient/ben"
echo '== a version, a deleted resource, one that never was'
fire_curl -X POST -H "$json" --data @reads.json "$BASE"; echo
fire_stop
