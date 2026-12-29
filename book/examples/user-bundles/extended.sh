#!/bin/sh
# The extended API: $autocomplete, and a version taken in at
# PUT <Type>/_history/<id>.
. "$EXAMPLES/lib.sh"
fire_start
json='Content-Type: application/fhir+json'

for person in Smith:John:1980-02-03 Smythe:Jane:1975-11-30 Smith:Mary:1991-06-15 Schmidt:Karl:1968-01-09; do
  family=${person%%:*}; rest=${person#*:}; given=${rest%%:*}; born=${rest#*:}
  fire_curl -o /dev/null -X PUT -H "$json" --data "{\"resourceType\":\"Patient\",
    \"identifier\":[{\"system\":\"urn:mrn\",\"value\":\"M-$given\"}],
    \"name\":[{\"family\":\"$family\",\"given\":[\"$given\"]}],\"gender\":\"female\",
    \"birthDate\":\"$born\"}" "$BASE/Patient/$(echo "$given" | tr 'A-Z' 'a-z')"
done

ask() { echo "$1"; fire_curl "$BASE/Patient/\$autocomplete?$1"; echo; }
echo '== $autocomplete'
fire_curl -i "$BASE/Patient/\$autocomplete?family=sm"; echo
ask 'family=SM&_count=1'
ask 'family=sm&_count=1&_offset=1'
ask 'name=sm'
ask 'name=sm&_autocomplete=given'
ask 'family=sm&_autocomplete=_id'
ask '_id=john&_autocomplete=name'
ask 'identifier=m-j'
ask 'identifier=urn:mrn|'
ask 'identifier=|'
ask 'identifier=|&_offset=3'
ask 'identifier=urn:mrn|M-Karl&_autocomplete=family'
ask 'birthdate=19&_autocomplete=birthdate'
ask 'birthdate=198&_autocomplete=family'
ask 'gender=f'
ask 'nonsense=x'
ask 'family=sm&given=j'
ask '_count=3'

echo '== a version taken in'
cat > moved.json <<'EOF'
{"resourceType":"Patient","id":"moved",
 "meta":{"versionId":"7","lastUpdated":"2001-02-03T04:05:06Z"},
 "gender":"unknowable","name":[{"family":"Moved"}]}
EOF
fire_curl -i -X PUT -H "$json" --data @moved.json "$BASE/Patient/_history/moved"
fire_curl -i "$BASE/Patient/moved"; echo
echo '== and the next'
fire_curl -o /dev/null -w '%{http_code}\n' -X PUT -H "$json" \
  --data '{"resourceType":"Patient","name":[{"family":"Moved","given":["Again"]}]}' \
  "$BASE/Patient/_history/moved"
fire_curl "$BASE/Patient/moved/_history"; echo
echo '== what is not the resource the address names'
fire_curl -X PUT -H "$json" --data @moved.json "$BASE/Patient/_history/other"; echo
fire_curl -X PUT -H "$json" --data @moved.json "$BASE/Observation/_history/moved"; echo
fire_curl -X PUT -H "$json" --data '{"id":"moved"}' "$BASE/Patient/_history/moved"; echo
