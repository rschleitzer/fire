# Seed data: a directory "seed" where the server is started, loaded when
# the server makes the schema, and again on request.
# Needs sqlite3 beside sh and curl.
. "$EXAMPLES/lib.sh"
set -e
mkdir seed
cat > seed/10-organizations.json <<'END'
{"resourceType":"Bundle","type":"collection","entry":[
 {"resource":{"resourceType":"Organization","id":"clinic","name":"Example Clinic"}}
]}
END
cat > seed/20-practitioners.json <<'END'
{"resourceType":"Bundle","type":"collection","entry":[
 {"resource":{"resourceType":"Practitioner","id":"drx",
              "name":[{"family":"Careful","given":["Adam"]}]}},
 {"resource":{"resourceType":"Practitioner","name":[{"family":"Nameless"}]}},
 {"resource":{"resourceType":"Practitioner","id":"bad","gender":"neither"}}
]}
END
cat > seed/30-transaction.json <<'END'
{"resourceType":"Bundle","type":"transaction","entry":[
 {"resource":{"resourceType":"Organization","id":"skipped","name":"Never Loaded"},
  "request":{"method":"PUT","url":"Organization/skipped"}}
]}
END
rows() {
  sqlite3 fire.db "SELECT 'Organization', id, version_id FROM Organization UNION ALL SELECT 'Practitioner', id, version_id FROM Practitioner ORDER BY 1, 2"
}
fire_start
echo '== after the first start'
cat fire.log
rows
echo '== loaded again'
fire_curl -X POST "http://localhost:$FIRE_PORT/admin/seed"
echo
rows
fire_stop
: > fire.log
fire_start
echo '== after a second start'
cat fire.log
rows
echo '== reseed, no secret set'
fire_curl -o /dev/null -w '%{http_code}\n' -X POST "http://localhost:$FIRE_PORT/admin/abc/reseed/Practitioner"
fire_stop
echo '== reseed, with the secret abc'
ReseedSecret=abc
export ReseedSecret
fire_start
fire_curl -o /dev/null -X PUT -H 'Content-Type: application/fhir+json' \
  -d '{"resourceType":"Practitioner","id":"mine"}' "http://localhost:$FIRE_PORT/fire/Practitioner/mine"
rows
fire_curl -o /dev/null -w '%{http_code}\n' -X POST "http://localhost:$FIRE_PORT/admin/xyz/reseed/Practitioner"
fire_curl -X POST "http://localhost:$FIRE_PORT/admin/abc/reseed/Practitioner"
echo
rows
sqlite3 fire.db "SELECT count(*) FROM Practitioner_resource_history"
fire_stop
