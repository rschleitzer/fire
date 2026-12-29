# What a create, an update and a delete write: the rows of a Patient in an
# SQLite database, looked at with sqlite3 while the server runs.
# Needs sqlite3 beside sh and curl.
. "$EXAMPLES/lib.sh"
set -e
fire_start
JSON='Content-Type: application/fhir+json'

echo '== the tables of Patient'
sqlite3 fire.db "SELECT name FROM sqlite_master WHERE type = 'table' AND name LIKE 'Patient%' ORDER BY name"
echo '== the version of the schema'
sqlite3 fire.db "SELECT name, value FROM fire_meta_dbinfo"

echo '== create'
cat > patient.json <<'END'
{"resourceType":"Patient","id":"p1",
 "identifier":[{"system":"urn:example:mrn","value":"4711"}],
 "active":true,
 "name":[{"family":"Chalmers","given":["Peter","James"]}],
 "gender":"male","birthDate":"1974-12-25"}
END
fire_curl -o /dev/null -w '%{http_code}\n' -X PUT -H "$JSON" -d @patient.json "$BASE/Patient/p1"
sqlite3 -header fire.db "SELECT id, version_id, typeof(content), length(content), active, gender FROM Patient"
echo '== the content'
sqlite3 fire.db "SELECT CAST(content AS TEXT) FROM Patient WHERE id = 'p1'"
echo '== its search rows'
sqlite3 -header fire.db "SELECT * FROM Patient_search_name"
sqlite3 -header fire.db "SELECT * FROM Patient_search_identifier"
sqlite3 -header fire.db "SELECT * FROM Patient_search_birthdate"

echo '== update'
sed 's/,"James"//' patient.json > update.json
fire_curl -o /dev/null -w '%{http_code}\n' -X PUT -H "$JSON" -d @update.json "$BASE/Patient/p1"
sqlite3 -header fire.db "SELECT id, version_id, length(content) FROM Patient"
sqlite3 -header fire.db "SELECT id, version_id, length(content), history_operation FROM Patient_resource_history ORDER BY version_id"
sqlite3 -header fire.db "SELECT * FROM Patient_search_name"

echo '== delete'
fire_curl -o /dev/null -w '%{http_code}\n' -X DELETE "$BASE/Patient/p1"
sqlite3 fire.db "SELECT count(*) FROM Patient"
sqlite3 -header fire.db "SELECT id, version_id, length(content), history_operation FROM Patient_resource_history ORDER BY version_id"
sqlite3 fire.db "SELECT count(*) FROM Patient_search_name"
fire_stop
