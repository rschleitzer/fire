# Looking after a database over HTTP: a version taken back, a deleted
# resource brought back, the deleted purged, the indexes and a search table
# dropped and made again.
# Needs sqlite3 beside sh and curl.
. "$EXAMPLES/lib.sh"
set -e
fire_start
JSON='Content-Type: application/fhir+json'
HOST="http://localhost:$FIRE_PORT"
put() {
  fire_curl -o /dev/null -X PUT -H "$JSON" "$BASE/Patient/$1" \
    -d "{\"resourceType\":\"Patient\",\"id\":\"$1\",\"name\":[{\"family\":\"$2\",\"given\":[\"$3\"]}]}"
}
rows() {
  sqlite3 fire.db "SELECT 'current', id, version_id, '' FROM Patient UNION ALL SELECT 'history', id, version_id, history_operation FROM Patient_resource_history ORDER BY 2, 3, 1"
}
put p1 Chalmers Peter
put p1 Chalmers Pete
put p2 Windsor Mary
put p3 Levin Henry

echo '== before'
rows
echo '== the current version of p1 taken back'
fire_curl -X POST "$BASE/Patient/p1/_rollback/2"
echo
rows
echo '== a version that is not the current one'
fire_curl -X POST "$BASE/Patient/p1/_rollback/7"
echo
echo '== the only version taken back'
fire_curl -w ' %{http_code}\n' -X POST "$BASE/Patient/p1/_rollback/1"
fire_curl -o /dev/null -w '%{http_code}\n' "$BASE/Patient/p1"
rows

echo '== p2 and p3 deleted, p2 brought back'
fire_curl -X DELETE "$BASE/Patient/p2"
fire_curl -X DELETE "$BASE/Patient/p3"
fire_curl -X POST "$BASE/Patient/p2/\$undelete"
echo
rows
echo '== all deleted Patients brought back'
fire_curl -X POST "$HOST/admin/undelete/Patient"
echo
rows

echo '== p3 deleted again, a GET of the purge'
fire_curl -X DELETE "$BASE/Patient/p3"
fire_curl -i "$HOST/purgeschema/Patient"
echo
rows
echo '== the deleted purged'
fire_curl -X POST "$HOST/purgeschema/Patient"
echo
rows
fire_curl -o /dev/null -w '%{http_code}\n' "$BASE/Patient/p3"

echo '== the indexes'
sqlite3 fire.db "SELECT count(*) FROM sqlite_master WHERE type = 'index' AND sql IS NOT NULL"
fire_curl -X POST "$HOST/admin/indexes/drop"
echo
sqlite3 fire.db "SELECT count(*) FROM sqlite_master WHERE type = 'index' AND sql IS NOT NULL"
fire_curl -X POST "$HOST/admin/indexes/create"
echo
sqlite3 fire.db "SELECT count(*) FROM sqlite_master WHERE type = 'index' AND sql IS NOT NULL"

echo '== a search table dropped'
fire_curl -X POST "$HOST/admin/dropsearch/Patient/family"
echo
fire_curl -o /dev/null -w '%{http_code}\n' "$BASE/Patient?family=windsor"
fire_curl -o /dev/null -w '%{http_code}\n' -X PUT -H "$JSON" "$BASE/Patient/p4" -d '{"resourceType":"Patient","id":"p4","name":[{"family":"Doe"}]}'
echo '== and made again'
fire_curl -X POST "$HOST/admin/createsearch/Patient/family"
echo
sqlite3 fire.db "SELECT * FROM Patient_search_family"
fire_curl -o /dev/null -w '%{http_code}\n' "$BASE/Patient?family=windsor"
echo '== made a second time'
fire_curl -w ' %{http_code}\n' -X POST "$HOST/admin/createsearch/Patient/family"
echo '== what the routes refuse'
fire_curl -w ' %{http_code}\n' -X POST "$HOST/admin/dropsearch/Patient/gender"
fire_curl -w ' %{http_code}\n' -X POST "$HOST/admin/dropsearch/Patient/nonsense"
fire_curl -w ' %{http_code}\n' -X POST "$HOST/admin/undelete/Nonsense"
fire_stop
