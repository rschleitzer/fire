# PATCH: a JSON Patch (RFC 6902) on a stored resource.
. "$EXAMPLES/lib.sh"
fire_start
JSON='Content-Type: application/fhir+json'
PATCH='Content-Type: application/json-patch+json'

fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Patient","id":"pat4","name":[{"family":"Chalmers","given":["Peter"]}],"gender":"male","birthDate":"1974-12-25"}' "$BASE/Patient/pat4"

echo '== replace'
fire_curl -i -X PATCH -H "$PATCH" -d '[{"op":"replace","path":"/gender","value":"female"}]' "$BASE/Patient/pat4"
echo
echo '== all six operations'
fire_curl -X PATCH -H "$PATCH" -d '[
  {"op":"add","path":"/name/0/given/-","value":"James"},
  {"op":"add","path":"/active","value":true},
  {"op":"remove","path":"/birthDate"},
  {"op":"copy","from":"/name/0","path":"/name/1"},
  {"op":"replace","path":"/name/1/family","value":"Windsor"},
  {"op":"move","from":"/name/1","path":"/name/0"},
  {"op":"test","path":"/gender","value":"female"}
]' "$BASE/Patient/pat4"
echo
echo '== a test that fails: nothing is changed'
fire_curl -i -X PATCH -H "$PATCH" -d '[{"op":"replace","path":"/gender","value":"male"},{"op":"test","path":"/active","value":false}]' "$BASE/Patient/pat4"
echo
fire_curl -I "$BASE/Patient/pat4" | grep ETag
echo '== If-Match with a version that is not the current one'
fire_curl -i -X PATCH -H "$PATCH" -H 'If-Match: W/"1"' -d '[{"op":"replace","path":"/gender","value":"male"}]' "$BASE/Patient/pat4"
echo
echo '== what is refused'
fire_curl -X PATCH -H "$PATCH" -d '{"op":"replace","path":"/gender","value":"male"}' "$BASE/Patient/pat4"
echo
fire_curl -X PATCH -H "$PATCH" -d '[{"op":"increment","path":"/gender","value":1}]' "$BASE/Patient/pat4"
echo
fire_curl -X PATCH -H "$PATCH" -d '[{"op":"replace","path":"/nothing","value":1}]' "$BASE/Patient/pat4"
echo
fire_curl -X PATCH -H "$PATCH" -d '[{"op":"replace","path":"gender","value":"male"}]' "$BASE/Patient/pat4"
echo
fire_curl -X PATCH -H "$PATCH" -d '[{"op":"add","path":"/name/7","value":{}}]' "$BASE/Patient/pat4"
echo
fire_curl -X PATCH -H "$PATCH" -d '[{"op":"replace","path":"/gender"}]' "$BASE/Patient/pat4"
echo
fire_curl -X PATCH -H "$PATCH" -d '[{"op":"replace","path":"/gender","value":"male"}]' "$BASE/Patient/nobody"
echo
echo '== what comes out is not validated'
fire_curl -X PATCH -H "$PATCH" -d '[{"op":"replace","path":"/gender","value":"m"}]' "$BASE/Patient/pat4"
echo
echo '== but the type stays'
fire_curl -X PATCH -H "$PATCH" -d '[{"op":"replace","path":"/resourceType","value":"Group"}]' "$BASE/Patient/pat4"
echo
fire_curl -X PATCH -H "$PATCH" -d '[{"op":"remove","path":"/resourceType"}]' "$BASE/Patient/pat4"
echo
fire_stop
