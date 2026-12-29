# What the server answers at all: a path it has, and paths it has not.
. "$EXAMPLES/lib.sh"
fire_start

echo '== a type the server does not store'
fire_curl -i "$BASE/Nonsense/1"
echo '== the name of a type in other letters'
fire_curl -i "$BASE/patient/1"
echo '== an id that is not there'
fire_curl -i "$BASE/Patient/1"
echo
echo '== the base address is asked with POST alone'
fire_curl -i "$BASE"
echo '== a method a path does not take'
fire_curl -i -X OPTIONS "$BASE/Patient/1"
echo '== the head alone'
fire_curl -I "$BASE/metadata"
echo '== a status 503 for a request that is wrong'
fire_curl -o /dev/null -X PUT -H 'Content-Type: application/fhir+json' -d '{"resourceType":"DocumentReference","id":"d1","status":"current","content":[{"attachment":{"url":"http://example.org/x"}}],"date":"2020-01-01T10:00:00Z"}' "$BASE/DocumentReference/d1"
fire_curl -i -X PATCH -d '[{"op":"replace","path":"/date","value":"nonsense"}]' "$BASE/DocumentReference/d1"
echo
fire_stop
