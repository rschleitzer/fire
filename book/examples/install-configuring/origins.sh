# Changes that a page of another origin asks for: what the server answers a
# browser that sends one, and the setting Origins, which names an origin whose
# pages may change data. curl says here what a browser would say.
. "$EXAMPLES/lib.sh"
set -e
JSON='Content-Type: application/fhir+json'
PATIENT='{"resourceType":"Patient","id":"p1"}'
put() { fire_curl -o /dev/null -w '%{http_code}\n' -X PUT -H "$JSON" "$@" -d "$PATIENT" "$BASE/Patient/p1"; }

fire_start
echo '== a page of another origin'
fire_curl -i -X PUT -H "$JSON" -H 'Origin: https://app.example.org' -d "$PATIENT" "$BASE/Patient/p1"
echo
echo '== it reads, and it searches with a form'
fire_curl -o /dev/null -w '%{http_code}\n' -H 'Origin: https://app.example.org' "$BASE/Patient"
fire_curl -o /dev/null -w '%{http_code}\n' -H 'Origin: https://app.example.org' -d 'gender=female' "$BASE/Patient/_search"
echo '== a program that is no browser'
put
echo '== a page of the server itself'
put -H "Origin: http://localhost:$FIRE_PORT" -H 'Sec-Fetch-Site: same-origin'
echo '== behind a proxy that hands on the Host, and behind one that does not'
put -H 'Origin: https://fhir.example.org' -H 'Host: fhir.example.org'
put -H 'Origin: https://fhir.example.org'
fire_stop

echo '== the origin named'
: > fire.log
Origins__0='*'
Origins__1=https://app.example.org
Origins__2=https://other.example.org/
export Origins__0 Origins__1 Origins__2
fire_start
cat fire.log
put -H 'Origin: https://app.example.org' -H 'Sec-Fetch-Site: cross-site'
echo '== one that is not'
put -H 'Origin: https://other.example.org'
fire_stop
