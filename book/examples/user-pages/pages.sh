# What a browser gets: a file of the web root, and the HTML form of an
# answer of the API. (The fire Book, User's Guide, "The Pages the Server
# Serves".)
. "$EXAMPLES/lib.sh"
fire_start
HOST="${BASE%/fire}"
JSON='Content-Type: application/fhir+json'
HTML='Accept: text/html'

echo '== a script of the web root'
fire_curl -I "$HOST/js/Bundle.js" | sed -n '1p;/^Content-Type/p'
echo '== the address of the server itself'
fire_curl -i "$HOST/" | sed -n '1p;/^Content-Type/p;/<title>/p'
echo '== a directory, a file that is not there, another method'
fire_curl -I "$HOST/css/" | sed -n 1p
fire_curl -I "$HOST/nothing.html" | sed -n 1p
fire_curl -i -X POST "$HOST/index.html" | sed -n 1p

fire_curl -H "$JSON" -d '{"resourceType":"Patient","name":[{"family":"Chalmers","given":["Peter"]}],"gender":"male","birthDate":"1974-12-25"}' "$BASE/Patient" > created
id="$(sed -n 's/.*"id":"\([^"]*\)".*/\1/p' created)"

echo '== a search, asked for as a browser asks'
fire_curl -i -H "$HTML" "$BASE/Patient"
echo
echo '== a search saved as a file'
fire_curl -o Bundle.json "$BASE/Patient?family=Chalmers&_format=json"
sed 's/,"link".*//' Bundle.json
echo
echo '== a resource'
fire_curl -i -H "$HTML" "$BASE/Patient/$id" | sed -n "1p;/^Content-Type/p;/<title>/p;/<script/p;/<body/p"
echo '== a resource that is not there'
fire_curl -i -H 'Accept: text/html' "$BASE/Patient/nobody" |
  sed -n "1p;/^Content-Type/p;/<script/p;/id='json'/p"
echo '== the capability statement, and the script its page names'
fire_curl -i -H 'Accept: text/html' "$BASE/metadata" |
  sed -n "1p;/^Content-Type/p;/<script/p"
fire_curl -I "$HOST/js/CapabilityStatement.js" | sed -n 1p
echo '== _format=html at a read'
fire_curl -i "$BASE/Patient/$id?_format=html" | sed -n '1p;/^Content-Type/p'
echo '== _format at a search'
fire_curl -i "$BASE/Patient?family=nobody&_format=xml"
echo '== a Binary, asked for as a browser asks'
fire_curl -o /dev/null -X PUT -H "$JSON" -d '{"resourceType":"Binary","id":"page","contentType":"text/html","data":"PGI+eDwvYj4="}' "$BASE/Binary/page"
fire_curl -i -H "$HTML" "$BASE/Binary/page"
echo
fire_stop
