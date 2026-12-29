# Loading: a loop of requests, and the same resources as one transaction.
. "$EXAMPLES/lib.sh"
set -e
fire_start
JSON='Content-Type: application/fhir+json'
echo '== a request each'
n=1
while [ $n -le 20 ]; do
  printf '{"resourceType":"Patient","id":"one-%s","gender":"other",' $n > patient.json
  printf '"name":[{"family":"Loaded","given":["Number %s"]}]}' $n >> patient.json
  fire_curl -o /dev/null -X PUT -H "$JSON" -d @patient.json "$BASE/Patient/one-$n"
  n=$((n+1))
done
fire_curl "$BASE/Patient?_summary=count" | grep -o '"total":[0-9]*'

echo '== one transaction'
{
  printf '{"resourceType":"Bundle","type":"transaction","entry":['
  n=1
  while [ $n -le 20 ]; do
    [ $n -gt 1 ] && printf ','
    printf '{"resource":{"resourceType":"Patient","id":"all-%s","gender":"other",' $n
    printf '"name":[{"family":"Loaded","given":["Number %s"]}]},' $n
    printf '"request":{"method":"PUT","url":"Patient/all-%s"}}' $n
    n=$((n+1))
  done
  printf ']}'
} > bundle.json
fire_curl -o answer.json -w '%{http_code}\n' -X POST -H "$JSON" -d @bundle.json "$BASE"
grep -o '"status":"[0-9]*"' answer.json | sort | uniq -c | sed 's/^ *//'
fire_curl "$BASE/Patient?_summary=count" | grep -o '"total":[0-9]*'

echo '== taken in without the checks'
fire_curl -o /dev/null -w '%{http_code}\n' -X PUT -H "$JSON" "$BASE/Patient/_history/moved-1" \
  -d '{"resourceType":"Patient","id":"moved-1","gender":"neither"}'
fire_curl -o /dev/null -w '%{http_code}\n' -X PUT -H "$JSON" "$BASE/Patient/moved-2" \
  -d '{"resourceType":"Patient","id":"moved-2","gender":"neither"}'
fire_curl "$BASE/Patient/moved-1"
echo
fire_stop
