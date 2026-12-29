# How the program ends: a start that fails, and the end on SIGTERM while a
# transaction runs and another client holds a connection without a word.
. "$EXAMPLES/lib.sh"

echo '== a database the runtime has no provider for'
DatabaseType=Oracle "$FIRE"; echo "status $?"

fire_start
echo '== a port somebody listens on'
said=$(DatabaseType=Sqlite ConnectionString="Data Source=$PWD/other.db" \
Kestrel__Endpoints__MyHttpEndpoint__Url="http://localhost:$FIRE_PORT" "$FIRE"); status=$?
# (the port differs from run to run)
echo "$said" | sed "s/port $FIRE_PORT\$/port <port>/"; echo "status $status"

# a transaction of 4000 Patients
{
  printf '{"resourceType":"Bundle","type":"transaction","entry":['
  i=0
  while [ $i -lt 4000 ]; do
    [ $i -eq 0 ] || printf ','
    printf '{"resource":{"resourceType":"Patient","name":[{"family":"Load%d","given":["A","B"]}],"birthDate":"1970-01-01","identifier":[{"system":"urn:x","value":"%d"}]},"request":{"method":"POST","url":"Patient"}}' $i $i
    i=$((i + 1))
  done
  printf ']}'
} > bundle.json

echo '== SIGTERM while the transaction runs'
# a client that asks once and then holds its connection
(printf 'GET /healthz HTTP/1.1\r\nHost: localhost\r\n\r\n'; sleep 30) | nc 127.0.0.1 "$FIRE_PORT" > /dev/null 2>&1 &
holder=$!
fire_curl -o answer.json -w '%{http_code}\n' -H 'Content-Type: application/fhir+json' --data-binary @bundle.json "$BASE" > status.txt &
asker=$!
sleep 0.5
kill -TERM "$FIRE_PID"
wait "$FIRE_PID"; echo "the server ended with status $?"
FIRE_PID=; rm -f fire.pid
wait "$asker"; echo "the transaction was answered with $(cat status.txt)"
echo "entries created: $(grep -o '"status":"201' answer.json | wc -l | tr -d ' ')"
kill "$holder" 2> /dev/null
echo '== what the server said'
cat fire.log
