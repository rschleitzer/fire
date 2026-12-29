#!/bin/sh
# book/examples/install-configuring/settings.sh -- what the server says and
# how it ends where a setting is wrong: a database type it does not know, a
# connection string that is missing or asks for what the server does not
# have, an address it cannot take, a database it cannot open, a port
# somebody listens on. Run by book/examples/run.sh.
. "$EXAMPLES/lib.sh"
URL="http://localhost:$FIRE_PORT"

echo "== a database type the server does not know"
status=0
DatabaseType=Oracle ConnectionString="Data Source=fire.db" \
Kestrel__Endpoints__MyHttpEndpoint__Url="$URL" "$FIRE" || status=$?
echo "status $status"

echo "== the names of the three are case-sensitive"
status=0
DatabaseType=sqlite ConnectionString="Data Source=fire.db" \
Kestrel__Endpoints__MyHttpEndpoint__Url="$URL" "$FIRE" || status=$?
echo "status $status"

echo "== SQLite, and no file named"
status=0
DatabaseType=Sqlite Kestrel__Endpoints__MyHttpEndpoint__Url="$URL" "$FIRE" || status=$?
echo "status $status"

echo "== a keyword that asks for what the server does not have"
status=0
DatabaseType=PostgreSql ConnectionString="Host=localhost;Database=Fire;SSL Mode=Require" \
Kestrel__Endpoints__MyHttpEndpoint__Url="$URL" "$FIRE" || status=$?
echo "status $status"

echo "== an address without a port"
status=0
DatabaseType=Sqlite ConnectionString="Data Source=fire.db" \
Kestrel__Endpoints__MyHttpEndpoint__Url="http://localhost" "$FIRE" || status=$?
echo "status $status"

echo "== an address that asks for TLS"
status=0
DatabaseType=Sqlite ConnectionString="Data Source=fire.db" \
Kestrel__Endpoints__MyHttpEndpoint__Url="https://localhost:$FIRE_PORT" "$FIRE" || status=$?
echo "status $status"

echo "== a database that cannot be opened"
status=0
DatabaseType=Sqlite ConnectionString="Data Source=nowhere/fire.db" \
Kestrel__Endpoints__MyHttpEndpoint__Url="$URL" "$FIRE" || status=$?
echo "status $status"

echo "== a port somebody listens on"
fire_start
status=0
DatabaseType=Sqlite ConnectionString="Data Source=fire.db" \
Kestrel__Endpoints__MyHttpEndpoint__Url="$URL" "$FIRE" > second.log || status=$?
sed "s/port $FIRE_PORT/port <port>/" second.log
echo "status $status"

echo "== the address in the answers is the one the request named"
fire_curl -H 'Host: fhir.example.org' "$BASE/Patient?_count=1" \
  | grep -o '"url":"[^"]*"'
fire_stop
