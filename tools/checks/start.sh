#!/bin/bash
# tools/checks/start.sh -- what the server refuses at its start, and what it
# says there: a setting that asks for what it does not do, a database it
# cannot use, a port that is taken, seed data and upgrade steps that do not
# go in. A refused start ends with a status that is not 0 and a line that
# says why, before the server listens.
#
# The cases with a PostgreSQL run where FIRE_CHECK_PG names one (lib.sh);
# those of the upgrade steps where `scaly` is on the PATH and FIRE_SERVER is
# not set: they build four servers whose model has steps.
. "$(dirname "$0")/lib.sh"
unset DatabaseType ConnectionString SeedDataPath externalUrl
URL=Kestrel__Endpoints__MyHttpEndpoint__Url

# said 'text' -- is it in the log of the last start
said() { grep -qF -- "$1" "$WORK/server.log"; }
unsaid() { ! said "$1"; }

# refused 'what' status 'text' NAME=value ... -- a start that must end, with
# the status and the text in its log
refused() {
  local what="$1" expected="$2" text="$3" n=0 got; shift 3
  stop_server
  start_plain "$@"
  while alive && [ $n -lt 150 ]; do sleep 0.1; n=$((n + 1)); done
  if alive; then
    got="a server that runs (/readyz: $(status GET /readyz), Patient: $(status GET Patient))"
    stop_server
  else
    wait "$SERVER_PID"; got=$?
    SERVER_PID=
  fi
  is "$what: the status" "$expected" "$got"
  holds "$what: says '$text'" said "$text"
  holds "$what: does not listen" unsaid "Now listening"
}

# started NAME=value ... -- a start that must work, waited for
started() {
  local n=0
  stop_server
  start_plain "$@"
  until curl -s -o /dev/null "$HOST/readyz"; do
    n=$((n + 1))
    if [ $n -gt 300 ] || ! alive; then return 1; fi
    sleep 0.1
  done
}

# runs 'what' NAME=value ... -- it starts, is ready and stores a resource
runs() {
  local what="$1"; shift
  started "$@"
  is "$what: ready" 200 "$(status GET /readyz)"
  is "$what: a Patient is stored" 201 "$(post Patient '{"resourceType":"Patient","name":[{"family":"Start"}]}')"
}

# --- which database ---
refused "Sqlite without a ConnectionString" 2 "ConnectionString is not set" DatabaseType=Sqlite
refused "SqlServer without a ConnectionString" 2 "ConnectionString is not set" DatabaseType=SqlServer
refused "an unknown DatabaseType" 2 "Unsupported database type: MySql" DatabaseType=MySql "ConnectionString=Data Source=$WORK/a.db"
refused "a string that is none" 2 "ConnectionString cannot be read" DatabaseType=Sqlite "ConnectionString=$WORK/a.db"

# --- SQLite: a file, that can be written ---
sqlite() { local what="$1" text="$2" string="$3"; shift 3; refused "SQLite, $what" 2 "$text" DatabaseType=Sqlite "ConnectionString=$string" "$@"; }
sqlite "another database's string" "names no SQLite database" "Host=localhost;Database=Fire;Username=postgres"
sqlite "an empty Data Source" "names no SQLite database" "Data Source="
sqlite "in memory" "must be the path of a file" "Data Source=:memory:"
sqlite "a Password" "cannot encrypt a SQLite database" "Data Source=$WORK/a.db;Password=secret"
sqlite "Mode=ReadOnly" "Mode=ReadOnly" "Data Source=$WORK/a.db;Mode=ReadOnly"
sqlite "Mode=Memory" "Mode=Memory" "Data Source=$WORK/a.db;Mode=Memory"
sqlite "Mode=ReadWrite without the file" "Mode=ReadWriteCreate makes one" "Data Source=$WORK/a.db;Mode=ReadWrite"
holds "no refused start made a file" test ! -e "$WORK/a.db"
refused "SQLite, a directory that is not there" 3 "Cannot open the SQLite database" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/none/a.db"

runs "SQLite, a quoted file name and other keywords" DatabaseType=Sqlite "ConnectionString=data source=\"$WORK/a;b.db\";Mode=ReadWriteCreate;Cache=Shared"
holds "the file of the quoted name is there" test -s "$WORK/a;b.db"
holds "a keyword that is not read is named" said "The connection string's Cache is not read by this server"
holds "one that is read is not" unsaid "Mode is not read"
runs "SQLite, Mode=ReadWrite with the file" DatabaseType=Sqlite "ConnectionString=Filename='$WORK/a;b.db';Mode=ReadWrite"
stop_server

if [ "$(id -u)" -ne 0 ]; then
  mkdir "$WORK/kept"; cp "$WORK/a;b.db" "$WORK/kept/a.db"
  chmod 444 "$WORK/kept/a.db"
  refused "SQLite, a file that can only be read" 3 "Cannot write the SQLite database" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/kept/a.db"
  chmod 644 "$WORK/kept/a.db"; chmod 555 "$WORK/kept"
  refused "SQLite, a directory that can only be read" 3 "Cannot write the SQLite database" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/kept/a.db"
  chmod 755 "$WORK/kept"
  runs "SQLite, the same file when it can be written" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/kept/a.db"
  stop_server
else
  echo "$NAME: skipped, runs as root: a file that can only be read"
fi

python3 - "$WORK/a;b.db" << 'EOF'
import sqlite3, sys
db = sqlite3.connect(sys.argv[1])
db.execute("UPDATE fire_meta_dbinfo SET value = '99.0.0' WHERE name = 'version'")
db.commit()
EOF
refused "a database newer than the software" 3 "Database version 99.0.0 is newer than software version" DatabaseType=Sqlite "ConnectionString=Data Source=\"$WORK/a;b.db\""
holds "and nothing is said to be refused by the library" unsaid "refused:"

# --- what asks for a session the server does not have ---
PG_NONE="Host=127.0.0.1;Port=1;Database=Fire;Username=postgres"
for mode in "SSL Mode=Require" "SslMode=VerifyCA" "ssl mode=verifyfull" "Channel Binding=Require" "Require Auth=ScramSHA256" "GSS Encryption Mode=Require"; do
  refused "PostgreSQL, $mode" 2 "The connection string asks for" DatabaseType=PostgreSql "ConnectionString=$PG_NONE;$mode"
done
refused "PostgreSQL, a string without a Host" 2 "names no Host" DatabaseType=PostgreSql "ConnectionString=Database=fire;Username=postgres;Password=quiet"
refused "PostgreSQL, a Port that is none" 2 "Port is no port number" DatabaseType=PostgreSql "ConnectionString=Host=127.0.0.1;Port=54x;Username=postgres"
refused "PostgreSQL, SSL Mode=Prefer" 3 "is not encrypted" DatabaseType=PostgreSql "ConnectionString=$PG_NONE;SSL Mode=Prefer"
refused "PostgreSQL, a misspelt keyword" 3 "The connection string's Pasword is not read" DatabaseType=PostgreSql "ConnectionString=$PG_NONE;Pasword=quiet"
holds "its value is not said" unsaid quiet
refused "PostgreSQL, SSL Mode=Disable" 3 "Cannot connect to PostgreSQL" DatabaseType=PostgreSql "ConnectionString=$PG_NONE;SSL Mode=Disable"
holds "nothing is said of encryption on the loopback" unsaid "encrypted"

MS_NONE="Server=127.0.0.1,1;Database=Fire;User Id=sa;Password=none"
for mode in "Encrypt=Strict" "TrustServerCertificate=False" "TrustServerCertificate=Mandatory" "Encrypt=True;Trust Server Certificate=no" "TrustServerCertificate=True;HostNameInCertificate=db" "Column Encryption Setting=Enabled"; do
  refused "SQL Server, $mode" 2 "The connection string" DatabaseType=SqlServer "ConnectionString=$MS_NONE;$mode"
done
refused "SQL Server, Encrypt=False with TrustServerCertificate=False" 3 "Cannot connect to SQL Server" DatabaseType=SqlServer "ConnectionString=$MS_NONE;Encrypt=False;TrustServerCertificate=False"

# --- where it listens ---
FILE="ConnectionString=Data Source=$WORK/url.db"
refused "a URL without a port" 2 "must name a host and a port" DatabaseType=Sqlite "$FILE" "$URL=http://localhost"
refused "a URL that is none" 2 "must name a host and a port" DatabaseType=Sqlite "$FILE" "$URL=localhost:$PORT"
refused "a port that is none" 2 "must name a host and a port" DatabaseType=Sqlite "$FILE" "$URL=http://localhost:99999"
refused "an https URL" 2 "asks for https" DatabaseType=Sqlite "$FILE" "$URL=https://localhost:$PORT"
holds "no refused start made a database" test ! -e "$WORK/url.db"
runs "another host" DatabaseType=Sqlite "$FILE" "$URL=http://0.0.0.0:$PORT/"
holds "says where it listens" said "this server listens on 127.0.0.1 alone"

# a second server on the port of the one that runs
first=$SERVER_PID; SERVER_PID=
refused "a port that is taken" 4 "Cannot listen on port $PORT" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/second.db"
holds "and its database is not touched" test ! -e "$WORK/second.db"
SERVER_PID=$first
is "the first server answers" 200 "$(status GET /readyz)"

# --- seed data ---
mkdir "$WORK/seed"
echo '{"resourceType":"Bundle","type":"collection","entry":[{"resource":{"resourceType":"Patient","id":"good","name":[{"family":"Good"}]}}]}' > "$WORK/seed/a.json"
echo '{"resourceType":"Bundle","entry":[' > "$WORK/seed/b.json"
echo '{"resourceType":"Patient","id":"alone"}' > "$WORK/seed/c.json"
echo '{"resourceType":"Bundle","type":"collection","entry":[{"resource":{"resourceType":"Patient","id":"also"}},{"resource":{"resourceType":"Patient","active":true}}]}' > "$WORK/seed/d.json"
runs "a server with seed data" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/seeded.db" "SeedDataPath=$WORK/seed"
is "what is good went in" 200 "$(status GET Patient/good)"
holds "a file that is no JSON is named" said "seed/b.json cannot be read as a JSON object"
holds "a file that is no Bundle is named" said "seed/c.json is no Bundle"
holds "a file with a refused resource is named" said "1 of the resources of $WORK/seed/d.json failed"
holds "and all are counted" said "Seed data: 2 created, 0 updated, 1 failed."
runs "a SeedDataPath that is not there" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/unseeded.db" "SeedDataPath=$WORK/nowhere"
holds "is named" said "There is no directory $WORK/nowhere"
stop_server

# --- upgrade steps ---
# stepped 'the versions' 'the records of the steps' -- a server of the model
# in the tree with these steps, built in $WORK/stepped
stepped() {
  rm -rf "$WORK/stepped"
  mkdir -p "$WORK/stepped/server/build" "$WORK/stepped/packages"
  cp -R "$ROOT/server/fire.scaly" "$ROOT/server/fire" "$WORK/stepped/server/"
  cp -R "$ROOT/packages/fhir" "$WORK/stepped/packages/"
  python3 - "$WORK/stepped/server/fire/Model.scaly" "$1" "$2" << 'EOF' || return 1
import sys
path, versions, steps = sys.argv[1:]
text = open(path, encoding="utf-8").read()
none = '    record(out, "@@=:upgrades\\n\\n")\n'
assert text.count(none) == 1, "the model has steps of its own"
made = '    record(out, "@@=:upgrades\\n%s\\n")\n' % versions
for step in steps.split("|"):
    if step:
        assert text.count('"@@=:version\\n5.0.0\\n"') == 1, "the model is of another version"
        text = text.replace('"@@=:version\\n5.0.0\\n"', '"@@=:version\\n5.0.1\\n"')
        made += '    record(out, "@@U:%s\\n")\n' % step.replace("/", "\\n")
open(path, "w", encoding="utf-8").write(text.replace(none, made))
EOF
  (cd "$WORK/stepped" && scaly build server/fire.scaly -o server/build/fire) > "$WORK/build.log" 2>&1
}
if [ -z "${FIRE_SERVER:-}" ] && command -v scaly > /dev/null; then
  SERVER="$WORK/stepped/server/build/fire"
  holds "a server with steps that do not rise builds" stepped "5.0.2 5.0.1" ""
  refused "upgrade steps that do not rise" 3 "are not in order: 5.0.1 stands behind 5.0.2" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/order.db"
  holds "a server with a step beyond the model's version builds" stepped "5.0.2" ""
  refused "an upgrade step beyond the model's version" 3 "step 5.0.2 is beyond its own version 5.0.0" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/beyond.db"
  # (the databases to upgrade: as the server without steps made them)
  cp "$WORK/unseeded.db" "$WORK/action.db"; cp "$WORK/unseeded.db" "$WORK/news.db"
  holds "a server with an unknown action builds" stepped "5.0.1" "5.0.1/recreatestorage/"
  refused "an upgrade action that is not known" 3 "action recreatestorage is not known" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/action.db"
  holds "a server with a type's seed data builds" stepped "5.0.1" "5.0.1/newresource Patient/"
  refused "an upgrade whose seed data fail" 3 "The seed data of Patient did not go in: 1 resources failed" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/news.db" "SeedDataPath=$WORK/seed"
  rm "$WORK/seed/d.json"
  runs "the same upgrade with seed data that go in" DatabaseType=Sqlite "ConnectionString=Data Source=$WORK/news.db" "SeedDataPath=$WORK/seed"
  holds "is done" said "Database upgraded to 5.0.1."
  SERVER="$ROOT/server/build/fire"
else
  echo "$NAME: skipped, no scaly on the PATH or FIRE_SERVER set: the upgrade steps"
fi

# --- a PostgreSQL that is there ---
if [ -n "${FIRE_CHECK_PG:-}" ]; then
  PG="ConnectionString=$FIRE_CHECK_PG;Database=check_start_$$"
  refused "a PostgreSQL that is there, SSL Mode=Require" 2 "cannot encrypt its session with PostgreSQL" DatabaseType=PostgreSql "$PG;SSL Mode=Require"
  runs "a PostgreSQL, SSL Mode=Prefer" DatabaseType=PostgreSql "$PG;SSL Mode=Prefer;Maximum Pool Size=5"
  holds "says that the session is not encrypted" said "is not encrypted"
  holds "names the keyword it does not read" said "Maximum Pool Size is not read"
  runs "a PostgreSQL, nothing said of encryption" DatabaseType=PostgreSql "$PG"
  holds "on the loopback nothing is said either" unsaid "encrypted"
else
  echo "$NAME: skipped, no PostgreSQL: the starts on one (FIRE_CHECK_PG)"
fi
finish
