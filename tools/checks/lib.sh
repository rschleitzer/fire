# tools/checks/lib.sh -- what the checks under tools/checks share. A check is
# a shell script that sources this file, starts a server of its own on a
# database of its own, asks it, and ends with `finish`.
#
#   FIRE_SERVER       the server to check         (server/build/fire)
#   FIRE_WEBROOT      the web root it serves      (server/wwwroot)
#   FIRE_CHECK_PORT   the port it listens on      (5587)
#   FIRE_CHECK_PG     a PostgreSQL to use in place of SQLite: a connection
#                     string WITHOUT its Database (the check names one of
#                     its own for every start and the server makes it)
#
# Nothing but the server a check started is stopped, and a port that is
# taken ends the check.
ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
SERVER="${FIRE_SERVER:-$ROOT/server/build/fire}"
WEBROOT="${FIRE_WEBROOT:-$ROOT/server/wwwroot}"
PORT="${FIRE_CHECK_PORT:-5587}"
HOST="http://127.0.0.1:$PORT"
BASE="$HOST/fire"
WORK="$(mktemp -d "${TMPDIR:-/tmp}/fire-check.XXXXXX")"
NAME="$(basename "$0" .sh)"
SERVER_PID=
DATABASES=0
passed=0
failed=0

[ -x "$SERVER" ] || { echo "$NAME: no server at $SERVER (tools/generate.sh, then scaly build)" >&2; exit 2; }

listening() { lsof -nP -iTCP:"$PORT" -sTCP:LISTEN > /dev/null 2>&1; }

stop_server() {
  if [ -n "$SERVER_PID" ]; then
    kill "$SERVER_PID" 2> /dev/null
    wait "$SERVER_PID" 2> /dev/null
    SERVER_PID=
  fi
}
trap 'stop_server; rm -rf "$WORK"' EXIT
trap 'exit 130' INT TERM

# is the server this check started still running
alive() { [ -n "$SERVER_PID" ] && kill -0 "$SERVER_PID" 2> /dev/null; }

# start_server [NAME=value ...] -- a server on a NEW, empty database, with
# the settings given in addition; waits until it answers. The log of the
# last start is $WORK/server.log.
start_server() {
  stop_server
  listening && { echo "$NAME: port $PORT is taken" >&2; exit 2; }
  DATABASES=$((DATABASES + 1))
  if [ -n "${FIRE_CHECK_PG:-}" ]; then
    set -- "DatabaseType=PostgreSql" "ConnectionString=$FIRE_CHECK_PG;Database=check_${NAME//[^a-z0-9]/_}_$$_$DATABASES" "$@"
  else
    set -- "DatabaseType=Sqlite" "ConnectionString=Data Source=$WORK/fire$DATABASES.db" "$@"
  fi
  start_plain "$@"
  local n=0
  until curl -s -o /dev/null "$HOST/readyz"; do
    n=$((n + 1))
    if [ $n -gt 300 ] || ! alive; then
      echo "$NAME: the server did not start" >&2; tail -5 "$WORK/server.log" >&2; exit 2
    fi
    sleep 0.1
  done
}

# start_plain NAME=value ... -- the server with exactly these settings and
# the port; does not wait (for a check of what a start says or refuses)
start_plain() {
  env "Kestrel__Endpoints__MyHttpEndpoint__Url=http://localhost:$PORT" \
      "ASPNETCORE_WEBROOT=$WEBROOT" "$@" "$SERVER" > "$WORK/server.log" 2>&1 &
  SERVER_PID=$!
}

# status METHOD path [curl arguments ...] -- the status of an answer; the
# body is left in $WORK/body, the header fields in $WORK/head. A path that
# begins with / is the host's, any other the FHIR base's, and the empty
# one the base itself (where a Bundle is posted).
status() {
  local method="$1" path="$2"; shift 2
  case "$path" in /*) path="$HOST$path" ;; '') path="$BASE" ;; *) path="$BASE/$path" ;; esac
  curl -s -g -o "$WORK/body" -D "$WORK/head" -w '%{http_code}' -X "$method" "$@" "$path"
}

# post Type '{...}' / put Type/id '{...}' -- a resource written, the status
post() { status POST "$1" -H 'Content-Type: application/fhir+json' --data-binary "$2"; }
put() { status PUT "$1" -H 'Content-Type: application/fhir+json' --data-binary "$2"; }

# total 'Type?query' -- how many resources a search finds (its Bundle's total)
total() { curl -s -g "$BASE/$1" | python3 -c 'import json,sys; print(json.load(sys.stdin).get("total"))' 2> /dev/null; }

# is 'what is checked' expected actual
is() {
  if [ "$2" = "$3" ]; then
    passed=$((passed + 1))
  else
    failed=$((failed + 1))
    echo "$NAME: FAIL -- $1: expected $2, got $3"
  fi
}

# holds 'what is checked' command ... -- the command must succeed
holds() {
  local what="$1"; shift
  if "$@" > /dev/null 2>&1; then passed=$((passed + 1)); else failed=$((failed + 1)); echo "$NAME: FAIL -- $what"; fi
}

finish() {
  stop_server
  if [ $failed -eq 0 ]; then
    echo "$NAME: passed -- $passed checks"
  else
    echo "$NAME: FAILED -- $failed of $((passed + failed)) checks"
    exit 1
  fi
}
