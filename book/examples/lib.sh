# book/examples/lib.sh -- what an example of The fire Book starts and stops
# its server with. An example is a script for sh that book/examples/run.sh
# runs in a fresh, empty directory; it begins with
#
#   . "$EXAMPLES/lib.sh"
#
# and has then
#
#   fire_start   starts the server ($FIRE, with the web root $FIRE_WEBROOT)
#                on http://localhost:$FIRE_PORT with SQLite, its database
#                the file fire.db of the directory the example began in
#                (FIRE_HOME), and waits until
#                $BASE/metadata answers, 60 seconds at most. What the
#                server prints is appended to fire.log beside the database,
#                its process is in fire.pid. After a fire_stop a second
#                fire_start goes on with the same file.
#   fire_stop    ends the server (SIGTERM to its process) and waits until
#                it is gone
#   fire_curl    curl -s
#   BASE         http://localhost:$FIRE_PORT/fire
#
# A server that still runs when the example ends -- of itself, by a command
# that failed under set -e, by a signal -- is ended then: the script sets
# traps, and an example sets none of its own for EXIT, INT, TERM and HUP.

for fire_needed in FIRE FIRE_WEBROOT FIRE_PORT; do
  if eval "[ -z \"\${$fire_needed:-}\" ]"; then
    echo "lib.sh: $fire_needed is not set: an example is run by book/examples/run.sh" >&2
    exit 2
  fi
done

BASE="http://localhost:$FIRE_PORT/fire"
FIRE_HOME="$PWD"
FIRE_PID=

fire_curl() { curl -s "$@"; }

# Does somebody listen on the port? (curl says 7 where nobody takes the
# connection.)
fire_listening() {
  curl -s -o /dev/null --max-time 2 "http://localhost:$FIRE_PORT/" && return 0
  [ $? -ne 7 ]
}

# Is the server's process there? (One that ended and was not yet waited for
# still has its number: its state begins with Z.)
fire_running() {
  [ -n "$FIRE_PID" ] || return 1
  kill -0 "$FIRE_PID" 2>/dev/null || return 1
  case "$(ps -o stat= -p "$FIRE_PID" 2>/dev/null)" in Z*) return 1 ;; esac
  return 0
}

fire_start() {
  if [ -n "$FIRE_PID" ]; then
    echo "fire_start: the server runs already: fire_stop first" >&2; return 1
  fi
  if fire_listening; then
    echo "fire_start: somebody listens on port $FIRE_PORT: set FIRE_PORT to a free one" >&2; return 1
  fi
  DatabaseType=Sqlite ConnectionString="Data Source=$FIRE_HOME/fire.db" \
  Kestrel__Endpoints__MyHttpEndpoint__Url="http://localhost:$FIRE_PORT" \
  ASPNETCORE_WEBROOT="$FIRE_WEBROOT" "$FIRE" >> "$FIRE_HOME/fire.log" 2>&1 &
  FIRE_PID=$!
  echo "$FIRE_PID" > "$FIRE_HOME/fire.pid"
  fire_until=$(( $(date +%s) + 60 ))
  while :; do
    if ! fire_running; then
      echo "fire_start: the server ended, having said:" >&2; cat "$FIRE_HOME/fire.log" >&2
      wait "$FIRE_PID" 2>/dev/null || :
      FIRE_PID=; rm -f "$FIRE_HOME/fire.pid"
      return 1
    fi
    if curl -s -f -o /dev/null --max-time 5 "$BASE/metadata"; then return 0; fi
    if [ "$(date +%s)" -ge "$fire_until" ]; then
      echo "fire_start: $BASE/metadata did not answer in 60 seconds" >&2
      fire_stop
      return 1
    fi
    sleep 0.2 2>/dev/null || sleep 1
  done
}

fire_stop() {
  [ -n "$FIRE_PID" ] || return 0
  kill "$FIRE_PID" 2>/dev/null || :
  fire_until=$(( $(date +%s) + 30 ))
  while fire_running; do
    if [ "$(date +%s)" -ge "$fire_until" ]; then
      echo "fire_stop: the server did not end in 30 seconds and is killed" >&2
      kill -9 "$FIRE_PID" 2>/dev/null || :
      break
    fi
    sleep 0.1 2>/dev/null || sleep 1
  done
  wait "$FIRE_PID" 2>/dev/null || :
  FIRE_PID=
  rm -f "$FIRE_HOME/fire.pid"
  return 0
}

trap fire_stop EXIT
trap 'exit 129' HUP
trap 'exit 130' INT
trap 'exit 143' TERM
