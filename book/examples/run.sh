#!/bin/sh
# book/examples/run.sh -- run the examples of The fire Book again and hold
# what the server answers against what the books show.
#
#   book/examples/run.sh [<chapter-id>/<name>.sh ...]
#   book/examples/run.sh --write <chapter-id>/<name>.sh ...
#   book/examples/run.sh --normalise < what-was-printed > name.out
#
# An example is book/examples/<chapter-id>/<name>.sh, a script for sh, with
# what it prints beside it in <name>.out. Without a name all are run, in
# the order of their names; a name is taken from this directory, else as
# the path of a script anywhere. Each runs in a fresh, empty directory that
# is removed when it ended, and finds in its environment:
#
#   FIRE_ROOT     a tree of fire where the server was generated and built
#                 (default: the tree this script lies in)
#   FIRE          the server (default: $FIRE_ROOT/server/build/fire)
#   FIRE_WEBROOT  its web root (default: $FIRE_ROOT/server/wwwroot)
#   FIRE_PORT     the port its server listens on (default: 5757); nobody
#                 else may listen there
#   EXAMPLES      this directory: . "$EXAMPLES/lib.sh" gives fire_start,
#                 fire_stop, fire_curl and BASE (see there)
#
# What an example writes to the standard output is compared with its .out
# after what differs from run to run was replaced:
#
#   a UUID                                          <id>
#   an instant with a fraction of a second, as the
#     server stamps a resource with it
#     (2026-12-29T12:06:53.031+00:00, in JSON
#     \u002B for the plus sign)                     <time>
#   a date of HTTP (Tue, 29 Dec 2026 12:06:53 GMT)  <time>
#   localhost:5757, whatever the port is            localhost:<port>
#
# and a carriage return at the end of a line is left out (the lines of an
# answer's head have one). A time without a fraction of a second is data of
# the example and stays. An example fails where the two differ, where it
# has no .out, where it ends with a status other than 0, and where it
# leaves its server running; what it wrote to the standard error is shown
# then.
#
# --write runs the named examples and writes their .out anew: for looking
# at with a diff, not for making a failure go away. --normalise does the
# replacement alone, from the standard input to the standard output.
#
# Needs curl, and a server that was built.

EXAMPLES="$(cd "$(dirname "$0")" && pwd)"
CR="$(printf '\r')"

normalise() {
  sed -E \
    -e 's/[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}/<id>/g' \
    -e 's/[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]+(Z|(\+|-|\\u002[Bb])[0-9]{2}:[0-9]{2})/<time>/g' \
    -e 's/(Mon|Tue|Wed|Thu|Fri|Sat|Sun), [0-9]{2} (Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Oct|Nov|Dec) [0-9]{4} [0-9]{2}:[0-9]{2}:[0-9]{2} GMT/<time>/g' \
    -e 's/localhost:[0-9]+/localhost:<port>/g' \
    -e "s/$CR\$//" | awk '{ print }'
}

write=
case "${1:-}" in
  --normalise) normalise; exit ;;
  --write)
    write=1; shift
    if [ $# -eq 0 ]; then echo "examples: --write is given the examples to write" >&2; exit 2; fi ;;
  -*) echo "examples: no option $1 (--write, --normalise)" >&2; exit 2 ;;
esac

absolute() { case "$1" in /*) echo "$1" ;; *) echo "$PWD/$1" ;; esac; }
FIRE_ROOT="$(absolute "${FIRE_ROOT:-$EXAMPLES/../..}")"
[ -d "$FIRE_ROOT" ] && FIRE_ROOT="$(cd "$FIRE_ROOT" && pwd)"
FIRE="$(absolute "${FIRE:-$FIRE_ROOT/server/build/fire}")"
FIRE_WEBROOT="$(absolute "${FIRE_WEBROOT:-$FIRE_ROOT/server/wwwroot}")"
FIRE_PORT="${FIRE_PORT:-5757}"
export EXAMPLES FIRE_ROOT FIRE FIRE_WEBROOT FIRE_PORT

if [ ! -f "$FIRE" ] || [ ! -x "$FIRE" ] || [ ! -d "$FIRE_WEBROOT" ]; then
  echo "examples: no server at $FIRE with its web root $FIRE_WEBROOT: in $FIRE_ROOT run tools/generate.sh, mkdir -p server/build and scaly build server/fire.scaly -o server/build/fire, or set FIRE_ROOT to a tree where that was done" >&2
  exit 1
fi
if ! command -v curl > /dev/null 2>&1; then echo "examples: no curl" >&2; exit 1; fi
# (curl says 7 where nobody takes the connection)
curl -s -o /dev/null --max-time 2 "http://localhost:$FIRE_PORT/"
if [ $? -ne 7 ]; then
  echo "examples: somebody listens on port $FIRE_PORT: set FIRE_PORT to a free one" >&2
  exit 1
fi

WORK="$(mktemp -d)" || exit 1
dir=
cleanup() { rm -rf "$WORK"; [ -z "$dir" ] || rm -rf "$dir"; }
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# the examples to run, a line each: all, or the named ones -- and a name
# that is no example ends the run before anything is started
if [ $# -eq 0 ]; then
  ( cd "$EXAMPLES" && for f in */*.sh; do [ -f "$f" ] && echo "$f"; done ) | sort > "$WORK/list"
else
  for name in "$@"; do
    case "$name" in *.sh) ;; *) name="$name.sh" ;; esac
    if [ ! -f "$EXAMPLES/$name" ] && [ ! -f "$name" ]; then echo "examples: no example $name" >&2; exit 2; fi
    echo "$name"
  done > "$WORK/list"
fi

# Did an example leave its server running (it set a trap of its own, or was
# killed)? Then the server is ended here, by the process the example's
# fire_start wrote down.
left_behind() {
  [ -f "$1/fire.pid" ] || return 1
  pid="$(cat "$1/fire.pid")"
  case "$(ps -o comm= -p "$pid" 2>/dev/null)" in
    *"$(basename "$FIRE")") ;;
    *) return 1 ;;
  esac
  kill "$pid" 2>/dev/null
  n=0
  while kill -0 "$pid" 2>/dev/null && [ $n -lt 100 ]; do n=$((n + 1)); sleep 0.1 2>/dev/null || sleep 1; done
  return 0
}

ok=0; failed=0
while IFS= read -r name <&3; do
  label="${name%.sh}"
  if [ -f "$EXAMPLES/$name" ]; then script="$EXAMPLES/$name"
  elif [ -f "$name" ]; then script="$(absolute "$name")"
  else failed=$((failed + 1)); echo "$label: FAIL -- $name is not there any more"; continue
  fi
  expected="${script%.sh}.out"
  dir="$(mktemp -d)" || exit 1
  ( cd "$dir" && exec sh "$script" ) < /dev/null > "$WORK/raw" 2> "$WORK/err"
  status=$?
  normalise < "$WORK/raw" > "$WORK/got"
  why=
  if left_behind "$dir"; then why="it left its server running (ended now)"
  elif [ $status -ne 0 ]; then why="it ended with status $status"
  elif [ -n "$write" ]; then cp "$WORK/got" "$expected"
  elif [ ! -f "$expected" ]; then why="no ${expected##*/} beside it: book/examples/run.sh --write $name"
  elif ! diff -u "$expected" "$WORK/got" > "$WORK/diff"; then why="it does not print what ${expected##*/} has"
  fi
  if [ -z "$why" ]; then
    ok=$((ok + 1))
    if [ -n "$write" ]; then echo "$label: written"; else echo "$label: ok"; fi
  else
    failed=$((failed + 1))
    echo "$label: FAIL -- $why"
    [ -s "$WORK/diff" ] && sed 's/^/    /' "$WORK/diff"
    [ -s "$WORK/err" ] && sed 's/^/    | /' "$WORK/err"
  fi
  : > "$WORK/diff"
  rm -rf "$dir"; dir=
done 3< "$WORK/list"

if [ $failed -eq 0 ]; then
  echo "examples: $ok ok"
else
  echo "examples: $ok ok, $failed FAIL"; exit 1
fi
