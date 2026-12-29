#!/bin/bash
# tools/generate.sh -- everything the Scaly server is built from that is
# generated, none of it in git:
#   server/fire.scaly         the program: the model handed to the runtime
#   server/fire/Model.scaly   the model as one text of records, by
#                             codegen/scaly.dsl from model/fhir.xml
#   server/fire/Schema.scaly  upstream's schema and index scripts as records
#                             (tools/schema.sh)
#   server/wwwroot/           the web root: scripts and pages of the model
#                             (codegen/scaly.dsl), the documentation
#                             (upstream's DocBook and its stylesheet), the
#                             style sheets and images
#   packages/fireclient/      the search parameters of the model's resources
#                             for the client package (codegen/client.scm)
# The runtime itself is the package packages/fhir, written by hand.
# dazzle is on the PATH, or named by $DAZZLE. tools/measure.sh runs this
# before it builds.
#
# All of it is made in a directory of its own and takes the place of what was
# there only when it is whole: a run that fails changes nothing, and nothing
# of an earlier run stays (server/build is not generated and is let be).
set -eu
cd "$(dirname "$0")/.."
ROOT="$PWD"
export SP_ENCODING=utf-8
die() { echo "generate: $*" >&2; exit 1; }
dazzle="${DAZZLE:-dazzle}"
dazzle="$(command -v "$dazzle")" || die "no dazzle: ${DAZZLE:-dazzle} is not a program (it is looked for on the PATH, or DAZZLE names it)"
case "$dazzle" in /*) ;; *) dazzle="$ROOT/$dazzle" ;; esac
MADE="$(mktemp -d "${TMPDIR:-/tmp}/fire-generate.XXXXXX")"
trap 'rm -rf "$MADE"' EXIT
trap 'exit 130' INT TERM
mkdir "$MADE/tree"
# A stylesheet with an error does not stop dazzle: it says so in a message
# (:E:), goes on, and ends with status 1 (older ones with 0) -- both are
# looked at. The rule that failed is passed over and its element's children
# are processed as if it were not there: their files land outside server/,
# and the text of the model on the standard output, which is not kept.
run() {
  local status=0
  (cd "$MADE/tree" && "$dazzle" -t sgml -d "$ROOT/$1" "$ROOT/$2") > /dev/null 2> "$MADE/messages" || status=$?
  cat "$MADE/messages" >&2
  ! grep -q ':E:' "$MADE/messages" || die "$1 has errors"
  [ $status -eq 0 ] || die "dazzle ended with status $status on $1"
}
run codegen/scaly.dsl model/fhir.xml
run upstream/codegen/documentation.dsl documentation/fire.xml
mkdir -p "$MADE/tree/server/wwwroot/css"
cp upstream/codegen/css/* "$MADE/tree/server/wwwroot/css/"
cp upstream/codegen/img/* "$MADE/tree/server/wwwroot/"
for f in server/fire.scaly server/fire/Model.scaly server/wwwroot/index.html; do
  [ -s "$MADE/tree/$f" ] || die "no $f"
done
[ -d "$MADE/tree/packages/fireclient" ] || die "no packages/fireclient"
FIRE_OUT="$MADE/tree" tools/schema.sh fire
# what was made is what the head of this file lists, and nothing beside it
for f in "$MADE"/tree/* "$MADE"/tree/server/* "$MADE"/tree/packages/*; do
  case "${f#"$MADE"/tree/}" in
    server|packages|server/fire.scaly|server/fire|server/wwwroot|packages/fireclient) ;;
    *) die "${f#"$MADE"/tree/} was made, which no part of the server is" ;;
  esac
done
mkdir -p server
for f in server/fire.scaly server/fire server/wwwroot packages/fireclient; do
  rm -rf "$f"
  mv "$MADE/tree/$f" "$f"
done
