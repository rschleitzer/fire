#!/bin/bash
# tools/pages-test.sh [web root] -- the page scripts of the generated web
# root (server/wwwroot, by tools/generate.sh) run under node on resources
# whose values are markup: no value becomes markup, Save keeps every value,
# and the buttons do what they say (tools/pages-test/pages-test.mjs). No
# browser and no server are needed. NODE names another node than the
# PATH's (22 or newer).
set -eu
here="$(cd "$(dirname "$0")" && pwd)"
root="${1:-$here/../server/wwwroot}"
[ -s "$root/js/Elements.js" ] || { echo "pages-test: no scripts in $root/js (tools/generate.sh)" >&2; exit 2; }
exec "${NODE:-node}" "$here/pages-test/pages-test.mjs" "$root"
