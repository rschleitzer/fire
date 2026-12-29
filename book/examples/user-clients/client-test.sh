#!/bin/sh
# The client's own test, tools/client-test, against the Scaly server.
# It needs scaly, the tool of the Scaly toolchain.
. "$EXAMPLES/lib.sh"
here=$(pwd)
(cd "$FIRE_ROOT" && scaly build tools/client-test/client-test.scaly -o "$here/client-test") || exit 1
fire_start
./client-test "$FIRE_PORT" book
echo "status $?"
fire_stop
