#!/bin/sh
# The example client of the chapter: built where packages/ lies, run against
# a server of its own. It needs scaly, the tool of the Scaly toolchain.
. "$EXAMPLES/lib.sh"
here=$(pwd)
(cd "$FIRE_ROOT" && scaly build "$EXAMPLES/user-clients/client.scaly" -o "$here/client") || exit 1
fire_start
./client "$FIRE_PORT"
echo "status $?"
fire_stop
./client "$FIRE_PORT"
echo "status $?"
