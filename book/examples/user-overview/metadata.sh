# The capability statement.
. "$EXAMPLES/lib.sh"
fire_start

echo '== its head'
fire_curl -I "$BASE/metadata"
echo '== how it begins'
fire_curl "$BASE/metadata" > statement
cut -c1-157 statement
echo '== the types it names'
grep -o '{"type":"[A-Za-z]*","interaction"' statement | wc -l | tr -d ' '
echo '== what it says of a type'
grep -o '{"type":"Patient","interaction".*' statement | cut -c1-401
echo '== the search parameters of that type'
grep -o '{"type":"Patient","interaction".*' statement | sed 's/\]}.*//' | grep -o '"name":' | wc -l | tr -d ' '
echo '== how it ends'
grep -o '"interaction":\[{"code":"transaction"}.*' statement
echo
echo '== in XML'
fire_curl -I "$BASE/metadata?_format=xml" | grep '^Content-Type'
fire_stop
