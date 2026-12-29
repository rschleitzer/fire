# The pieces of tools/throughput.sh that need no load generator, against a
# server of one's own: the data it loads, a look at what the scenarios
# will find, and what the kernel counted of the server's process.
# (The fire Book, User's Guide, "What It Does in a Second".) Needs python3.
. "$EXAMPLES/lib.sh"
fire_start

echo '== the load: 200 Patients and an Observation each'
python3 "$FIRE_ROOT/tools/throughput/load.py" "http://localhost:$FIRE_PORT" 200

echo '== what the scenario "search" finds for one family name'
fire_curl -H 'Accept: application/fhir+json' "$BASE/Patient?family=fam07x&_count=10&_elements=name" | tr ',' '\n' | grep -c '"family"'
echo '== what the scenario "reference" finds for one Patient'
fire_curl -H 'Accept: application/fhir+json' "$BASE/Observation?subject=Patient/tp0042&_summary=count" | sed 's/.*"total":\([0-9]*\).*/total \1/'
echo

echo '== the numbers rusage.py prints of the server process'
python3 "$FIRE_ROOT/tools/throughput/rusage.py" "$FIRE_PID" | wc -w | tr -d ' '
fire_stop
