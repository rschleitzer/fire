#!/bin/bash
# tools/checks/alive.sh -- the server starts on an empty database, answers,
# and ends when it is told to.
. "$(dirname "$0")/lib.sh"
start_server
is "the capability statement" 200 "$(status GET metadata)"
is "a Patient created" 201 "$(post Patient '{"resourceType":"Patient","name":[{"family":"Alive"}]}')"
is "found again" 1 "$(total 'Patient?family=Alive')"
holds "the server still runs" alive
finish
