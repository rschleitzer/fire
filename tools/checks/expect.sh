#!/bin/bash
# tools/checks/expect.sh -- a request's body that comes late: `Expect:
# 100-continue` gets the interim answer before the body is sent (RFC 9110,
# 10.1.1) or the refusal at once, a body in pieces is put together, a
# refusal reaches a client that is still sending, and a connection opened
# after a minute without any is given as long as every other. That minute
# is waited for: the check takes over two minutes.
. "$(dirname "$0")/lib.sh"

cat > "$WORK/late.py" <<'PY'
# late.py PORT CASE -- one conversation over a socket; prints what came
import socket, sys, time
port, case = int(sys.argv[1]), sys.argv[2]
LIMIT = 16 * 1024 * 1024


def head(length, expect=True, version='1.1', method='POST', path='/fire/Patient'):
    text = '%s %s HTTP/%s\r\nHost: localhost\r\n' % (method, path, version)
    if length is not None:
        text += 'Content-Type: application/fhir+json\r\nContent-Length: %d\r\n' % length
    if expect:
        text += 'expect: 100-Continue\r\n'
    return (text + '\r\n').encode()


def patient(family):
    return ('{"resourceType":"Patient","name":[{"family":"%s"}]}' % family).encode()


def answer(s, wait=10):
    """The status of the next answer, 'nothing' in time, 'end' or 'reset';
    its body is read too."""
    s.settimeout(wait)
    data = b''
    try:
        while b'\r\n\r\n' not in data:
            got = s.recv(1)
            if not got:
                return 'end'
            data += got
        status = data[9:12].decode()
        length = 0
        for line in data.split(b'\r\n'):
            if line.lower().startswith(b'content-length:'):
                length = int(line.split(b':')[1])
        while length > 0:
            length -= len(s.recv(length))
        return status
    except socket.timeout:
        return 'nothing'
    except OSError:
        return 'reset'


s = socket.create_connection(('127.0.0.1', port))
said = []
if case == 'waits':
    # the interim answer, the body after it; twice on one connection
    for family in ('Waits', 'Again'):
        body = patient(family)
        s.sendall(head(len(body)))
        said.append(answer(s, 0.8))
        s.sendall(body)
        said.append(answer(s))
elif case == 'pieces-of-head':
    body = patient('Halves')
    text = head(len(body))
    s.sendall(text[:40])
    said.append(answer(s, 0.3))
    s.sendall(text[40:])
    said.append(answer(s, 0.8))
    s.sendall(body)
    said.append(answer(s))
elif case == 'at-once':
    body = patient('Atonce')
    s.sendall(head(len(body)) + body)
    said.append(answer(s))
    said.append(answer(s, 0.3))
elif case == 'pieces':
    body = patient('Pieces')
    s.sendall(head(len(body)))
    said.append(answer(s, 0.8))
    for i in range(0, len(body), 11):
        s.sendall(body[i:i + 11])
        time.sleep(0.1)
    said.append(answer(s))
elif case == 'not-asked':
    # no interim answer to who does not ask for one, or cannot know it
    for text in (head(len(patient('Silent')), False), head(len(patient('Silent')), True, '1.0')):
        s = socket.create_connection(('127.0.0.1', port))
        s.sendall(text)
        said.append(answer(s, 0.5))
        s.sendall(patient('Silent'))
        said.append(answer(s))
elif case == 'no-body':
    s.sendall(head(None, True, method='GET', path='/fire/metadata'))
    said.append(answer(s))
    said.append(answer(s, 0.3))
elif case == 'too-long':
    # refused by its head: no interim answer, the end of the connection
    s.sendall(head(LIMIT + 1))
    said.append(answer(s, 0.8))
    said.append(answer(s, 1))
elif case == 'too-long-at-once':
    # refused while the client sends, and the client reads the refusal
    # only when it has sent everything
    s.sendall(head(LIMIT + 1, False))
    try:
        for i in range(16):
            s.sendall(b' ' * (1024 * 1024))
            time.sleep(0.02)
        s.sendall(b' ')
        said.append('sent')
    except OSError:
        said.append('cut')
    said.append(answer(s, 2))
    said.append(answer(s, 2))
elif case == 'late':
    # the body two seconds and a half after the head
    body = patient('Late')
    s.sendall(head(len(body), False))
    said.append(answer(s, 2.5))
    if said[0] == 'nothing':
        s.sendall(body)
        said.append(answer(s))
elif case == 'kept':
    # two seconds and a half between two requests of one connection
    for wait in (2.5, 0):
        s.sendall(head(None, False, method='GET', path='/healthz'))
        said.append(answer(s))
        time.sleep(wait)
print(' '.join(said))
PY
late() { python3 "$WORK/late.py" "$PORT" "$1"; }

# one serving thread: the thread that was quiet is the one that is asked
start_server SCALY_WORKERS=1
is "the interim answer, then the answer; twice" "100 201 100 201" "$(late waits)"
is "both stored" "1 1" "$(total 'Patient?family=Waits') $(total 'Patient?family=Again')"
is "a head in two pieces" "nothing 100 201" "$(late pieces-of-head)"
is "head and body at once: the answer alone" "201 nothing" "$(late at-once)"
is "a body in pieces" "100 201" "$(late pieces)"
is "no interim answer without the header, none in HTTP/1.0" "nothing 201 nothing 201" "$(late not-asked)"
is "a request without a body" "200 nothing" "$(late no-body)"
is "a body over the limit is refused before it is sent" "413 end" "$(late too-long)"
is "... and its refusal reaches a client that sends it" "sent 413 end" "$(late too-long-at-once)"

# curl asks by itself for a body over a megabyte, and waits a second
python3 - > "$WORK/bundle.json" <<'PY'
import json
print(json.dumps({'resourceType': 'Bundle', 'type': 'transaction', 'entry': [
    {'resource': {'resourceType': 'Patient', 'name': [{'family': 'Big', 'text': 'x' * 6000}]},
     'request': {'method': 'POST', 'url': 'Patient'}} for i in range(200)]}))
PY
big() { curl -s -v -o /dev/null -w '%{http_code}' -X POST -H 'Content-Type: application/fhir+json' --data-binary @"$WORK/bundle.json" "$BASE" 2> "$WORK/curl.log"; }
is "curl with a bundle over a megabyte" 200 "$(big)"
holds "curl was told to go on" grep -q '^< HTTP/1.1 100 Continue' "$WORK/curl.log"

sleep 64
is "after a minute's quiet: a body that comes late" "nothing 201" "$(late late)"
sleep 64
is "after a minute's quiet: a connection kept between two requests" "200 200" "$(late kept)"
is "nothing was lost" "1 200" "$(total 'Patient?family=Late') $(total 'Patient?family=Big')"
holds "the server still runs" alive
finish
