# tools/checks/parameters.py -- every search parameter of every active type of
# the model, asked of a server that runs (tools/checks/parameters.sh starts
# one), and the search tables of two databases compared.
#
#   parameters.py ask <base> <model> <exceptions> [Type[/parameter] ...]
#   parameters.py rows <database> <database>
#
# ask: for each parameter, and each path the model gives it, the smallest
# valid resource that has the member at the end of the path is made from the
# model alone -- the required members, and the ones on the way -- and stored;
# then it must be found by the parameter. A reference parameter is asked in a
# chain, in _has and in _include too, and every parameter by :missing and in
# _sort. The same resource with the members on the way in the other
# cardinality (a list where the model has one, one where it has a list) must
# not end a request with 500. What a server does not find is said by name in
# the file of exceptions, one a line:
#
#   Type parameter[@n] question    reason
#
# n the path (from 1; without it every path), Type a * for every type, the
# question one of store, find, only, missing, sort, chain, has, include, or a *. A
# line that nothing fails on is itself a failure.
#
# rows: the search tables of two databases must hold the same rows. A
# database is the name of an SQLite file, or pg:<container>:<database>, which
# psql in that container reads.
import http.client, json, re, sqlite3, subprocess, sys, threading, urllib.parse
import xml.etree.ElementTree as ET
from concurrent.futures import ThreadPoolExecutor

DAY = '2024-03-05'
PRIMITIVE = {
    'date': DAY, 'dateTime': DAY + 'T10:00:00Z', 'instant': DAY + 'T10:00:00Z', 'time': '10:00:00',
    'boolean': True, 'integer': 3, 'integer64': 3, 'positiveInt': 3, 'unsignedInt': 3, 'decimal': 3.5,
    'uri': 'urn:x:word', 'url': 'http://example.org/word', 'canonical': 'http://example.org/fhir/ValueSet/word',
    'oid': 'urn:oid:1.2.3', 'uuid': 'urn:uuid:c757873d-ec9a-4326-a141-556f43239520', 'id': 'word',
    'versionid': 'word', 'base64Binary': 'd29yZA==', 'xhtml': '<div xmlns="http://www.w3.org/1999/xhtml">word</div>',
}
CODED = {'codeableconcept', 'coding', 'identifier', 'contactpoint'}


class Model:
    def __init__(self, path):
        text = open(path, encoding='utf-8').read()
        root = ET.fromstring(re.sub(r'<!DOCTYPE[^>]*>', '', text, count=1))
        self.ids = {e.get('id'): e for e in root.iter() if e.get('id')}
        self.types = [r for r in root.find('resources') if r.get('active') == 'true']
        self.active = {r.get('name') for r in self.types}

    def value(self, kind, ref, seen=()):
        """The smallest value of a member of that type."""
        if kind == 'element':
            return self.least(self.ids[ref], seen) if ref in self.ids else {}
        if kind == 'code' and ref in self.ids:
            code = self.ids[ref].find('codes/code')
            return code.get('value') if code is not None else 'word'
        return PRIMITIVE.get(kind, 'word')

    def least(self, owner, seen=()):
        """An object with the required members of an element or a resource."""
        made = {}
        if owner.get('id') in seen:
            return made
        for p in owner.find('properties'):
            if p.get('notnull') == 'true':
                self.put(made, p, None, seen + (owner.get('id'),))
        return made

    def put(self, made, p, cast, seen=()):
        """The member p made in the object, answered with its key, its type
        and what its type is defined by; a choice as the type cast to."""
        kind, ref, key = p.get('type', 'string'), p.get('ref'), p.get('name')
        choices = p.findall('variants/variant')
        if choices:
            def named(v):
                return v.get('ref') if v.get('type') == 'element' else v.get('type', 'string')
            chosen = next((v for v in choices if cast and named(v).lower() == cast.lower()), choices[0])
            for v in choices:
                name = named(v)
                made.pop(key + self.pascal(name, v), None)
            key, kind, ref = key + self.pascal(named(chosen), chosen), chosen.get('type', 'string'), chosen.get('ref')
        value = self.value(kind, ref, seen)
        made[key] = [value] if p.get('iscollection') == 'true' else value
        return key, kind, ref

    def pascal(self, name, v):
        if v.get('type') == 'element' and name in self.ids:
            name = self.ids[name].get('name', name)
        return name[:1].upper() + name[1:]


class Case:
    """One path of one parameter: the resource, and the questions."""

    def __init__(self, model, resource, search, number, path, n):
        self.type, self.param, self.kind = resource.get('name'), search.get('name'), search.get('type', 'string')
        self.path, self.id, self.asked, self.target = number, 'p%d' % n, None, None
        made = model.least(resource)
        made.update(resourceType=self.type, id=self.id)
        cast = path.find('casts/cast')
        cast = cast.get('to') if cast is not None else None
        at, self.way, parts = made, [], path.find('parts').findall('part')
        for k, part in enumerate(parts):
            p = model.ids[part.get('ref')]
            last = k == len(parts) - 1
            if p.find('variants') is not None or p.get('name') not in at or last:
                key, kind, ref = model.put(at, p, cast)
            else:
                key, kind, ref = p.get('name'), p.get('type', 'string'), p.get('ref')
            self.way.append(key)
            holder, many = at, isinstance(at[key], list)
            at = at[key][0] if many else at[key]
        value = self.leaf(model, path, part, kind, ref, at)
        holder[key] = [value] if many else value
        # a parameter of the contact points of ONE system is not to find another's
        self.narrow = many and part.get('property') == 'system'
        if self.narrow:
            holder[key].append({'system': 'fax', 'value': 'elsewhere'})
        if self.param == '_id':
            made['id'], self.asked = self.id, self.id
        if self.param == '_lastUpdated':
            self.asked = 'ge2020-01-01'
        self.body = made

    def leaf(self, model, path, part, kind, ref, value):
        """What stands at the end of the path, and self.asked, by which it is found."""
        element = ref if kind == 'element' else None
        if self.kind == 'reference':
            targets = [t.get('resource') for t in path.findall('targets/target')]
            known = [t for t in targets if t in model.active and t != 'Binary'] or [t for t in targets if t in model.active] or targets or ['Patient']
            self.target = known[0]
            self.asked = self.target + '/target'
            if element == 'reference':
                return dict(value, reference=self.asked)
            self.target = None
            self.asked = 'http://example.org/fhir/%s/target' % known[0]
            if element == 'relatedartifact':
                return dict(value, type=part.get('type'), resource=self.asked)
            return self.asked if element is None else value
        if self.kind == 'date':
            self.asked = DAY
            if element == 'period':
                return {'start': DAY, 'end': DAY}
            if element == 'timing':
                return {'event': [DAY + 'T10:00:00Z']}
            return value
        if self.kind in ('number', 'quantity'):
            self.asked = str(value) if element is None else '7.5'
            if element == 'range':
                return {'low': {'value': 7.5}, 'high': {'value': 7.5}}
            if element == 'sampleddata':
                return dict(value, origin={'value': 7.5})
            return value if element is None else dict(value, value=7.5)
        if element == 'codeableconcept':
            self.asked = 'urn:x|word'
            return {'coding': [{'system': 'urn:x', 'code': 'word'}]}
        if element == 'coding':
            self.asked = 'urn:x|word'
            return dict(value, system='urn:x', code='word')
        if element == 'identifier':
            self.asked = 'urn:x|word'
            return dict(value, system='urn:x', value='word')
        if element == 'contactpoint':
            self.asked = 'word'
            return dict(value, system=part.get('type') or 'phone', value='word')
        if element == 'humanname':
            field = self.param if self.param in ('given', 'family') else 'family'
            self.asked = 'word'
            return dict(value, **{field: ['word'] if field == 'given' else 'word'})
        if element == 'address':
            self.asked = 'word'
            return dict(value, city='word')
        self.asked = str(value).lower() if isinstance(value, bool) else str(value)
        return value

    def name(self):
        return '%s %s@%d' % (self.type, self.param, self.path)

    def turned(self):
        """The resource with every member on the way in the other cardinality."""
        made = json.loads(json.dumps(self.body))
        at = made
        for key in self.way:
            if not isinstance(at, dict) or key not in at:
                break
            if isinstance(at[key], list):
                at[key] = at[key][0]
                at = at[key]
            else:
                at[key] = [at[key]]
                at = at[key][0]
        return made


class Server:
    def __init__(self, base):
        self.at = urllib.parse.urlsplit(base)
        self.local = threading.local()

    def ask(self, method, path, body=None):
        text = json.dumps(body).encode() if body is not None else None
        for last in (False, True):
            if getattr(self.local, 'c', None) is None:
                self.local.c = http.client.HTTPConnection(self.at.hostname, self.at.port, timeout=60)
            try:
                self.local.c.request(method, self.at.path + '/' + path, text, {'Content-Type': 'application/fhir+json', 'Accept': 'application/fhir+json'})
                answer = self.local.c.getresponse()
                content = answer.read()
                try:
                    return answer.status, json.loads(content)
                except ValueError:
                    return answer.status, {}
            except (OSError, http.client.HTTPException):
                self.local.c = None
                if last:
                    return 0, {}


def said(status, body):
    issue = (body.get('issue') or [{}])[0] if isinstance(body, dict) else {}
    return '%s %s' % (status, str(issue.get('diagnostics', ''))[:150])


def check(server, case):
    """What fails, as (question, what was answered)."""
    failed = []
    asked = 0
    status, body = server.ask('PUT', '%s/%s' % (case.type, case.id), case.body)
    if status != 201:
        failed.append(('store', said(status, body)))
        return 1, failed + turned(server, case)
    q = lambda s: urllib.parse.quote(s, safe=':._-')
    mine = '%s?_id=%s&' % (case.type, case.id)

    def found(question, query, total=1, entries=None):
        nonlocal asked
        asked += 1
        status, body = server.ask('GET', query)
        if status != 200:
            failed.append((question, said(status, body)))
        elif body.get('total') != total:
            failed.append((question, 'total %s' % body.get('total')))
        elif entries is not None and len(body.get('entry', [])) != entries:
            failed.append((question, '%d entries' % len(body.get('entry', []))))

    found('find', mine + '%s=%s' % (q(case.param), q(case.asked)))
    if case.narrow:
        found('only', mine + '%s=elsewhere' % q(case.param), 0)
    if not case.param.startswith('_'):
        found('missing', mine + '%s:missing=false' % q(case.param))
    if case.kind != 'reference':
        found('sort', mine + '_sort=%s' % q(case.param))
    if case.target:
        found('include', mine + '_include=%s:%s' % (case.type, q(case.param)), 1, 2)
        found('sort', mine + '_sort=%s:%s._lastUpdated' % (q(case.param), case.target))
        found('chain', mine + '%s:%s._id=target' % (q(case.param), case.target))
        found('has', '%s?_id=target&_has:%s:%s:_id=%s' % (case.target, case.type, q(case.param), case.id))
    elif case.kind == 'reference':
        # (the address of a definition: nothing of this server is included for it)
        found('include', mine + '_include=%s:%s' % (case.type, q(case.param)), 1, 1)
    return asked + 2, failed + turned(server, case)


def turned(server, case):
    status, body = server.ask('PUT', '%s/%sx' % (case.type, case.id), case.turned())
    return [] if status in (200, 201, 400) else [('turned', said(status, body))]


def cases(model, only):
    made, n = [], 0
    for resource in model.types:
        for search in resource.find('searches'):
            if search.get('type') in ('composite', 'special'):
                continue
            seen = set()
            for path in search.findall('paths/path'):
                n += 1
                case = Case(model, resource, search, len(seen) + 1, path, n)
                way = json.dumps([case.way, case.asked])
                if way in seen:
                    continue
                seen.add(way)
                name = resource.get('name')
                if not only or name in only or '%s/%s' % (name, case.param) in only:
                    made.append(case)
    return made


def ask(base, model, exceptions, only):
    model, server = Model(model), Server(base)
    listed = {}
    for line in open(exceptions, encoding='utf-8'):
        line = line.split('#')[0].split(None, 3)
        if line:
            listed[tuple(line[:3])] = 0
    for resource in model.types:
        body = dict(model.least(resource), resourceType=resource.get('name'), id='target')
        status, answer = server.ask('PUT', '%s/target' % resource.get('name'), body)
        if status != 201:
            print('parameters: %s: the smallest resource is refused: %s' % (resource.get('name'), said(status, answer)))
    todo = cases(model, only)
    # one resource type at a time in a thread
    by_type = {}
    for case in todo:
        by_type.setdefault(case.type, []).append(case)
    with ThreadPoolExecutor(6) as pool:
        results = list(pool.map(lambda some: [(c, *check(server, c)) for c in some], by_type.values()))
    asked = known = 0
    bad, parameters = [], set()
    for case, n, failed in (r for some in results for r in some):
        asked += n
        for question, answer in failed:
            hit = False
            for t in (case.type, '*'):
                for p in ('%s@%d' % (case.param, case.path), case.param, '*'):
                    for w in (question, '*'):
                        if (t, p, w) in listed:
                            listed[(t, p, w)] += 1
                            hit = True
            if hit:
                known += 1
            else:
                bad.append('%s %s: %s' % (case.name(), question, answer))
                parameters.add((case.type, case.param))
    if not only:
        bad += ['%s %s %s: listed as an exception, and nothing of it fails' % k for k, n in listed.items() if n == 0]
    for line in bad:
        print('parameters: FAIL -- ' + line)
    print('parameters: %s -- %d parameters, %d paths, %d requests, %d listed; %d fail, of %d parameters' % (
        'FAILED' if bad else 'passed', len({(c.type, c.param) for c in todo}), len(todo), asked, known, len(bad), len(parameters)))
    return 1 if bad else 0


def rows_of(name):
    """Every row of every search table, as {table: sorted rows}."""
    if name.startswith('pg:'):
        _, container, database = name.split(':')

        def psql(text):
            return subprocess.run(['docker', 'exec', '-i', container, 'psql', '-U', 'postgres', '-d', database, '-AtqX', '-F', '\x1f', '-P', 'null=\\N', '-f', '-'],
                                  input=text, capture_output=True, text=True, check=True).stdout.splitlines()
        tables = psql("select table_schema || '.' || table_name from information_schema.tables where table_name like 'search\\_%' order by 1;")
        made = {t: [] for t in tables}
        text = ''.join("select '%s', t.* from \"%s\".\"%s\" t;\n" % (t, *t.split('.')) for t in tables)
        for line in psql(text):
            table, row = line.split('\x1f', 1)
            made[table].append(row)
        return {t: sorted(r) for t, r in made.items()}
    db = sqlite3.connect('file:%s?mode=ro' % name, uri=True)
    tables = [t for (t,) in db.execute("select name from sqlite_master where type = 'table' and name like '%search\\_%' escape '\\' order by 1")]
    return {t: sorted(repr(r) for r in db.execute('select * from "%s"' % t)) for t in tables}


def rows(a, b):
    a, b = rows_of(a), rows_of(b)
    bad = 0
    for t in sorted(set(a) | set(b)):
        if a.get(t) != b.get(t):
            bad += 1
            one, other = a.get(t) or [], b.get(t) or []
            print('parameters: FAIL -- %s: %d rows and %d' % (t, len(one), len(other)))
            for r in sorted(set(one) ^ set(other))[:4]:
                print('    %s %s' % ('<' if r in one else '>', r))
    print('parameters: %s -- %d search tables, %d rows compared, %d tables differ' % (
        'FAILED' if bad else 'passed', len(a), sum(map(len, a.values())), bad))
    return 1 if bad or not a else 0


if __name__ == '__main__':
    if sys.argv[1] == 'rows':
        sys.exit(rows(sys.argv[2], sys.argv[3]))
    sys.exit(ask(sys.argv[2], sys.argv[3], sys.argv[4], set(sys.argv[5:])))
