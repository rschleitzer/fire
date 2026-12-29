// tools/pages-test/pages-test.mjs <web root> -- runs the page scripts of a
// generated web root on resources whose values are markup, and holds that
// a value never becomes an element, an attribute or a script, that it is
// shown as it is, and that Save sends back what the page was opened with.
import { readFileSync, readdirSync, existsSync } from 'node:fs';
import { isDeepStrictEqual } from 'node:util';
import vm from 'node:vm';
import { Document } from './dom.mjs';

const root = process.argv[2];
let passed = 0;
const failures = [];

function is(what, expected, actual) {
    if (isDeepStrictEqual(expected, actual)) { passed++; return; }
    const show = value => (JSON.stringify(value) ?? 'undefined').slice(0, 300);
    failures.push(`${what}: expected ${show(expected)}, got ${show(actual)}`);
}
const holds = (what, truth) => is(what, true, Boolean(truth));

let running = '';
process.on('unhandledRejection', error => { failures.push(`${running}: a script failed: ${error?.message}`); });

async function test(name, run) {
    running = name;
    try { await run(); }
    catch (error) { failures.push(`${name}: ${error?.stack?.split('\n').slice(0, 2).join(' ') ?? error}`); }
}

const sources = new Map();
function script(name) {
    if (!sources.has(name))
        sources.set(name, new vm.Script(readFileSync(`${root}/js/${name}.js`, 'utf8'), { filename: `${name}.js` }));
    return sources.get(name);
}

const settled = async () => { for (let i = 0; i < 40; i++) await new Promise(resolve => setImmediate(resolve)); };

const answer = (status, body, statusText = '') => ({
    ok: status >= 200 && status < 300, status, statusText,
    text: async () => typeof body === 'string' ? body : JSON.stringify(body),
    json: async () => typeof body === 'string' ? JSON.parse(body) : body,
});

// A page opened: the content as the servers lay it into one, the scripts
// they name, and what the scripts asked for.
async function open(content, { at, reply, confirm = true } = {}) {
    const type = content.resourceType;
    const json = JSON.stringify(content).replaceAll('>', '\\u003E');
    const page = { asked: [], alerts: [], confirms: [], assigned: null, reloads: 0, errors: [] };
    page.document = new Document(`<div id='json'><!--${json}--></div>`, type === 'Bundle' ? undefined : 'body');
    const address = new URL(at ?? `/fire/${type}/${content.id ?? ''}`, 'http://fire.test');
    const location = {
        href: address.href, pathname: address.pathname, search: address.search,
        assign: to => { page.assigned = to; }, reload: () => { page.reloads++; },
    };
    const sandbox = {
        document: page.document, location, URL, console: { error: (...a) => page.errors.push(a.join(' ')) },
        alert: text => { page.alerts.push(String(text)); },
        confirm: text => { page.confirms.push(String(text)); return typeof confirm === 'function' ? confirm(text) : confirm; },
        fetch: async (url, options = {}) => {
            const request = { method: options.method ?? 'GET', url: String(url), headers: options.headers ?? {}, body: options.body };
            page.asked.push(request);
            if (request.url.includes('$autocomplete')) return answer(200, []);
            return reply ? reply(request) : answer(200, {});
        },
        DOMParser: class { parseFromString(text) { return new Document(/<body[^>]*>([\s\S]*)<\/body>/.exec(text)?.[1] ?? text); } },
    };
    sandbox.window = sandbox;
    page.context = vm.createContext(sandbox);
    page.run = code => vm.runInContext(code, page.context);
    for (const name of ['Elements', type]) script(name).runInContext(page.context);
    page.run(type === 'Bundle' ? 'buildBundle()' : 'buildResource()');
    await settled();
    page.elements = () => [...page.document.body.all()];
    page.failure = () => page.document.getElementById('failure')?.textContent;
    page.table = () => page.document.getElementById('body').children.map(row => row.children.map(cell => cell.textContent.trim()));
    page.save = async () => { page.run('save()'); await settled(); return page.asked.findLast(r => r.method !== 'GET'); };
    return page;
}

// ---- values that are markup ----

const HOSTILE = [
    '<img src=x onerror=alert(1)>', '"><script>alert(1)</script>', "' onmouseover='alert(1)", "it's O'Brien", '&amp;', '&#39;&lt;b&gt;',
    '</script>', '-->', '--!><b>', '-/->', '`${alert(1)}`', '</td></tr></table><h1>x</h1>', '\\', 'javascript:alert(1)',
];

// Each text of a resource a value of its own: markup, or a plain word where
// the markup would be.
function filled(resource, hostile) {
    let next = 0;
    const walk = value => {
        if (Array.isArray(value)) return value.map(walk);
        if (value !== null && typeof value === 'object')
            return Object.fromEntries(Object.entries(value).map(([key, inner]) => [key, walk(inner)]));
        if (typeof value === 'string' && value.includes('*')) {
            const text = hostile ? HOSTILE[next % HOSTILE.length] : 'word';
            next++;
            return value.replace('*', text);
        }
        return value;
    };
    return walk(resource);
}

// What a value must not change: the elements, their attributes' names, and
// everything that is run or says how.
const skeleton = page => page.elements().map(e => [e.name, [...e.attributes].map(([name, value]) =>
    /^on|^(style|sandbox|type)$/.test(name) ? `${name}=${value}` : name).join(' ')].join(' '));

// (before the narrative in its frame stands the policy it is shown under)
const narrative = frame => frame?.getAttribute('srcdoc')?.replace(/^<meta [^>]*>/, '');
const shown = page => page.elements().flatMap(e => [e.value, e.children.length === 0 ? e.textContent.trim() : undefined, e.getAttribute('alt'), narrative(e)]);

const texts = value => typeof value === 'string' ? [value]
    : value !== null && typeof value === 'object' ? Object.values(value).flatMap(texts) : [];

const links = page => page.elements().flatMap(e => ['href', 'src'].map(a => e.getAttribute(a))).filter(l => l !== null);

function safeLinks(name, page) {
    is(`${name}: no link runs a script`, [], links(page).filter(l => !/^(\/(?!\/)|https?:|#|\?)/i.test(l)));
    // (the routes beside the FHIR base are administrative, and a GET is enough for some)
    is(`${name}: no link of this server leaves the FHIR base`, [], links(page).filter(outside));
    is(`${name}: the page asks for nothing outside the FHIR base`, [], page.asked.map(r => r.url).filter(outside));
}
function outside(link) {
    const url = new URL(link, 'http://fire.test/fire/');
    return url.origin === 'http://fire.test' && !/^\/fire(\/|$)/.test(url.pathname);
}

const meta = { versionId: '3', lastUpdated: '2026-01-01T00:00:00+00:00' };
const extension = [
    { url: '*', valueString: '*' },
    { url: '*', valueCodeableConcept: { text: '*', coding: [{ system: '*', code: '*' }] } },
    { url: '*', valueDecimal: 1.5 },
    { url: '*', extension: [{ url: '*', valueReference: { reference: 'Group/*', display: '*' } }, { url: '*', valueBoolean: true }] },
];

const PATIENT = {
    resourceType: 'Patient', id: 'p1', meta, implicitRules: '*', language: '*',
    text: { status: 'generated', div: '<div xmlns="http://www.w3.org/1999/xhtml"><b>*</b></div>' },
    identifier: [{ system: '*', value: '*', period: { start: '*' }, assigner: { reference: 'Organization/*', display: '*' } }, { value: '*' }],
    active: true,
    name: [{ family: '*', given: ['*', '*', '*'], text: '*' }],
    telecom: [{ system: 'phone', value: '*' }],
    gender: 'female', birthDate: '*', deceasedDateTime: '*',
    address: [{ text: 'first line *\nsecond line', line: ['*', '*'], city: '*', postalCode: '*' }],
    maritalStatus: { coding: [{ system: '*', code: '*', display: '*' }], text: '*' },
    multipleBirthInteger: 2,
    photo: [{ contentType: '*', url: '*', title: '*' }],
    contact: [{ name: { family: '*' }, extension: [{ url: '*', valueString: '*' }] }],
    generalPractitioner: [{ reference: 'Practitioner/*' }, { reference: '#*' }, { display: '*' }, { reference: 'http://example.org/fhir/Practitioner/*' }],
    managingOrganization: { identifier: { value: '*' } },
    link: [{ other: { reference: 'Binary/*' }, type: 'seealso' }],
    extension,
};

const OBSERVATION = {
    resourceType: 'Observation', id: 'o1', meta,
    status: 'final',
    category: [{ coding: [{ system: '*', code: '*' }] }],
    code: { coding: [{ code: '*', display: '*' }], text: '*' },
    subject: { reference: 'Patient/*', type: '*', display: '*' },
    effectivePeriod: { start: '*', end: '*' },
    performer: [{ reference: 'Practitioner/*/_history/2' }],
    valueQuantity: { value: 1.5, unit: '*', system: '*', code: '*' },
    interpretation: [{ text: '*' }],
    note: [{ authorString: '*', text: '*' }],
    component: [
        { code: { text: '*' }, valueString: '*', referenceRange: [{ text: '*' }] },
        { code: { text: '*' }, valueCodeableConcept: { text: '*' } },
    ],
};

const SERVICE_REQUEST = {
    resourceType: 'ServiceRequest', id: 's1', meta, instantiatesUri: ['*', '*'], status: 'draft', intent: 'order',
    subject: { reference: 'Patient/*' },
};

const CONTAINED = { ...PATIENT, contained: [{ resourceType: 'Practitioner', id: 'c1', name: [{ family: '*' }] }] };

for (const form of [PATIENT, OBSERVATION, SERVICE_REQUEST]) {
    const name = form.resourceType;
    await test(`the page of a ${name}`, async () => {
        const hostile = filled(form, true);
        const page = await open(hostile);
        const plain = await open(filled(form, false));
        is(`${name}: a value makes no element, no attribute, no script`, skeleton(plain), skeleton(page));
        safeLinks(name, page);
        const there = shown(page);
        for (const text of new Set(texts(hostile)).difference(new Set([name])))
            holds(`${name}: shown as it is: ${text}`, there.includes(text));
        const sent = await page.save();
        is(`${name}: Save sends what the page was opened with`, hostile, JSON.parse(sent?.body ?? 'null'));
    });
}

await test('an apostrophe', async () => {
    const page = await open({ resourceType: 'Patient', id: 'p1', meta, name: [{ family: "O'Brien" }] });
    is('an apostrophe stays one at Save', "O'Brien", JSON.parse((await page.save()).body).name[0].family);
});

await test('the name of a reference', async () => {
    const page = await open(filled(OBSERVATION, false));
    is('a name asked of the server is escaped', '<a href=\'/fire/Patient/1\' data-reference=\'Patient/1\'>&lt;img src=x&gt;</a>',
        await page.run(`getResourceName = () => Promise.resolve('<img src=x>'); buildReferenceLink('Patient/1')`));
});

await test('the id in a path', async () => {
    const page = await open({ resourceType: 'Patient', id: "a/../'?x=1#<b>", meta });
    holds('an id is one segment of a path', links(page).some(l => l === "/fire/Patient/a%2F..%2F'%3Fx%3D1%23%3Cb%3E/_history"));
});

await test('the narrative', async () => {
    const div = '<div xmlns="http://www.w3.org/1999/xhtml"><script>alert(1)</script><br/><b onclick="alert(1)">b</b></div>';
    const page = await open({ resourceType: 'Patient', id: 'p1', meta, text: { status: 'generated', div } });
    is('it makes no element of the page', 0, page.elements().filter(e => ['script', 'b', 'br'].includes(e.name)).length);
    const frame = page.elements().find(e => e.name === 'iframe');
    is('its frame runs no script', 'allow-same-origin', frame?.getAttribute('sandbox'));
    is('Save sends it as it came', div, JSON.parse((await page.save()).body).text?.div);
    is('and the frame shows it as it came', div, narrative(frame));

    // what its markup would load of itself: a picture's address is a request of
    // the one who looks at it
    const policy = /^<meta http-equiv="Content-Security-Policy" content="([^"]*)">/.exec(frame.getAttribute('srcdoc'))?.[1];
    is('it loads nothing but its own pictures and those of the server',
        ["default-src 'none'", "style-src 'unsafe-inline'", 'img-src data: http://fire.test/fire/Binary/'], policy?.split('; '));
});

await test('a narrative typed into the form', async () => {
    const press = async (page, row) => {
        const button = row.children[1].children[0];
        page.context.event = { target: button };
        page.run(button.getAttribute('onclick'));
        await settled();
    };
    const row = (page, name) => page.elements().find(e => e.name === 'tr' && e.children[0]?.textContent.trim() === name);
    const div = text => `<div xmlns="http://www.w3.org/1999/xhtml">${text}</div>`;
    for (const [typed, saved] of [[div('<b>x</b>'), div('<b>x</b>')], [' <div>&amp;</div> ', '<div>&amp;</div>'], ['Tom & Anna, a < b', div('Tom &amp; Anna, a &lt; b')], ['', '']]) {
        const page = await open({ resourceType: 'Patient', id: 'p1', meta }, { reply: () => answer(200, { id: 'p1', meta }) });
        await press(page, row(page, 'text'));
        const before = page.elements().length;
        row(page, 'div *').children[2].children[0].value = typed;
        is(`typed ${typed}: saved`, saved, JSON.parse((await page.save())?.body ?? 'null')?.text?.div);
        is(`typed ${typed}: no element of the page`, before, page.elements().length);
    }
    const page = await open({ resourceType: 'Patient', id: 'p1', meta, text: { status: 'empty' } });
    is('a text without a div is saved', 'empty', JSON.parse((await page.save())?.body ?? 'null')?.text?.status);
});

await test('a form that cannot be read', async () => {
    for (const [button, title] of [['save()', 'Save failed'], ['rollback()', 'Rollback failed']]) {
        const page = await open({ resourceType: 'Patient', id: 'p1', meta });
        page.run(`getPatientProperties = () => { throw new Error('unreadable'); }; ${button}`);
        await settled();
        is(`${button}: it is said`, `${title}: Error: unreadable`, page.failure());
        is(`${button}: nothing is sent`, [], page.asked.filter(r => r.method !== 'GET'));
    }
});

await test('codes that are markup', async () => {
    const sent = async content => JSON.parse((await (await open(content)).save()).body);
    for (const comparator of ['<', '<=', '>=', '>', 'ad']) {
        const valueQuantity = { value: 5, comparator };
        is(`a Quantity ${comparator} 5 is saved`, valueQuantity, (await sent({ resourceType: 'Observation', id: 'o1', meta, valueQuantity })).valueQuantity);
    }
    for (const operator of ['exists', '=', '!=', '>', '<', '>=', '<='])
        is(`enableWhen ${operator} is saved`, operator,
            (await sent({ resourceType: 'Questionnaire', id: 'q1', meta, item: [{ linkId: '1', type: 'string', enableWhen: [{ question: '2', operator, answerInteger: 1 }] }] })).item?.[0].enableWhen?.[0].operator);

    // each code of a list that a script builds by itself
    const page = await open({ resourceType: 'Patient', id: 'p1', meta });
    const lists = [...readFileSync(`${root}/js/Elements.js`, 'utf8').matchAll(/^function (build\w+)\(code\)/gm)].map(m => m[1]);
    holds('there are lists', lists.length > 0);
    const wrong = lists.flatMap(name => {
        const codes = markup => new Document(markup).body.children[0].options;
        return codes(page.run(`${name}(null)`)).map(o => o.value)
            .filter(code => codes(page.run(`${name}(${JSON.stringify(code)})`)).findLast(o => o.attributes.has('selected'))?.value !== code).map(code => `${name} ${code}`);
    });
    is('each code of a list selects its option', [], wrong);
});

await test('what an extension holds', async () => {
    const extension = [{ id: 'e1', url: 'a', valueInteger64: '12345678901234' }, { url: 'b', valueMeta: { versionId: '2' } }, { url: 'c', valueAvailability: { availableTime: [{ allDay: true }] } },
        { url: 'd', valueExtendedContactDetail: { period: { start: '2026' } } }, { id: "'><b>", url: 'e', extension: [{ id: 'e2', url: 'f', valueString: 'x' }] }];
    const page = await open({ resourceType: 'Patient', id: 'p1', meta, extension });
    is('its id and its value are saved, whatever the type', extension, JSON.parse((await page.save()).body).extension);
});

// references and uris that a path cannot hold, or that lead somewhere else
await test('the addresses in a resource', async () => {
    const paths = ['Binary/../../admin/dropsearch/Patient/name', 'Binary/%2e%2E/.%2e/admin/seed', 'Binary\\..\\..\\admin\\seed', 'Binary/.\t./..\n/admin/seed',
        'Patient/../../admin/seed', '../purgeschema/Patient', '/admin/seed', '//evil.test/', ' javascript:alert(1)', 'JAVASCRIPT:alert(1)', '\u0001javascript:alert(1)',
        'data:text/html,<script>alert(1)</script>', 'vbscript:x', 'Patient/\uD800', 'Binary/\uDC00', '\uD800/x', '', '/', '#c1', '?a=b', 'urn:uuid:1', `Binary/'><b>`, `Binary/" onerror="alert(1)`, 'https:evil', "http://x.test/'><b>"];
    const form = { resourceType: 'Patient', id: 'p1', meta, implicitRules: paths[0],
        generalPractitioner: paths.map(reference => ({ reference })), extension: paths.map(valueUrl => ({ url: 'u', valueUrl })) };
    const page = await open(form);
    safeLinks('a Patient', page);
    is('every reference has its place', paths, page.elements().map(e => e.getAttribute('data-reference')).filter(r => r !== null));
    is('and is saved as it came', form.generalPractitioner, JSON.parse((await page.save()).body).generalPractitioner);
    const uri = await open({ resourceType: 'Patient', id: '\uD800', meta, implicitRules: '../admin/seed' });
    safeLinks('a uri', uri);
    holds('an id with half of a character leaves a page', uri.elements().length > 20);

    // a link made in the form, from what was typed or stood there
    for (const reference of paths) {
        const one = await open({ resourceType: 'Observation', id: 'o1', meta, subject: { reference } });
        const row = one.elements().find(e => e.name === 'tr' && e.children[0].textContent.trim() === 'reference');
        const select = row.children[1].children[0];
        for (const choice of ['edit', 'link']) {
            select.value = choice;
            one.context.event = { target: select };
            one.run(select.getAttribute('onchange'));
            await settled();
        }
        safeLinks(`a link made of ${JSON.stringify(reference)}`, one);
    }
});

// an address written out may be one of this server: its routes beside the FHIR
// base act on a GET
await test('addresses written out', async () => {
    const inside = ['http://fire.test/fire/Patient/1', 'HTTP://FIRE.test:80/fire/Patient/1', 'http:/fire/Patient/1'];
    const elsewhere = ['http://x.test/admin/seed', 'https://x.test/fhir/Patient/1', 'http://fire.test:81/admin/seed'];
    const beside = ['http://fire.test/admin/indexes/drop', 'HTTP://FIRE.TEST/admin/seed', 'http://fire.test:80/admin/seed', 'http://u:p@fire.test/admin/seed', 'http:/admin/seed',
        'http:admin/../../../admin/seed', 'http:\\\\fire.test\\admin\\seed', 'http:\\admin\\seed', 'ht\ttp:/admin/seed', 'http:\n//fire.test/admin/seed', 'http:////fire.test/admin/seed',
        ' http:/admin/seed', '\u0001http://fire.test/admin/seed', 'http://fire.test/fire/../admin/seed', 'http://fire.test/fire/%2e%2e/admin/seed', 'http://fire.test/purgeschema/Patient',
        'http://fire.test/fire%2F..%2Fadmin/seed', 'http://fire.test/fired', '//fire.test/admin/seed', '\\\\fire.test\\admin\\seed', 'http://['];
    for (const address of [...inside, ...elsewhere, ...beside]) {
        const name = JSON.stringify(address);
        const patient = await open({ resourceType: 'Patient', id: 'p1', meta, implicitRules: address, generalPractitioner: [{ reference: address }] });
        const row = { resourceType: 'Observation', id: 'o1', subject: { reference: address }, device: { reference: address } };
        const bundle = await open({ resourceType: 'Bundle', link: [{ relation: 'next', url: address }], entry: [{ resource: row }] }, { at: '/fire/Observation' });
        safeLinks(`a Patient with ${name}`, patient);
        safeLinks(`a Bundle with ${name}`, bundle);
        if (!beside.includes(address)) {
            is(`${name} is a link in a Patient`, 2, links(patient).filter(l => l === address).length);
            is(`${name} is a link in a Bundle`, 2, links(bundle).filter(l => l === address).length);
        }
    }
});

// what a form offers for a value it does not know, and values of another kind
await test('values no field expects', async () => {
    const page = await open({ resourceType: 'Patient', id: 'p1', meta: { versionId: `'><b>`, lastUpdated: '"><b>' }, gender: `x'><script>alert(1)</script>`,
        address: [{ text: 'a\n</textarea><script>alert(1)</script>' }], active: '<b>', multipleBirthInteger: `'><b>`, contained: [{ resourceType: '<b>', id: `'><b>` }],
        extension: [{ url: `'><b>`, valueDecimal: '<b>', valueBoolean: '<b>', extension: [{ url: '"><script>', valueCode: '--><b>' }] }] });
    is('they make no element', 0, page.elements().filter(e => ['b', 'script'].includes(e.name)).length);
    safeLinks('a Patient', page);
});

// every type's script: the page of a resource with little in it
await test('every type', async () => {
    const types = readdirSync(`${root}/js`).map(f => f.replace('.js', ''))
        .filter(t => !['Elements', 'Bundle', 'OperationOutcome', 'CapabilityStatement'].includes(t));
    holds('there are types', types.length > 0);
    const form = { id: 'x1', meta, language: '*', implicitRules: '*', text: PATIENT.text, extension: extension.slice(0, 2) };
    for (const resourceType of types) await test(`the page of a ${resourceType}`, async () => {
        const page = await open(filled({ resourceType, ...form }, true));
        const plain = await open(filled({ resourceType, ...form }, false));
        holds(`${resourceType}: there is a page`, page.elements().length > 20);
        is(`${resourceType}: a value makes nothing`, skeleton(plain), skeleton(page));
        safeLinks(resourceType, page);
    });
});

// ---- Save, New, Rollback ----

await test('Save', async () => {
    const saved = { resourceType: 'Patient', id: 'p1', meta: { versionId: '7' } };
    const page = await open(filled(CONTAINED, true), { reply: () => answer(200, saved) });
    const sent = await page.save();
    is('the version it was made from is named', ['PUT', '/fire/Patient/p1', 'W/"3"'], [sent.method, sent.url, sent.headers['If-Match']]);
    is('contained resources are kept', filled(CONTAINED, true).contained, JSON.parse(sent.body).contained);
    is('the page goes to the version the server says', '/fire/Patient/p1/_history/7', page.assigned);

    const outcome = { resourceType: 'OperationOutcome', issue: [{ diagnostics: 'one' }, { diagnostics: 'two' }] };
    const refused = await open(filled(PATIENT, false), { reply: () => answer(400, outcome) });
    await refused.save();
    is('a refusal is said', ['Save failed: one\ntwo', null], [refused.failure(), refused.assigned]);

    for (const [status, over] of [[409, false], [412, true]]) {
        const late = await open(filled(PATIENT, false), { confirm: over, reply: r => r.headers['If-Match'] ? answer(status, outcome) : answer(200, saved) });
        await late.save();
        is(`${status}: a later version is written over only when that is wanted`, [1, over ? 2 : 1, over ? '/fire/Patient/p1/_history/7' : null],
            [late.confirms.length, late.asked.filter(r => r.method === 'PUT').length, late.assigned]);
    }
});

await test('New', async () => {
    const page = await open(filled(CONTAINED, false), { reply: () => answer(201, { resourceType: 'Patient', id: 'n1', meta: { versionId: '1' } }) });
    page.run('NewPatient()');
    await settled();
    const sent = await page.save();
    is('a new resource is created, with nothing of the old one', ['POST', '/fire/Patient', { resourceType: 'Patient' }],
        [sent.method, sent.url, JSON.parse(sent.body)]);
    is('and shown', '/fire/Patient/n1/_history/1', page.assigned);
});

await test('a choice made in the form', async () => {
    const page = await open({ resourceType: 'Observation', id: 'o1', meta, status: 'final' });
    const row = page.elements().find(e => e.name === 'tr' && e.children[0].textContent.trim() === 'value');
    const select = row.children[1].children[0];
    select.value = 'Quantity';
    page.context.event = { target: select };
    page.run(select.getAttribute('onchange'));
    await settled();
    const unit = [...row.children[2].all()].find(e => e.name === 'tr' && e.children[0].textContent.trim() === 'unit');
    const button = unit.children[1].children[0];
    page.context.event = { target: button };
    page.run(button.getAttribute('onclick'));
    unit.children[2].children[0].value = 'mg';
    is('what is typed into its table is saved', { unit: 'mg' }, JSON.parse((await page.save()).body).valueQuantity);
});

await test('Rollback', async () => {
    const page = await open(filled(PATIENT, false), { reply: () => answer(200, { resourceType: 'Patient', id: 'p1', meta: { versionId: '2' } }) });
    page.run('rollback()');
    await settled();
    is('the version it leaves is shown', '/fire/Patient/p1/_history/2', page.assigned);
    const refused = await open(filled(PATIENT, false), { reply: () => answer(404, { issue: [{ diagnostics: 'rollback failed' }] }) });
    refused.run('rollback()');
    await settled();
    is('a refusal is said', [null, 'Rollback failed: rollback failed'], [refused.assigned, refused.failure()]);
});

// ---- the page of a Bundle ----

const PRACTITIONER = { resourceType: 'Practitioner', id: '*', meta: { versionId: '*', lastUpdated: '*' }, active: true,
    identifier: [{ value: '*' }], name: [{ family: '*', given: ['*'] }], address: [{ line: ['*'], postalCode: '*', city: '*' }] };
const ROW = { Patient: { ...PRACTITIONER, resourceType: 'Patient', gender: '*', birthDate: '*' }, Practitioner: PRACTITIONER,
    Observation: { resourceType: 'Observation', id: '*', meta: { versionId: '*' }, status: '*', code: { coding: [{ code: '*' }] }, effectiveDateTime: '*',
        effectivePeriod: { start: '*', end: '*' }, subject: { reference: 'Patient/*' }, device: { reference: 'Device/*' } },
    Binary: { resourceType: 'Binary', id: '*', meta: { versionId: '*' }, contentType: 'image/*' } };

for (const type of Object.keys(ROW)) await test(`a Bundle of ${type}`, async () => {
    const form = { resourceType: 'Bundle', type: 'searchset', total: 14,
        link: ['self', 'first', 'previous', 'next', 'last'].map(relation => ({ relation, url: `http://fire.test/fire/${type}?name=*` })),
        entry: Array(HOSTILE.length).fill({ resource: ROW[type] }) };
    const at = `/fire/${type}?name=x`;
    const page = await open(filled(form, true), { at });
    const plain = await open(filled(form, false), { at });
    is(`${type}: a value makes no element, no attribute, no script`, skeleton(plain), skeleton(page));
    safeLinks(type, page);
    is(`${type}: the ids are shown as they are`, filled(form, true).entry.map(e => e.resource.id), page.table().map(r => r[2]));
});

await test('the links of a Bundle', async () => {
    const page = await open({ resourceType: 'Bundle', link: [{ relation: 'self', url: 'http://other.test/' }, { relation: 'next', url: 'javascript:alert(1)' }] }, { at: '/fire/Patient?name=a&_format=html' });
    safeLinks('a Bundle', page);
    for (const format of ['json', 'xml'])
        holds(`the page's own address as ${format}`, links(page).includes(`/fire/Patient?name=a&_format=${format}`));

    // (a link is a page of this server, whatever it names)
    const next = async url => {
        const relations = ['next', 'previous', 'first', 'last'];
        const page = await open({ resourceType: 'Bundle', link: relations.map(relation => ({ relation, url })) }, { at: '/fire/Patient' });
        safeLinks(`a link to ${url}`, page);
        is(`the four links to ${url} are alike`, [4, 1], [links(page).length, new Set(links(page)).size]);
        return links(page)[0];
    };
    is('the next page', '/fire/Patient?_count=2&_offset=2', await next('http://fire.test/fire/Patient?_count=2&_offset=2'));
    is('one named with another host of the server', '/fire/Patient?_offset=2', await next('https://proxy.test/fire/Patient?_offset=2'));
    for (const url of ['/admin/dropsearch/Patient/name', 'http://fire.test/fire/../admin/seed', '//evil.test/x', ' javascript:alert(1)', '\tjava\nscript:alert(1)',
        'DATA:text/html,<script>alert(1)</script>', 'vbscript:x', 'http://[', '/firefly'])
        is(`no link to ${JSON.stringify(url)}`, '#', await next(url));

    const at = `/fire/Patient?name='"><script>alert(1)</script>&x=%27%22%3E%3Cb%3E#'><b>`;
    const own = { resourceType: 'Bundle', link: [{ relation: 'self', url: '/fire/Patient' }] };
    is('the address of the page makes no element', skeleton(await open(own, { at: '/fire/Patient?name=x' })), skeleton(await open(own, { at })));
});

await test('entries of a Bundle that are nothing the server writes', async () => {
    const odd = [{ fullUrl: '"><b>', resource: { resourceType: '"><script>alert(1)</script>', id: '"><b>', meta: { versionId: "'><b>" } } },
        { fullUrl: 'javascript:alert(1)', resource: { resourceType: '../admin', id: '..' } }, { resource: { resourceType: 'Patient' } }, { resource: { resourceType: 'Patient', id: '\uD800' } },
        { request: { method: '<b>', url: '<script>/"><b>' }, response: { lastModified: '<b>' } }, {}];
    const page = await open({ resourceType: 'Bundle', total: '<b>', entry: odd }, { at: '/fire/Patient', reply: () => answer(204, '') });
    is('they make no element', 0, page.elements().filter(e => ['b', 'script'].includes(e.name)).length);
    safeLinks('a Bundle', page);
    is('a row for each', odd.length, page.table().length);
    page.document.getElementById('body').children[2].children[0].children[0].checked = true;
    page.run('deleteSelected()');
    await settled();
    is('a row without an id deletes nothing', [], page.asked.filter(r => r.method === 'DELETE'));
});

const entry = (type, id, versionId = '1') => ({ resource: { resourceType: type, id, meta: { versionId, lastUpdated: 'then' } } });
const deletion = (type, id) => ({ request: { method: 'DELETE', url: `${type}/${id}` }, response: { status: '204', lastModified: 'later' } });

const HISTORY = { resourceType: 'Bundle', type: 'history', total: 5, link: [{ relation: 'self', url: 'http://fire.test/fire/_history' }],
    entry: [deletion('Patient', 'gone'), entry('Patient', 'gone'), entry('Observation', 'o1', '2'), entry('Observation', 'o1', '1'), entry('Patient', 'p1')] };

for (const at of ['/fire/_history', '/fire/Patient/_history', '/fire/Patient/gone/_history'])
    await test(`a history with a deletion at ${at}`, async () => {
        const page = await open(HISTORY, { at });
        is(`${at}: a row for each entry`, [['', 'Patient', 'gone', 'deleted', 'later'], ['', 'Patient', 'gone', '1', 'then']],
            page.table().slice(0, 2).map(row => row.slice(0, 5)));
        is(`${at}: five rows`, 5, page.table().length);
        const links = page.document.getElementById('body').children.map(row => row.children[1].children[0]?.href);
        is(`${at}: a version's link`, [undefined, 'http://fire.test/fire/Patient/gone/_history/1', 'http://fire.test/fire/Observation/o1/_history/2'], links.slice(0, 3));
    });

const RESULT = { resourceType: 'Bundle', type: 'searchset', total: 90, link: [{ relation: 'self', url: 'http://fire.test/fire/Observation?_count=3' }],
    entry: [entry('Observation', 'o1'), entry('Observation', "o'2&x"), entry('Patient', 'p1')] };
const deletes = page => page.asked.filter(r => r.method === 'DELETE').map(r => r.url);

const refusal = { resourceType: 'OperationOutcome', issue: [{ diagnostics: 'no <b>criterion</b>' }, { diagnostics: 'nothing deleted' }] };

await test('Delete all', async () => {
    const at = '/fire/Observation?status=final&_count=3';
    const page = await open(RESULT, { at, reply: () => answer(204, '') });
    page.run('deleteAll()');
    await settled();
    is('the search is deleted by its own address', [`http://fire.test${at}`], deletes(page));
    holds('it says that this is more than the rows', /not only the rows shown/.test(page.confirms[0]));
    is('the page is loaded again', [1, undefined], [page.reloads, page.failure()]);

    const refused = await open(RESULT, { at, reply: () => answer(400, refusal) });
    const before = refused.elements().length;
    refused.run('deleteAll()');
    await settled();
    is('a refusal is shown, every issue, as text', 'Delete failed: no <b>criterion</b>\nnothing deleted', refused.failure());
    is('in one element', before + 1, refused.elements().length);
    is('and the page stays', 0, refused.reloads);

    // (_format goes before Accept: the refusal would come back as a page)
    const formed = await open(RESULT, { at: '/fire/Observation?_format=html&status=final&_FORMAT=xml', reply: () => answer(400, refusal) });
    formed.run('deleteAll()');
    await settled();
    is('what the page is shown as is not asked of a delete', ['http://fire.test/fire/Observation?status=final'], deletes(formed));

    const kept = await open(RESULT, { at, confirm: false });
    kept.run('deleteAll()');
    await settled();
    is('nothing is deleted without the yes', [], deletes(kept));
});

await test('Delete selected', async () => {
    const at = '/fire/Observation?_count=3';
    const select = async (page, rows) => {
        for (const i of rows) page.document.getElementById('body').children[i].children[0].children[0].checked = true;
        page.run('deleteSelected()');
        await settled();
    };
    const page = await open(RESULT, { at, reply: () => answer(204, '') });
    await select(page, [0, 1, 2]);
    is('the rows selected, of every type', ['/fire/Observation?_id=o1,o\'2%26x', '/fire/Patient?_id=p1'], deletes(page));
    is('the page is loaded again', 1, page.reloads);

    const refused = await open(RESULT, { at, reply: r => r.url.includes('Patient') ? answer(400, refusal) : answer(204, '') });
    await select(refused, [0, 2]);
    is('a refusal is shown, and the page stays', ['Delete failed: Patient: no <b>criterion</b>\nnothing deleted', 0], [refused.failure(), refused.reloads]);

    const history = await open(HISTORY, { at: '/fire/_history', reply: () => answer(204, '') });
    history.context.event = { target: { checked: true } };
    history.run('toggleAll(event)');
    await select(history, []);
    is('a deletion in a history has nothing to select', ['/fire/Patient?_id=gone,p1', '/fire/Observation?_id=o1,o1'], deletes(history));
});

// ---- the pages without a form ----

await test('an OperationOutcome', async () => {
    const form = { resourceType: 'OperationOutcome', issue: Array(HOSTILE.length).fill({ severity: '*', code: '*', diagnostics: '*' }) };
    const page = await open(filled(form, true));
    is('a value makes nothing', skeleton(await open(filled(form, false))), skeleton(page));
    is('every issue is shown', HOSTILE.length, page.elements().filter(e => e.textContent.trim() === 'severity:' && e.name === 'b').length);
    const text = page.document.body.textContent;
    for (const value of HOSTILE) holds(`shown as it is: ${value}`, text.includes(value));
});

await test('the CapabilityStatement', async () => {
    holds('there is a script', existsSync(`${root}/js/CapabilityStatement.js`));
    const form = { resourceType: 'CapabilityStatement', status: 'active', fhirVersion: '*', format: ['json', '*'], rest: [{ mode: 'server', resource: [
        { type: 'Patient', interaction: [{ code: 'read' }, { code: '*' }], searchParam: [{ name: '*', type: '*' }] },
        ...HOSTILE.map(() => ({ type: '*', interaction: [{ code: '*' }], searchParam: [{ name: '*' }] }))] }] };
    const page = await open(filled(form, true), { at: '/fire/metadata' });
    is('a value makes nothing', skeleton(await open(filled(form, false), { at: '/fire/metadata' })), skeleton(page));
    safeLinks('the CapabilityStatement', page);
    holds('a type leads to its resources', links(page).includes('/fire/Patient'));
});

// ---- the scripts as text: what a run on some resources might miss ----

await test('the scripts', async () => {
    for (const file of readdirSync(`${root}/js`)) {
        const text = readFileSync(`${root}/js/${file}`, 'utf8');
        is(`${file}: what stands in a text is escaped, or markup the scripts made`, [], [...new Set(insertions(text).filter(e => !known(e)))]);
        is(`${file}: no text is run`, [], text.match(/\beval\(|new Function|document\.write|outerHTML|setTimeout|setInterval/g) ?? []);
        is(`${file}: an attribute has quotes`, [], text.match(/<[a-z][^<>`]*\s[a-z-]+\s*=\s*\$\{/g) ?? []);
    }
});

// The expressions of the template strings of a script: every ${...}.
function insertions(text) {
    const found = [];
    for (let at = text.indexOf('${'); at >= 0; at = text.indexOf('${', at + 2)) {
        let depth = 1, end = at + 2;
        for (; depth > 0 && end < text.length; end++)
            depth += text[end] === '{' ? 1 : text[end] === '}' ? -1 : 0;
        found.push(text.slice(at + 2, end - 1).trim());
    }
    return found;
}

// Is an expression one that no value leaves as markup? A new one is looked at
// and added here, or it is escaped.
function known(expression) {
    // one call of a function that escapes, around everything
    const call = /^(escapeHtml|pathSegment|encodeURIComponent)\(/.exec(expression);
    if (call) {
        let depth = 0;
        for (let i = call[0].length - 1; i < expression.length; i++) {
            depth += expression[i] === '(' ? 1 : expression[i] === ')' ? -1 : 0;
            if (depth === 0) return i === expression.length - 1;
        }
        return false;
    }
    return [
        /^values\[\d+\]$/, /^\w+Html$/, /^(html|contents|result|rows|headerColumnsString)$/,             // markup made before
        /^(element\.\w+|code|b|entry\.request\?\.method)( [!=]= (undefined|'[^']*'))? \? '[^'<]*' : '[^'<]*'$/, // one of two words
        /^element\.id != undefined \? buildString\(element\.id\) : ''$/, /^buildLinks\(element\.id\)$/, /^fn\(s\)$/, /^getHistoryHref\(resource\)$/, /^\(element\.issue \?\? \[\]\)\.map\(buildoperationoutcomeissue\)\.join\(''\)$/,
        /^(resource\.\w+)\?\.reference != undefined \? buildUriLink\(\1\.reference\) : ''$/,
        /^\(resource\.\w+ \?\? \[\]\)\.map\((\w) => escapeHtml\(\1\.[^)]*\)?'?\)\)\.join\(', '\)$/,
        /^resource\.contentType\?\.startsWith\("image\/"\) \? "<img src='\/\w+\/Binary\/" \+ pathSegment\(resource\.id\) \+ "' style='[\w:;-]*'>" : ""$/,
        // the name of a reference, which buildReferenceLink escapes; an address and a header field
        /^(id|resourceType)$/, /^loaded\.meta\.versionId$/, /^idsByType\[resourceName\]\.join\(','\)$/, /^pictures$/,
    ].some(form => form.test(expression));
}

for (const failure of failures.slice(0, 60)) console.log(`pages-test: FAIL -- ${failure}`);
if (failures.length > 60) console.log(`pages-test: and ${failures.length - 60} more`);
console.log(failures.length === 0 ? `pages-test: passed -- ${passed} checks` : `pages-test: FAILED -- ${failures.length} of ${passed + failures.length} checks`);
process.exitCode = failures.length === 0 ? 0 : 1;
