// tools/pages-test/dom.mjs -- as much of a browser's document as the page
// scripts of the web root use. Markup is parsed the way a browser does it
// where it matters to them: character references, implied table bodies and
// rows, a table that is laid into a table, elements without an end tag.

const VOID = new Set(['area', 'base', 'br', 'col', 'embed', 'hr', 'img', 'input', 'link', 'meta', 'source', 'track', 'wbr']);
const RAW = new Set(['script', 'style']);
const NAMED = { amp: '&', lt: '<', gt: '>', quot: '"', apos: "'", nbsp: '\u00A0' };

export function decode(text) {
    return text.replace(/&(?:#x([0-9a-f]+);?|#([0-9]+);?|([a-z]+);)/gi, (all, hex, dec, name) =>
        hex ? String.fromCodePoint(parseInt(hex, 16)) : dec ? String.fromCodePoint(parseInt(dec, 10)) : NAMED[name] ?? all);
}

const escaped = text => text.replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;');

class Node {
    constructor(kind, data) { this.kind = kind; this.data = data; this.parentElement = null; }
    get textContent() { return this.data; }
}

export class Element {
    constructor(name) {
        this.kind = 'element';
        this.name = name;
        this.attributes = new Map();
        this.childNodes = [];
        this.parentElement = null;
        this.style = {};
    }
    get tagName() { return this.name.toUpperCase(); }
    get children() { return this.childNodes.filter(n => n.kind === 'element'); }
    getAttribute(name) { return this.attributes.has(name) ? this.attributes.get(name) : null; }
    setAttribute(name, value) { this.attributes.set(name, String(value)); }
    append(node) { node.parentElement = this; this.childNodes.push(node); return node; }
    appendChild(node) { node.parentElement?.removeChild(node); return this.append(node); }
    prepend(node) { this.append(node); this.childNodes.unshift(this.childNodes.pop()); }
    removeChild(node) {
        const at = this.childNodes.indexOf(node);
        if (at < 0) throw new Error(`removeChild: not a child of <${this.name}>`);
        this.childNodes.splice(at, 1);
        node.parentElement = null;
        return node;
    }
    focus() {}
    get textContent() { return this.childNodes.filter(n => n.kind !== 'comment').map(n => n.textContent).join(''); }
    set textContent(value) { this.childNodes = []; this.append(new Node('text', String(value))); }
    get text() { return this.textContent; }
    set text(value) { this.textContent = value; }
    get innerHTML() { return this.childNodes.map(serialize).join(''); }
    set innerHTML(html) { this.childNodes = []; parse(html, this); }
    insertAdjacentHTML(where, html) {
        const old = this.childNodes;
        this.childNodes = [];
        parse(html, this);
        if (where === 'beforeend') this.childNodes = [...old, ...this.childNodes];
        else if (where === 'afterbegin') this.childNodes = [...this.childNodes, ...old];
        else throw new Error(`insertAdjacentHTML: ${where}`);
    }
    get id() { return this.getAttribute('id') ?? ''; }
    get type() { return this.getAttribute('type') ?? ''; }
    set type(value) { this.setAttribute('type', value); }
    get alt() { return this.getAttribute('alt') ?? ''; }
    set alt(value) { this.setAttribute('alt', value); }
    get href() { return this.attributes.has('href') ? new URL(this.getAttribute('href'), 'http://fire.test/').href : ''; }
    set href(value) { this.setAttribute('href', value); }
    get src() { return this.attributes.has('src') ? new URL(this.getAttribute('src'), 'http://fire.test/').href : ''; }
    set src(value) { this.setAttribute('src', value); }
    get options() { return this.children.filter(c => c.name === 'option'); }
    get checked() { return this.isChecked ?? this.attributes.has('checked'); }
    set checked(value) { this.isChecked = value; }
    get selected() { return this.parentElement?.name === 'select' && this.parentElement.chosen === this; }
    get chosen() { return this.choice ?? this.options.findLast(o => o.attributes.has('selected')) ?? this.options[0]; }
    get value() {
        if (this.held !== undefined) return this.held;
        if (this.name === 'select') return this.chosen?.value ?? '';
        if (this.name === 'option') return this.getAttribute('value') ?? this.textContent;
        if (this.name === 'textarea') return this.textContent.replaceAll('\r\n', '\n').replaceAll('\r', '\n');
        if (this.name === 'input') return (this.getAttribute('value') ?? '').replace(/[\r\n]/g, '');
        return undefined;
    }
    set value(value) {
        if (this.name === 'select') this.choice = this.options.find(o => o.value === value);
        else this.held = String(value);
    }
    *all() { for (const child of this.children) { yield child; yield* child.all(); } }
}

function serialize(node) {
    if (node.kind === 'comment') return `<!--${node.data}-->`;
    if (node.kind === 'text') return escaped(node.data);
    const attributes = [...node.attributes].map(([k, v]) => ` ${k}="${v.replaceAll('&', '&amp;').replaceAll('"', '&quot;')}"`).join('');
    return `<${node.name}${attributes}>` + (VOID.has(node.name) ? '' : `${node.innerHTML}</${node.name}>`);
}

// html parsed into the children of root
export function parse(html, root) {
    html = html.replace(/\r\n?/g, '\n');
    let open = [root];
    const top = () => open[open.length - 1];
    const within = (...names) => names.includes(top().name);
    const popTo = (...names) => { while (open.length > 1 && !within(...names)) open.pop(); };
    // is there an open element of the name inside the innermost table
    const inTable = (...names) => {
        for (let i = open.length - 1; i > 0; i--) {
            if (names.includes(open[i].name)) return true;
            if (open[i].name === 'table') return false;
        }
        return false;
    };
    const push = element => { top().append(element); open.push(element); };
    let at = 0;
    while (at < html.length) {
        const lt = html.indexOf('<', at);
        const raw = lt < 0 ? html.slice(at) : html.slice(at, lt);
        if (raw) {
            if (within('table', 'tbody', 'thead', 'tr') && raw.trim())
                throw new Error(`text beside the cells of a table: ${raw.trim().slice(0, 60)}`);
            top().append(new Node('text', decode(raw)));
        }
        if (lt < 0) break;
        if (html.startsWith('<!--', lt)) {
            const end = /--!?>/g;
            end.lastIndex = lt + 4;
            const found = end.exec(html);
            top().append(new Node('comment', html.slice(lt + 4, found ? found.index : html.length)));
            at = found ? end.lastIndex : html.length;
            continue;
        }
        const close = /<\/([a-z][^\s/>]*)[^>]*>/giy;
        close.lastIndex = lt;
        const ended = close.exec(html);
        if (ended) {
            const name = ended[1].toLowerCase();
            const i = open.findLastIndex((e, i) => i > 0 && e.name === name);
            if (i > 0) open = open.slice(0, i);
            at = close.lastIndex;
            continue;
        }
        const start = /<([a-z][^\s/>]*)/iy;
        start.lastIndex = lt;
        const begun = start.exec(html);
        if (!begun) {
            top().append(new Node('text', '<'));
            at = lt + 1;
            continue;
        }
        const element = new Element(begun[1].toLowerCase());
        at = start.lastIndex;
        const attribute = /[\s/]*(?:([^\s=>/][^\s=>/]*)(?:\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s>]*)))?)?/y;
        while (at < html.length && html[at] !== '>') {
            attribute.lastIndex = at;
            const m = attribute.exec(html);
            if (attribute.lastIndex === at) { at++; continue; }
            at = attribute.lastIndex;
            if (m[1] && !element.attributes.has(m[1].toLowerCase()))
                element.attributes.set(m[1].toLowerCase(), decode(m[2] ?? m[3] ?? m[4] ?? ''));
        }
        at++;
        const name = element.name;
        if (name === 'table' && within('table', 'tbody', 'thead', 'tr')) {
            // (a table directly in a table ends that one; the element the
            // markup is laid into cannot be ended)
            const outer = open.findLastIndex((e, i) => i > 0 && e.name === 'table');
            if (outer < 0) continue;
            open = open.slice(0, outer);
        }
        if (['tbody', 'thead'].includes(name)) {
            if (inTable('tbody', 'thead')) popTo('table');
            if (!within('table')) continue;
        }
        if (name === 'tr') {
            if (inTable('tr')) popTo('tbody', 'thead', 'table');
            if (within('table')) push(new Element('tbody'));
            if (!within('tbody', 'thead')) continue;
        }
        if (['td', 'th'].includes(name)) {
            if (inTable('td', 'th')) { popTo('td', 'th'); open.pop(); }
            if (within('table')) push(new Element('tbody'));
            if (within('tbody', 'thead')) push(new Element('tr'));
            if (!within('tr')) continue;
        }
        if (RAW.has(name) || name === 'textarea') {
            const end = html.toLowerCase().indexOf(`</${name}`, at);
            let data = html.slice(at, end < 0 ? html.length : end);
            if (name === 'textarea') data = decode(data.replace(/^\n/, ''));
            element.append(new Node('text', data));
            top().append(element);
            at = end < 0 ? html.length : html.indexOf('>', end) + 1;
            continue;
        }
        if (VOID.has(name)) top().append(element);
        else push(element);
    }
}

export class Document {
    constructor(html, bodyId) {
        this.root = new Element('html');
        this.head = this.root.append(new Element('head'));
        this.body = this.root.append(new Element('body'));
        if (bodyId) this.body.setAttribute('id', bodyId);
        parse(html, this.body);
    }
    getElementById(id) {
        for (const element of this.root.all())
            if (element.id === id) return element;
        return null;
    }
    createElement(name) { return new Element(name); }
}
