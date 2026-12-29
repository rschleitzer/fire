#!/usr/bin/env python3
"""build.py [--check] -- what the books need beside their text, and the
checks of the books.

The three books of the set, fire-book.xml, are written by hand: a chapter
is a file of chapters/ and an entity of the set, and none is made from a
template. The same set in another language is a document beside it,
fire-book.<language>.xml, with its chapters in chapters/<language>/. What a book shows of a command and of what it gave is kept as
an example that is run again (examples/run.sh, which needs a server that
is built; this script needs none).

  build.py           lays the books' copy of the outfit for DocBook,
                     docbook/ beside the set, where it is not there, and
                     takes a newer one in the place of an older copy: the
                     document type the set names and the stylesheets it
                     is set with (tools/set.sh). The copy is not in the
                     repository; it is laid by docbook/outfit.py of a
                     dazy checkout (https://github.com/rschleitzer/dazy).
  build.py --check   writes nothing and holds the books, each check a
                     line or its failures, status 1 if any failed. The
                     checks set, valid and index are made of the set in
                     every language there is, each with a line of its own:

    set        the set against its chapters: every entity of the set
               names chapters/<its name>.xml -- in another language
               chapters/<language>/<its name>.xml --, stands once in the
               set, and the file is there; every file of that directory
               is an entity; a directory of chapters has its set;
               a chapter is no document of its own (no XML declaration,
               no document type declaration); a book has an ID that
               begins with book- and an index of its own; an ID is said
               once in the whole set, and what a reference names
               (linkend) is an ID of the set; no chapter has a picture
               (tools/set.sh copies none).
    valid      xmllint --noout --valid of the set, with the books' copy
               of the outfit: SKIPPED by name where xmllint or the copy
               is not there.
    names      names.py: what a chapter, in whatever language, marks up
               as a name of the repository is one, a listing says its
               language, a section has its ID.
    languages  languages.py: a set in another language is the English
               one chapter by chapter.
    index      the index of each book measured by tools/index.py of the
               dazy checkout (--wrong: a line with more than six places,
               one secondary alone, a see that leads nowhere, ...): every
               line it says is a failure, but two lines that differ only
               in a sign, a capital or an ending where one of them is a
               name its term marks up whole -- the program dazzle beside
               the variable DAZZLE are two; and a book whose index has no
               line at all is one. SKIPPED by name without a dazy
               checkout.

  OUTFIT     docbook/outfit.py of a dazy checkout, as tools/set.sh takes
             it; the index is measured by tools/index.py of the same
             checkout. Without it: the checkout beside this repository's,
             ../dazy.

No check needs an engine. Only the standard library; xmllint and git
where they are there."""
import glob
import os
import re
import shutil
import subprocess
import sys

BOOK = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ROOT = os.path.dirname(BOOK)
SET = 'fire-book.xml'
OTHER = re.compile(r'fire-book\.([a-z]+)\.xml$')
ENTITY = re.compile(r'<!ENTITY\s+([^\s%]+)\s+SYSTEM\s+(?:"([^"]*)"|\'([^\']*)\')\s*>')
COMMENT = re.compile(r'<!--.*?-->', re.S)


def outfit_script():
    """docbook/outfit.py of a dazy checkout: the one OUTFIT names, else the
    one of the checkout beside this repository's."""
    return os.environ.get('OUTFIT') or os.path.join(os.path.dirname(ROOT), 'dazy', 'docbook', 'outfit.py')


def text_of(path):
    """A file without its comments; their lines stay, for the numbers."""
    with open(path, encoding='utf-8') as f:
        return COMMENT.sub(lambda m: '\n' * m.group(0).count('\n'), f.read())


def documents():
    """The document of the set in every language there is, English first."""
    return [SET] + sorted(name for name in os.listdir(BOOK) if OTHER.match(name))


def the_set(document):
    """The set against its chapters; the lines that fail, and what was held."""
    failed = []
    text = text_of(os.path.join(BOOK, document))
    language = OTHER.match(document)
    directory = 'chapters/' + language.group(1) if language else 'chapters'
    entities = [(m.group(1), m.group(2) if m.group(2) is not None else m.group(3)) for m in ENTITY.finditer(text)]
    body = text[text.find(']>') + 2:] if ']>' in text else text
    ids, references, chapters = {}, [], 0

    def take(shown, part):
        for m in re.finditer(r'<([A-Za-z][\w.:-]*)\b([^<>]*?)/?>', part):
            for name in re.findall(r'(?:^|\s)xml:id\s*=\s*["\']([^"\']*)["\']', m.group(2)):
                at = '%s:%d' % (shown, part.count('\n', 0, m.start()) + 1)
                if name in ids:
                    failed.append('%s: xml:id="%s" is said a second time (the first: %s)' % (at, name, ids[name]))
                else:
                    ids[name] = at
            for names in re.findall(r'(?:^|\s)(?:linkend|linkends|startref|otherterm|zone)\s*=\s*["\']([^"\']*)["\']', m.group(2)):
                at = '%s:%d' % (shown, part.count('\n', 0, m.start()) + 1)
                references.extend((at, name) for name in names.split())
            if m.group(1) in ('imagedata', 'imageobject', 'mediaobject', 'inlinemediaobject'):
                failed.append('%s:%d: <%s>: the books have no picture (tools/set.sh copies none); what a surface shows is said in words' % (
                    shown, part.count('\n', 0, m.start()) + 1, m.group(1)))

    take(document, body)
    for name, file in entities:
        want = '%s/%s.xml' % (directory, name)
        if file != want:
            failed.append('%s: the entity %s names %s: a chapter is %s, named after its entity' % (document, name, file, want))
        stands = len(re.findall(r'&%s;' % re.escape(name), body))
        if stands != 1:
            failed.append('%s: the entity %s stands %d times in the set' % (document, name, stands))
        path = os.path.join(BOOK, file)
        if not os.path.isfile(path):
            failed.append('%s: is not there, and the set names it (the entity %s)' % (file, name))
            continue
        chapters += 1
        with open(path, encoding='utf-8') as f:
            raw = f.read()
        if raw.lstrip().startswith('<?xml') or '<!DOCTYPE' in raw:
            failed.append('%s: a chapter is an entity of the set, no document of its own: it has no XML declaration and no document type declaration' % file)
        take(file, COMMENT.sub(lambda m: '\n' * m.group(0).count('\n'), raw))
    known = {file for _, file in entities}
    pattern = os.path.join(BOOK, directory, '*.xml')
    for path in sorted(glob.glob(pattern)):
        file = os.path.relpath(path, BOOK).replace(os.sep, '/')
        if file not in known:
            failed.append('%s: is a chapter of no entity of the set' % file)
    if not language:
        # (chapters in another language that no set takes are in no book)
        for path in sorted(glob.glob(os.path.join(BOOK, 'chapters', '*', ''))):
            name = os.path.basename(os.path.dirname(path))
            if glob.glob(os.path.join(path, '*.xml')) and not os.path.isfile(os.path.join(BOOK, 'fire-book.%s.xml' % name)):
                failed.append('chapters/%s/: chapters, and the set that takes them, fire-book.%s.xml, is not there' % (name, name))
    for m in re.finditer(r'&([A-Za-z_][\w.-]*);', body):
        if m.group(1) not in dict(entities) and m.group(1) not in ('lt', 'gt', 'amp', 'quot', 'apos'):
            failed.append('%s: &%s; is no entity of the set' % (document, m.group(1)))
    books = re.findall(r'<book\b([^>]*)>(.*?)</book\s*>', body, re.S)
    for attributes, inner in books:
        name = (re.search(r'xml:id\s*=\s*["\']([^"\']*)["\']', attributes) or [None, ''])[1]
        if not name.startswith('book-'):
            failed.append('%s: <book xml:id="%s">: the ID of a book begins with book- (its PDF and its first page are named after the rest)' % (document, name))
        if len(re.findall(r'<index\b', inner)) != 1:
            failed.append('%s: the book %s has not one index of its own' % (document, name))
    if not books:
        failed.append('%s: is no set of books' % document)
    for at, name in references:
        if name not in ids:
            failed.append('%s: "%s" is no ID of the set' % (at, name))
    if not chapters:
        failed.append('%s: names no chapter that is there' % document)
    return failed, 'set: %s -- %d books, %d chapters of %d entities, %d IDs each said once, %d references that lead to one' % (
        document, len(books), chapters, len(entities), len(ids), len(references))


def valid(document):
    """xmllint of the set with the books' copy of the outfit; None: skipped."""
    if not shutil.which('xmllint'):
        return None, 'valid: SKIP (no xmllint)'
    if not os.path.isfile(os.path.join(BOOK, 'docbook', 'dazy.dtd')):
        return None, 'valid: SKIP (the books\' copy of the outfit, docbook/, is not laid: book/tools/build.py lays it)'
    said = subprocess.run(['xmllint', '--noout', '--valid', document], cwd=BOOK, capture_output=True,
                          encoding='utf-8', errors='replace')
    if said.returncode != 0:
        lines = (said.stderr or said.stdout).rstrip('\n').split('\n')
        return lines[:40] + (['... (%d lines)' % len(lines)] if len(lines) > 40 else []), ''
    return [], 'valid: %s is valid against the document type of the outfit (xmllint)' % document


def index(document):
    """The index of each book, measured by the dazy checkout's tool."""
    tool = os.path.join(os.path.dirname(os.path.dirname(os.path.abspath(outfit_script()))), 'tools', 'index.py')
    if not os.path.isfile(tool):
        return None, 'index: SKIP (no dazy checkout with tools/index.py: OUTFIT names its docbook/outfit.py)'
    # (utf-8 whatever the locale: an index in another language is not ASCII)
    asked = lambda how: subprocess.run([sys.executable, '-I', '-X', 'utf8', tool, how, os.path.join(BOOK, document)],
                                       capture_output=True, encoding='utf-8', errors='replace')
    said = asked('--wrong')
    lines = [line for line in (said.stdout + said.stderr).split('\n') if line.strip()]
    if said.returncode != 0:
        return lines[:40] or ['the tool ended with status %d' % said.returncode], ''
    # (how many lines the index of each book has: one without any has
    # nothing wrong with it, and is no index)
    counted, book = {}, ''
    for line in asked('--index').stdout.split('\n'):
        head = re.match(r'== .*\(([^()\s]+)\)$', line)
        if head:
            book = head.group(1)
            counted[book] = 0
        elif line.strip() and book:
            counted[book] += 1
    empty = ['index: %s: the book %s has no line in its index' % (document, book) for book, many in counted.items() if not many]
    if empty or not counted:
        return empty or ['index: %s: the tool finds no book in it' % document], ''
    # (the names of each book: the lines a term marks up whole, which the
    # tool writes between backticks where it says the whole index)
    names, book = {}, ''
    for line in asked('--full').stdout.split('\n'):
        head = re.match(r'== .*\(([^()\s]+)\)$', line)
        if head:
            book = head.group(1)
        name = re.match(r'`([^`]+)`(?:\s+\[\d+\])?(?:\s+<-- .*)?$', line)
        if name:
            names.setdefault(book, set()).add(name.group(1))
    failed, two = [], 0
    for line in lines:
        parts = line.split('\t')
        kind, text, book = parts[0], parts[1] if len(parts) > 1 else '', parts[2] if len(parts) > 2 else ''
        if kind == 'alike' and ': ' in text:
            # (two lines that differ only in a sign, a capital or an ending
            # ARE two where one is a name: the program dazzle, the variable DAZZLE)
            one, others = text.split(': ', 1)
            known = names.get(book, set())
            if one in known or all(other in known for other in others.split(' | ')):
                two += 1
                continue
        failed.append('index: %s: %s' % (document, ' -- '.join(part for part in parts if part)))
    if failed:
        return failed, ''
    return [], 'index: nothing wrong with the index of any book of %s, %s lines (the measures of tools/index.py of dazy%s)' % (
        document, ' + '.join(str(many) for many in counted.values()), '; %d lines beside a line that differs only in a sign, a capital or an ending, one of the two a name' % two if two else '')


def beside(script):
    """A check that is a script beside this one: what it says, and its status."""
    def check(document):
        said = subprocess.run([sys.executable, '-I', '-X', 'utf8', os.path.join(BOOK, 'tools', script)],
                              capture_output=True, encoding='utf-8', errors='replace')
        lines = (said.stdout + said.stderr).rstrip('\n')
        return (lines.split('\n'), '') if said.returncode != 0 else ([], lines)
    return check


def lay():
    """The books' copy of the outfit, laid or renewed by the outfit's script."""
    script = outfit_script()
    if not os.path.isfile(script):
        print('build: no outfit for DocBook at %s -- set OUTFIT to docbook/outfit.py of a dazy checkout (https://github.com/rschleitzer/dazy)' % script)
        return 1
    laid = subprocess.run([sys.executable, '-I', script, os.path.join(BOOK, 'docbook')], capture_output=True, text=True)
    print('build: ' + ((laid.stdout or laid.stderr).split('\n')[0] or 'the outfit\'s script said nothing'))
    return laid.returncode


def main():
    args = sys.argv[1:]
    if [a for a in args if a != '--check']:
        sys.stderr.write(__doc__ + '\n')
        return 2
    if '--check' not in args:
        return lay()
    other = 0
    every = documents()
    for name, check, document in ([('set', the_set, d) for d in every] + [('valid', valid, d) for d in every]
                                  + [('names', beside('names.py'), SET), ('languages', beside('languages.py'), SET)]
                                  + [('index', index, d) for d in every]):
        failed, held = check(document)
        if failed:
            for line in failed:
                print(line)
            # (a script beside this one says its own last line)
            if not failed[-1].startswith(name + ': FAIL'):
                print('%s: FAIL -- %d' % (name, len(failed)))
            other += 1
        else:
            print(held)
    return 1 if other else 0


if __name__ == '__main__':
    sys.exit(main())
