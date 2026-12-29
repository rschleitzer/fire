# The fire Book

One DocBook document, a set of three books: **Installation**, the
**User's Guide** and the **Developer's Guide**. The last chapter of the
Developer's Guide, *How These Books Are Made* (`chapters/dev-books.xml`),
says all of this in full.

```
fire-book.xml     the set: three books, every chapter an entity
fire-book.de.xml  the same set in German, "Das fire-Buch"
chapters/         a file for each chapter, named after its entity and its ID;
                  the German ones in chapters/de/, under the same names
examples/         the commands the books show, as scripts that are run again,
                  each with what it printed (run.sh, lib.sh)
style/            the books' own stylesheets over the outfit's: print, HTML
tools/            set.sh sets the books; build.py --check holds them, with
                  names.py and languages.py
docbook/          NOT in git: the books' copy of the outfit for DocBook
```

## What they are set with

The document type and the stylesheets are dazy's outfit for DocBook
(<https://github.com/rschleitzer/dazy>, `docbook/`); the engine is
[dazzle](https://github.com/rschleitzer/dazzle), the program that also runs
fire's generator. The books name the outfit beside themselves, in
`book/docbook/`. That copy is not in the repository; it is laid by the
outfit's own script, from a dazy checkout:

```bash
python3 <dazy>/docbook/outfit.py book/docbook
```

or, where the dazy checkout lies beside this repository's (`../dazy`) or
`OUTFIT` names its `docbook/outfit.py`, by `python3 book/tools/build.py`.
Nothing in the copy is changed by hand: what these books want otherwise is
said in `book/style/`. The books want version 16 of it or newer (the switch
between the languages).

## Setting them

```bash
DAZZLE=<the program dazzle> book/tools/set.sh pdf <out-dir>
DAZZLE=<the program dazzle> book/tools/set.sh html <out-dir>
DAZZLE=<the program dazzle> book/tools/set.sh pdf <out-dir> de
DAZZLE=<the program dazzle> book/tools/set.sh html <out-dir> de
```

`pdf` writes `fire-install.pdf`, `fire-user.pdf` and `fire-developer.pdf`
into the directory, `html` the pages of all three books, each named after
the ID of its element (`index.html` is the set's first page,
`book-user.html` a book's, `user-search.html` a chapter's). With
`SET_PDFS=.` the pages lead to the PDFs beside them.

The third argument is the language: `de` writes the German books into
`<out-dir>/de/`, under the same names. Every page of HTML leads at its head to
the same page in the other language; that is said of a page whether or not the
other language is set into the same directory, so whoever hands out one
language alone sets it with `SET_ALTERNATES=no`. Where the PDFs of both hang
side by side, `SET_PDF_SUFFIX=.de` tells the German ones apart
(`fire-user.de.pdf`).

The script copies what it needs to a scratch directory and starts the engine
there; nothing is written into the tree. Its head says the rest
(`SET_PDF_PREFIX`, `SET_FONTS`, `OUTFIT`, `-V`).

## Changing a chapter

A change to an English chapter is made in the German chapter of the same name
in the same commit. The elements keep their IDs, and a listing or a screen is
the English one, word for word.

## Holding them

```bash
python3 book/tools/build.py --check
```

needs no engine and says a line a check, or what fails -- **set**, **valid**
and **index** a line for each language:

- **set** -- the set against its chapters: every entity a file of
  `chapters/` (`chapters/de/`) named after it, every file an entity, an ID
  said once in the whole set, every reference an ID of the set, no picture.
- **valid** -- `xmllint --noout --valid` of the set, with the outfit's copy
  laid (skipped by name without `xmllint` or without the copy).
- **names** -- `tools/names.py`, of the chapters of both languages: a
  `<filename>` is a file of the repository (what is generated or built says
  `role="made"`), a `<function>` and its kin a word of the sources, an
  `<envar>` one too, a `programlisting` says its language, a section has an
  ID that begins with its chapter's.
- **languages** -- `tools/languages.py`: a set in another language
  (`fire-book.de.xml`, `chapters/de/`) is the English one chapter by
  chapter: the same chapters, the same elements with an ID in the same order,
  the same listings and screens.
- **index** -- the index of each book, measured by `tools/index.py` of the
  dazy checkout (skipped by name without one): no line with more than six
  places, no secondary alone under its primary, no entry written twice, and
  no index that is empty.

The commands the books show are kept as examples and run again against a
server that was generated and built (`tools/generate.sh`,
`mkdir -p server/build`, `scaly build server/fire.scaly -o server/build/fire`):

```bash
book/examples/run.sh
```

An example runs in a fresh directory, where it starts the server with a
SQLite file of its own on the port `FIRE_PORT`; what it prints is compared
with the `.out` beside it. The script's head says how.
