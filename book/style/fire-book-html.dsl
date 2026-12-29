<!DOCTYPE style-sheet PUBLIC "-//James Clark//DTD DSSSL Style Sheet//EN" [
<!ENTITY html.dsl SYSTEM "../docbook/dsssl/html.dsl" CDATA DSSSL>
]>
<!--
    fire-book-html.dsl: the stylesheet the pages of The fire Book are
    made with, a stylesheet over the dazy stylesheets for DocBook, for
    HTML. The document is a set of three books; their pages lie in one
    directory, each named after the ID of its element, and the first
    page names the three with their contents. The switch from every
    page to the same page in another language is the outfit's; which
    pages get one is said for a run (SET_ALTERNATES of
    book/tools/set.sh).
      dazzle -t sgml-html -V '(define %html-dir% "site")' -d style/fire-book-html.dsl ...
-->
<style-sheet>
<style-specification use="html">
<style-specification-body>

;; The pages of the three books lie in ONE directory: a page is named
;; after the ID of its element, and an ID is one in the whole set.
(define %html-book-dirs% #f)

;; Where the PDFs of the books lie, as a page says it before their
;; names: "" beside the pages, "../" one directory up, or an address
;; that ends in a slash -- a directory, never a file. #f: no page names
;; a PDF. (Given for a run: SET_PDFS of book/tools/set.sh.)
(define %book-pdfs% #f)

;; What the name of each PDF begins with, before the name of its book:
;; "fire-" makes fire-user.pdf of the book "book-user". Who hands the
;; books out under other names says it here and defines nothing else
;; again.
;; (SET_PDF_PREFIX of book/tools/set.sh.)
(define %book-pdf-prefix% "fire-")

;; What stands between the name of the book and ".pdf" in the name of
;; each PDF: ".de" where the books of two languages hang side by side,
;; fire-user.pdf and fire-user.de.pdf. (SET_PDF_SUFFIX of
;; book/tools/set.sh.)
(define %book-pdf-suffix% "")

;; What the line that leads to a PDF says, in the language of the
;; element it stands under -- as the words of the stylesheets are (their
;; language-of: xml:lang, or what a run names). A language that is not
;; here reads the first.
(define %book-words%
  '(("en" ("pdf" "This book as a PDF") ("pdfs" "As PDF: "))
    ("de" ("pdf" "Dieses Buch als PDF") ("pdfs" "Als PDF: "))))

(define (book-word key nd)
  (let ((own (assoc (language-of nd) %book-words%)))
    (cadr (assoc key (cdr (if own own (car %book-words%)))))))

;; The address of a book's PDF: where they lie, what their names begin
;; with, the ID of the book without its "book-", what stands behind
;; that, and ".pdf".
(define (book-pdf book)
  (let ((id (attribute-string "xml:id" book)))
    (string-append %book-pdfs% %book-pdf-prefix% (substring id 5 (string-length id)) %book-pdf-suffix% ".pdf")))

;; Under the title matter of a book the line that leads to its PDF; under
;; that of the set one that leads to all three, each by its title.
(define ($html-under-title$ nd)
  (cond ((not %book-pdfs%) (empty-sosofo))
        ((equal? (gi nd) "book")
         (hb "p" '(("class" "also"))
           (h "a" (list (list "href" (book-pdf nd))) (literal (book-word "pdf" nd)))))
        ((equal? (gi nd) "set")
         (hb "p" '(("class" "also"))
           (literal (book-word "pdfs" nd))
           (let loop ((books (select-elements (children nd) "book")) (first? #t) (out (empty-sosofo)))
             (if (node-list-empty? books)
                 out
                 (loop (node-list-rest books) #f
                       (sosofo-append out
                         (literal (if first? "" ", "))
                         (h "a" (list (list "href" (book-pdf (node-list-first books))))
                           (title-again (node-list-first books)))))))))
        (else (empty-sosofo))))

</style-specification-body>
</style-specification>
<external-specification id="html" document="html.dsl">
</style-sheet>
