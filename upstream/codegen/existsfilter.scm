; Reverse-existence search filters -- neutral default.
;
; repositories.scm calls (repo-exists-filter-cases rn db) for every resource search
; and expects a string of C# case blocks. An extension point, empty here: no such
; filter is written. The existsfilter entity of map.dsl names the file it comes from.
(define (repo-exists-filter-cases rn db) "")
