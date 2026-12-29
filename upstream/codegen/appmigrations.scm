; appmigrations.scm - hook for application migrations in the database provider.
;
; An extension point, empty here: dbprovider.scm calls both functions unconditionally, and what
; they answer goes into the interface and into each database's implementation.

; Interface lines of IDatabaseProvider, inserted after InsertVersionSql.
(define (dbp-application-migration-interface) "")

; Implementation members of DatabaseProvider for one database, inserted after InsertVersionSql.
(define (dbp-application-migration-sql db) "")
