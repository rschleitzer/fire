#!/bin/sh
# book/examples/install-databases/sqlite.sh -- what the server makes in a
# SQLite file at its first start, a second start with the same file, and
# what it says of a database that is newer than itself. It needs sqlite3
# beside sh and curl. Run by book/examples/run.sh.
. "$EXAMPLES/lib.sh"
set -e

echo "== the first start makes the file and the schema"
fire_start
cat fire.log
fire_stop

echo "== the version the database is at"
sqlite3 fire.db "select name, value from fire_meta_dbinfo"

echo "== tables, and those of one resource type"
sqlite3 fire.db "select count(*) from sqlite_master where type = 'table'"
sqlite3 fire.db "select name from sqlite_master where type = 'table' and (name = 'Flag' or name like 'Flag\_%' escape '\') order by name"

echo "== a second start with the same file"
: > fire.log
fire_start
cat fire.log
fire_stop

echo "== a database that is newer than the server"
sqlite3 fire.db "update fire_meta_dbinfo set value = '5.0.1' where name = 'version'"
status=0
DatabaseType=Sqlite ConnectionString="Data Source=fire.db" \
Kestrel__Endpoints__MyHttpEndpoint__Url="http://localhost:$FIRE_PORT" "$FIRE" || status=$?
echo "status $status"
