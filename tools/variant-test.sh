#!/bin/bash
# tools/variant-test.sh <variant> -- what fire's own model does not have,
# measured as everything else is: against the C# server. A variant is a
# directory of tools/variants/: model.py makes a model of model/fhir.xml,
# steps.txt is what both servers are asked. Both servers are GENERATED from
# that model; each creates a database of its own and answers the steps, and
# then the same must hold of both: the schema (pg_dump), the answer to
# every step (status, Location, ETag, content type, the body without ids
# and times), and every row of every table (without ids and times).
# A throwaway postgres:18 -- or, with FIRE_DATABASE=sqlite, a file each.
# dazzle on the PATH, or $DAZZLE.
#   FIRE_DATABASE   postgresql (the default), sqlite or sqlserver
#   FIRE_PG_PORT    the throwaway PostgreSQL      (55437)
#   FIRE_MSSQL_PORT the throwaway SQL Server      (55437)
#   FIRE_HTTP_PORT  the server that is asked      (5583)
#   FIRE_MEASURE    scratch and answers, in variant-<variant> below it
#                   (~/.cache/fire-measure; FIRE_MEASURE_HOME is read where
#                   it is not set)
# Only the server and the container a run started are stopped, and a port
# that is taken ends it.
set -u
# (FIRE_SCALY_HOME: a Scaly checkout to build the Scaly server with, as tools/measure.sh)
scaly_build() {
  if [ -n "${FIRE_SCALY_HOME:-}" ]; then SCALY_HOME="$FIRE_SCALY_HOME" "$FIRE_SCALY_HOME/scalyc/build/scaly" build "$@"
  else scaly build "$@"; fi
}
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
VARIANT=${1:?usage: tools/variant-test.sh <variant>}
HERE="$ROOT/tools/variants/$VARIANT"
[ -f "$HERE/model.py" ] || { echo "variant-test: no variant $VARIANT" >&2; exit 2; }
DATABASE="${FIRE_DATABASE:-postgresql}"
WORK="${FIRE_MEASURE:-${FIRE_MEASURE_HOME:-$HOME/.cache/fire-measure}}/variant-$VARIANT"
[ "$DATABASE" = postgresql ] || WORK="$WORK-$DATABASE"
MSSQL_PASSWORD='Throwaway!1'
# a query on a database of the throwaway SQL Server, a row a line
mssql() { docker exec "$PG_NAME" /opt/mssql-tools18/bin/sqlcmd -S localhost -U sa -P "$MSSQL_PASSWORD" -C -y 0 -d "$1" -Q "set nocount on; $2" | sed 's/[[:space:]]*$//'; }
DAZZLE="${DAZZLE:-dazzle}"
PG_NAME="fire-variant-pg-$$" PG_PORT="${FIRE_PG_PORT:-55437}" PG_PASSWORD=throwaway PORT="${FIRE_HTTP_PORT:-5583}"
[ "$DATABASE" != sqlserver ] || PG_PORT="${FIRE_MSSQL_PORT:-55437}"
BASE="http://localhost:$PORT"
export SP_ENCODING=utf-8
die() { echo "variant-test: $*" >&2; exit 1; }
SERVER_PID="" PG_ID=""
stop_server() {
  [ -z "$SERVER_PID" ] || { kill "$SERVER_PID" 2>/dev/null; wait "$SERVER_PID" 2>/dev/null; }
  SERVER_PID=""
}
trap 'stop_server; [ -z "$PG_ID" ] || docker rm -f -v "$PG_ID" > /dev/null 2>&1' EXIT
trap 'exit 130' INT TERM
listening() { lsof -nP -iTCP:"$1" -sTCP:LISTEN > /dev/null 2>&1; }
ports_free() {
  ! listening "$PORT" || die "port $PORT is taken (FIRE_HTTP_PORT names another)"
  [ "$DATABASE" = sqlite ] || [ -n "$PG_ID" ] || ! listening "$PG_PORT" \
    || die "port $PG_PORT is taken (FIRE_PG_PORT, or FIRE_MSSQL_PORT for SQL Server, names another)"
}
ports_free
# generated <log> <what>: the generator ended with status 0 and wrote no error
generated() {
  local status=$? error
  error=$(grep -m1 ':E:' "$1" | cut -c1-200)
  [ -z "$error" ] || die "$2: $error"
  [ $status -eq 0 ] || die "$2: dazzle ended with status $status (see $1)"
}

# start <log> <database> <directory> <command...>: a server on the database,
# in that directory, until it listens. The process it names is the server.
start() {
  local log=$1 database=$2 directory=$3; shift 3
  local kind=PostgreSql connection="Host=localhost;Port=$PG_PORT;Database=$database;Username=postgres;Password=$PG_PASSWORD"
  [ "$DATABASE" = sqlite ] && kind=Sqlite connection="Data Source=$WORK/$database.db"
  [ "$DATABASE" = sqlserver ] && kind=SqlServer connection="Server=localhost,$PG_PORT;Database=$database;User Id=sa;Password=$MSSQL_PASSWORD;TrustServerCertificate=True"
  ports_free
  (cd "$directory" && exec env DatabaseType=$kind SeedDataPath="$ROOT/tools/turns/seed" ReseedSecret=variant-secret \
    ConnectionString="$connection" \
    Kestrel__Endpoints__MyHttpEndpoint__Url="$BASE" "$@") > "$log" 2>&1 &
  SERVER_PID=$!
  local i=0
  while [ $i -lt 120 ]; do
    grep -q "Now listening" "$log" && return 0
    kill -0 "$SERVER_PID" 2>/dev/null || { cat "$log" >&2; return 1; }
    sleep 1; i=$((i+1))
  done
  return 1
}

# steps <server: s or c>: every line of the variant's steps.txt
steps() {
  local n=0 method path rest out field args
  while read -r method path rest; do
    case "$method" in ''|'#'*) continue ;; esac
    n=$((n+1)); out="$WORK/$1.$n"
    field=""
    case "$rest" in *' | '*) field=${rest#* | }; rest=${rest%% | *} ;; '| '*) field=${rest#| }; rest="" ;; esac
    args=(-s -o "$out.body" -D "$out.head" -w '%{http_code}\n' -H 'Accept: application/fhir+json')
    [ -z "$field" ] || args+=(-H "$field")
    case "$method" in
      GET|DELETE) curl "${args[@]}" -X "$method" "$BASE/fire/$path" > "$out.status" ;;
      BUNDLE) curl "${args[@]}" -X POST -H 'Content-Type: application/fhir+json' --data-binary @"$HERE/$path" "$BASE/fire" > "$out.status" ;;
      *) if [ -n "$rest" ]; then
           curl "${args[@]}" -X "$method" -H 'Content-Type: application/fhir+json' --data-binary @"$HERE/$rest" "$BASE/fire/$path" > "$out.status"
         else
           curl "${args[@]}" -X "$method" -H 'Content-Type: application/fhir+json' --data-binary '' "$BASE/fire/$path" > "$out.status"
         fi ;;
    esac
    grep -i '^\(location\|etag\|content-type\):' "$out.head" | tr -d '\r' | sort >> "$out.status"
    echo "$method $path $rest${field:+ | $field}" > "$out.request"
  done < "$HERE/steps.txt"
  STEPPED=$n
}

# An answer, or a row, without what differs by nature: ids the server made, times.
neutral() { [ -f "$1" ] || return 0; sed -E 's/[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}/<id>/g; s/[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:.]+(\\u002B|[+-])[0-9:]+/<time>/g; s/[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:.]+Z/<time>/g' "$1"; }

# rows <database>: every row of every table, the content as text
rows() {
  local tables sql= t
  if [ "$DATABASE" = sqlserver ]; then
    # one statement, made and run by the server: a sqlcmd a table took the
    # better part of an hour for a model of every resource
    mssql "$1" "$(cat <<'SQL'
declare @sql nvarchar(max);
select @sql = string_agg(cast(q.part as nvarchar(max)), N' union all ') from (
  select N'select N''' + quotename(s.name) + N'.' + quotename(t.name) + N'|'' + '
    + isnull((select string_agg(cast(N'isnull(cast(' + quotename(c.name) + N' as nvarchar(max)), N''NULL'')' as nvarchar(max)), N' + N''|'' + ')
                within group (order by c.column_id)
              from sys.columns c where c.object_id = t.object_id and c.name not in ('last_updated', 'history_timestamp', 'content')), N'N''''')
    + case when exists (select 1 from sys.columns c where c.object_id = t.object_id and c.name = 'content')
        then N' + N''|'' + cast(content as varchar(max))' else N'' end
    + N' from ' + quotename(s.name) + N'.' + quotename(t.name) as part
  from sys.tables t join sys.schemas s on s.schema_id = t.schema_id) q;
exec sp_executesql @sql;
SQL
)" > "$WORK/$1.rows.raw" || return 1
    ! grep -q '^Msg [0-9]' "$WORK/$1.rows.raw" || { grep -A2 '^Msg [0-9]' "$WORK/$1.rows.raw" | head -6 >&2; return 1; }
    neutral "$WORK/$1.rows.raw" | sort > "$WORK/$1.rows"
    return
  fi
  if [ "$DATABASE" = sqlite ]; then
    for t in $(sqlite3 "$WORK/$1.db" "select name from sqlite_master where type = 'table' order by 1"); do
      sqlite3 "$WORK/$1.db" "select '$t', $(sqlite3 "$WORK/$1.db" "select group_concat('quote(' || name || ')', ' || ''|'' || ') from pragma_table_info('$t') where name not in ('last_updated', 'history_timestamp', 'content')") $(sqlite3 "$WORK/$1.db" "select ', content' from pragma_table_info('$t') where name = 'content'") from \"$t\""
    done > "$WORK/$1.rows.raw" || return 1
    neutral "$WORK/$1.rows.raw" | sort > "$WORK/$1.rows"
    return
  fi
  tables=$(docker exec "$PG_NAME" psql -U postgres -d "$1" -Atc \
    "select quote_ident(table_schema) || '.' || quote_ident(table_name) from information_schema.tables
      where table_schema not in ('pg_catalog', 'information_schema') and table_type = 'BASE TABLE' order by 1")
  for t in $tables; do
    sql="$sql${sql:+ union all }select '$t' as t, (to_jsonb(x) - 'last_updated' - 'history_timestamp' - 'content' - 'data')::text
      || coalesce(' ' || case when to_jsonb(x) ? 'content' then convert_from(decode(substr(to_jsonb(x)->>'content', 3), 'hex'), 'UTF8') end, '')
      || coalesce(' ' || (to_jsonb(x)->>'data'), '') from $t x"
  done
  # on stdin: a statement over every table of a large model is beyond an argument list
  printf '%s;\n' "$sql" | docker exec -i "$PG_NAME" psql -U postgres -d "$1" -At -v ON_ERROR_STOP=1 > "$WORK/$1.rows.raw" || return 1
  neutral "$WORK/$1.rows.raw" | sort > "$WORK/$1.rows"
}

rm -rf "$WORK"; mkdir -p "$WORK"
echo "variant-test: $VARIANT -- the model"
mkdir -p "$WORK/model" && cp "$ROOT"/model/* "$WORK/model/"
python3 "$HERE/model.py" "$ROOT/model/fhir.xml" "$WORK/model/fhir.xml" || die "the variant's model is not made"

echo "variant-test: the Scaly server of it"
mkdir -p "$WORK/scaly/packages" && cp -R "$ROOT/packages/fhir" "$ROOT/packages/fhirclient" "$WORK/scaly/packages/"
(cd "$WORK/scaly" && "$DAZZLE" -t sgml -d "$ROOT/codegen/scaly.dsl" "$WORK/model/fhir.xml") > "$WORK/generate.s.log" 2>&1
generated "$WORK/generate.s.log" "the Scaly generator"
FIRE_OUT="$WORK/scaly" "$ROOT/tools/schema.sh" fire || die "tools/schema.sh"
mkdir -p "$WORK/scaly/server/build"
(cd "$WORK/scaly" && scaly_build server/fire.scaly -o server/build/fire) > "$WORK/build.s.log" 2>&1 || { cat "$WORK/build.s.log" >&2; die "the Scaly server does not build"; }

echo "variant-test: the C# server of it"
mkdir -p "$WORK/csharp" && rsync -a --exclude bin --exclude obj --exclude server --exclude model --exclude client --exclude fhir-r5 "$ROOT/upstream/" "$WORK/csharp/"
cp "$WORK/model/fhir.xml" "$WORK/csharp/fhir.xml"
(cd "$WORK/csharp" && "$DAZZLE" -t sgml -d codegen/map.dsl fhir.xml) > "$WORK/generate.c.log" 2>&1
generated "$WORK/generate.c.log" "upstream's generator"
(cd "$WORK/csharp/server" && dotnet build -v q) > "$WORK/build.c.log" 2>&1 || { grep -m5 'error' "$WORK/build.c.log" >&2; die "the C# server does not build"; }

if [ "$DATABASE" = sqlserver ]; then
  PG_ID=$(docker run -d --rm --platform linux/amd64 --name "$PG_NAME" -e ACCEPT_EULA=Y -e MSSQL_SA_PASSWORD="$MSSQL_PASSWORD" -p "127.0.0.1:$PG_PORT:1433" mcr.microsoft.com/mssql/server:2022-latest) || die "no SQL Server"
  until mssql master "select 1" > /dev/null 2>&1; do sleep 1; done
  # (it answers its own tool before it takes logins from outside)
  sleep 8
fi
if [ "$DATABASE" = postgresql ]; then
  PG_ID=$(docker run -d --rm --name "$PG_NAME" -e POSTGRES_PASSWORD="$PG_PASSWORD" -e POSTGRES_DB=FireS -p "127.0.0.1:$PG_PORT:5432" postgres:18) || die "no PostgreSQL"
  until docker exec "$PG_NAME" pg_isready -U postgres -q; do sleep 1; done; sleep 2
  docker exec "$PG_NAME" psql -U postgres -q -c 'create database "FireC"' || die "the second database"
fi

echo "variant-test: scaly answers the steps"
start "$WORK/s.log" FireS . "$WORK/scaly/server/build/fire" || die "the Scaly server does not start (see $WORK/s.log)"
steps s; stop_server
echo "variant-test: csharp answers the same"
start "$WORK/c.log" FireC "$WORK/csharp/server" dotnet bin/Debug/net10.0/Fire.dll || die "the C# server does not start (see $WORK/c.log)"
steps c; stop_server

FAILED="" UNLIKE=0
n=1
while [ $n -le "$STEPPED" ]; do
  if [ "$(neutral "$WORK/s.$n.status")" != "$(neutral "$WORK/c.$n.status")" ] || [ "$(neutral "$WORK/s.$n.body")" != "$(neutral "$WORK/c.$n.body")" ]; then
    echo "variant-test: FAIL -- $n $(cat "$WORK/s.$n.request"): scaly $(head -1 "$WORK/s.$n.status"), csharp $(head -1 "$WORK/c.$n.status") (diff $WORK/s.$n.body $WORK/c.$n.body)"
    FAILED=1; UNLIKE=$((UNLIKE+1))
  fi
  n=$((n+1))
done
for d in FireS FireC; do
  if [ "$DATABASE" = sqlserver ]; then
    # every column with its type, and every index with its columns
    mssql $d "select s.name + '.' + t.name + '.' + c.name + ' ' + ty.name + ' ' + cast(c.max_length as varchar(10)) + ' ' + cast(c.precision as varchar(10)) + ' ' + cast(c.scale as varchar(10)) + ' ' + cast(c.is_nullable as varchar(1)) from sys.columns c join sys.tables t on t.object_id = c.object_id join sys.schemas s on s.schema_id = t.schema_id join sys.types ty on ty.user_type_id = c.user_type_id order by 1" > "$WORK/$d.schema"
    mssql $d "select 'index ' + s.name + '.' + t.name + '.' + i.name + ' ' + cast(i.is_primary_key as varchar(1)) + ' ' + (select string_agg(c.name, ',') within group (order by ic.key_ordinal) from sys.index_columns ic join sys.columns c on c.object_id = ic.object_id and c.column_id = ic.column_id where ic.object_id = i.object_id and ic.index_id = i.index_id) from sys.indexes i join sys.tables t on t.object_id = i.object_id join sys.schemas s on s.schema_id = t.schema_id where i.name is not null and i.is_primary_key = 0 order by 1" >> "$WORK/$d.schema"
  elif [ "$DATABASE" = sqlite ]; then
    sqlite3 "$WORK/$d.db" .schema > "$WORK/$d.schema"
  else
    docker exec "$PG_NAME" pg_dump -U postgres --schema-only --no-owner -d $d | grep -v '^\\\(un\)\?restrict\|^-- Dumped' > "$WORK/$d.schema"
  fi
  rows $d || die "the rows of $d"
done
cmp -s "$WORK/FireS.schema" "$WORK/FireC.schema" || { echo "variant-test: FAIL -- the schemas differ: diff $WORK/FireS.schema $WORK/FireC.schema"; FAILED=1; }
cmp -s "$WORK/FireS.rows" "$WORK/FireC.rows" || { echo "variant-test: FAIL -- the rows differ: diff $WORK/FireS.rows $WORK/FireC.rows"; FAILED=1; }
[ -s "$WORK/FireS.rows" ] || { echo "variant-test: FAIL -- no rows to compare"; FAILED=1; }
[ -z "$FAILED" ] || { echo "variant-test: FAILED ($UNLIKE of $STEPPED steps unlike)"; exit 1; }
echo "variant-test: passed -- $VARIANT on $DATABASE: $STEPPED steps answered alike, the schemas the same ($(wc -l < "$WORK/FireS.schema" | tr -d ' ') lines), $(wc -l < "$WORK/FireS.rows" | tr -d ' ') rows equal"
