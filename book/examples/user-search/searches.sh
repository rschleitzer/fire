#!/bin/sh
# The searches of the chapter "Searching": a server of its own is given the
# fourteen resources of data/ -- two Practitioners, four Patients, two
# Encounters, six Observations that refer to each other -- and asked.
# Needs, beyond sh, curl, grep and sed: awk, tr, head, tail and basename.
. "$EXAMPLES/lib.sh"
fire_start

# A resource is a file <type>.<id>.json and is stored under that id.
for file in "$EXAMPLES"/user-search/data/*.json; do
    name=$(basename "$file" .json)
    fire_curl -o /dev/null -w "PUT ${name%%.*}/${name#*.} %{http_code}\n" -X PUT \
        -H 'Content-Type: application/fhir+json' --data-binary "@$file" \
        "$BASE/${name%%.*}/${name#*.}"
done

# ask <type>?<query> -- the search, and its answer in one line: the total
# and the entries in their order, "(include)" behind one that is no match;
# for an answer that is no Bundle the status and what the OperationOutcome
# says. (\u0027 in JSON is an apostrophe, \u003C and \u003E are < and >.)
ask() {
    answer=$(fire_curl -g -w '\n%{http_code}' "$BASE/$1")
    code=$(printf '%s\n' "$answer" | tail -n 1)
    body=$(printf '%s\n' "$answer" | sed '$d')
    if [ "$code" = 200 ]; then
        total=$(printf '%s' "$body" | grep -o '"total":[0-9]*' | head -n 1 | sed 's/"total"://')
        entries=$(printf '%s' "$body" | grep -o -E '"fullUrl":"[^"]*"|"mode":"[a-z]*"' |
            sed -e 's/"fullUrl":"[^"]*\/fire\///' -e 's/"mode":"match"//' \
                -e 's/"mode":"include"/(include)/' -e 's/"$//' |
            tr '\n' ' ' | sed -e 's/  */ /g' -e 's/ (include)/(include)/g' -e 's/ $//')
        echo "$1 => ${total:--}: $entries"
    else
        said=$(printf '%s' "$body" | grep -o '"diagnostics":"[^"]*"' |
            sed -e 's/"diagnostics":"//' -e 's/"$//' -e "s/.u0027/'/g" \
                -e 's/.u003C/</g' -e 's/.u003E/>/g')
        echo "$1 => $code $said"
    fi
}

# links <type>?<query> -- the links of the answer, as the JSON has them.
links() {
    echo "$1"
    fire_curl -g "$BASE/$1" | grep -o '{"relation":"[a-z]*","url":"[^"]*"}'
}

# resource <type>?<query> -- the first resource of the answer, broken into
# lines before some of its members.
resource() {
    echo "$1"
    fire_curl -g "$BASE/$1" | grep -o '"resource":{.*},"search":{"mode":"match"}' |
        sed -e 's/,"search":{"mode":"match"}.*//' -e 's/^"resource"://' | awk '{
        gsub(/,"name":/, ",\n\"name\":")
        gsub(/,"gender":/, ",\n\"gender\":")
        gsub(/,"meta":/, ",\n\"meta\":")
        gsub(/,"tag":/, ",\n\"tag\":")
        gsub(/,"code":"SUBSETTED"/, ",\n\"code\":\"SUBSETTED\"")
        print }'
}

# bundle <type>?<query> -- the whole answer, a line for each of its members.
bundle() {
    echo "$1"
    fire_curl -g "$BASE/$1" | awk '{
        gsub(/,"link":/, ",\n\"link\":")
        gsub(/,"url":/, ",\n\"url\":")
        gsub(/,"total":/, ",\n\"total\":")
        gsub(/,"entry":\[/, ",\n\"entry\":[\n")
        gsub(/,"resource":/, ",\n\"resource\":")
        gsub(/,"name":/, ",\n\"name\":")
        gsub(/,"gender":/, ",\n\"gender\":")
        gsub(/,"meta":/, ",\n\"meta\":")
        gsub(/,"search":/, ",\n\"search\":")
        gsub(/},{"relation"/, "},\n{\"relation\"")
        gsub(/},{"fullUrl"/, "},\n{\"fullUrl\"")
        print }'
}

echo '# a search and its answer'
bundle 'Patient?gender=female&_count=1'
bundle 'Patient?name=nobody'
echo 'Patient?nonsense=1'
fire_curl -i "$BASE/Patient?nonsense=1"
echo

echo '# all of a type'
ask 'Patient'
ask 'Observation'

echo '# string'
ask 'Patient?name=brown'
ask 'Patient?name=BROWN'
ask 'Patient?family=brown'
ask 'Patient?given=lou'
ask 'Practitioner?name=dr'
ask 'Patient?name:exact=Brown'
ask 'Patient?name:exact=brown'
ask 'Patient?name:contains=row'
ask 'Patient?address=haupt'
ask 'Patient?address=berlin'
ask 'Patient?address:contains=berlin'
ask 'Patient?address-city=ber'
ask 'Patient?phonetic=brown'
ask 'Patient?name=b_own'
ask 'Patient?name=%25ylo'
ask 'Patient?name:contains=%25'
ask 'Patient?name=%C3%96zdemir'
ask 'Patient?name=%C3%B6zdemir'
ask 'Patient?name:exact=%C3%96zdemir'
ask 'Patient?name:contains=zdemir'

echo '# several values, several conditions'
ask 'Patient?name=brownl,taylor'
ask 'Patient?name=brown&name=taylor'
ask 'Patient?name=brown&gender=male'
ask 'Patient?name='

echo '# token'
ask 'Patient?identifier=P-1'
ask 'Patient?identifier=p-1'
ask 'Patient?identifier=urn:example:mrn|P-1'
ask 'Patient?identifier=urn:example:mrn|'
ask 'Patient?identifier=|P-1'
ask 'Patient?identifier=|'
ask 'Patient?identifier=urn:example:mrn|P-1,urn:example:mrn|P-2'
ask 'Patient?identifier:contains=p-'
ask 'Patient?identifier:not=urn:example:mrn|P-1'
ask 'Patient?telecom=phone|%2B49%2030%201234'
ask 'Patient?telecom=phone|+49+30+1234'
ask 'Patient?email=emma@example.org'
ask 'Patient?deceased=true'
ask 'Observation?code=8867-4'
ask 'Observation?code=http://loinc.org|8867-4'
ask 'Observation?code=8480-6'
ask 'Observation?component-code=8480-6'
ask 'Observation?combo-code=8480-6'
ask 'Observation?value-concept=urn:example:answers|good'
ask 'Encounter?class=AMB'

echo '# token kept as a column of the resource'
ask 'Patient?gender=male'
ask 'Patient?gender=MALE'
ask 'Patient?gender=male,female'
ask 'Patient?gender=http://hl7.org/fhir/administrative-gender|male'
ask 'Patient?gender=|male'
ask 'Patient?gender:not=male'
ask 'Patient?gender:contains=ema'
ask 'Observation?status=final'
ask 'Observation?status:not=final'
ask 'Patient?active=true'
ask 'Patient?active=TRUE'
ask 'Patient?active=false'
ask 'Patient?active:not=true'
ask 'Patient?active=yes'

echo '# missing, not'
ask 'Patient?active:missing=true'
ask 'Patient?identifier:missing=true'
ask 'Patient?general-practitioner:missing=true'
ask 'Observation?value-quantity:missing=false'
ask 'Encounter?end-date:missing=true'
ask 'Patient?name:not=brown'
ask 'Patient?birthdate:not=1990'
ask 'Observation?subject:not=Patient/p1'

echo '# a modifier that is not known'
ask 'Patient?name:nonsense=brown'
ask 'Patient?identifier:text=P-1'
ask 'Observation?code:text=heart'
ask 'Observation?subject:Practitioner=p1'
ask 'Observation?subject:identifier=urn:example:mrn|P-1'

echo '# date'
ask 'Patient?birthdate=1990-04-05'
ask 'Patient?birthdate=1990'
ask 'Patient?birthdate=2001'
ask 'Patient?birthdate=2001-07-15'
ask 'Patient?birthdate=ne1990'
ask 'Patient?birthdate=gt1990'
ask 'Patient?birthdate=ge1990'
ask 'Patient?birthdate=lt1990'
ask 'Patient?birthdate=le1990'
ask 'Patient?birthdate=sa1990'
ask 'Patient?birthdate=eb1990'
ask 'Patient?birthdate=ge1986&birthdate=le2000'
ask 'Patient?birthdate=1990,2001'
ask 'Observation?date=2026-03-04'
ask 'Observation?date=2026-03-04T09:30:00Z'
ask 'Observation?date=2026-03-04T10:30:00%2B01:00'
ask 'Observation?date=2026-03-04T09:30'
ask 'Observation?date=2026-03-02'
ask 'Observation?date=ge2026-03-02&date=le2026-03-03'
ask 'Observation?date=lt2026'
ask 'Encounter?date=2026-03-04'
ask 'Encounter?date=ge2026-03-06'
ask 'Encounter?date=gt2026-03-06'
ask 'Patient?birthdate=ap1990'
ask 'Patient?birthdate=xx1990'
ask 'Patient?birthdate=nonsense'
ask 'Observation?date=nonsense'

echo '# _id and _lastUpdated'
ask 'Patient?_id=p1'
ask 'Patient?_id=p1,p2,nope'
ask 'Patient?_id=P1'
ask 'Patient?_id='
ask 'Patient?_id:not=p1'
ask 'Patient?_lastUpdated=gt2020-01-01'
ask 'Patient?_lastUpdated=lt2020-01-01'
ask 'Patient?_lastUpdated=gt2030'
ask 'Patient?_lastUpdated=sa2030'
ask 'Patient?_lastUpdated=nonsense'

echo '# quantity and number'
ask 'Observation?value-quantity=72'
ask 'Observation?value-quantity=72.0'
ask 'Observation?value-quantity=gt80'
ask 'Observation?value-quantity=le95.5'
ask 'Observation?value-quantity=ne72'
ask 'Observation?value-quantity=ap80'
ask 'Observation?value-quantity=72|http://unitsofmeasure.org|/min'
ask 'Observation?value-quantity=72||/min'
ask 'Observation?value-quantity=72||beats/minute'
ask 'Observation?value-quantity=gt80||kg'
ask 'Observation?value-quantity=72,81.5'
ask 'Observation?component-value-quantity=gt100||mm[Hg]'
ask 'Observation?combo-value-quantity=120'
ask 'Encounter?length=gt30||min'
ask 'Observation?value-quantity=72|/min'
ask 'Observation?value-quantity=abc'
ask 'Observation?value-quantity=sa72'
ask 'RiskAssessment?probability=gt0.5'
ask 'RiskAssessment?probability=ap0.5'
ask 'RiskAssessment?probability=abc'

echo '# uri'
ask 'Observation?value-canonical=http://example.org/fhir/ValueSet/checkups/yearly'
ask 'Observation?value-canonical=http://example.org/fhir/ValueSet/checkups'
ask 'Observation?value-canonical=HTTP://example.org/fhir/ValueSet/checkups/yearly'
ask 'Observation?value-canonical:below=http://example.org/fhir/ValueSet'
ask 'Observation?value-canonical:below=http://example.org/fhir/Value'
ask 'Observation?value-canonical:above=http://example.org/fhir/ValueSet/checkups/yearly/2026'

echo '# reference'
ask 'Observation?subject=Patient/p1'
ask 'Observation?subject=p1'
ask 'Observation?patient=p1'
ask 'Observation?subject=http://example.org/fhir/Patient/p1'
ask 'Observation?subject=Practitioner/p1'
ask 'Observation?subject=Patient/p1,Patient/p3'
ask 'Observation?subject=Patient/p1/_history/1'
ask 'Observation?performer=Practitioner/gp1'
ask 'Observation?encounter=e1'
ask 'Observation?has-member=Observation/o1'
ask 'Patient?link=Patient/p1'

echo '# chains'
ask 'Patient?general-practitioner.family=schmidt'
ask 'Patient?general-practitioner:Practitioner.family=schmidt'
ask 'Patient?general-practitioner:Organization.name=schmidt'
ask 'Patient?general-practitioner.family:exact=schmidt'
ask 'Patient?general-practitioner.family=schmidt,johnson'
ask 'Patient?general-practitioner.family=schmidt&general-practitioner.given=anna'
ask 'Patient?general-practitioner.family=schmidt&general-practitioner.given=bo'
ask 'Observation?subject.family=taylor'
ask 'Observation?encounter.status=completed'
ask 'Observation?subject._id=p3'
ask 'Observation?patient.general-practitioner.family=johnson'
ask 'Observation?patient.general-practitioner:Practitioner.identifier=urn:example:staff|S-1&code=8867-4'
ask 'Patient?general-practitioner.nonsense=x'
ask 'Patient?general-practitioner:Nope.name=x'
ask 'Patient?nonsense.family=x'
ask 'Observation?has-member.code-value-quantity=8867-4$gt80'

echo '# reverse chains'
ask 'Patient?_has:Observation:subject:code=8867-4'
ask 'Patient?_has:Observation:patient:code=8867-4'
ask 'Patient?_has:Observation:subject:code=nope'
ask 'Patient?_has:Observation:subject:value-quantity=gt80'
ask 'Patient?_has:Observation:subject:code=8867-4&_has:Observation:subject:status=preliminary'
ask 'Patient?_has:Observation:subject:code=8867-4&gender=male'
ask 'Patient?_has:Encounter:patient:status=completed'
ask 'Practitioner?_has:Patient:general-practitioner:_id=p3'
ask 'Practitioner?_has:Encounter:practitioner:patient=p1'
ask 'Patient?_has:Observation:subject:nonsense=1'
ask 'Patient?_has:Observation:subject:value-quantity=bogus'
ask 'Patient?_has:Observation:nonsense:code=8867-4'
ask 'Patient?_has:Nope:subject:code=8867-4'
ask 'Patient?_has:Observation:subject:code=8867-4&_id=p2'
ask 'Patient?_has:Observation:patient:encounter.status=completed'
ask 'Patient?_has:Observation:subject:code-value-quantity=8867-4$gt80'
ask 'Patient?_has:Observation:subject=x'

echo '# composite'
ask 'Observation?code-value-quantity=8867-4$gt80'
ask 'Observation?code-value-quantity=http://loinc.org|8867-4$72'
ask 'Observation?code-value-concept=mood$good'
ask 'Observation?code-value-concept=urn:example:codes|mood$urn:example:answers|good'
ask 'Observation?component-code-value-quantity=8480-6$gt100'
ask 'Observation?component-code-value-quantity=8462-4$gt100'
ask 'Observation?component-code-value-quantity=8480-6$gt100&component-code-value-quantity=8462-4$lt90'
ask 'Observation?code-value-quantity=8867-4$gt70&_sort=date&_count=1'
ask 'Observation?code-value-quantity=8867-4$ap72'
ask 'Observation?code-value-quantity=8867-4$72||/min'
ask 'Observation?code-value-quantity=8867-4$gt80,29463-7$gt80'
ask 'Observation?code-value-quantity=http://loinc.org|$gt80'
ask 'Observation?code-value-quantity=8867-4$abc'
ask 'Observation?code-value-quantity=8867-4'
ask 'Observation?code-value-quantity=8867-4$gt70&code=29463-7'
ask 'Observation?combo-code-value-quantity=8480-6$gt100'
ask 'Device?code-value-concept=a$b'

echo '# _include'
ask 'Observation?_id=o1&_include=Observation:subject'
ask 'Observation?_id=o1&_include=Observation:subject&_include=Observation:performer'
ask 'Observation?_id=o1&_include=Observation:subject,Observation:performer'
ask 'Observation?_id=o1&_include=Observation:subject:Patient'
ask 'Observation?_id=o1&_include=Observation:subject:Group'
ask 'Observation?_id=o1&_include=Observation:*'
ask 'Observation?_id=o1,o3&_include=Observation:subject'
ask 'Observation?_id=o5&_include=Observation:subject'
ask 'Observation?_id=o1&_include=*'
ask 'Observation?_id=o1&_include=Observation:nonsense'
ask 'Observation?_id=o1&_include=Patient:general-practitioner'
ask 'Observation?_id=o1&_include=Observation:subject&_include:iterate=Patient:general-practitioner'
ask 'Observation?_id=o6&_include=Observation:has-member&_include:iterate=Observation:subject'
ask 'Observation?_id=o1&_include:iterate=Observation:subject'
ask 'Observation?_id=o1&_include=Observation:encounter&_include:iterate=Encounter:patient&_include:iterate=Patient:general-practitioner'
ask 'Observation?_id=o1&_include=Observation:encounter&_include:iterate=Patient:general-practitioner&_include:iterate=Encounter:patient'
ask 'Observation?_id=o1&_include:recurse=Observation:subject'

echo '# _revinclude'
ask 'Patient?_id=p1&_revinclude=Observation:subject'
ask 'Patient?_id=p1&_revinclude=Observation:subject&_revinclude=Encounter:patient'
ask 'Patient?_id=p1&_revinclude=Patient:link'
ask 'Patient?_id=nope&_revinclude=Observation:subject'
ask 'Patient?_id=p1&_revinclude=Nope:subject'
ask 'Patient?_id=p1&_revinclude=Encounter:patient&_revinclude:iterate=Observation:encounter'
ask 'Patient?_id=p1&_revinclude=Encounter:patient&_include:iterate=Encounter:practitioner'
ask 'Patient?_id=p1&_include=Patient:general-practitioner&_revinclude:iterate=Patient:general-practitioner'
ask 'Patient?_count=2&_include=Patient:general-practitioner'
ask 'Patient?_id=p1&_revinclude=Observation:nonsense'
ask 'Patient?_id=p1&_revinclude=Observation:*'
ask 'Patient?_id=nope&_revinclude=Observation:nonsense'

echo '# _sort'
ask 'Patient?_sort=birthdate'
ask 'Patient?_sort=-birthdate'
ask 'Patient?_sort=family'
ask 'Patient?_sort=gender,-birthdate'
ask 'Patient?_sort=gender&_sort=birthdate'
ask 'Patient?_sort=_lastUpdated'
ask 'Patient?_sort=active'
ask 'Observation?_sort=date'
ask 'Observation?_sort=-date'
ask 'Patient?_sort=general-practitioner:Practitioner.family'
ask 'Observation?_sort=patient:Patient.birthdate,-date'
ask 'Patient?_sort=general-practitioner'
ask 'Patient?_sort=name'
ask 'Patient?_sort=_id'
ask 'Observation?_sort=value-quantity'
ask 'Patient?_sort=nonsense'
ask 'Patient?_sort:desc=birthdate'

echo '# _count, _offset, _total'
ask 'Patient?_count=2'
ask 'Patient?_count=2&_offset=2'
ask 'Patient?_count=2&_offset=3'
ask 'Patient?_offset=10'
ask 'Patient?_count=2&_offset=-1'
ask 'Patient?_count=0'
ask 'Patient?_count=-1'
ask 'Patient?_count=abc'
ask 'Patient?_count=2&_format=json&_pretty=true'
ask 'Patient?_summary=count'
ask 'Patient?_total=none&_count=2'
ask 'Patient?_total=estimate&_count=2'
links 'Patient?_count=2&gender=male,female'
links 'Patient?gender=male,female&_count=2&_offset=2'
links 'Patient?_total=none&_count=2'
links 'Patient?_summary=count'

echo '# _summary, _elements'
resource 'Patient?_id=p4'
resource 'Patient?_id=p4&_summary=true'
resource 'Patient?_id=p4&_summary=text'
resource 'Patient?_id=p4&_elements=name,gender'
resource 'Patient?_id=p4&_elements=name.family'

echo '# POST _search'
echo 'POST Patient/_search name=brown&_sort=family&_count=1'
fire_curl -d 'name=brown&_sort=family&_count=1' "$BASE/Patient/_search" |
    grep -o -E '\{"relation":"[a-z]*","url":"[^"]*"\}|"total":[0-9]*|"fullUrl":"[^"]*"'
links 'Patient?name=brown&_sort=family&_count=1&_offset=1'
echo 'POST Patient/_search?name=brown&_sort=family gender=male'
fire_curl -d 'gender=male' "$BASE/Patient/_search?name=brown&_sort=family" |
    grep -o -E '"total":[0-9]*|"fullUrl":"[^"]*"'
echo 'POST Observation/_search code-value-quantity=8867-4$gt80'
fire_curl --data-urlencode 'code-value-quantity=8867-4$gt80' "$BASE/Observation/_search" |
    grep -o -E '"total":[0-9]*|"fullUrl":"[^"]*"'

echo '# what is refused'
ask 'Patient?nonsense=1'
ask 'Patient?nonsense='
ask 'Patient?nonsense:missing=true'
ask 'Patient?nonsense:not=x'
ask 'Patient?code-value-quantity=x'
ask 'Patient?Name=brown'
ask 'Patient?_text=brown'
ask 'Patient?_content=brown'
ask 'Patient?_filter=x'
ask 'Patient?_tag=x'
ask 'Patient?_profile=x'
ask 'Patient?_security=x'
ask 'Patient?_source=x'
ask 'Patient?_list=x'
ask 'Patient?_type=Patient'
ask 'Patient?_has=x'
ask 'Location?near=52.5|13.4'
ask 'Composition?section-text=x'
echo 'Prefer: handling=lenient Patient?nonsense=1'
fire_curl -o /dev/null -w '%{http_code}\n' -H 'Prefer: handling=lenient' "$BASE/Patient?nonsense=1"
echo 'GET /fire?_id=p1'
fire_curl -o /dev/null -w '%{http_code}\n' "$BASE?_id=p1"
echo 'POST /fire/_search _id=p1'
fire_curl -o /dev/null -w '%{http_code}\n' -d '_id=p1' "$BASE/_search"

fire_stop
