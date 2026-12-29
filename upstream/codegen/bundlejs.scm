<![CDATA[
; --- bundle-elements: &_elements= query parameter for bundle search links ---

(define (bundle-elements resource)
  ($
    "&amp;_elements=id,meta"
    (case (name-of resource)
        (("Binary") ",contentType")
        (("Observation") ",status,code,effective,subject,device")
        (("Patient") ",identifier,name,gender,birthDate,address,active")
        (("Practitioner") ",identifier,name,address,active")
        (else "")
    )
  )
)

; --- Bundle.js ---

(define (bundle-js)
    (file "Bundle.js" ($
"function buildBundle() {
    var bundle = takePageJson();
    if (bundle == null)
        return;

    var body = document.body;
    body.innerHTML = '';

    var total = bundle.total ?? 0;
    body.insertAdjacentHTML('beforeend', `<p>The query returned ${escapeHtml(total)} resources.</p>`);

    body.insertAdjacentHTML('beforeend', `
    <table><tbody><tr>
      <td><input type='button' value='New' onclick='newResource()'></input></td>
      <td><input type='button' style='color: red' value='Delete selected' onclick='deleteSelected()'></input></td>
      <td><input type='button' style='color: red' value='Delete all' onclick='deleteAll()'></input></td>
    </tr></tbody></table>`);

    // Pagination links
    var linkHtml = '<table><tbody><tr>';
    if (bundle.link) {
        for (var link of bundle.link) {
            if (link.relation == 'self') {
                linkHtml += `<td><a href='${escapeHtml(formatUri('json'))}' download='Bundle.json'>JSON</a></td>`;
                linkHtml += `<td><a href='${escapeHtml(formatUri('xml'))}' download='Bundle.xml'>XML</a></td>`;
            }
            else if (link.relation == 'first')
                linkHtml += `<td><a href='${escapeHtml(pageUri(link.url))}'>first</a></td>`;
            else if (link.relation == 'last')
                linkHtml += `<td><a href='${escapeHtml(pageUri(link.url))}'>last</a></td>`;
            else if (link.relation == 'previous')
                linkHtml += `<td><a href='${escapeHtml(pageUri(link.url))}'>previous</a></td>`;
            else if (link.relation == 'next')
                linkHtml += `<td><a href='${escapeHtml(pageUri(link.url))}'>next</a></td>`;
        }
    }
    linkHtml += '</tr></tbody></table>';
    body.insertAdjacentHTML('beforeend', linkHtml);

    // Table header: the columns of the first resource's type
    var headerColumnsString = '';
    var entries = bundle.entry ?? [];
    var columnsType = entries.find(entry => entry.resource)?.resource.resourceType;
    if (columnsType) {
        switch (columnsType) {
"
    (for-active-resources (lambda (resource)
        (let ((rn (name-of resource)))
            ($"            case '"rn"':
"               (case rn
                    (("Binary") ($"                headerColumnsString = '<th>Typ</th><th>Bild</th>';
"                   ))
                    (("Observation") ($"                headerColumnsString = '<th>Status</th><th>Code</th><th>Time</th><th>Start</th><th>End</th><th>Subject</th><th>Device</th>';
"                   ))
                    (("Patient") ($"                headerColumnsString = '<th>Identifier</th><th>Given</th><th>Family</th><th>Gender</th><th>Birth</th><th>Address</th><th>Zip</th><th>City</th><th>Active</th>';
"                   ))
                    (("Practitioner") ($"                headerColumnsString = '<th>Identifier</th><th>Family</th><th>Given</th><th>Address</th><th>Zip</th><th>City</th><th>Active</th>';
"                   ))
                    (else "")
                )
"                break;
"           )
        )
    ))
"        }
    }

    body.insertAdjacentHTML('beforeend', `
        <table class='grid'>
          <thead>
            <tr id='header'>
              <th><input type='checkbox' onclick='toggleAll(event)' id='toggleAll'></input></th>
              <th>Type</th>
              <th>Id</th>
              <th>Version</th>
              <th>Last Updated</th>
              ${headerColumnsString}
            </tr>
          </thead>
          <tbody id='body'></tbody>
        </table>`);

    var tableBody = document.getElementById('body');
    entries.forEach((entry) => {
        var resource = entry.resource;
        if (!resource) {
            // a deletion in a history, or an entry that only says a request
            var [deletedType, deletedId] = (entry.request?.url ?? '').split('/');
            tableBody.insertAdjacentHTML('beforeend', `<tr>
    <td></td>
    <td>${escapeHtml(deletedType)}</td>
    <td>${escapeHtml(deletedId)}</td>
    <td>${entry.request?.method == 'DELETE' ? 'deleted' : ''}</td>
    <td>${escapeHtml(entry.response?.lastModified)}</td></tr>`);
            return;
        }
        var rowString = getMetaDataElements(resource);
        if (resource.resourceType === columnsType) switch (resource.resourceType) {
"   (for-active-resources (lambda (resource)
        (let ((rn (name-of resource)))
            ($"            case '"rn"':
"               (case rn
                    (("Binary") ($
"                rowString += `
    <td>${escapeHtml(resource.contentType)}</td>
    <td>${resource.contentType?.startsWith(\"image/\") ? \"<img src='/" (route-prefix) "/Binary/\" + pathSegment(resource.id) + \"' style='max-height:60px;max-width:80px;'>\" : \"\"}</td>
`;
"))
                    (("Observation") ($
"                rowString += `
    <td>${escapeHtml(resource.status)}</td>
    <td>${escapeHtml(resource.code?.coding?.at(0)?.code)}</td>
    <td>${escapeHtml(resource.effectiveDateTime)}</td>
    <td>${escapeHtml(resource.effectivePeriod?.start)}</td>
    <td>${escapeHtml(resource.effectivePeriod?.end)}</td>
    <td>${resource.subject?.reference != undefined ? buildUriLink(resource.subject.reference) : ''}</td>
    <td>${resource.device?.reference != undefined ? buildUriLink(resource.device.reference) : ''}</td>
`;
"                    ))
                    (("Patient") ($
"                rowString += `
    <td>${escapeHtml(resource.identifier?.at(0)?.value)}</td>
    <td>${escapeHtml(resource.name?.at(0)?.given)}</td>
    <td>${escapeHtml(resource.name?.at(0)?.family)}</td>
    <td>${escapeHtml(resource.gender)}</td>
    <td>${escapeHtml(resource.birthDate)}</td>
    <td>${escapeHtml(resource.address?.at(0)?.line?.at(0))}</td>
    <td>${escapeHtml(resource.address?.at(0)?.postalCode)}</td>
    <td>${escapeHtml(resource.address?.at(0)?.city)}</td>
    <td>${escapeHtml(resource.active)}</td>
`;
"                    ))
                    (("Practitioner") ($
"                rowString += `
    <td>${escapeHtml(resource.identifier?.at(0)?.value)}</td>
    <td>${escapeHtml(resource.name?.at(0)?.family)}</td>
    <td>${escapeHtml(resource.name?.at(0)?.given)}</td>
    <td>${escapeHtml(resource.address?.at(0)?.line?.at(0))}</td>
    <td>${escapeHtml(resource.address?.at(0)?.postalCode)}</td>
    <td>${escapeHtml(resource.address?.at(0)?.city)}</td>
    <td>${escapeHtml(resource.active)}</td>
`;
"                    ))
                    (else "")
                )
"                break;
"           )
        )
    ))
"        }
        rowString += '</tr>';
        tableBody.insertAdjacentHTML('beforeend', rowString);
    });
}

// This page's address, its answer in another form.
function formatUri(format) {
    var url = new URL(window.location.href);
    url.searchParams.set('_format', format);
    return url.pathname + url.search;
}

function getMetaDataElements(resource) {
    var entryColumnsString = `<tr>
    <td><input type=\"checkbox\" id=\"${escapeHtml(resource.resourceType)}/${escapeHtml(resource.id)}\"></input>
    </td><td><a href=\"${getHistoryHref(resource)}\">${escapeHtml(resource.resourceType)}</a></td>
    <td>${escapeHtml(resource.id)}</td>
    <td>${escapeHtml(resource.meta?.versionId)}</td>
    <td>${escapeHtml(resource.meta?.lastUpdated)}</td>`;
    return entryColumnsString;
}

// The address of a resource's version, as the value of an attribute.
function getHistoryHref(resource) {
    var href = `/" (route-prefix) "/${pathSegment(resource.resourceType)}/${pathSegment(resource.id)}`;
    if (resource.meta?.versionId != undefined)
        href += `/_history/${pathSegment(resource.meta.versionId)}`;
    return href;
}

async function deleteSelected() {
    if (window.confirm('All selected resources will be deleted!')) {
        var body = document.getElementById('body');
        var idsByType = {};
        for (var row of body.children) {
            var td = row.children[0];
            var input = td.children[0];
            if (input?.checked) {
                var inputId = input.id;
                var slash = inputId.indexOf('/');
                if (slash == inputId.length - 1)
                    continue; // (without an id it would be a criterion that finds others)
                (idsByType[inputId.slice(0, slash)] ??= []).push(encodeURIComponent(inputId.slice(slash + 1)));
            }
        }

        // a conditional delete for each type among the rows
        var failures = [];
        for (var resourceName in idsByType) {
            var failure = await deleteMatches(`/" (route-prefix) "/${encodeURIComponent(resourceName)}?_id=${idsByType[resourceName].join(',')}`);
            if (failure != null)
                failures.push(resourceName + ': ' + failure);
        }
        if (failures.length > 0)
            showFailure('Delete failed', failures.join('\\n'));
        else if (Object.keys(idsByType).length > 0)
            window.location.reload();
    }
}

async function deleteAll() {
    if (window.confirm('Every resource that matches the criteria of this search will be deleted, not only the rows shown on this page!')) {
        // (without _format, which goes before Accept: a refusal is read as JSON)
        var url = new URL(window.location.href);
        for (var name of [...url.searchParams.keys()].filter(name => name.toLowerCase() == '_format'))
            url.searchParams.delete(name);
        var failure = await deleteMatches(url.href);
        if (failure != null)
            showFailure('Delete failed', failure);
        else
            window.location.reload();
    }
}

// Deletes what an address finds; what the server says when it refuses, else null.
function deleteMatches(address) {
    return fetch(address, {
        method: 'DELETE',
        headers: {
            'Content-Type': 'application/json',
            'Accept': 'application/fhir+json'
        },
        body: ''
    })
    .then((response) => response.ok ? null : readFailure(response))
    .catch((error) => { console.error('Error:', error); return String(error); });
}

function toggleAll(event) {
    var checkBox = event.target;
    var state = checkBox.checked;
    var body = document.getElementById('body');
    for (var row of body.children) {
        var td = row.children[0];
        var input = td.children[0];
        if (input)
            input.checked = state;
    }
}

function newResource() {
    var pathParts = window.location.pathname.split('/').filter(part => part !== '');
    var fhirIndex = pathParts.indexOf('" (route-prefix) "');
    if (fhirIndex === -1 || fhirIndex + 1 >= pathParts.length) {
        alert('Cannot determine resource type from URL');
        return;
    }
    var resourceType = pathParts[fhirIndex + 1];
    if (!/^[A-Za-z]+$/.test(resourceType)) {
        alert('Cannot determine resource type from URL');
        return;
    }
    var functionName = 'New' + resourceType;
    if (typeof window[functionName] === 'function') {
        window[functionName]();
        return;
    }
    var script = document.createElement('script');
    script.src = '/js/' + resourceType + '.js';
    script.onload = function() {
        if (typeof window[functionName] === 'function') {
            window[functionName]();
        } else {
            alert('Creating new ' + resourceType + ' resources is not yet supported');
        }
    };
    script.onerror = function() {
        alert('Creating new ' + resourceType + ' resources is not yet supported');
    };
    document.head.appendChild(script);
}
")))

(define (operationoutcome-js)
    (file "OperationOutcome.js" ($
"function buildResource(){
    var element = takePageJson();
    document.getElementById('body').insertAdjacentHTML('beforeend', `
        <h1>OperationOutcome</h1>
        ${(element.issue ?? []).map(buildoperationoutcomeissue).join('')}
`);
}

function buildoperationoutcomeissue(element) {
    return `    <p>
      <b>severity: </b>
      ${escapeHtml(element.severity)}
    </p>
    <p>
      <b>code: </b>
      ${escapeHtml(element.code)}
    </p>
    <p>
      <b>diagnostics: </b>
      <br/>
      ${escapeHtml(element.diagnostics ?? element.details?.text)}
    </p>
`;
}
")))

; --- CapabilityStatement.js: the page of <base>/metadata ---
; (a model that has CapabilityStatement as an active resource has the
; script of the resource)

(define (capabilitystatement-js)
    (if (string=? "" (for-active-resources (lambda (resource) (if (string=? "CapabilityStatement" (name-of resource)) "active" ""))))
    (file "CapabilityStatement.js" ($
"function buildResource(){
    var element = takePageJson();
    var rows = (element.rest ?? []).flatMap(rest => rest.resource ?? []).map(resource => `
          <tr>
            <td><a href='/" (route-prefix) "/${pathSegment(resource.type)}'>${escapeHtml(resource.type)}</a></td>
            <td>${(resource.interaction ?? []).map(i => escapeHtml(i.code)).join(', ')}</td>
            <td>${(resource.searchParam ?? []).map(p => escapeHtml(p.name + ' (' + p.type + ')')).join(', ')}</td>
          </tr>`).join('');
    document.getElementById('body').insertAdjacentHTML('beforeend', `
        <h1>CapabilityStatement</h1>
        <table><tbody>
          <tr>
            <td><a download='CapabilityStatement.json' href='/" (route-prefix) "/metadata?_format=json'>JSON</a></td>
            <td><a download='CapabilityStatement.xml' href='/" (route-prefix) "/metadata?_format=xml'>XML</a></td>
          </tr>
        </tbody></table>
        <p><b>FHIR version: </b>${escapeHtml(element.fhirVersion)}</p>
        <p><b>status: </b>${escapeHtml(element.status)}</p>
        <p><b>formats: </b>${escapeHtml((element.format ?? []).join(', '))}</p>
        <table class='grid'>
          <thead><tr><th>Resource</th><th>Interactions</th><th>Search parameters</th></tr></thead>
          <tbody>${rows}
          </tbody>
        </table>`);
}
")) (empty-sosofo)))
]]>
