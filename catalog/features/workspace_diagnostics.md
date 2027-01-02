---
id: feature.workspace_diagnostics
title: Problems of closed files (ssl/workspaceDiagnostics)
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/server/workspace_diagnostics_test.go
  - internal/server/custom_requests_test.go
history:
  - date: 2027-01-01
    ref: "issue #423"
    note: >-
      New custom request. Problems were known of open documents only: after
      a procedure was renamed or removed, a call to it from a file that was
      not open had no finding until somebody opened the file.
issues: []
---

## Behavior

The server answers the custom request `ssl/workspaceDiagnostics` with the
problems of the workspace's files that are not open, a part at a time. The
one param is optional:

```json
{ "cursor": "file:///scripts/Wells/Level.ssl" }
```

The result is:

```json
{
  "items": [ { "uri": "file:///scripts/Wells/Hints.ssl", "diagnostics": [ ... ] } ],
  "next": "file:///scripts/Wells/Hints.ssl",
  "checked": 210,
  "total": 4620,
  "indexing": false
}
```

**Files.** Every file the workspace index holds, scripts and data sources,
that is not open. An open document is left out: its problems are published.
Files are taken in the order of their URIs. A file is read from disk when
its turn comes, and nothing of it is kept.

**Problems.** `diagnostics` is what `textDocument/publishDiagnostics` would
carry if the file were opened: the same rules, the settings of its folder,
`@ssl-disable`, the limit on the number of problems, and UTF-16 ranges. A
file with no problems is not in `items`.

**Parts.** An answer stops after about a tenth of a second of checking, and
has always checked at least one file. `next` is the cursor to ask for the
next part with, and is absent when every file is checked. `checked` of
`total` files are behind it. A file added or removed between two parts
moves no other. A file that changes after its turn is not taken again; the
client starts anew for that.

**Cancelling** is not asking for the next part. The server does nothing
between two parts and answers other requests there.

**Indexing.** While the index is still being built, nothing is checked,
since a call could not be told from one to a file not yet read: `indexing`
is true, and `next` is the cursor as sent. The client asks again later.

The server checks no closed file unasked, and does not answer the standard
`workspace/diagnostic`.

## Acceptance

- A1: Given a closed file that calls a procedure another script does not have, one its own script does not have and a method the class it creates does not have, and a closed class that calls a method of its own it does not have, when the client sends `ssl/workspaceDiagnostics`, then the items have `unknown_procedure` for the first three and `unknown_method` for the last.
- A2: Given scripts, a class and a data source, with a byte-order mark, CR LF, a character of two UTF-16 units and `@ssl-disable` among them, with default settings or with a severity, a check and a lower limit on problems, when each file is opened after the request, then what is published for it equals its item, and is empty for a file that had none.
- A3: Given a request, when it is answered, then the server holds no document, cached problems or inputs of the files it checked.
- A4: Given an answer that checks one file at a time, when the client asks with each `next` until there is none, then the parts together are the items of one whole answer, in the same order, and `checked` counts up to `total`; with the file of the cursor deleted in between, the next part starts after its place.
- A5: Given an open document, when the client sends the request, then the document is in neither `items` nor `total`.
- A6: Given an index still being built, when the client sends the request with a cursor, then `indexing` is true, `items` is empty and `next` is that cursor.
- A7: Given params that are not a JSON object of this shape, when the client sends the request, then it fails with an error; with no workspace folder, the result has no items and no `next`.
- A8: Given an initialize request, when the server answers, then `capabilities.experimental.ssl.workspaceDiagnostics` is the shape version, 1.

## Rationale

The standard request for this is `workspace/diagnostic`. A server that
offers it offers pull diagnostics, and editors then ask for it over and
over, for every file, whether or not anybody looks; they would also show an
open document's problems twice, pulled and published. A request of its own
is asked when the client wants the answer (D19).

It comes in parts because the server answers one message at a time, and
4,600 scripts take seconds. One long answer would hold up completion in the
file being edited, and a request to cancel it would be read after it is
done. With parts, both come for nothing.
