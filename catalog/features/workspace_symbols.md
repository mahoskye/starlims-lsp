---
id: feature.workspace_symbols
title: Workspace symbol search
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/server/index_freshness_test.go
  - internal/server/workspace_index_test.go
  - internal/server/handler_test.go
  - internal/server/server_state_test.go
history:
  - date: 2026-01-10
    ref: "442fa69 (v0.1.0)"
    note: Initial workspace symbols over open documents only.
  - date: 2026-03-28
    ref: "be7a174"
    note: >-
      Background workspace indexing added: on-disk SSL files are scanned at
      initialization (4 bounded workers) and kept fresh via registered file
      watchers, so search covers the whole workspace, not just open
      documents. 500-result cap introduced.
  - date: 2026-07-02
    ref: "issue #45"
    note: Open-document results now classify :CLASS file procedures as
      Method (6), matching the index-side kind for the same file.
  - date: 2026-07-02
    ref: "feature.cross_file_resolution"
    note: >-
      Index enriched for cross-file resolution: per-file script identity
      (category/script/anchor), entry-point :PARAMETERS, procedure
      docblocks (Raw dropped) and visibility flags. Symbol search
      behavior is unchanged; memory grows by the docblock prose.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Dot-directories below a workspace root (.git, .claude, .history)
      are skipped by the background walk and by watcher events: copies of
      scripts in them (history snapshots, agent worktrees) listed every
      procedure twice (A8). Stale "open-document results are always
      Function" text removed.
  - date: 2026-12-15
    ref: "v0.34.0 review"
    note: >-
      Saving a document re-indexes it, and closing one only does when the
      walk would have indexed it: a file opened from `.history` or another
      folder used to enter the index on close (A9).
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      A symbolic link as the workspace root gave an empty index (A10), and
      the deletion of a directory left the symbols of its files (A11).
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A result's range is the procedure's name (A12), where a jump to the
      procedure from a call lands (feature.definition A26). It was the
      procedure's lines, so a client that puts the caret at the start of
      the range put it at column 0 of the header, where references,
      highlight and rename have nothing to answer on an indented header.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The request answered null for a query matching nothing, where A5
      gives an empty result; it answers an empty list now. Raised by an
      independent checker.
issues: ["#45"]
---

## Behavior

Serves `workspace/symbol` across the entire workspace:

- Matching is case-insensitive substring match on procedure names; an empty
  query returns all known procedures. Fuzzy matching is NOT provided.
- Only procedures are returned; variables and regions MUST NOT appear.
  Index results use kind Function (12) for script files and kind Method (6)
  for files whose first significant token is `:CLASS`, whether the file
  is open or only indexed.
- On initialization the server MUST index all workspace files with SSL
  extensions (`.srvscr`, `.ssl`, `.ssl.txt`, `.ds`, `.ds.txt`,
  case-insensitive) in the background, and register file watchers for those
  globs, with a client that accepts dynamic registration, so the index
  tracks creates, changes, and deletes without a restart. A root that is a
  symbolic link is followed, and the files below it keep the name the
  client gave the root.
  Dot-directories below a root (`.git`, `.claude`, `.history`, ...) are
  never indexed, by the walk or from watcher events — they hold copies of
  scripts that would list every procedure twice. The same holds for a
  document opened from a dot-directory or from outside the workspace roots:
  closing or saving it does not add it.
- Open documents are authoritative: when a file is both open and indexed,
  results come from the open document and the index entry is skipped — the
  same procedure MUST NOT appear twice.
- When a document is saved or closed it is re-indexed from disk; when a watched file
  is deleted, its symbols are removed from the index and MUST NOT appear in
  later searches. A deletion event for a directory removes every file below
  it.
- If the client provides no `workspaceFolders`/`rootURI`/`rootPath`,
  indexing is skipped and only open documents are searched; the request
  still succeeds.
- Results are capped at 500 symbols. Each result carries the file URI and
  the range of the procedure's name on its header line, for an open file
  and a closed one: the place definition lands on from a call
  (feature.definition A26), and one where references, highlight and
  rename answer.

## Acceptance

- A1: Given an open document defining `ProcA` and `ProcB`, when querying `procb` (lowercase), then `ProcB` is returned with kind Function (12) and the open document's URI — case-insensitive substring matching.
- A2: Given a workspace file on disk that is not open, when the background index has scanned the workspace roots and the file's procedure name is queried, then the symbol is returned with that file's URI; non-SSL files in the same tree are never indexed.
- A3: Given a file that is both open and indexed, when querying a procedure it defines, then exactly one result is returned (from the open document) — the index MUST NOT contribute a duplicate.
- A4: Given an indexed file starting with `:CLASS`, when querying one of its procedures, then the symbol kind is Method (6), not Function (12).
- A5: Given a query matching nothing, when searching, then an empty result is returned and no error is raised.
- A6: Given an indexed file that is removed from the index (deletion event), when the query is repeated, then its procedures MUST NOT appear.
- A7: Given a client that supplies no workspace root, when searching, then only open documents are consulted and the server does not error.
- A8: Given copies of an SSL file under `.history/`, `.git/`, or `.claude/worktrees/…` below a workspace root, when the background index scans or a watcher event reports one, then the copies are not indexed and the procedure is listed once.
- A9: Given a document opened from a dot-directory or from outside every workspace root, when it is saved or closed, then its procedures are not added to the index; given an indexed document saved with a new procedure, then the index has that procedure while the document is still open.
- A10: Given a workspace root that is a symbolic link to a directory, when the background index runs, then the files below it are indexed under the URI of the link.
- A11: Given indexed files in a directory, when a deletion event names the directory, then the symbols of all of them are gone and those of a sibling directory whose name starts the same way remain.
- A12: Given a procedure `Total` on an indented header line, in an open file and in a closed one, with and without a character outside the Basic Multilingual Plane before it, when `total` is queried, then the result's range is the name's range in UTF-16 units, the same as go to definition gives from a call to it.

## Rationale

v0.1.0 searched open documents only; be7a174 (2026-03-28) added the
background `WorkspaceIndex` so Ctrl+T works across a whole STARLIMS
checkout. Open-document priority keeps unsaved edits authoritative over
stale disk state, and the skip-open-URIs rule (A3) is what prevents the
double-entry noise that plagues naive merge implementations. Procedures-only
keeps the index lightweight (name, parameters, line range per entry) so a
10K-file workspace stays in the tens of megabytes and searches in
microseconds; the 500-result cap protects clients from unbounded empty-query
responses. Substring rather than fuzzy matching is deliberate: STARLIMS
procedure names are long and prefix-heavy, and substring results are
predictable.

## Known gaps

- The deletion path is specified at the index level (A6 exercises
  RemoveFile); the `workspace/didChangeWatchedFiles` handler wiring that
  invokes it has no direct test.
