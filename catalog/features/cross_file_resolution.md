---
id: feature.cross_file_resolution
title: Cross-file target resolution
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/server/index_freshness_test.go
  - internal/server/script_identity_test.go
  - internal/server/cross_file_test.go
  - internal/server/workspace_index_test.go
  - internal/server/uri_test.go
  - internal/server/uri_server_test.go
  - internal/providers/crossfile_test.go
  - internal/server/literal_targets_test.go
  - internal/server/client_spelling_test.go
  - internal/server/folder_events_test.go
  - internal/server/dotted_category_folder_test.go
history:
  - date: 2026-07-02
    ref: "cross-file milestone plan"
    note: >-
      Resolver subsystem introduced on top of the workspace index
      (be7a174): script identity derivation, the dispatch/include
      resolution chain, and the open-document overlay. First consumed by
      go-to-definition, hover, and completion in follow-up PRs.
  - date: 2026-07-03
    ref: "RunDS navigation PR"
    note: >-
      Data-source resolution added for RunDS targets (A15-A17), with the
      script/data-source partition: dispatch and include resolution no
      longer return data-source files, and RunDS resolution returns only
      them.
  - date: 2026-07-03
    ref: "include-aware diagnostics PR"
    note: >-
      Include declaration closure added (A18-A19): resolved :INCLUDE
      targets contribute their declared variable names to the including
      file's diagnostics, transitively with a cycle guard. Consumed by
      diag.undeclared_variable and diag.invalid_sql_param.
  - date: 2026-08-07
    ref: "issue #143 (ssl-style-guide#37)"
    note: >-
      Resolver audited against the namespace doctrine adopted upstream:
      applications and server-script categories share a single namespace,
      so a dotted path's first segment always names exactly one container.
      The resolver was already consistent — it models categories only and
      has no application-vs-category precedence hedging. (The 2-part
      Cat.Script vs Script.Proc dual interpretation is shape ambiguity
      within the language, not a namespace collision, and is unaffected.)
      Class-only dispatch classification (DispatchResolvesToClassOnly)
      added for diag.execfunction_class_target.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      ProcedureInfo.IsPrivate now requires an annotation in force — the
      exact lowercase form on the line immediately before :PROCEDURE —
      matching diag.visibility_annotation. A near-miss spelling or an
      annotation detached by a blank line or another comment used to mark
      the procedure private (and hide it from completion) although the
      runtime leaves it public.
  - date: 2026-10-13
    ref: "issue #255 (features audit)"
    note: >-
      Truthful null enforced: when a rule finds the named script but the
      script lacks the procedure, neither the basename degradation nor the
      workspace-unique fallback runs (they used to land in an unrelated
      script, which rename then treated as an unambiguous caller). A7
      strengthened; class-only classification gets its criterion (A20).
  - date: 2026-10-13
    ref: "issue #304"
    note: >-
      The include closure reports whether it is complete (A23). A
      document whose :INCLUDE could not be read no longer gets
      undeclared_variable findings: on the production corpus's
      unmodified product code, 134 of the 210 --strict findings in files
      with an :INCLUDE named a variable the included script declares.
  - date: 2026-10-13
    ref: "issue #258"
    note: >-
      One canonical file URI (A21). The index keyed files by an unescaped
      URI built from the path while VS Code sends `%20`-escaped ones, so
      the open-document overlay never applied, cross-file rename skipped
      call sites, workspace symbols listed an open file twice, a didClose
      re-index added a second entry, and Delete events missed. On Windows
      the drive letter broke the path conversion both ways and the index
      found nothing. Index maintenance hardened (A22): a file whose parse
      panics is logged and skipped, watched-file re-indexing runs on the
      background worker, and a delete supersedes an in-flight parse.
  - date: 2026-11-18
    ref: "issue #369"
    note: >-
      Class resolution added for the class named by CreateUdObject and
      :INHERIT (A24): class files only, by the category chain, degrading
      to a basename match. First consumed by the call graph's class edges.
  - date: 2026-12-15
    ref: "v0.34.0 review"
    note: >-
      A procedure that only the open buffer has is a candidate (A25). The
      overlay could drop a procedure the buffer no longer has, but never add
      one, so after a rename the new name resolved nowhere until the file
      was closed.
  - date: 2026-12-17
    ref: "SSL Studio QA round"
    note: >-
      A 2-part target reaches a script through its parent folder (A26-A28).
      A project kept as `src/Orders/SaveOrder.ssl` calls the script as
      `Orders.SaveOrder`, but a category came only from a canonical anchor,
      so definition was null and the call graph showed an existing script as
      unresolved; 3-part targets already worked by degrading to the
      basename. The reading runs last and only for a target nothing else
      resolved, so no target that resolved before resolves elsewhere.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      The entry of a SQL data source is found in the documented order of
      such a file: a SQL comment and the builder directives may stand above
      `:PARAMETERS` (A29). The file was read as SSL statements, where a `/*
      ... */` comment runs on to the next `;` and a directive ends the
      search, so hover said "No parameters" and definition landed on line 0.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      What a call names is one string literal alone, of any of the three
      kinds of string (A30). The first piece of a concatenation was read as
      the whole name: `DoProc("Add" + sSuffix)` was followed to a procedure
      `Add`, listed among its references, and rewritten when `Add` was
      renamed, which changed the procedure the call reaches. A bracket
      string was called "not legal dispatch syntax" and skipped, though no
      source said so: the SSL runner of the sibling project (built from
      compiler source; not STARLIMS itself) calls `DoProc([AddUp])`,
      `ExecFunction([Cat.Script.Proc])`, `RunDS([Cat.Ds])` and
      `CreateUdObject([Cat.Class])` as it calls the quoted forms. It
      refuses `:INCLUDE [Cat.Script];` and `:INCLUDE "Cat.Script";` alike
      ("Expected IDENT"), so the reading of `:INCLUDE` is as it was.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      An answer names an open document as the client spelled it when it
      opened it (A31). Every answer used the canonical spelling, which is
      VS Code's: a client that writes `(` or lower-case escapes got its
      problems published under an address it had not opened, and edits
      keyed by one. A21 already said "the client's own spelling", and the
      tests for it spelled as the server does.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A watched-file Created event that names a folder is read as that
      folder's files (A32). A folder renamed outside the editor and
      reported as the old folder deleted and the new one created lost its
      files from the index: the deletion was read as its files', the
      creation as nothing.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A 3-part target outside the canonical layout is told apart by its
      folder (A33): of `Orders/Helpers.ssl` and `Lab/Helpers.ssl`,
      `Orders.Helpers.Total` means the first, as the 2-part
      `Orders.Helpers` already did (A26). Both were candidates, so a
      rename left every such call as one that could mean either
      (feature.rename A40).
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A class file whose :CLASS follows a :REGION (which the SSL runner runs)
      was no class to the index: :INHERIT and method targets reached nothing,
      `Me:` completion missed the parent's methods, and workspace symbols
      named its methods as functions. A :REGION before :CLASS is skipped now;
      inline code there is not (the SSL runner: "Unsupported directive
      :CLASS"). Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A dispatch target naming a script and a procedure of a script it brings
      in with :INCLUDE found nothing, and renaming that procedure left the
      call; the SSL runner reaches it. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      An :INCLUDE in a procedure, a block, a region or an inline-code body
      joins nothing (the SSL runner: "Invalid method" for a procedure it would
      bring in) and is no longer read as joining one, for every feature that
      follows includes.
  - date: 2026-12-21
    ref: "feature-assurance decision pass"
    note: >-
      Added dynamic `workspace/didChangeWorkspaceFolders` support (A34),
      advertising `workspace.workspaceFolders` (`supported: true`,
      `changeNotifications: true`), thread-safe root add/remove with lazy
      index/watcher initialization and nested-root preservation. Codified
      the read-only basename fallback vs write-safe A42 rationale.
  - date: 2027-01-01
    ref: "issue #437"
    note: >-
      The folder that stands in for a category with a dot in its name is
      first the one of the whole name (A35). Only the last part was
      compared.
issues: []
---

## Behavior

The workspace index derives a **script identity** for every indexed file
and resolves dotted cross-file targets against it. All matching is
case-insensitive at every segment.

**Identity derivation** (path components, case-insensitive, tolerant of
Windows-style `/C:/...` paths):

- `.../Server Scripts/CATEGORY/SCRIPT.<ext>` → category `CATEGORY`,
  script `SCRIPT`, anchored. The analogous `Data Sources` anchor applies
  to data source files.
- `.../Applications/APP/MODULE/Server Scripts/SCRIPT.<ext>` → category
  `MODULE` (the app name is runtime context, not part of the namespace),
  anchored.
- Any other location → no category, script = basename minus its SSL
  extension (longest suffix first, so `NAME.ssl.txt` → `NAME`),
  unanchored — the flat-layout fallback.

**Call targets.** What a call names is read from one string literal
alone: the first argument of `DoProc`, `ExecFunction`, `RunDS` or
`CreateUdObject`, written as a string of any of the three kinds (`"…"`,
`'…'`, `[…]`), closed, on one line, not empty, and followed by the
argument's `,` or the call's `)`. The three kinds are one kind of value,
and the name in brackets is called as the name in quotes is. A first
argument that is anything else names nothing the server can read: a
variable, and a concatenation (`"Orders.Helpers." + sName`), whose leading
literal is a piece of the name and can be the whole name of another
procedure. Every reader takes this one reading (`targetLiteral`):
definition, hover, references, rename, document highlight, the call graph,
inlay hints, semantic tokens and `diag.execfunction_class_target`. The
path after `:INCLUDE` is not such an argument and is read as it was: bare
(`:INCLUDE Category.Script;`) or in quotes, and not in brackets.

**Dispatch resolution** (`DoProc`/`ExecFunction` string targets):

- 1-part targets are same-script by language semantics and never resolve
  cross-file here. The scripts an `:INCLUDE` brings in are part of the
  script: the features look there themselves (feature.definition A32). (A bare `ExecFunction("Name")` workspace fallback was
  deliberately omitted; revisit with usage evidence.)
- 2-part `A.B`: rule 1 — category `A` + script `B` → the script's **entry
  point** (the file-level `:PARAMETERS` line when present, else the first
  line); rule 2 — script-basename `A` containing procedure `B` → that
  procedure (the flat-layout form). When both rules hit, both candidate
  sets are returned.
- 3+-part `…Cat.Script.Proc`: category chain first (all leading segments
  joined form the category); when the chain finds no script, degrade to
  script-basename match on the second-to-last segment. Of several scripts
  of that name, those outside the canonical layout whose parent folder
  stands in for the category are the candidates, and the others are not:
  a folder of the category's whole name (`Rain.Days/` for
  `Rain.Days.DaySum.Of`), or, where none has the script, one named as the
  category's last part (`Days/`). When no such script exists, every script of
  the name is a candidate as before.
- A script's procedures include those of the scripts it brings in with
  `:INCLUDE`, at every level, which compile into it: a target naming the
  script and such a procedure resolves to it there (the SSL runner runs
  `ExecFunction("T.B.LP")` with `LP` in a script `B` includes). The
  script's own procedure of the name comes first.
- Final fallback for either shape: the last segment as a
  **workspace-unique** procedure name — applied only when no rule found
  the named script and exactly one candidate exists. Two or more
  candidates yield nothing (the uniqueness gate keeps flat-layout guessing
  quiet).
- **Parent-folder reading**, for a 2-part `A.B` that nothing above resolved:
  the one unanchored script `B` whose parent folder is named `A` → its entry
  point. Only the folder that holds the file counts. Two or more such scripts
  yield nothing. Because it runs last, it never adds a candidate to a target
  another reading resolved: unlike rules 1 and 2, it is not returned beside
  them. The folder is not a category: the file's identity, its display name
  and category completion do not change.
- **Truthful null**: a resolved script that lacks the named procedure
  contributes nothing, and its presence stops the later rules — neither
  the degradation, the fallback nor the parent-folder reading runs — so
  resolution never lands "near" a target in some other script.
- **Class-only classification** (for `diag.execfunction_class_target`):
  a dotted target is class-only when it has at least one candidate and
  every candidate is a `:CLASS` file.

**Include resolution** (`:INCLUDE` targets, already unquoted): dotted
`Category.Script` uses the category chain, degrading to a basename match;
bare `Name` is a basename match. Targets resolve to the file (line 0).

**Data-source resolution** (`RunDS` string targets): dotted
`Category.Name` uses the category chain, degrading to a basename match;
bare `Name` is a basename match — 1-part RunDS targets DO resolve, unlike
dispatch targets, because a data source is always a separate file. Targets
resolve to the data-source file's entry (the file-level `:PARAMETERS` line
when present, else the first line).

**Class resolution** (the class named by `CreateUdObject("…")` or after
`:INHERIT`): dotted `Category.Class` uses the category chain, degrading to
a basename match; bare `Class` is a basename match. Only `:CLASS` files
are candidates, so a script or a data source of the same name is never
one. Targets resolve to the file (line 0). The call graph, go to
definition, hover, references and completion after an object all resolve
a class this way (feature.definition A29); `diag.unknown_procedure` and
the call graph do not take a match by name alone for the class a target
names.

**Written targets only.** The call graph asks for each of these
resolutions without the matches by last name alone: no basename match
outside the category a target names, and no workspace-unique procedure
(feature.call_graph A27). Navigation keeps them.

**Script/data-source partition**: dispatch and include resolution consider
only non-data-source files; data-source resolution considers only
data-source files (`.ds`/`.ds.txt`). `RunDS` is the only dispatcher that
reaches data sources, and it reaches nothing else.

**Include declaration closure** (for diagnostics): `:INCLUDE` splices the
included script's full text, so every variable name the included script
declares (`:DECLARE`/`:PUBLIC`/`:PARAMETERS`, anywhere in the file) counts
as declared in the including file. The closure is transitive — included
scripts' own `:INCLUDE`s contribute too — with a visited-set cycle guard,
and an ambiguous include target contributes the union of all its
resolution candidates (erring toward fewer false positives). Unresolvable
targets contribute nothing. Open included documents contribute their
live-buffer declarations, consistent with the open-document overlay.
Consumers: `diag.undeclared_variable` and `diag.invalid_sql_param`.
The closure also reports whether it is complete: every `:INCLUDE` target
in it resolved to a readable file. A document with an `:INCLUDE` whose
closure is incomplete — a target that does not resolve, or no workspace
index at all, as in `--validate` — gets no `undeclared_variable`
findings, since the unread script may declare any name (DECISIONS.md
D10, issue #304). `invalid_sql_param` keeps its single-file behavior.

**Candidate ordering and cap**: anchored canonical-layout matches order
before flat matches, path-lexicographic within each group, capped at 10.

**Visibility**: `/*@private;` and `/*@protected;` procedures resolve for
navigation (following author intent); completion surfaces filter them out
separately (feature.completion, when cross-file completion lands). A
procedure counts as annotated only when the annotation is in force — the
exact form on the line immediately before `:PROCEDURE` — the same verdict
diag.visibility_annotation reports (issue #255).

**Open-document overlay**: resolutions into currently-open documents
re-derive their target line from the live document cache, so unsaved
edits never produce stale jump targets; a procedure deleted in the live
buffer drops that candidate entirely. A procedure the buffer has and the
file on disk does not (just renamed or added) is a candidate from the next
definition, references or rename request on, without a save.

**File identity**: a file has one URI inside the server. Every URI a
client sends (document requests, watched-file events, workspace roots)
is canonicalized at the handler boundary, and the index builds its keys
from paths with the same function, so the open-document store and the
index always agree on which file is which. The canonical form is the
one VS Code sends: unreserved characters and `/` literal, every other
byte percent-encoded (`Server%20Scripts`), and on Windows a lower-case,
escaped drive letter (`file:///c%3A/...`). Converting back to a path
strips the slash before a Windows drive letter and maps a URI authority
to a UNC path.

**The client's spelling.** A client need not spell an address as the
server does: it may leave `(` unescaped, write its escapes in lower case
(`%c3%a9`), or keep a Windows drive letter in upper case with its colon.
It still names the same file (the paragraph above), and it knows its open
documents by its own spelling. So for a document the client has open,
every answer and notification names it as the `didOpen` did: the address
problems are published under, also when they follow a change elsewhere
and when the document closes; locations; the keys of a `WorkspaceEdit`;
workspace symbols; the `uri` of the custom requests' results; and the call
graph's ids, which are built from the address. The spelling is applied
where a message leaves the server, to a string that is, in whole, such an
address (or a call graph id built from one), and never to the text of an
edit. A file the client has not open (never opened, or closed since) is
named in the canonical form.

**Index maintenance**: the startup walk and every later re-index (a
watched-file Created or Changed event, a document being saved or closing) parse on a
bounded background worker, never on the request goroutine. A file whose
parse panics is logged to stderr and skipped. A Delete event, or a newer
re-index of the same file, supersedes any parse of it still in flight,
so a stale parse cannot re-add a deleted file.

A watched-file event may name a folder where another client names each
file. A Deleted event for a folder removes every file the index holds
below it. A Created event for a folder indexes the SSL files below it as
the startup walk would: on the background worker, dot-directories left
out, and only for a workspace root or a folder below one that is in no
dot-directory itself. A file among them that is open is left as the index
has it, as for a Created event of its own. A Changed event for a folder is
not read.

**Dynamic workspace folders**: the server advertises
`workspace.workspaceFolders` (`supported: true`, `changeNotifications: true`)
and handles `workspace/didChangeWorkspaceFolders`. Adding a folder adds its
root (lazily initializing the workspace index if the server started with no
roots) and indexes SSL files beneath it on the background worker; removing a
folder removes its root and purges indexed or in-flight files beneath it
that are not indexable under any remaining root, then refreshes open-document
diagnostics (A34).

## Acceptance

- A1: Given a file at `Server Scripts/LIMS_UTILS/HELPERS.srvscr` (any component casing), when identity is derived, then category is `LIMS_UTILS`, script is `HELPERS`, and the file is anchored.
- A2: Given `Applications/MYAPP/MYMODULE/Server Scripts/TASKS.srvscr`, when identity is derived, then category is `MYMODULE`.
- A3: Given a file outside any anchor (e.g. `repo/lib/Helpers.ssl.txt`), when identity is derived, then script is `Helpers` (longest extension stripped), with no category and no anchor.
- A4: Given an indexed script with a file-level `:PARAMETERS`, when a 2-part `Category.Script` target resolves, then the result is that script's entry point at the `:PARAMETERS` line (line 0 when the script has none).
- A5: Given a flat-layout file `Helpers.ssl` containing `:PROCEDURE CalculateTotal`, when `Helpers.CalculateTotal` resolves, then the result is that procedure's line in that file.
- A6: Given `Cat.Script.Proc` where the category is unknown to the workspace, when it resolves, then the script-basename degradation finds `Script` and returns procedure `Proc`.
- A7: Given a target whose script resolves but whose procedure does not exist in it, when it resolves, then NO result is returned — even when another script defines a workspace-unique procedure of that name.
- A8: Given targets differing from the indexed names only by case, when they resolve, then they resolve identically to the exact-case forms.
- A9: Given two files matching the same target (one anchored, one flat), when it resolves, then both candidates are returned with the anchored match first.
- A10: Given a target matching no category or script rule whose last segment names a procedure found in exactly one workspace file, when it resolves, then that procedure is returned; given the same shape with the procedure in two files, then nothing is returned (unless A26 applies).
- A11: Given `:INCLUDE` targets `SharedLib` (bare) and `LIMS_UTILS.HELPERS` (dotted), when they resolve, then each yields the target file at line 0, with dotted targets degrading to a basename match when the category is unknown.
- A12: Given a resolution into a document that is open with unsaved edits, when it resolves, then the target line reflects the live buffer, and a procedure no longer present in the buffer is dropped from the candidates.
- A13: Given a `/*@private;`-annotated procedure, when a dispatch target names it, then it still resolves (navigation is not filtered).
- A14: Given a 1-part dispatch target, when it resolves, then the cross-file resolver returns nothing.
- A15: Given a data-source file at `Data Sources/QUERIES/ORDERS.ds`, when the data-source target `QUERIES.ORDERS` resolves, then the result is that file's entry (its file-level `:PARAMETERS` line when present, else line 0).
- A16: Given a flat-layout data-source file `Orders.ds`, when the 1-part data-source target `Orders` resolves, then the file is returned — 1-part data-source targets resolve by basename.
- A17: Given a script and a data source sharing a name, when a dispatch or include target names it, then only the script is returned; when a data-source target names it, then only the data source is returned.
- A18: Given file A with `:INCLUDE B;` where B declares `:PUBLIC gShared;` and B itself includes C declaring `:PUBLIC gDeep;`, when A's include declaration closure is computed, then it contains both `gShared` and `gDeep`; a cyclic include chain (C including A) terminates without error.
- A19: Given an include target resolving to two candidate files with different declarations, when the closure is computed, then it contains the union of both candidates' declared names; an unresolvable include target contributes nothing.
- A20: Given a dotted dispatch target whose every candidate is a `:CLASS` file, when class-only classification runs, then it is true; when any candidate is an ordinary script, or there is no candidate, then it is false.
- A21: Given workspace files under a path containing a space and a client that sends `%20`-escaped URIs (and, on Windows, `file:///c%3A/...` drive URIs), when the client opens, closes, renames across, or reports watched-file events for those files, then each file is indexed under exactly one key — the open-document overlay applies, cross-file rename reaches the closed callers, workspace symbols list an open file once, a didClose re-index leaves one entry, and a Delete event removes it — and the URIs in responses are the client's own spelling; Windows paths and URIs convert in both directions (drive letters, percent-encoding, UNC).
- A22: Given background indexing, when a file's parse panics, then the panic is logged and only that file is skipped; when watched-file Created/Changed events arrive, then the handler returns without parsing and the files are indexed on the background worker; and when a Delete event arrives while a re-index of the same file is queued or parsing, then the file is not added back.
- A23: Given a document with `:INCLUDE B;` and a name declared nowhere, when diagnostics run with undeclared checking on, then `undeclared_variable` flags the name only when B resolves through the workspace index (the closure is complete); when B does not resolve, or there is no workspace index, then the document gets no `undeclared_variable` finding, and a document without an `:INCLUDE` is checked as before (issue #304).
- A24: Given a class file in a canonical layout, a class file in a flat folder, and a script and a data source that share their names, when a class target resolves, then `Category.Class` and the bare `Class` give the class file at line 0, a dotted target whose category matches nothing degrades to the basename, matching is case-insensitive, and a target that names only a script, a data source, nothing, or has an empty segment gives no candidate.
- A25: Given an open document whose buffer renames or adds a procedure the file on disk does not have, when a dispatch target naming it resolves for definition, references or rename, then it resolves to the buffer's procedure; when the buffer drops the name again, then it no longer resolves.
- A26: Given an unanchored script `src/Orders/SaveOrder.ssl`, when the 2-part target `Orders.SaveOrder` (any casing) resolves, then the result is that script's entry point (the `:PARAMETERS` line, line 0 when it has none), for definition and the call graph alike; a data source of the same name in the folder and a script of the same name in another folder are no candidates; and a folder further up (`src.SaveOrder`) or a 3-part `src.Orders.SaveOrder` does not match this way.
- A27: Given two unanchored scripts `SaveOrder`, each in a folder named `Orders`, when `Orders.SaveOrder` resolves, then nothing is returned; given also a canonical `Server Scripts/Orders/SaveOrder.srvscr`, then that script alone is returned.
- A28: Given a script A26 would return, when the target also names a procedure `SaveOrder` in a script `Orders`, or a workspace-unique procedure `SaveOrder` in any script, then only that procedure is returned; when a script `Orders` exists without such a procedure, then nothing is returned (A7).
- A29: Given a SQL-mode data source in the documented order — a `/* ... */` comment (on one line or several) or `--` comments at the top, then builder directives (`:DSN := ...;`, `:NULLASBLANK := true;`, each with or without an SSL comment, `/* ...;`, after it on its line), then its `:PARAMETERS` statement, any of the first two left out — when its target resolves, then the entry line is the `:PARAMETERS` line and the entry parameters are the names it declares, a default with a comma in its value (`sDay := Max(1, 2)`) counting as one; the same holds when the data source is open in the editor, and with a parameter renamed there and not saved, hover names the parameters the buffer declares. A `/* ... */` comment between the header statements or after one on its line changes nothing of this (feature.diagnostics_pipeline A38).
- A30: Given `DoProc([LocalUp])`, `ExecFunction([Cat.Script.Proc])` and `RunDS([Cat.Ds])`, when a call's target is read, then each is the target its quoted form is, located at the name with the brackets excluded: definition follows it from any place in the name, references list it and rename edits it with the brackets kept, in the same file and from another; given `DoProc("Add" + sSuffix)`, `ExecFunction("Cat.Script." + sName)`, a literal followed by anything but the argument's `,` or the call's `)`, an empty string, one never closed or one that runs over a line, then no target is read: definition answers nothing there, the call is in no procedure's references, and renaming a procedure `Add` leaves the text as it was.
- A31: Given a document opened under a spelling of its address that is not the canonical one (`(` unescaped, escapes in lower case, a drive letter as `C:`), when the server answers or notifies, then that document is named as the client spelled it: `publishDiagnostics` on open, after a change in another file and on close; definition, references and workspace symbol locations; the keys of rename's and a quick fix's `WorkspaceEdit`; the `uri` of `ssl/lexicalTokens` and `ssl/syntaxTree`; and the ids, containers, ends and locations of `ssl/callGraph` (`uri`, `uri#procedure`, `unresolved:uri#procedure`). A file the client has not open, and a document after it is closed, are named in the canonical form; text that holds an address (the code of an edit, a label) is not changed.
- A32: Given a folder of scripts renamed outside the editor and reported as a Deleted event for the old folder and a Created event for the new one, when the events are handled, then the index holds the files under the new folder (those in its subfolders too) and none under the old, and a target that resolved into the old folder resolves into the new; a Created event for a dot-directory, a folder below one, a folder outside the workspace, a folder that is not there or a file that is no script adds nothing; and a file below a created folder that is open in the editor is left to its buffer.
- A33: Given unanchored scripts `Orders/Helpers.ssl` and `Lab/Helpers.ssl` that both define `Total`, when `Orders.Helpers.Total` resolves, then the one candidate is the procedure in `Orders/Helpers.ssl`, and a rename of that procedure edits the call; `Helpers.Total`, which names no folder, has both as candidates and is left; and a target is still left when two folders named `Orders` each hold a `Helpers`, when it names a folder no `Helpers` is in or one further up the path, and when a script of the name stands in the canonical layout under that category, which is then the one meant.
- A34: Given a running server, when `workspace/didChangeWorkspaceFolders` adds a folder (including on a server started with no initial roots), then SSL files beneath that folder are indexed asynchronously and become resolvable for navigation, workspace symbols, and diagnostics; when a folder is removed, then files beneath it that are not covered by any remaining root are purged from the index and no longer resolve (while files still under a remaining root stay indexed).
- A35: Given unanchored scripts `Rain.Days/DaySum.ssl`, `Days/DaySum.ssl` and `Lab/DaySum.ssl` that all define `Of`, when `Rain.Days.DaySum.Of` resolves, then the one candidate is the procedure in `Rain.Days/DaySum.ssl`.

## Rationale

The workspace index (be7a174) already held every procedure's location;
this entry gives it the identity layer that dispatch strings and
`:INCLUDE` targets actually name. The degradation chain exists because
the maintainer's real workspaces are frequently flat checkouts, not
canonical STARLIMS export trees — the canonical anchors are authoritative
when present, but resolution must not depend on them. Read-only
navigation intentionally keeps basename degradation (A6, A11, A24) so
partial or renamed-category checkouts still jump and hover (with hover
naming the resolved category/script so any mismatch is immediately
visible), whereas write operations (feature.rename A42), the call graph
(feature.call_graph A27) and missing-target
diagnostics (`diag.unknown_procedure`) stay strict and never act on a
cross-category guess. The uniqueness gates
on the procedure-name fallback and the parent-folder reading, the
truthful-null rule, and the candidate cap all guard the same value:
navigation must never guess loudly. The parent-folder reading gives way to
every other one so that a call with one target keeps it: a second candidate
would make the call ambiguous, and rename skips ambiguous calls. The
1-part `ExecFunction` fallback and any `ssl.workspace.*` layout settings
were considered and deferred until real usage argues for them;
`/*@protected;` is collapsed into the private flag until a reachability
difference is demonstrated.
