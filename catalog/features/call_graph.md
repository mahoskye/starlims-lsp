---
id: feature.call_graph
title: Call graph (ssl/callGraph)
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/server/custom_requests_test.go
  - internal/providers/class_sites_test.go
  - internal/providers/class_sites_spacing_test.go
  - internal/server/included_calls_test.go
  - internal/server/call_graph_written_target_test.go
  - internal/server/dotted_category_folder_test.go
history:
  - date: 2026-11-01
    ref: "issue #360"
    note: >-
      New custom request for editors that draw scripts and procedures
      joined by their calls (SSL Studio's graph view), resolved the way go
      to definition resolves them (D19).
  - date: 2026-11-18
    ref: "issue #369"
    note: >-
      Class edges: `CreateUdObject` to the class created, `Method` to the
      method called on `Me`, `Base` or an object whose class the procedure
      settles, and `Inherit` from a class to its parent (A13-A20). A project
      built on classes showed almost none of its structure, and SSL Studio
      was reading `:INHERIT` out of the text by itself. New kinds only, so
      the shape version stays 1 (D19).
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      The dispatch and `RunDS` calls inside a code block are edges
      (feature.references A27).
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      A call is resolved against what the open buffers hold, as definition
      resolves it (A21). The graph asked the index, which read the file from
      disk: with a procedure typed over and not saved, the call to the old
      name was still drawn resolved, to a node on a line that no longer had
      it.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A call's target is one string literal alone (A22). `ExecFunction(
      "Orders.Helpers." + sName)` was drawn as a call to a missing target
      `Orders.Helpers.`, and `"Orders.Helpers.Add" + sSuffix` as a call to
      a procedure `Add` it never reaches: the first piece of the
      concatenation was read as the whole name. A bracket string is a
      target (A23): `DoProc([AddUp])` calls the procedure, as the SSL
      runner of the sibling project shows, and was no edge. The same for
      the class a `CreateUdObject` names.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      White space, a line break or a comment at a member call's colon is
      the same call (A24). The SSL runner built from the compiler's source
      runs `Me: Twice(1)`, `Me :Twice(1)` and `Me` then `:Twice(1)` on the
      next line as `Me:Twice(1)`, and refuses `Me: Missing(1)` in a class as
      it refuses `Me:Missing(1)`; the graph, definition, hover, references
      and the two rules for missing methods read only the written-together
      form, and a test asked for no edge after a space.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A variable another procedure assigns without declaring it, or one
      declared `:PUBLIC`, has no settled class (A20). A procedure that
      assigns a name it does not declare assigns its caller's variable:
      the SSL runner ran `oRule:Fast()` on the class a called `Swap` made,
      while the graph drew the call to the class the caller made, and
      `diag.unknown_procedure` reported it as missing there.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A class typed into a new file is a class before it is saved (A18).
      Whether a file was a class was read from disk alone, so a call to
      its method was an unresolved edge, and definition, hover and
      completion after the object found nothing, until the file was saved.
      Found by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A one-part `ExecFunction("Name")` is a script's name, never a
      procedure's: the SSL runner's late binding hands every
      ExecFunction name to the script runner, so it never reaches the
      caller's own or included procedures (a script `Total` beside an
      included procedure `Total`: `ExecFunction("Total")` runs the
      script). Only a one-part DoProc names a procedure of the script.
      Raised by an independent checker.
  - date: 2026-12-21
    ref: "feature-assurance decision pass"
    note: >-
      In document scope (`textDocument` set, `procedure` omitted), file
      nodes added for reached procedures now count as reached before edge
      filtering so file-level `:INCLUDE` and `:INHERIT` edges between two
      returned file nodes are included (A25); procedure-scoped queries
      keep container file nodes as metadata only (preserving A4).
  - date: 2026-12-24
    ref: "issue #399"
    note: >-
      A one-part `DoProc` whose procedure an included script has is an
      edge to that procedure. It was drawn unresolved.
  - date: 2027-01-01
    ref: "issue #418"
    note: >-
      Only what a target names as written is resolved (A27). The graph took
      go to definition's guesses: with no category `Ice`,
      `CreateUdObject("Ice.Gauge")` was drawn to every class `Gauge`, and
      `ExecFunction("Wells.DayCount.DryDays")`, with no script `DayCount`,
      to a `DryDays` in another script, each `resolved`. In folders outside
      the canonical layout `Snow.Gauge` was drawn to `Rain/Gauge.ssl` too.
      `RunDS` and `:INCLUDE` targets were the same.
  - date: 2027-01-01
    ref: "issue #437"
    note: >-
      In plain folders a category with a dot in its name is found in a
      folder of the whole name (A28). Only the last part was compared, so
      since A27 every target in `Rain.Days/` was unresolved, or drawn to a
      file of the name in a folder `Days`.
issues: []
---

## Behavior

The server answers the custom request `ssl/callGraph`. Every param is
optional:

```json
{ "textDocument": { "uri": "..." }, "procedure": "Calc", "depth": 1, "direction": "incoming" }
```

The result is `{ "nodes": [...], "edges": [...], "indexing": false }`.

**Files.** The graph covers every file the workspace index holds and every
open document. An open document is read from its buffer; any other file
from the index, which reflects the file on disk. `indexing` is true while
the index is still being built, when calls into files not yet read show as
unresolved.

**Nodes** have an `id`, a `kind` and a `name`:

- `script`: one per script or class file (`isClass` true for a class). The
  id is the file URI; the name is `Category.Script`, or the script name when
  the file sits in no canonical layout (feature.cross_file_resolution A1-A3);
  the location is the file.
- `dataSource`: one per data-source file, likewise.
- `procedure`: one per procedure (or class method). The id is the file URI,
  `#`, and the lowercased name; `container` is the file's id; the location
  covers the lines from `:PROCEDURE` through `:ENDPROC`; `regions` names the
  comment regions around the `:PROCEDURE` line, outermost first.
- `unresolved`: a call target that resolved to nothing, named as written. A
  missing procedure of the same file (`DoProc("Gone")`) is one node per
  file; any other missing target is one node for the whole workspace,
  however many files call it.

**Edges** are call sites, one per call and resolution candidate: `from` is
the procedure holding the call, or the file's node for code outside every
procedure; `to` is the target node; `kind` is `DoProc`, `ExecFunction`,
`RunDS` or `Include`, or one of the class kinds below; `target` is the
target string as written; `location` is that string at the call site,
quotes excluded; `resolved` says whether the target resolved; `ambiguous`
marks each edge of a call with more than one candidate.

**Class edges** join classes to the code that uses them:

- `CreateUdObject`: `CreateUdObject("Category.Class", …)`, from the
  procedure holding it to the class file's node. Only one string literal
  alone names a class, as it names a call's target (Resolution below);
  `CreateUdObject()` and `CreateUdObject(aPropertyDefs)` make an
  `SSLExpando` and are no edge.
- `Inherit`: `:INHERIT Category.Class;`, from the class file's node to its
  parent's. Only a class file inherits: the statement in any other file is
  no edge.
- `Method`: a method call, from the procedure holding it to the method's
  `procedure` node. `target` is `receiver:Method` as written, and
  `location` covers it. The receiver is `Me` (the class holding the call),
  `Base` (its parent), or a variable whose class the procedure settles:
  every assignment to it in the procedure holding the call (or in the code
  outside every procedure) is a statement that is `CreateUdObject("Class",
  …)` and nothing else, always of one class, and it is not a parameter.
  The order of the statements is not read. A receiver that is a member or
  an element (`a:b:Go()`, `a[1]:Go()`) is not such a variable.

A class that resolves to nothing is an `unresolved` node, one for the
workspace, as for a missing script. A method is looked for in the
receiver's class, then in each ancestor in turn; the edge points at the
nearest class that declares it. A method no class in the chain declares is
no edge and no node. Go to definition follows the same calls with two
differences (feature.definition A27-A31): it also follows `Me:Name()` into
a procedure of a script the class includes, for which the graph draws no
edge, and it takes a step to a class only when exactly one file has the
name, where the graph draws an edge to each candidate (A19). It also takes
a class found by its last name alone, which the graph does not (A27).

**Resolution** is go to definition's (feature.cross_file_resolution)
without its guesses, which **Written targets** below leaves out: a
1-part `DoProc` target is a procedure of the same file or, where it has
none of the name, of a script it includes (feature.definition), matched
case-insensitively (a 1-part `ExecFunction` name is a script's, drawn
unresolved); a dotted target, a `RunDS` target and an
`:INCLUDE` path resolve through the workspace index. A call that resolves
to a script's entry point points at the script node. Only a target written
as one string literal alone is a call (`ExtractCallSites`, #125), those
inside a code block included: a string of any of the three kinds (`"…"`,
`'…'`, `[…]`) that is the whole first argument
(feature.cross_file_resolution, call targets). A first argument built by
concatenation (`"Orders.Helpers." + sName`) is not a call the graph can
draw: it gives no edge and no `unresolved` node. A class name, in
`CreateUdObject` or after `:INHERIT`, resolves to class files only
(feature.cross_file_resolution, class resolution).

**Written targets.** An edge is `resolved` only when the file is the one
the target names as it is written (A27). Where the target has a category,
the file is in it: in the category of its canonical layout, or outside one
in the folder that stands in for it: one of the category's whole name
(`Rain.Days/`), or, where none has the file, one of its last part's name
(`Days/`; A28). A script, class, data source or
included script of the name in another category, and a procedure of the
name in another script, which go to definition offers where there is
nothing better, are no match here: the edge points at an `unresolved`
node, and `target` and its name say what was written. Where a file fits
the whole written name, it alone is the target. A two-part dispatch target
may also be `Script.Procedure`, and a one-part class, `RunDS` or
`:INCLUDE` name names no category: both are found in any. The same holds
for the steps on the way: a parent class, and the scripts an `:INCLUDE`
brings in. A method call on an object of a class that is not there is no
edge, like any method no class declares.

**Scope.** Without `textDocument` the result is the whole graph. With it,
the scope is that document's file node and procedures, or, when `procedure`
names one, that procedure alone. The result is the nodes reachable from the
scope within `depth` edges (omitted: no bound; 0: the scope alone),
following edges in `direction`: `outgoing` (what the scope calls),
`incoming` (what calls it) or `both` (the default); plus the file node of
each procedure reached, and every edge between two reached nodes. In
document scope (`procedure` omitted), the file nodes added for reached
procedures count as reached before edge filtering, so file-level edges such
as `:INCLUDE` and `:INHERIT` between two returned file nodes are included.
In procedure scope (`procedure` set), container file nodes are returned as
enclosing-file metadata only so A4 keeps only the edges between the reached
procedures.

## Acceptance

- A1: Given a workspace with two scripts in a canonical layout, a data source and calls to missing targets, when the client sends `ssl/callGraph` with no params, then there is a `script` node per script (named `Category.Script`), a `dataSource` node, a `procedure` node per procedure with its container, its lines and its region path, and an `unresolved` node per missing target.
- A2: Given calls by `:INCLUDE`, a 1-part `DoProc`, a dotted `ExecFunction` and `RunDS`, when the graph is built, then each is an edge of its kind from the procedure holding it (the file for the `:INCLUDE`) to the resolved node, with `resolved` true and the location of the target string.
- A3: Given a dotted `ExecFunction` whose target does not exist, and a 1-part `DoProc` of a name that neither its file nor a script it includes has, when the graph is built, then each edge points at an `unresolved` node with `resolved` false, the 1-part one specific to the calling file.
- A4: Given `textDocument`, `procedure`, depth 1 and direction `incoming`, when the graph is built, then the result holds the procedure, its direct callers with their file nodes, and only the edges between them.
- A5: Given a document scope with depth 0, when the graph is built, then the result holds that file's nodes and the edges among them only; with direction `outgoing` and no depth it holds everything the file calls.
- A6: Given an open document whose buffer differs from the file on disk, when the graph is built, then its procedures and call sites come from the buffer.
- A7: Given an initialize request, when the server answers, then `capabilities.experimental.ssl.callGraph` is the shape version, 1.
- A8: Given a procedure inside nested comment regions Outer and Inner, when the graph is built, then its `regions` is `["Outer", "Inner"]`, outermost first.
- A9: Given a `RunDS` target and an `:INCLUDE` path that do not exist, each called from two files, when the graph is built, then each target is one `unresolved` node that both files' edges point at, with `resolved` false.
- A10: Given a file the client has not opened, holding a character outside the Basic Multilingual Plane before a call's target string on the same line, when the graph is built, then the edge's location is in UTF-16 code units.
- A11: Given a dotted target that names two scripts (the same `Category.Script` under two folders), when the graph is built, then the call has one edge per script, each `resolved` and `ambiguous`.
- A12: Given a `textDocument` the graph holds no file for, when the graph is built, then `nodes` and `edges` are empty lists, not null; given params that are not a JSON object of this shape, the request fails with an error.
- A13: Given `CreateUdObject("Category.Class", …)` in a procedure, when the graph is built, then there is a `CreateUdObject` edge from the procedure to the class file's node, `resolved`, located at the class name with the quotes excluded; a class that resolves to nothing gives an edge to an `unresolved` node; and `CreateUdObject()`, `CreateUdObject(aPropertyDefs)` and a class name that is not a string literal give no edge.
- A14: Given a class file with `:INHERIT Category.Class;`, when the graph is built, then there is an `Inherit` edge from the class file's node to the parent's file node, located at the parent's name; a parent that resolves to nothing gives an edge to an `unresolved` node; and an `:INHERIT` in a file that is not a class gives no edge.
- A15: Given `Me:Name()` in a class method, `Base:Name()` in a class that inherits, and `oVar:Name()` on a variable created as a class, when the graph is built, then each is a `Method` edge from the procedure holding the call to the method's `procedure` node, with `target` `receiver:Name` and the location of that text.
- A16: Given a method call whose receiver's class does not declare the method, when the graph is built, then the edge points at the nearest ancestor that declares it; a method no class in the chain declares gives no edge and no `unresolved` node; and classes that inherit each other in a circle end the search.
- A17: Given `textDocument`, `procedure` naming a method, depth 1 and direction `incoming`, when the graph is built, then the result holds the procedures that call the method through `Method` edges, with their file nodes.
- A18: Given an open class document whose buffer differs from the file on disk, when the graph is built, then its `:INHERIT` and its method calls come from the buffer; a class typed into a file that is still empty on disk is a class, and a call to its method is a resolved edge.
- A19: Given a class name that names two class files, when the graph is built, then a `CreateUdObject` of it has one edge per file and a method call on the object one edge per method found, each `resolved` and `ambiguous`.
- A20: Given `oVar:Name()` where the variable is a parameter, is never assigned, is assigned anything but a whole-statement `CreateUdObject` of one class in the procedure holding the call, is assigned in another procedure that does not declare it for itself, is declared `:PUBLIC`, or is a member or an element of something else, when the graph is built, then the call gives no edge.
- A21: Given an open document whose buffer renames a procedure the file on disk still has under its old name, when the graph is built, then a dotted call to the old name from another file has `resolved` false and points at an `unresolved` node, there is no procedure node for the old name, and a dotted call to the new name is resolved to the buffer's procedure.
- A22: Given `ExecFunction("Orders.Helpers." + sName)`, `ExecFunction("Orders.Helpers.Add" + sSuffix)` beside a procedure `Add`, `DoProc("Local" + sSuffix)` beside a procedure `Local`, `RunDS("Orders.Get" + sName)` and `CreateUdObject("Rules." + sName)`, when the graph is built, then none of them is an edge, there is no `unresolved` node for the first piece, and no edge points at `Add` or `Local`.
- A23: Given `DoProc([LocalUp])`, `ExecFunction([Orders.Helpers.AddUp])`, `RunDS([Orders.GetOrders])` and `CreateUdObject([Rules.DueRule])`, when the graph is built, then each is an edge as its quoted form is, resolved the same way, located at the name with the brackets excluded.
- A24: Given `Me: Name()`, `Me :Name()`, `Me:` with `Name()` on the next line, `Me` with `:Name()` on the next line, and the same on `Base` and on a variable created as a class, when the graph is built, then each is the `Method` edge `Me:Name()` written together is; the same call is followed by definition, hover and references, and judged by `diag.unknown_method` and `diag.unknown_procedure`.
- A25: Given a document-scoped `ssl/callGraph` (`textDocument` set, `procedure` omitted) whose procedures reach procedures in two other scripts `B` and `C` where `B` has `:INCLUDE` or `:INHERIT` pointing to `C`, when the graph is built, then both file nodes `B` and `C` AND the `Include`/`Inherit` edge between them are returned; given a procedure-scoped request (`procedure` set), container file nodes remain metadata only and do not pull in unrelated file-level `:INCLUDE` edges (preserving A4).
- A26: Given a script that includes `Rules.Lib` and one that includes that script, each with `DoProc("MaxDays")` and no such procedure, when the graph is built, then each call is a `DoProc` edge with `resolved` true to the `MaxDays` of `Rules.Lib`; in a script with a `MaxDays` of its own the edge goes to that one.
- A27: Given classes `Rain/Gauge.ssl` and `Snow/Gauge.ssl` with a method `Read` and a script `Wells/Season.ssl` with a procedure `DryDays`, in the canonical layout or in plain folders, when the graph is built, then `CreateUdObject("Snow.Gauge")` is one `resolved` edge to `Snow/Gauge.ssl`, not `ambiguous`, and `oGauge:Read()` on it one edge to that class's `Read`; `CreateUdObject("Ice.Gauge")`, `:INHERIT Ice.Gauge;`, `ExecFunction("Wells.DayCount.DryDays")`, `ExecFunction("Ice.Season.DryDays")`, `ExecFunction("DayCount.DryDays")`, and a `RunDS` and an `:INCLUDE` with a category that is not there are each one edge to an `unresolved` node with `resolved` false; a method call on the `Ice.Gauge` object is no edge, and neither a one-part `DoProc` nor a dotted call reaches a procedure through that `:INCLUDE`; `ExecFunction("Season.DryDays")` and the bare `Gauge`, which name no category, resolve as before; and go to definition still follows `Wells.DayCount.DryDays` to `DryDays`.
- A28: Given a class `Gauge`, a script `DaySum` with a procedure `Of`, a data source `DayList` and a script `Lib`, all of a category `Rain.Days`, when the graph is built, then `CreateUdObject("Rain.Days.Gauge")`, a method call on that object, `ExecFunction("Rain.Days.DaySum.Of")`, `RunDS("Rain.Days.DayList")` and `:INCLUDE Rain.Days.Lib;` are each one `resolved` edge to the file, in the canonical layout, in a plain folder `Rain.Days` in any letter case, and in one named `Days`; where both folders have files of the names, the edges go to those in `Rain.Days` alone; and a target in `Snow.Days` is not resolved into `Rain.Days`.

## Rationale

A graph view needs the same answers as go to definition, for every call at
once, and is built from the same workspace index. It differs in one thing:
it takes no guess. Going to a like-named procedure helps somebody who asked
to go somewhere, and the reader sees where the jump landed. In a graph, and
in a list of who calls a procedure, the same guess is a call that does not
exist, and it hides the missing script the view should show (issue #418). Open buffers win over the index
for positions, as for references and rename (#125): the index is candidate
discovery, and positions sent to a client must match the text it holds.

The class edges say what the dispatch edges cannot: an object's methods
are called by name on a value, not through a target string. `Me` and
`Base` name their class by where they stand. A variable does only when the
procedure leaves no doubt, which is why one assignment that is not a
`CreateUdObject`, or a parameter, gives no edge at all: a line drawn to the
wrong class is worse than a line missing. The check reads assignments, not
their order, so a call written above the `CreateUdObject` is an edge too;
that is a mistake the diagnostics may report, not one the graph hides.

A method no class declares is not shown as missing in the graph, unlike a
missing script. The diagnostics report it where the workspace settles the
class (`diag.unknown_method`, `diag.unknown_procedure`), with the methods
every object answers (`AddProperty`, `IsMethod`, `IsProperty`) left
alone.

Unresolved targets are nodes rather than dropped edges, because a missing
script is exactly what a graph view should show. A missing same-file
procedure stays per file, since two files' `DoProc("Gone")` are two
different mistakes; a missing dotted target names one script, so its
callers share the node.
