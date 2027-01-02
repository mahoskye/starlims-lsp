---
id: feature.completion
title: Completion
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/providers_test.go
  - internal/providers/class_members_test.go
  - internal/providers/udobject_shapes_test.go
  - internal/server/handler_test.go
  - internal/server/class_members_test.go
  - internal/server/hover_scope_test.go
  - internal/server/cross_file_test.go
  - internal/server/completion_places_test.go
  - internal/server/byte_order_mark_test.go
  - internal/providers/class_navigation_test.go
  - internal/server/class_navigation_test.go
history:
  - date: 2026-05-06
    ref: "PR #10 (v0.7.4), issues #8/#9"
    note: >-
      Removed `,`, `.`, and `(` as auto-trigger characters — they fired
      during list/decimal/expression entry and Enter-selected wrong tokens
      (e.g. .AND. while typing a list literal). Only `:` auto-triggers.
  - date: 2026-05-09
    ref: "PR #13, issues #11/#12"
    note: >-
      `:` trigger gated: keyword completions only offered when the `:` is
      preceded by whitespace/start-of-line; accepting a keyword suggestion
      replaces the typed `:` instead of duplicating it.
  - date: 2026-07-03
    ref: "feature.cross_file_resolution"
    note: >-
      Dispatch-string completion made segment-aware and cross-file
      (categories-only level 0 per the noise policy); the pre-existing
      vs-code-ssl-formatter#74 same-file exception is now documented
      here and A5 narrowed to non-dispatch strings.
  - date: 2026-10-13
    ref: "#252"
    note: >-
      Built-in function, keyword, operator, and literal completion
      documentation now comes from the vendored reference (shared with
      hover), and function snippets use reference parameter names as
      placeholders (`SQLExecute(${1:sCommandString})`). The trigger and
      context contract below is unchanged.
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
    ref: "issue #258"
    note: >-
      Variable completions scoped: the cursor's procedure plus
      script-level and :PUBLIC declarations, one item per name
      case-insensitively (A12). Every declaration from every procedure
      was listed before, duplicates included.
  - date: 2026-11-27
    ref: "issue #379"
    note: >-
      The token before the cursor, and the text typed so far in a
      dispatch string, are found by character count (A13, A14). Both used a
      token's UTF-8 byte length against a character column. A string
      earlier on the line whose extra bytes outnumbered the characters
      between it and the cursor (Cyrillic, Greek or CJK text does it in
      a few words) hid the `:` before the cursor, and member completion
      answered nothing. A dispatch-string prefix was cut short after a
      non-ASCII character.
  - date: 2026-11-27
    ref: "issue #380"
    note: >-
      `Me:` and `Base:` list the members of the class the document
      declares (A4, A15-A19). The class name was looked up among the
      built-in classes only, so a class written in the workspace listed
      nothing, and one named like a built-in (`:CLASS Email`) listed the
      built-in's members. A4's test used that name and passed either
      way. `Me:` now lists the class's own fields and methods, then what
      it inherits and what it includes; `Base:` lists what it inherits.
      Inherited and included members are offered only where the parent
      or the include resolves to exactly one workspace file, and only as
      far as the behavior has been verified: the Behavior text records
      what is left out and why.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      Member completion tells like-named receivers in different
      procedures apart (A20): after `oM:` it listed the members of
      another procedure's `oM`.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      A member name being typed keeps the list of its colon (A21). Asked for
      after `Me:Coun`, the answer was the general list, whose
      `Me:CountsDay(...)` item accepted there wrote `Me:Me:CountsDay(...)`,
      and `oMail:Su` did not offer `Subject`. After a receiver nothing is
      known of, a member name being typed gets no items.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Five places answer differently. Directly after the colon of a
      receiver nothing is known of, explicit invocation answers no items
      (A24); it answered the full set, with `Me:Method()` items in a class
      method, where a letter later the answer was already none (A21). The
      Behavior text said "the full set on explicit invocation" for a
      `Me:` or `Base:` with no member known; that is changed with it. In
      the SQL of a SQL data source nothing of SSL is offered, and after
      `@` the parameters the header declares are (A25, A26); the full SSL
      set was offered there. The very start of a file that starts with a
      comment or a string answers as the start of any other line (A22);
      it answered nothing. `oRow:` typed above `sText := "a";` no longer
      offers `sText` as a property of the object (A23). With the caret
      before a byte-order mark the client keeps, every item names the
      place after the mark (A27); the items carried no range and were
      written in front of the mark.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      After a variable whose class is settled (`oRule :=
      CreateUdObject("Rules.DueRule");`), completion offers the members of
      that class (A28). It offered only the properties the script itself
      had assigned to the object, so nothing the class declares.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A member name typed with white space after its colon keeps the
      member list (A21): after `Me: Bu` the answer was the general list of
      keywords and functions, though the list after `Me: ` is the
      members, and the SSL runner reads `Me: Bump(1)` as `Me:Bump(1)`
      (feature.call_graph A24).
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Dispatch completion offers scripts only (A8). A data source was
      offered as a script with 0 procedures, hid the script of its name,
      and a category of data sources alone was offered; accepting one gave
      a call that resolves to nothing. Each procedure now names its own
      script (A9): of two scripts named `Helpers`, both lists said the
      first. Found by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      On the name a :PROCEDURE or :CLASS header writes, the list offered the
      procedure itself, and accepting it made the header a call. No list is
      offered there. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      Dispatch completion after `Cat.Script.` offered the script's own
      procedures alone, and counted them alone, where a target reaches
      those of the scripts it brings in with :INCLUDE as well (the SSL
      runner runs `ExecFunction("Core.Helpers.Limit")` with Limit in an
      included script). They are offered and counted now, as hover
      counts them. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      After a dispatch target's script, a procedure it brings in with
      :INCLUDE is labelled with the script it is written in, and the
      script's count leaves out its /*@private; procedures, as the list
      does. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      Inside `ExecFunction("")` the file's procedures are no longer
      offered: a one-part ExecFunction name runs the script of that
      name, never a procedure (the SSL runner: "There is no script with
      name: Other among default categories"). Raised by an independent
      checker.
  - date: 2026-12-21
    ref: "feature-assurance decision pass"
    note: >-
      Dispatch completion after `Cat.Script.` now narrows unanchored
      scripts by parent folder when matching (matching
      `feature.cross_file_resolution/A33`) and reads open buffers live
      instead of mixing stale disk procedures with unsaved renames (A9).
issues: []
---

## Behavior

The server answers `textDocument/completion` under a deliberately narrow
trigger policy:

- The only advertised trigger character is `:`. `.`, `,`, and `(` must never
  auto-open completion; the full inventory is available on explicit
  invocation (Ctrl+Space).
- On `:` auto-trigger the response depends on context:
  - After `Me`/`Base` inside a `:CLASS` file, after a built-in class
    instance, or after a shape-inferred UDObject variable: only that
    receiver's members. For `Me` and `Base` these are the class members
    below, and the same list answers explicit invocation there.
  - While a member name is typed after such a receiver (`Me:Coun`,
    `oMail:Su`), a request at the end of the name gets the same members:
    the editor narrows them by the letters typed. The receiver is found
    as it is for the colon, so it may stand a space or a line away
    (`oMail` and `:Su` on a continuation line). After any other receiver
    that stands directly against the colon — a name, a string, or what a
    `)`, `]` or `}` closes — it gets no items. The full set is names that
    stand on their own, and none of them is a member. A colon with a
    space or a line start before it and no known receiver can begin a
    keyword, and the name after it gets the full set.
  - Directly after such a colon — one that stands against a receiver
    nothing is known of — the answer is no items as well, and anywhere
    in a member name that follows it on the line. This holds for the
    typed `:` and for explicit invocation alike: what follows the colon
    is a member name, whoever asks. On a later line the request is one
    at that line.
  - Otherwise, when the `:` is preceded by whitespace or start-of-line:
    keyword completions only (no procedures, variables, or snippets).
  - Accepting a keyword completion replaces the already-typed `:` — the
    result is `:DECLARE`, never `::DECLARE`.
- Explicit invocation returns the full set, except after a member colon
  (above) and in the SQL of a data source (below): keywords, built-in functions and
  classes, literals, operators, document-local procedures and variables, and
  snippets. Variables are those visible at the cursor — the enclosing
  procedure's locals and parameters, script-level declarations, and
  `:PUBLIC` names — one item per name case-insensitively, the nearest
  scope winning; another procedure's locals are never offered. Inside `:CLASS` methods it adds class-context forms (`Me`,
  `Base`, `Constructor`) and inserts sibling methods as `Me:Method(...)`.
- Class-only forms are never suggested outside a `:CLASS` method.
- Inside string literals and comments, no completions are returned. The
  very start of a file is in front of its first token and inside none: a
  file that starts with a comment or a string answers there as at the
  start of any other line.
- Variables initialized via `CreateUDObject({{...}})` get an inferred
  property shape (inherited through `:clone()`); member completion after
  `<var>:` lists exactly the inferred properties. The variable is the one
  in force at the cursor, for shapes and built-in class instances alike:
  what another procedure assigns to its own like-named variable is not
  listed (feature.hover states the scope rule).
- A statement runs to its `;`, so `oRow:` typed on the line above
  `sText := "a";` reads as `oRow:sText := "a";`, an assignment to a
  property, until the line is finished (the SSL runner takes the two
  lines so too). The property an object has only from the name that
  follows the cursor's colon on a later line is not listed after that
  colon: the object's other properties and members are, and with none
  the receiver is one nothing is known of. Hover and definition keep
  reading the statement as the language does.
- Class members. The class is the one the document declares with `:CLASS`,
  whatever its name: a class named like a built-in class (`:CLASS Email`)
  is still the document's class, and the built-in's members are not its
  members. `Me:` lists, one item per name case-insensitively, the first
  of these that declares the name:
  1. the class's own fields (the names declared by `:DECLARE` outside
     every procedure) and methods (its `:PROCEDURE`s);
  2. the procedures of each script the class file names in an `:INCLUDE`,
     which a method reaches as `Me:Name(...)` (verified on STARLIMS 12);
  3. the fields and methods of each ancestor, following `:INHERIT` up the
     chain, the nearer class first. `Me:` resolves against the current
     class and then its ancestors (reference, `Me`).

  `Base:` lists item 3 only, starting at the parent. A field inserts its
  name; a method inserts its name and its parameters as snippet
  placeholders (`Bump(${1:nBy})`), the form explicit invocation already
  inserts after `Me:`. `Constructor` is offered after `Base:` when an
  ancestor declares one (`Base:Constructor(args)` is the documented way
  to pass arguments to a parent constructor) and never after `Me:`.
- Items 2 and 3 are read from the workspace: the open buffer when the file
  is open, the index otherwise. Each step is taken only when the name
  resolves to exactly one file. A parent or an include that resolves to
  nothing, or to more than one file, contributes nothing, and an
  unresolved parent ends the walk up the chain: an accepted member that
  the class does not have is a compile-time error, so a guess is worse
  than a shorter list (D10). Classes that inherit each other in a circle
  end the walk. With no workspace index, `Me:` lists the class's own
  members and `Base:` has nothing to list.
- Left out because the behavior has not been run (D17), each a member that
  may exist and is not offered: a procedure of an included script whose
  `/*@private;` or `/*@protected;` annotation is in force; anything an
  included script includes in turn; what an ancestor includes; and the
  included script's own script-level variables. Where an included
  procedure and an inherited member share a name, which one `Me:` reaches
  has not been run either; the name is listed once, as the included
  procedure. The members every object has (`AddProperty`, `IsProperty`,
  ...) are not listed after `Me:` or `Base:`, as they are not for a
  shape-inferred object.
- When no member is known for `Me:` or `Base:` (an empty class, a `Base:`
  whose parent does not resolve), the response is the one an unknown
  receiver gets: no items, on the `:` trigger and on explicit invocation.
- Objects of a class. After a variable whose class is settled, the list is
  the one `Me:` gives inside that class: its fields and methods, the
  procedures of the scripts it includes, the fields and methods of its
  ancestors, one item per name from the first of these that declares it,
  and never `Constructor`. The properties the code around gave the object
  (`oRule:sNote := "n";`) follow, where the class has no member of that
  name. The variable is settled as the call graph settles it
  (feature.call_graph, `Method` edges): every assignment to it in the
  procedure (or in the code outside every procedure) is a statement that
  is `CreateUdObject("Class", …)` and nothing else, always of one class,
  and it is not a parameter. The class name has to resolve to exactly one
  class file; a name that resolves to none or to several offers nothing of
  any of them, and the variable is then completed as it was before. Every
  member is offered: a class has no private members
  (diag.visibility_annotation: a visibility annotation has no effect in a
  class, its methods are always public), and on the SSL runner of the
  sibling project, which is built from compiler source and is not
  STARLIMS, an object answers from outside for its fields, its inherited
  members and the procedures its class includes.
- SQL data sources. The SQL of a SQL-mode data source
  (feature.diagnostics_pipeline) is not SSL: no keyword, function,
  variable or snippet of SSL is offered in it, typed or asked for. The
  server gives language facts about SSL only, so it offers no SQL words,
  tables or columns either. The one thing of the file that stands in the
  SQL is a parameter, as `@name`: directly after such an `@`, and
  anywhere in the name that follows it, the parameters the header's
  `:PARAMETERS` declares are offered, one item per name
  case-insensitively, each with a text edit that replaces the name
  written there (nothing after a bare `@`). An `@` inside a SQL string or
  comment is text and `@@name` is a system function, as
  `datasource_undeclared_placeholder` reads them; neither gets items. `@`
  is not a trigger character: the items come on explicit invocation and
  while the name is typed.
- The SQL starts on the first line below the header that holds anything
  but a line starting with `:`. Such a line is a header statement, or one
  being typed, wherever it stands, since no SQL starts with a colon. On
  it, in the header, on the blank lines between the header and the SQL,
  in a data source with no SQL yet, and in a data source written in SSL,
  completion is the one described above.
- A document whose client keeps a byte-order mark
  (feature.diagnostics_pipeline A40): a request at the place before the
  mark is answered as one at the place after it, and each of its items
  carries a text edit that inserts there, so that accepting one leaves
  the mark first in the file. A colon typed directly after the mark
  begins a keyword like one at the start of any line.

- Inside the first string argument of `DoProc(...)`/`ExecFunction(...)`
  completion IS offered (the one string-context exception, added for
  vs-code-ssl-formatter#74 and previously undocumented here — a spec gap
  found during the cross-file design). The list is segment-aware
  (feature.cross_file_resolution): before any dot, same-file procedures
  plus workspace category names only; after `Category.`, that category's
  scripts; after `Category.Script.` or flat `Script.`, that script's
  procedures with `/*@private;`/`/*@protected;` ones excluded — an
  annotation counts only when it is in force (exact form, on the line
  immediately before `:PROCEDURE`; diag.visibility_annotation reports the
  inert ones, and an inert annotation never hides a procedure). All items
  insert plain text. `.` remains a non-trigger character (the trigger
  policy above is unchanged): segment completions appear on explicit
  invocation or while the popup is already open — do not "fix" this by
  re-adding `.` as a trigger.

## Acceptance

- A1: Given the user types `:` at the start of a line, when completion
  auto-triggers, then only keyword items are returned, and accepting one
  yields a single leading `:`.
- A2: Given the user types `,` or `.` or `(` in ordinary code, when the
  client would consult trigger characters, then completion does NOT
  auto-open.
- A3: Given `oObj:` where oObj has a CreateUDObject-inferred shape, when
  completion triggers, then exactly the inferred properties are listed.
- A4: Given `Me:` inside a method of `:CLASS Counter;`, a class with the field `:DECLARE nCount;` and the methods `Bump` (`:PARAMETERS nBy;`) and `Current`, when completion triggers on the `:` or is invoked explicitly, then exactly `nCount`, `Bump` and `Current` are listed — the field as a field inserting its name, the methods as methods inserting `Bump(${1:nBy})` and `Current()` — and no keyword, built-in function, variable or snippet is; given `Me` typed outside a class file, class-context forms are NOT suggested (issue #380).
- A5: Given the cursor is inside a comment or a non-dispatch string literal, when completion is requested, then no items are returned.
- A6: Given `x:` immediately after an identifier with no known shape, when
  completion auto-triggers, then procedures/variables/snippets are NOT
  included in the response.
- A7: Given the cursor inside `DoProc("")` with nothing typed, when completion is requested, then same-file procedures and workspace category names are offered (inside `ExecFunction("")` the categories alone: a one-part ExecFunction name is a script's) — workspace script names are NOT offered before a dot is typed (the categories-only noise floor).
- A8: Given `ExecFunction("Cat.")` where `Cat` is a workspace category, when completion is requested, then the scripts in that category are offered, each with its own count of procedures; a data source is not offered, nor is a category that holds only data sources.
- A9: Given `ExecFunction("Cat.Script.")` resolving to a workspace script, when completion is requested, then that script's procedures are offered, excluding `/*@private;` and `/*@protected;` ones, reading open buffers live (never mixing old disk names with unsaved renames); outside the canonical layout, unanchored scripts whose parent folder matches `Cat` narrow the candidates just like `feature.cross_file_resolution/A33` and A35; where `Script.` still names multiple scripts, each procedure's detail names the script it is in.
- A10: Given `DoProc("Script.")` where `Script` matches a flat-layout script basename, when completion is requested, then that script's non-private procedures are offered.
- A11: Given `aItems:` where aItems holds an SSL array, string, number, logical or date (no class, returns-object or CreateUdObject shape), when completion triggers, then no items are offered — in particular no SSL-object members (`GetProperty`, `IsProperty`, `AddProperty`, ...), which those values do not have, and no guessed .NET members, whose names are case-sensitive and unlisted (issue #267).
- A12: Given two procedures each declaring locals (one name repeated with different casing) plus script-level and `:PUBLIC` declarations, when completion is requested inside the second procedure, then its locals, the script-level variables, and the publics are offered, the first procedure's own locals are not, and each name appears once.
- A13: Given `sText := "Температура: " + oMail:` where `oMail := Email{};`, when completion triggers after the `:`, then the Email members are listed exactly as they are with an ASCII string of the same length in its place — a string's extent is counted in characters, never UTF-8 bytes, however much non-ASCII text it holds (issue #379).
- A14: Given `ExecFunction("Größe.")` where `Größe` is a workspace category, when completion is requested before the closing quote, then that category's scripts are offered — the text typed so far is cut by characters, so a non-ASCII character in it neither shortens nor splits the prefix (issue #379).
- A15: Given the class of A4 declared as `:CLASS Email;`, a built-in class's name, when completion triggers after `Me:`, then the same three members are listed and none of the built-in `Email` class's (`Subject`, `Send`) is (issue #380).
- A16: Given `:CLASS Child;` with `:INHERIT Lab.Parent;` and its own method `Bump`, where `Lab.Parent` is one workspace class file declaring the field `sName` and the methods `Describe`, `Bump` and `Constructor`, and itself inherits `Lab.Root` declaring `Audit`, when completion triggers after `Me:`, then Child's members are listed with `sName`, `Describe` and `Audit` marked as inherited from the class that declares them, `Bump` appears once as Child's own, and `Constructor` is not listed; after `Base:` exactly the inherited members are listed — `sName`, `Describe`, Parent's `Bump`, `Constructor` and `Audit` — and none of Child's own.
- A17: Given a class whose `:INHERIT` parent resolves to no workspace file, or to two, when completion triggers after `Me:`, then the class's own members are listed and nothing from either candidate is; after `Base:` no member is offered — the `:` trigger answers nothing.
- A18: Given a class file with `:INCLUDE Lab.Helpers;` resolving to one workspace script that declares `Normalize` and, under a `/*@private;` annotation in force, `Internal`, when completion triggers after `Me:`, then `Normalize` is listed as a method, marked as coming from the included script, and `Internal` is not; `Base:` lists neither.
- A19: Given the parent class open in the editor with an unsaved method the file on disk lacks, when completion triggers after `Me:` or `Base:` in the child, then the unsaved method is listed — an open file is read from its buffer.
- A20: Given one procedure with its own `oM := Email{};` and another with its own `oM := CreateUdObject({{"Subject", 1}, {"Total", 2}});`, when completion triggers after `oM:` in the second, then exactly `Subject` and `Total` are listed; in the first the `Email` members are; in a third that receives an unknown `oM` as a parameter, no member is.
- A21: Given the class of A4 and `Me:Bu` typed in a method, when completion is requested at the end of `Bu`, then the list is the one A4 gives after `Me:` and `Bump` inserts `Bump(${1:nBy})`; given `oMail:Su` where `oMail := Email{};`, then the `Email` members are listed and no built-in function is; given `Me :Bu`, or `Me` and `:Bu` on the next line, or `Me: Bu`, or `Me:` and `Bu` on the next line, then the same list as after `Me:`; given `oOther:Su`, `aRows[1]:Su`, `Trim(sText):Su`, `"abc":Su` or `Email{}:Su` where nothing is known of the receiver, then no items are returned; given `:RETU` on the line after a statement with no `;` yet, then the full set; a name with no receiver and colon directly before it gets the full set.
- A22: Given a file that starts with a comment (`/* Totals per day;`) or a string, when completion is invoked at 0:0, then the list is the one invoked at the start of the same text one line further down; one character further, inside the comment or string, no items are returned.
- A23: Given `oRow:` typed on the line above `sText := "a";`, with or without a comment between them, when completion triggers or is invoked after the colon, then `sText` is not offered: with `oRow := CreateUdObject({{"sName", "x"}});` before it exactly `sName` is listed, with `oMail := Email{};` the `Email` members are, and with nothing known of the receiver no items are returned; a property assigned in a statement of its own (`oRow:nCount := 1;`) is listed.
- A24: Given `oOther:`, `aRows[1]:`, `Trim(sText):`, `"abc":` or `Email{}:` where nothing is known of the receiver, in a script or in a class method, when completion is invoked explicitly directly after the colon, or after blanks that follow it on the line, then no items are returned, as on the `:` trigger; given `Me:` in a class with no member, or `Base:` whose parent does not resolve, the same; given a colon with a space or a line start before it (`oOther :`, a line that starts with `:`), the keywords on the trigger and the full set on explicit invocation; given the cursor before the colon, or on the next line, the full set.
- A25: Given a SQL data source `:DSN := LIMS;` / `:PARAMETERS nLab := 1, sDay := "";` over `SELECT ORDNO FROM ORDERS WHERE LAB = @nL`, when completion is requested at the end of `@nL`, then exactly `nLab` and `sDay` are offered as variables, each with a text edit that replaces `nL`; directly after a bare `@` the edit inserts; inside `@nLab` it replaces the whole name; with CR LF line ends, a character outside the Basic Multilingual Plane earlier on the line, or a kept byte-order mark, accepting an item gives the same text; after `@@`, after an `@` inside a SQL string or comment, and in a data source that declares no parameter, no items are returned.
- A26: Given the same data source, when completion is requested anywhere else in its SQL (at a line start, after a word, in a `--` or `/* */` comment, in a string, after `?`, on a blank line below the first SQL line), on the trigger or explicitly, then no items are returned; given a request in the header, on a blank line between the header and the SQL, on a line there that starts with `:`, in an empty data source, or in a data source written in SSL, then the answer is the one from before this rule: the keywords for a typed `:` at a line start, and the data source's full set, with the builder directives and the `sqlds` snippet, on explicit invocation.
- A27: Given an open document whose text starts with U+FEFF (a script, a class, a data source), when completion is invoked at 0:0, then the items are those invoked at 0:1 and each carries a text edit with the range 0:1 to 0:1 and the text the item inserts, so that accepting one leaves the mark first; invoked at 0:1 the items carry no edit; given a `:` typed directly after the mark, the keywords are offered and each replaces that colon.
- A28: Given `oRule := CreateUdObject("Rules.DueRule");` and `oRule:sNote := "n";` in a script, where `Rules.DueRule` declares the field `sName` and the methods `Check` (`:PARAMETERS nA;`) and `Double` and inherits `Rules.BaseRule` declaring `nDays`, `Days` and `Constructor`, when completion triggers after `oRule:`, is invoked there or at the end of `oRule:Ch`, with the class files closed or open, then exactly `sName`, `Check`, `Double`, `nDays`, `Days` and `sNote` are listed, `Check` as a method of `Rules.DueRule` that inserts `Check(${1:nA})`, `Days` marked as inherited from `Rules.BaseRule`, `sName` as a field, and no `Constructor`; after an object of no class (`CreateUdObject()`) the list is the one it was; and when two class files answer to the name, or the variable is created as two classes, no member of any class is offered.

## Rationale

Completion earns trust by staying out of the way: the v0.7.4/v0.7.6 noise
decisions (history) established that a wrong auto-popup is worse than no
popup, because Enter-acceptance corrupts code mid-flow. The trigger policy
is therefore a contract, not an implementation detail — broadening it again
requires editing this entry first.
