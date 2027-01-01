---
id: feature.inlay_hints
title: Parameter-name inlay hints
kind: feature
status: active
authority: tool
schema_ref: null
config:
  - ssl.inlayHints.enabled
  - ssl.inlayHints.minParameterCount
  - ssl.inlayHints.dispatcherParameters
tests:
  - internal/providers/code_block_names_test.go
  - internal/providers/inlayhints_test.go
  - internal/providers/inlayhints_slots_test.go
  - internal/server/utf16_output_test.go
  - internal/server/literal_targets_test.go
  - internal/server/inlay_refresh_test.go
  - internal/server/inlay_targets_test.go
history:
  - date: 2026-02-02
    ref: "b44eaf9"
    note: >-
      Inlay hints added (LSP 3.17 via wrapper handler), including the
      ssl.inlayHints.enabled and minParameterCount (default 2) settings.
      Hints are suppressed inside string and comment contexts — fixes
      extension issue #39, where hints rendered inside SQL string literals.
  - date: 2026-07-02
    ref: "issue #46"
    note: >-
      DoProc/ExecFunction argument-array hints implemented: a lone
      string-literal first argument resolves to a same-file procedure and
      the array elements are hinted with its parameter names. Dynamic
      targets stay unhinted.
  - date: 2026-10-13
    ref: "#252"
    note: >-
      Hint labels are the reference parameter names (`SubStr` hints
      `sSource:`, `nStartPos:`, `nLength:`; `DoProc` hints
      `sProcedureName:`/`aArguments:`, `ExecFunction` `sName:`/
      `aParameters:`), now that the signature database is generated from
      the reference. A function with alternative call forms is hinted
      only when the argument count selects one form (A9).
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Member calls get no built-in hints (A10): `sName:Replace(...)` is a
      .NET passthrough and `Me:Left(...)` a class method, yet both were
      labelled with the like-named SSL built-in's parameters (D10). Stale
      "inner-array hints not implemented" text removed; minParameterCount
      wording now matches what it gates.
  - date: 2026-10-13
    ref: "issue #307"
    note: >-
      Hint positions count UTF-16 code units (A11): they carried rune
      columns, one unit early per emoji before the argument on its
      line.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      A skipped argument keeps its slot (A12): `RunSQL(sSQL,, aValues)`
      labelled the values array as the connection name. Every element of
      a DoProc/ExecFunction array is hinted once (A13): a comma inside a
      subscript counted as an element, and an element that is itself an
      array got no hint.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      Calls inside a code block are hinted (A14). They had no hints.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A procedure named in a bracket string has its parameters hinted
      (A15), as one named in quotes: `DoProc([Calc], {100, 25.50})` calls
      the procedure too. After an inlay hint setting changes, the server
      asks the editor to fetch the hints again (A16). An editor asks again
      only when the text changes, so it went on showing the hints of the
      old settings.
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
  - date: 2027-01-01
    ref: "issue #422"
    note: >-
      A dotted target has its own parameters hinted (A17); only a `DoProc`
      of a procedure in the same script had them, so a call into another
      script showed the dispatcher's two names and none that help.
      `ssl.inlayHints.dispatcherParameters` leaves those two out (A18),
      and the editor is asked to fetch the hints again when a target's
      parameters change (A19).
issues: ["#46"]
---

## Behavior

Serves `textDocument/inlayHint` with parameter-name hints:

- Hints are of kind Parameter (2), rendered as `paramName:` positioned
  before the argument, with right padding (the `:` suffix and padding are
  applied by the server handler).
- Built-in function calls get hints from the canonical signature database.
  Functions not in that database get no hints — the server MUST NOT guess.
  The member name of a `:` access (`sName:Replace(...)`, `Me:Left(...)`)
  is never a built-in call: it belongs to the receiver, so it gets no
  hints even when it shares a built-in's name (D10).
- `DoProc(...)` and `ExecFunction(...)` calls (case-insensitive) get
  hints on their own two arguments from their reference signatures:
  `sProcedureName:` / `aArguments:` and `sName:` / `aParameters:`.
  `ssl.inlayHints.dispatcherParameters: false` (default `true`) leaves
  these two out, and nothing else.
- A dotted target of either, in a call whose second argument is an array
  literal, has the elements hinted with the parameters of what it names in
  the workspace: the procedure, or for a target that names a script, the
  script's own `:PARAMETERS`. The target is taken as written, as the call
  graph takes it (feature.call_graph A27), and has to name exactly one
  procedure or script. Where it names none, several, or a class file,
  which no dispatch runs, only the outer hints are shown. An open file is
  read from its buffer.
- A function with alternative call forms (`CreateUdObject`) is hinted only
  when exactly one form can take the call's argument count; otherwise the
  form is ambiguous and the call gets no hints.
- When the first DoProc argument is a string literal naming a
  `:PROCEDURE` in the current document (a one-part ExecFunction name is a
  script's, not the procedure's) and the second is an array literal
  `{...}`, the procedure's own parameter names are additionally hinted
  inside the array; when the name is a variable, only the outer hints are
  shown. The literal is one string alone, of any of the three kinds
  (`"Calc"`, `'Calc'`, `[Calc]`), as every reader of a call's target takes
  it (feature.cross_file_resolution, call targets): a name built by
  concatenation names no procedure.
- A skipped argument (`RunSQL(sSQL,, aValues)`) gets no hint and keeps its
  slot: the arguments after it are hinted with the parameters they bind to.
  The same holds for a skipped element of a DoProc/ExecFunction array. A
  skipped slot counts toward the argument count that selects a call form.
- Each element of the array is hinted once, at its first character, however
  deeply it nests arrays, subscripts, calls or code blocks.
- Hints are emitted only for arguments that are actually present, and for
  every call in nested expressions independently.
- Calls inside a code block (`{|x| Left(x, 2)}`) are hinted like any other,
  in nested blocks and on every line of a block that spans several.
- No hints may be produced for function-like text inside string literals
  (including SQL strings) or comments.
- `ssl.inlayHints.enabled: false` disables the feature entirely;
  `ssl.inlayHints.minParameterCount` (default 2) suppresses built-in hints
  for signatures with fewer parameters than the threshold, and inner
  DoProc/ExecFunction array hints for target procedures with fewer
  parameters. It does not reach the outer hints of the two.
- When one of the `ssl.inlayHints` settings changes, the server sends `workspace/inlayHint/refresh`, so the editor
  fetches the hints of the documents it shows again. The request goes only
  to a client that announced `workspace.inlayHint.refreshSupport`, and only
  when a value changed: a settings notification that leaves them as they
  were, or changes other settings, sends none.
- The same request is sent, to the same clients, when a target that the
  hints of an open document were last asked for has other parameters now:
  its file changed, in the editor or on disk, or the workspace index was
  not complete yet. One change sends one request, and a change that leaves
  those parameters as they were sends none.
- Only calls within the client-requested line range are processed.
- Hint positions count characters in UTF-16 code units, the encoding
  the server advertises, so a character outside the Basic Multilingual
  Plane earlier on the line cannot shift a hint (issue #307).

## Acceptance

- A1: Given `x := Substr("Hello", 1, 5);`, when hints are requested, then parameter-name hints of kind Parameter appear before each of the three arguments.
- A2: Given `x := Len(sValue);` with `minParameterCount` at its default of 2, when hints are requested, then no hint is produced for the call; with `minParameterCount: 1` the `vSource` hint appears.
- A3: Given `DoProc("MyProc", {100, 200});` or `ExecFunction(...)` in any casing, when hints are requested, then the dispatcher's own reference parameter names are hinted on the two outer arguments (`sProcedureName:`/`aArguments:` for DoProc, `sName:`/`aParameters:` for ExecFunction).
- A4: Given a document defining `:PROCEDURE Calc;` with `:PARAMETERS nQty, nPrice;` and a call `DoProc("Calc", {100, 25.50});`, when hints are requested, then `nQty:` and `nPrice:` hints are additionally produced inside the array literal.
- A5: Given `s := "Substr(a, 1, 2)";` or the same text inside a comment, when hints are requested, then no hint is produced for the call-shaped text in string or comment context.
- A6: Given `ssl.inlayHints.enabled: false`, when hints are requested, then the result is empty.
- A7: Given calls on several lines, when hints are requested for a narrower line range, then hints are produced only for calls inside that range.
- A8: Given `x := UnknownFunc(a, b, c);` where the callee is neither a built-in nor DoProc/ExecFunction, when hints are requested, then no hints are produced.
- A9: Given `o := CreateUdObject("Cat.Cls", {1});`, when hints are requested, then `sClassName:` and `aArgs:` are hinted; given the one-argument `CreateUdObject(vDefs)` (property-definition or class-name form), then no hint is produced.
- A10: Given `sOut := sName:Replace("a", "b");` or `x := Me:Left("abc", 2);`, when hints are requested, then no hints are produced for the member call, while a plain `Left("abc", 2)` call keeps its hints.
- A11: Given `sX := "<emoji>" + Left(sX, 1);` with an emoji (one character, two UTF-16 code units) in the string, when hints are requested, then each hint sits at its argument's UTF-16 offset (issue #307).
- A12: Given `RunSQL(s,, a);`, when hints are requested, then `s` is hinted `sCommandString:` and `a` is hinted `aValues:`, with no hint for the skipped connection name, whether or not a space separates the commas.
- A13: Given `:PROCEDURE P;` with `:PARAMETERS nA, nB, nC;`, when hints are requested for `DoProc("P", {aX[1,2], 5, 6})`, then `nA:`, `nB:` and `nC:` precede `aX[1,2]`, `5` and `6`; for `DoProc("P", {x, {1,2}, y})` they precede `x`, `{1,2}` and `y`; and for `DoProc("P", {x,, y})` only `nA:` and `nC:` appear.
- A14: Given `AEval(aRows, {|x| Left(x, 2)});`, when hints are computed, then the arguments of `Left` are hinted as well as those of `AEval`, also in a nested block and for a `DoProc` whose array names a procedure's parameters; on a block that spans lines only the calls on the requested lines are hinted, and a member call or a string in a block gets none.
- A15: Given a document defining `:PROCEDURE LocalUp;` with `:PARAMETERS nA, nB;` and a call `DoProc([LocalUp], {1, 2});`, when hints are requested, then `nA:` and `nB:` are produced inside the array as for `DoProc("LocalUp", {1, 2})`; given `DoProc("Local" + sSuffix, {1, 2})` beside a procedure `Local`, then only the two outer hints are produced.
- A16: Given a client that announced `workspace.inlayHint.refreshSupport`, when a `workspace/didChangeConfiguration` changes `ssl.inlayHints.enabled` or `ssl.inlayHints.minParameterCount`, then the server sends one `workspace/inlayHint/refresh` request; when the notification leaves both values as they were (the same values again, other settings, a value that is ignored), then it sends none; and a client that did not announce the capability is never sent one.
- A17: Given `Wells/Level.ssl` with `:PROCEDURE Depth;` and `:PARAMETERS sWell, dDay;`, and a script `Wells/Season.ssl` with its own `:PARAMETERS sYear, nDays;`, when hints are requested for `ExecFunction("Wells.Level.Depth", {"W-01", Today()})`, `DoProc("Wells.Level.Depth", {...})` and `ExecFunction("Wells.Season", {...})`, then the elements are hinted `sWell:` and `dDay:`, the same, and `sYear:` and `nDays:`; for a category, script or procedure that is not there, a target that names two scripts, a class file's method, a name built by concatenation, and a target with fewer parameters than `minParameterCount`, then only the two outer hints are produced; and when `Level.ssl` is open with the parameters renamed and not saved, then the hints have the new names.
- A18: Given `ssl.inlayHints.dispatcherParameters: false`, when hints are requested, then `DoProc` and `ExecFunction` calls have no `sProcedureName:`, `aArguments:`, `sName:` or `aParameters:`, and keep the hints of the array's elements, and built-in calls keep theirs; a change of the setting sends the refresh request of A16.
- A19: Given a client that announced `workspace.inlayHint.refreshSupport` and was given the hints of a call to `Wells.Level.Depth`, when `Level.ssl` comes into the workspace or has the parameters of `Depth` renamed, then the server sends one `workspace/inlayHint/refresh`; when it changes in another way, then it sends none; and a client that did not announce the capability is never sent one.

## Rationale

SSL calls procedures through `DoProc`/`ExecFunction` with positional array
arguments, so parameter names are otherwise invisible at call sites — hints
recover that signal (b44eaf9). The string/comment exclusion exists because
SQL literals are full of `name(...)` shapes that are not SSL calls
(extension issue #39). The `minParameterCount` default of 2 trades
completeness for noise reduction on trivial one-argument calls — `Len(x):`
hints teach nothing. Unknown callees get nothing rather than a guess (A8)
for the same reason hover returns null when it has no information.

## Known gaps

- The `paramName:` label suffix and right padding live in the server
  handler (handleInlayHint), outside the provider tests' reach; the wire
  format has no direct test.
