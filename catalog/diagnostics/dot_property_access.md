---
id: diag.dot_property_access
title: Dot notation used for property access
kind: diagnostic
status: active
authority: authoritative
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-02-02
    ref: "commit 7261172"
    note: >-
      Introduced with the gotcha checks (gotcha #8): SSL uses colon
      notation for member access, not dots.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; behavior unchanged.
  - date: 2026-05-01
    ref: "issue #56, commit 967c264"
    note: >-
      False positive fixed: dots inside :INCLUDE module paths (which can be
      deep, e.g. :INCLUDE A.B.C.D;) are path separators, not property access.
  - date: 2026-07-22
    ref: "issue #77"
    note: >-
      No longer runs in SQL-mode data-source documents: `table.column`
      qualified names in plain-SQL .ds files were the reported false
      positive. Suppression happens at the pipeline level
      (feature.diagnostics_pipeline A10-A12), not in this check.
  - date: 2026-08-08
    ref: "issue #149"
    note: >-
      False positive fixed: qualified base names in :INHERIT declarations
      (`:INHERIT Category.ScriptName;`) are required syntax per the schema
      (classes.signature.inherit), not property access. Exempted through
      the terminating `;`, same mechanism as :INCLUDE (issue #56).
  - date: 2026-08-12
    ref: "issue #164"
    note: >-
      No longer reaches :REGION bodies: region payload (HTML/JS/XML/SQL
      templates retrieved via GetRegion()) is captured as one raw token at
      the lexer, suppression shared by every check
      (feature.diagnostics_pipeline A23).
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      A call or subscript result also counts as a receiver
      (`GetObj().Name`, `aRows[1].Name` were only unknown_token
      warnings), and an unquoted ExecFunction/DoProc path is left to
      execfunction_missing_quotes so one defect reports once. The
      :INHERIT rationale is corrected: the qualified form is required.
      authority corrected to authoritative: the style-guide record
      dot_property_access (level authoritative) names this rule in
      enforced_by, so the guide is not silent.
  - date: 2026-10-13
    ref: "issue #255 (diagnostics audit, batch D)"
    note: >-
      Receiver widened: a `.name` after a call's `)` or a subscript's `]`
      (`oObj:Get().Value`, `aRows[1].Value`) is the same mistake and is
      reported here; it used to fall through to unknown_token with a
      generic message.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The fix of `o.Name.Length` changed the first dot only, and the rule then
      reported the second, so Fix All had to run twice. The fix takes both. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      The fix for `NOT.bDone` wrote `NOT:bDone`, which still fails with no
      finding; a bare NOT, AND or OR the file does not declare before the dot
      is the operator, and the fix writes `.NOT. bDone`, which the SSL runner
      runs. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A name with a dot in it that the file declares was reported as
      property access, and Fix All rewrote `:DECLARE x.y; x.y := 5;` to
      `x:y`, which the SSL runner refuses where the original runs. A
      declared dotted name, or a code block's, is not reported now, and
      the fix is not offered when nothing in the file has the name
      before the dot. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A :PROCEDURE name's dot is part of the name, as on :INCLUDE and
      :INHERIT: `:PROCEDURE A.B;` gets no finding (the SSL runner
      compiles it). Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A member call may name a dotted procedure of the class whole:
      `Me:B.X()` was an error, and the SSL runner gives 2. Raised by an
      independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A member written with a dot is a receiver for the next dot, on the
      next line too (`o.p⏎.q`): the second was "Unknown token" and needed
      a second Fix All. `.AND`, `.OR` or `.NOT` with no closing dot before
      an operand is no member: it is unexpected_token's, where
      `object:AND` was advised and its fix wrote a new error. Raised by an
      independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A dotted :CLASS name (`:CLASS T.Kid;`) was reported, where the SSL
      runner runs the class; the statement is exempt now, as :INHERIT's
      is. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-seventh pass (C14): `o:q.r`, a member's member written
      with a dot, got no colon fix, the member taken for a variable
      the file does not have; Fix All left it for a second pass.
  - date: 2026-12-21
    ref: "feature-assurance decision pass"
    note: >-
      Unquoted namespace paths in `RunDS` and `CreateUdObject` (when the
      path stands alone as the first argument and its first segment is not a
      declared/assigned variable) are now exempted alongside `ExecFunction`
      and `DoProc` and handled once by `execfunction_missing_quotes` with a
      quoting quick fix.
issues: []
---

## Behavior

Flags `identifier.identifier` patterns — property access using dot notation,
familiar from other languages but wrong in SSL, which uses colon notation
(`object:property`). Concretely: a `.name` fragment (lexed as an unknown
token starting with `.` followed by identifier characters) whose preceding
significant token can end a receiver: an identifier, or the `)` / `]`
closing a call or subscript (`GetObj().Name`, `aRows[1].Name`, issue
#255). The range covers the `.name` fragment
and the message names the property and the colon replacement.

It must NOT flag:

- colon member access (`oEmail:Subject`);
- dots inside `:INCLUDE` module paths, however deep (`:INCLUDE A.B.C.D;`) —
  the whole statement through its terminating `;` is exempt (issue #56);
- dots inside `:INHERIT` qualified base names
  (`:INHERIT Category.ScriptName;`) — the qualified form is the required
  one (reference keywords/INHERIT), so the whole statement through its
  terminating `;` is exempt (issue #149);
- dots inside a `:CLASS` name (`:CLASS T.Kid;`), the whole statement
  through its `;` (the SSL runner runs the class: its method gives 42);
- any `.Name` segment of an unquoted namespace path in `ExecFunction`,
  `DoProc`, `RunDS`, or `CreateUdObject`
  (`ExecFunction(Module.Proc, ...)`, `RunDS(Orders.GetPending)`,
  `CreateUdObject(Rules.DueRule)`) — `diag.execfunction_missing_quotes`
  reports that defect once with the quoting fix (issue #255; a built-in
  receiver such as `Me`/`Base`/`Request`/`Response` or a declared/assigned
  variable receiver such as `RunDS(oCfg.Query)` /
  `ExecFunction(oCfg.ProcName)` stays with `dot_property_access`);
- dotted logical operators and boolean literals (`.AND.`, `.OR.`, `.T.`,
  `.F.`), which lex as operators, not unknown fragments;
- numeric literals with decimal points;
- a name with a dot in it that the file declares (`:DECLARE x.y;`,
  `:PARAMETERS p.q;`, `:PUBLIC g.h;`) or that a code block takes as a
  parameter (`{|a.b| a.b * 2}`): SSL keeps the dot in the name, and
  `x.y := 5; :RETURN x.y;` runs in the SSL runner where `x:y` fails;
- a leading `.name` with no preceding receiver (`n := .foo;` — that is
  `unknown_token`);
- anything inside a `:REGION` body — region payload is opaque text, never
  lexed as SSL (issue #164, feature.diagnostics_pipeline).

The fix writes the colon only when what stands before the dot is a
variable the file declares or assigns, `Me`, `Request`/`Response` (D4
ambients), or a call or subscript: an assignment `x.y := 5;` with no
variable x sets a variable named `x.y`, which runs, and `x:y` fails
("Variable [x] is undefined!"). The finding stays.

Like every SSL check, it does not run at all in SQL-mode data-source
documents — plain-SQL `.ds` files are suppressed at the pipeline level
(feature.diagnostics_pipeline, issue #77), so `table.column` qualified
names there never reach this check.

## Examples

### Flags

```ssl
:PROCEDURE Demo;
	:DECLARE x, oEmail;
	oEmail := Email{};
	x := oEmail.Subject;
:ENDPROC;
```

### Flags

A call or subscript result is a receiver too.

```ssl
:PROCEDURE Demo;
	:DECLARE x, aRows;
	x := aRows[1].Name;
	x := Today().Year;
:ENDPROC;
```

### Flags

```ssl
:DECLARE oObj, aRows, nTotal;
nTotal := oObj:Get().Value;
nTotal := aRows[1].Value;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE x, oEmail;
	oEmail := Email{};
	x := oEmail:Subject;
:ENDPROC;
```

### Does not flag

The unquoted path is `execfunction_missing_quotes`' finding.

```ssl
:PROCEDURE Demo;
	:DECLARE n;
	n := ExecFunction(Utils.Helper, {1});
:ENDPROC;
```

### Does not flag

```ssl
:INCLUDE Framework.Core.Utils.Strings;
:PROCEDURE Demo;
:ENDPROC;
```

### Does not flag

```ssl
:CLASS RestApiUsers;
:INHERIT RestApi.RestApiBase;
:PROCEDURE GetUsers;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE bOk, a, b;
	:IF a .AND. b;
		bOk := .T.;
	:ENDIF;
:ENDPROC;
```

### Does not flag

```ssl
:PARAMETERS psName;
:REGION Html;
<div onclick="if(a && b[0] != null) frames[0].go();">x.y.z</div>
:ENDREGION;
:RETURN GetRegion("Html");
```

## Rationale

`object.property` is gotcha #8: it parses as garbage at runtime while looking
perfectly natural to most developers, so this is an error (7261172). The rule
leans on the lexer — a dot-fragment only becomes an unknown token when it is
not a valid SSL construct — and its one recorded false positive class,
`:INCLUDE` paths, is permanently pinned by the fence above (issue #56,
967c264).
