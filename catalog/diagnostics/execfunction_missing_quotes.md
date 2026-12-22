---
id: diag.execfunction_missing_quotes
title: Unquoted namespace path in ExecFunction/DoProc/RunDS/CreateUdObject
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
  - internal/providers/fp_audit_v034_test.go
history:
  - date: 2026-02-02
    ref: "commit 7261172"
    note: >-
      Introduced with the SSL gotcha checks (Gotcha #8, dot notation):
      ExecFunction(Module.Proc, ...) silently misbehaves because the
      namespace path must be a quoted string.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0), commit d744511"
    note: Stable code execfunction_missing_quotes assigned.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      dot_property_access no longer also reports the first `.Name`
      fragment of an unquoted dispatch path; this rule's fix-it message
      is the one finding.
  - date: 2026-10-13
    ref: "issue #328"
    note: >-
      The range spans the whole unquoted path, through its last segment
      (`Billing.Tax.Rate`); it stopped after the first `.segment.` token.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      A method of an object that shares the built-in's name
      (`oX:Name(...)`) is no longer read as the built-in.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A variable whose declared name has a dot in it (`:DECLARE
      s.Target;`) is no unquoted path: `ExecFunction(s.Target, {3})` runs
      the script it holds (the SSL runner: 6), and quoting it would call a
      script named s.Target. Raised by an independent checker.
  - date: 2026-12-21
    ref: "feature-assurance decision pass"
    note: >-
      Extended to unquoted namespace paths in `RunDS` and `CreateUdObject`
      calls when the path stands alone as the first argument and its first
      segment is not a declared or assigned variable in the file (so
      `RunDS(Orders.GetOrders)` and `CreateUdObject(Rules.DueRule)` report
      here instead of `dot_property_access`, while `RunDS(oCfg.Query)` on a
      declared/assigned `oCfg` stays `dot_property_access`). Added a
      preferred quick fix in `feature.code_actions` that quotes the path.
issues: []
---

## Behavior

Always-on check: flags a call to `ExecFunction`, `DoProc`, `RunDS`, or
`CreateUdObject` (matched case-insensitively) whose **first argument** is a
bare dotted namespace path — an identifier immediately followed by a
`.something` fragment — instead of a quoted string. The reported range spans
from the first-argument identifier through the final dotted segment.

For all four calls, the first segment must not be a built-in receiver
(`Me`, `Base`, `Request`, `Response`) or a declared or assigned variable in
the file (including code-block parameters) — so a property typo on an object
receiver (`RunDS(Me.sDs)`, `RunDS(Request.DsName)`,
`ExecFunction(oCfg.ProcName)`) stays `dot_property_access` rather than being
quoted as a literal path. Every `.segment` must be a valid non-empty
identifier (trailing `.` and `..` remain `unknown_token`), and for `RunDS`
and `CreateUdObject` the path must stand alone as the first argument
(followed by `,` or `)`), so method calls like `RunDS(oObj.GetQuery())` also
stay `dot_property_access`.

It must NOT flag when:

- the first argument is a quoted string (`ExecFunction("Module.Proc", ...)`)
  — the correct form;
- the first argument is a plain identifier with no dotted fragment after it
  (e.g. a variable holding the path), or a name with a dot in it that the
  file declares (`:DECLARE s.Target;`), which is one variable;
- the first segment names a built-in receiver (`Me`, `Base`, `Request`,
  `Response`) or a declared or assigned variable in the file or enclosing
  code block (`:DECLARE oCfg; ExecFunction(oCfg.ProcName);`,
  `RunDS(Me.sDs)`), or (for `RunDS`/`CreateUdObject`) is followed by a
  call/expression (`RunDS(oObj.GetQuery())`);
- the dotted path is malformed with a bare trailing `.` or `..`
  (`RunDS(Orders.)`, `RunDS(Orders..GetPending)`);
- the dotted path appears in a later argument — only the first argument is
  inspected;
- the identifier is none of `ExecFunction`, `DoProc`, `RunDS`, or
  `CreateUdObject`;
- the call is a method of an object with that name
  (`oRunner:DoProc(...)`) — it is not the built-in function (D10).

Note: `dot_property_access` stays silent on every segment of an unquoted
path reported here, so the defect reports once with the quoting quick fix
(issue #255, feature.code_actions).

## Examples

### Flags

```ssl
nResult := ExecFunction(Utils.Helper, {1});
```

### Flags

```ssl
DoProc(Reports.BuildSummary, {});
```

### Flags

```ssl
aRows := RunDS(Orders.GetPending, {1});
```

### Flags

```ssl
oRule := CreateUdObject(Rules.DueRule);
```

### Does not flag

```ssl
nResult := ExecFunction("Utils.Helper", {1});
```

### Does not flag

```ssl
:DECLARE sPath;
sPath := "Utils.Helper";
nResult := ExecFunction(sPath, {1});
```

### Does not flag

```ssl
:PROCEDURE Demo;
:PARAMETERS oCfg;
:DECLARE aRows;
aRows := RunDS(oCfg.QueryName);
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:PARAMETERS oRunner;
oRunner:DoProc(Reports.BuildSummary);
:ENDPROC;
```

## Rationale

Passing an unquoted namespace path is a classic SSL gotcha (commit 7261172,
Gotcha #8): the code does not do what it reads as doing, because dot notation
is not member access in SSL. Severity is error because the call cannot
succeed as written and the fix is mechanical — quote the path.
