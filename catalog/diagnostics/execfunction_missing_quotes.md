---
id: diag.execfunction_missing_quotes
title: Unquoted namespace path in ExecFunction/DoProc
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
issues: []
---

## Behavior

Always-on check: flags a call to `ExecFunction` or `DoProc` (matched
case-insensitively) whose **first argument** is a bare dotted namespace path
— an identifier immediately followed by a `.something` fragment — instead of
a quoted string. The reported range spans from the first-argument identifier
through the dotted fragment.

It must NOT flag when:

- the first argument is a quoted string (`ExecFunction("Module.Proc", ...)`)
  — the correct form;
- the first argument is a plain identifier with no dotted fragment after it
  (e.g. a variable holding the path), or a name with a dot in it that the
  file declares (`:DECLARE s.Target;`), which is one variable;
- the dotted path appears in a later argument — only the first argument is
  inspected;
- the identifier is neither `ExecFunction` nor `DoProc`;
- the call is a method of an object with that name
  (`oRunner:DoProc(...)`) — it is not the built-in function (D10).

Note: `dot_property_access` stays silent on that first `.Proc` fragment, so
the defect reports once, here, with the call-specific fix (issue #255).

## Examples

### Flags

```ssl
nResult := ExecFunction(Utils.Helper, {1});
```

### Flags

```ssl
DoProc(Reports.BuildSummary, {});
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
:PARAMETERS oRunner;
oRunner:DoProc(Reports.BuildSummary);
:ENDPROC;
```

## Rationale

Passing an unquoted namespace path is a classic SSL gotcha (commit 7261172,
Gotcha #8): the code does not do what it reads as doing, because dot notation
is not member access in SSL. Severity is error because the call cannot
succeed as written and the fix is mechanical — quote the path.
