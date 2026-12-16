---
id: diag.empty_optional_param_array
title: Trailing empty array passed for an optional parameter
kind: diagnostic
status: active
authority: style_only
schema_ref: lints.parameter_skipping_style.trailing_params
default_severity: info
config:
  - ssl.diagnostics.infoDiagnostics
severity_overridable: true
suppressible: true
spec_options:
  include_info_diagnostics: true
tests:
  - internal/providers/providers_test.go
  - internal/providers/fp_audit_v034_test.go
history:
  - date: 2026-03-21
    ref: "commit cdbfee6"
    note: >-
      Introduced during full alignment with ssl-style-guide: the guide
      recommends omitting trailing optional array arguments entirely rather
      than passing '{}'.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; behavior unchanged.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      authority corrected to style_only: the style-guide record
      empty_optional_param_array (level style_only) names this rule in
      enforced_by, so the guide is not silent.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      A method of an object that shares the built-in's name
      (`oX:Name(...)`) is no longer read as the built-in.
issues: []
---

## Behavior

Flags a literal empty array `{}` passed as the second argument of a
`DoProc`, `ExecFunction`, or `GetDataSet` call (case-insensitive function
match) when it is also the last argument provided. The style guide
recommends omitting the trailing optional array instead. The range covers
the `{}` literal. Whitespace or comments inside the braces still count as
empty; anything else does not.

It must NOT flag:

- calls that omit the array entirely (`DoProc("Name")`);
- a non-empty array argument (`DoProc("Name", {1})`);
- an empty array followed by further arguments — `{}` is then a positional
  placeholder that cannot be omitted;
- `{}` passed to functions other than the three targets, or in other
  argument positions;
- a method of an object with one of those names
  (`oRunner:DoProc("Name", {})`) — it is not the built-in function (D10).

## Examples

### Flags

```ssl
:PROCEDURE Main;
	:DECLARE result;
	result := DoProc("MyHelper", {});
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Main;
	:DECLARE result;
	result := DoProc("MyHelper", {1, 2});
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Main;
	:DECLARE result;
	result := DoProc("MyHelper");
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Main;
	:DECLARE result;
	result := ExecFunction("Mod.Proc", {}, .T.);
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Main;
	:PARAMETERS oRunner;
	oRunner:DoProc("MyHelper", {});
:ENDPROC;
```

## Rationale

Passing `{}` for a trailing optional parameter is harmless noise — the call
works — so this sits at info severity as a pure style nudge (cdbfee6). The
last-argument guard is the rule's precision core: when later arguments
exist, `{}` is load-bearing as a positional placeholder and removing it
would change the call, so the rule stays silent.
