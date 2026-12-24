---
id: diag.invalid_sql_param
title: Named SQL parameter matches no declared variable
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: warning
severity_overridable: true
suppressible: true
config:
  - ssl.diagnostics.sqlParams
  - ssl.diagnostics.globals
spec_options:
  check_sql_params: true
tests:
  - internal/providers/providers_test.go
  - internal/providers/sql_param_assignment_test.go
history:
  - date: 2026-02-02
    ref: "commit 0935ab2"
    note: SQL parameter validation introduced.
  - date: 2026-03-28
    ref: "commit be7a174"
    note: >-
      Predefined globals treated as declared; base-name extraction for
      property/array access placeholders.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0), commit d744511"
    note: Stable code invalid_sql_param assigned.
  - date: 2026-07-03
    ref: "include-aware diagnostics PR"
    note: >-
      Names declared by resolved :INCLUDE targets count as declared
      (feature.cross_file_resolution A18-A19), closing the
      included-script false-positive noted in the Rationale.
  - date: 2026-10-13
    ref: "#262 follow-up (strict-profile measurement)"
    note: >-
      Assignment targets count as declared. undeclared_variable already
      read `sName := ...;` as a declaration, so under --strict the two
      rules disagreed about the same name and every ?name? marker for an
      assigned variable was reported. Corpus under --strict: 9,478 ->
      540 findings.
  - date: 2026-10-13
    ref: "issue #255 (catalog audit)"
    note: >-
      Range fixed for multi-line SQL strings: it stayed on the string's
      first line, past its end. Shared helper with udobject_array_in_clause.
  - date: 2026-12-24
    ref: "issue #405"
    note: >-
      The check has a client setting, `ssl.diagnostics.sqlParams`, off by
      default as the check is. Only `--validate --strict` turned it on.
issues: []
---

## Behavior

Opt-in check (`ssl.diagnostics.sqlParams`, default off; `--validate
--strict`): scans every string literal in the file for named SQL
placeholders (`?name?`) and flags one whose base variable name is not
declared. The base name is the placeholder text up to the first `:`, `[`, or
`(` — so `?oUser:ID?` is checked as `oUser`. Reported once per parameter
name per line; the range covers the placeholder including both `?` marks,
on the placeholder's own line when the string spans several lines.

Treated as declared: names from `:DECLARE`/`:PUBLIC`/`:PARAMETERS`
statements, procedure parameters, built-in predefined globals and status
keywords, names configured in `ssl.diagnostics.globals`, and names
declared by the file's resolved `:INCLUDE` targets (the include
declaration closure, `feature.cross_file_resolution` A18-A19), and any
name that is the target of a plain assignment (`sName := ...;`, not a
member assignment `oObj:sName := ...`). An assigned variable exists at run
time, so `?sName?` substitutes it; `undeclared_variable` reads the same
assignment as a declaration, and the two rules must agree.

It must NOT flag:

- positional placeholders (bare `?`);
- placeholders containing function calls (`?Today()?`) — not variables;
- complex expressions that are not simple named placeholders (those belong
  to `complex_sql_placeholder`);
- anything when the check is disabled (the default).

Note the check is purely lexical over string literals: the string does not
need to be passed to a SQL function to be scanned.

## Examples

### Flags

```ssl
:DECLARE sSql;
sSql := "SELECT * FROM samples WHERE id = ?nSampleId?";
```

### Does not flag

```ssl
:DECLARE sSql, nSampleId;
sSql := "SELECT * FROM samples WHERE id = ?nSampleId?";
```

### Does not flag

```ssl
:DECLARE sSql;
sSql := "SELECT * FROM samples WHERE id = ?";
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE aRows;
	sStatus := "A";
	aRows := SQLExecute("SELECT * FROM Orders WHERE Status = ?sStatus?");
	:RETURN aRows;
:ENDPROC;
```

## Rationale

A `?name?` placeholder is substituted with the named variable at runtime;
if no such variable exists the query fails or silently binds nothing, so a
mismatch is warning-worthy but the detection (any string literal, no data
flow) is heuristic enough that error would overclaim. Opt-in per the
noisy-checks policy — endpoint files and included scripts reference
variables the scanner cannot see. History: introduced 0935ab2; be7a174
added the globals/base-name exemptions that the Does-not-flag fences
partially pin.
