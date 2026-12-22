---
id: diag.no_default_statements_in_datasource
title: DEFAULT statement used in a data source file
kind: diagnostic
status: active
authority: authoritative
schema_ref: module_structure.data_source_modules.lint_rules.no_default_statements_in_datasource
default_severity: error
severity_overridable: true
suppressible: true
spec_options:
  is_data_source_file: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-03-30
    ref: "commit f6e78ef"
    note: >-
      Introduced with data source file support (.ds/.ds.txt): data source
      builders rewrite inline :PARAMETERS defaults themselves, so a
      hand-written :DEFAULT never belongs in these files.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; behavior unchanged.
  - date: 2026-08-07
    ref: "issue #147, ssl-style-guide#48"
    note: >-
      Companion rule datasource_default_required removed — the builder
      accepts :PARAMETERS without inline defaults. This rule stays active,
      but whether hand-written :DEFAULT statements are truly an error in
      data source files is an open question on ssl-style-guide#48.
  - date: 2026-10-13
    ref: "issues #263, #269"
    note: >-
      Companion rule datasource_default_required reinstated (data sources
      need an inline default for every script-level parameter). The open
      question on ssl-style-guide#48 is closed: the style guide keeps
      no_default_statements_in_datasource at error, and
      inline_default_outside_datasource now covers the opposite direction
      in ordinary scripts.
  - date: 2026-10-13
    ref: "issue #328"
    note: >-
      Documented: a procedure nested in a data source defaults its
      parameters inline, which neither this rule nor
      datasource_default_required flags; a :DEFAULT there is still
      flagged, the ban covering the whole file.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Corrected #328. The builder rewrites only the data source's first
      :PARAMETERS; a procedure that does not hold it is plain SSL, where
      the SSL runner refuses an inline default ("Expected ;, found :=") and
      runs :DEFAULT. Such a procedure's :DEFAULT is no longer flagged, and
      its inline default is reported by inline_default_outside_datasource.
      A :DEFAULT outside every procedure, or in the procedure that holds
      the data source's :PARAMETERS, is still flagged per the authoritative
      style guide (error severity; helper procedures and later :PARAMETERS
      lists remain plain SSL).
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A script-level `:DEFAULT` is not flagged when the data source's own
      `:PARAMETERS` stands in a helper procedure above it: the script
      level is plain SSL then, the inline form there is
      inline_default_outside_datasource's error, and the SSL runner's
      RunDS runs the `:DEFAULT` form (10 with no argument, 6 with 3).
      Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A :DEFAULT that defaults a name of a later :PARAMETERS in the data
      source's scope is not flagged: that :PARAMETERS is plain SSL, and the
      fix inline_default_outside_datasource asks for led straight to this
      error. The SSL runner's RunDS gives 3 and 7. Raised by an independent
      checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      The data source's own :PARAMETERS is the first written in
      capitals, the only form the builder reads: a helper procedure's
      `:parameters p;` is plain SSL, and its :DEFAULT is not flagged
      (the SSL runner: RunDS gives '6'). Raised by an independent
      checker.
issues: []
---

## Behavior

Data-source-only rule (the file must be detected as a data source — URI
ending in `.ds` or `.ds.txt`; the spec fences run with
`is_data_source_file: true`). Flags every `:DEFAULT` keyword token, in any
casing, in the scope that holds the data source's own `:PARAMETERS` (the
first in the file): the procedure it stands in, or the script level. With
no `:PARAMETERS` in the file, the script level. Each is an error ranged on
the keyword. Data source files
declare parameter defaults inline (`:PARAMETERS p1 := val1, p2 := val2;`);
the server-side builder itself rewrites that form into `:DEFAULT`
statements during preprocessing, so a source-level `:DEFAULT` is always
wrong there.

It must NOT flag:

- the inline `:=` default form inside `:PARAMETERS` — that is the correct
  way to express a default in a data source (a parameter without one is
  reported by the companion rule `datasource_default_required`, not by
  this one);
- a `:PARAMETERS` statement whose parameters carry no defaults at all
  (again `datasource_default_required`'s finding, not this rule's);
- a `:DEFAULT` in a procedure that does not hold the data source's
  `:PARAMETERS` (`:PROCEDURE Widen; :PARAMETERS nWidth; :DEFAULT nWidth,
  4;`). The builder leaves that procedure as plain SSL, where `:DEFAULT`
  is how a parameter is defaulted and an inline `:=` does not compile
  (`inline_default_outside_datasource` reports that form);
- a `:DEFAULT` that defaults a name of a later `:PARAMETERS` in the same
  scope (`:PARAMETERS nA := 1;` then `:PARAMETERS nB;` and `:DEFAULT nB,
  2;`): every `:PARAMETERS` but the first is plain SSL, the form
  `inline_default_outside_datasource` asks for, and the SSL runner's
  `RunDS` runs it (3);
- a `:DEFAULT` at the script level when the data source's `:PARAMETERS`
  stands in a procedure above it (`:PROCEDURE Helper; :PARAMETERS nX :=
  1; ... :ENDPROC;` then `:PARAMETERS nLab; :DEFAULT nLab, 5;`): the
  script level is plain SSL then, and the SSL runner runs it;
- anything in ordinary (non-data-source) SSL files, where `:DEFAULT`
  statements are the normal way to set parameter defaults — the check
  simply does not run outside data source files.

## Examples

### Flags

```ssl
:PARAMETERS sStatus := "A";
:DEFAULT sStatus, "B";
```

### Does not flag

```ssl
:PARAMETERS dtStart := Today(), sStatus := "A";
```

```ssl
:PARAMETERS dtStart, sStatus;
```

```ssl
:PARAMETERS sStatus := "A";
:PROCEDURE Widen;
	:PARAMETERS nWidth;
	:DEFAULT nWidth, 4;
	:RETURN nWidth * 2;
:ENDPROC;
```

## Rationale

The style guide defines this rule verbatim at error level
(data_source_modules.lint_rules.no_default_statements_in_datasource):
data source files are preprocessed by server-side builders that expect
inline `:PARAMETERS` defaults and generate the `:DEFAULT` form themselves,
so a hand-written `:DEFAULT` breaks the data source. The companion rule
`datasource_default_required` makes the inline default mandatory (removed
in issue #147, reinstated in #263/#269), and
`inline_default_outside_datasource` reports the inline form where it does
not belong. The non-data-source
exemption is structural — the check is
only wired into the data-source diagnostic path (f6e78ef) — which is why
no fence can demonstrate it; providers_test.go
(TestGetDiagnostics_DataSource_DefaultStatementFlagged) covers the
positive case with the real option wiring.
