---
id: diag.invariant_date_columns_quoted
title: "Quoted :INVARIANTDATECOLUMNS column name"
kind: diagnostic
status: active
authority: authoritative
schema_ref: null
default_severity: warning
config:
  - ssl.diagnostics.rules
severity_overridable: true
suppressible: true
spec_options:
  is_data_source_file: true
tests:
  - internal/providers/datasource_header_rules_test.go
history:
  - date: 2026-10-13
    ref: "issue #260"
    note: >-
      Introduced from the reference's data-sources guide: the directive
      takes bare column names; a quoted name keeps its quotes and matches
      no column. Zero findings on the production corpus.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A name in single quotes is an error: the SSL runner's RunDS fails on
      `:INVARIANTDATECOLUMNS := 'a';` ("Expected ,, found a"), where
      double quotes and brackets run. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A name holding a single quote inside double quotes or brackets
      (`"it's"`, `[it's]`) is an error too: RunDS fails on it
      ("Unterminated string"). Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-seventh pass (C14): an :INVARIANTDATECOLUMNS written
      after the SQL, which the builder lifts from anywhere after
      :PARAMETERS, was not read; `'T'` there fails when it runs
      ("Expected ,, found T"). Its quoted names are reported as
      above the SQL.
issues: []
---

## Behavior

In a data source, flags each string-literal column name in an
`:INVARIANTDATECOLUMNS := ...;` directive, at warning severity, ranged on
the string; a name in single quotes, or holding one (`"it's"`), is an
error, as it breaks the code the builder writes and the data source fails
when it runs.

It must NOT flag bare column names (`:INVARIANTDATECOLUMNS := logdate,
releasedate;`).

## Examples

### Flags

```ssl
:INVARIANTDATECOLUMNS := "logdate";
:PARAMETERS sStatus := "A";
SELECT logdate FROM item WHERE status = @sStatus
```

### Does not flag

```ssl
:INVARIANTDATECOLUMNS := logdate, releasedate;
:PARAMETERS sStatus := "A";
SELECT logdate, releasedate FROM item WHERE status = @sStatus
```

## Rationale

The builder keeps the quotes as part of the column name, so a quoted name
matches no column and the date is not treated as invariant. No error is
raised; the behavior silently differs, so the severity is warning. Single
quotes are the exception: the builder writes the names into a string of
its own, which they end (the SSL runner: "Expected ,, found a").
