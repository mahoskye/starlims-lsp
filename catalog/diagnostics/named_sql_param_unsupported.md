---
id: diag.named_sql_param_unsupported
title: Named SQL parameter used with an unsupported SQL function
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-02-02
    ref: "commit 7261172"
    note: Introduced in the gotcha-detection pass (gotcha #7).
  - date: 2026-03-28
    ref: "commit be7a174"
    note: >-
      Placeholder detection moved to the shared SQL placeholder parser
      (ParseSQLPlaceholders), used by all SQL-string diagnostics.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; behavior unchanged.
  - date: 2026-10-13
    ref: "issue #269"
    note: >-
      Severity warning -> error, matching the style guide's
      named_sql_param_unsupported (authoritative, error). The warning was
      justified by coverage (only literal first arguments are read), but
      coverage limits false negatives, not the certainty of a reported
      finding, and severity encodes the kind of finding. A reported
      `?name?` in a positional function fails or mismatches at run time.
      Corpus: 2 findings, both genuine (a positional value array beside a
      named marker; a named marker with no value array).
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A `?name?` inside a single-quoted SQL value of a string that is the
      call's whole argument (`LSearch("SELECT '?x?' AS a")`) was an error,
      where the SSL runner returns "?x?"; it is text now. In a string
      joined to others the quotes may pair otherwise, and the marker is
      read as before. Raised by an independent checker.
  - date: 2026-12-21
    ref: "feature-assurance decision pass"
    note: >-
      Unified `GetSSLDataset` with SQL diagnostics (it takes `@name`
      parameters with parallel name/value arrays, not `SQLExecute`'s
      `?var?` substitution): SQL advisories and injection checks now read
      `GetSSLDataset` queries, and `?var?` in `GetSSLDataset` flags here
      directing the author to `@name` or `SQLExecute`.
issues: []
---

## Behavior

Flags a call to a non-`SQLExecute` SQL function whose first string
argument contains a named `?name?` placeholder. Only `SQLExecute` supports
`?name?` substitution; the positional family — `GetDataSet`, `GetDataSetEx`,
`GetDataSetWithSchemaFromSelect`, `GetDataSetXMLFromSelect`,
`GetNETDataSet`, `GetTables`, `RunSQL`, `LSearch`, `LSelect`, `LSelect1`,
`LSelectC`, `XmlExportSql` — and `GetSSLDataset` (which uses `@name` markers
with parallel name and value arrays) pass `?name?` through to the database
verbatim, where it fails or silently mismatches. Error severity, ranged
on the offending string token, at most one diagnostic per string. Function
name matching is case-insensitive; only the first top-level string argument
of the call is inspected.

It must NOT flag:

- `?name?` text inside a single-quoted SQL value of a string that is the
  call's whole argument (`SELECT '?x?' AS a`, `LIKE '?abc?'`): the
  compiler's SqlParamsSsl matches `('[^']*')|(\?[^\?]+\?)` and keeps a
  quoted value as it is, and the database reads it as text (the SSL
  runner: LSearch gives "?x?"). In a string joined to others the quotes
  may pair with the text joined to it (`"' AND ID = ?nId? AND C = '"`),
  so there the rule reads the marker as before;
- positional `?` placeholders with a value array
  (`RunSQL("... = ?", "CONN", {sValue})`);
- named placeholders in `SQLExecute` calls — that is the supported form;
- a member call such as `oDb:RunSQL(...)`: the object's own method, not
  the built-in (DECISIONS.md D10);
- SQL strings that are not the first string argument of a recognized
  positional SQL function (the rule inspects call sites, not free-standing
  strings).

## Examples

### Flags

```ssl
RunSQL("UPDATE SAMPLES SET STATUS = ?sStatus?", "CONN");
```

### Flags

```ssl
aRows := LSearch("SELECT ID FROM SAMPLES WHERE STATUS = ?sStatus?", "", "", {});
```

### Flags

```ssl
oDs := GetSSLDataset("SELECT ID FROM SAMPLES WHERE STATUS = ?sStatus?", {}, {});
```

### Does not flag

```ssl
oDs := GetSSLDataset("SELECT ID FROM SAMPLES WHERE STATUS = @sStatus", {"sStatus"}, {sStatus});
```

### Does not flag

```ssl
RunSQL("UPDATE SAMPLES SET STATUS = ?", "CONN", {sStatus});
```

### Does not flag

```ssl
aRows := SQLExecute("SELECT ID FROM SAMPLES WHERE STATUS = ?sStatus?");
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE oDb, bOk, sName;
	bOk := oDb:RunSQL("UPDATE T SET A = ?sName?");
:ENDPROC;
```

## Rationale

The style guide's SQL parameters section (support_level: authoritative)
records that only `SQLExecute` supports `?name?` substitution while the
other database functions take positional `?` with parameter arrays; the
function list in `constants.ParameterizedSQLFunctions` mirrors it. Passing
a named placeholder to a positional function fails or binds the wrong
values at run time, so a reported finding is an error. The check reads
only the literal first string argument — dynamically built SQL is
invisible to it — which limits what it finds, not how certain a finding
is. Severity and both boundary cases are pinned in providers_test.go
(TestGetDiagnostics_NamedSQLParamsWithWrongFunction*).
