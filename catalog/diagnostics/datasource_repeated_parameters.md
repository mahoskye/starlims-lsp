---
id: diag.datasource_repeated_parameters
title: Second :PARAMETERS statement in a SQL data source
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: false
spec_options:
  is_data_source_file: true
tests:
  - internal/providers/datasource_header_shapes_test.go
history:
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      New. Of two `:PARAMETERS` statements in a SQL data source the second
      was followed as a declaration: hover called its names parameters,
      references and rename took them for parameters, and only
      `datasource_undeclared_placeholder` said, rightly, that a
      placeholder for one of them has no declaration. Nothing reported the
      statement itself. Tried on the SSL runner's data source builder,
      which is built from the compiler's source and is not STARLIMS
      itself: it reads the first `:PARAMETERS` statement through its `;`
      and leaves the second in the SQL it sends. Found by an independent
      checker.
issues: []
---

## Behavior

SQL-mode data-source rule (the spec fences run with
`is_data_source_file: true`). Flags every `:PARAMETERS` statement of the
header after the first, at the keyword. A data source is built from its
first `:PARAMETERS` statement: a later one declares nothing, and its text
stays in the SQL that is sent to the database, which does not run it. The
message is `A second ':PARAMETERS' statement in a SQL data source. Only
the first is read; this one declares nothing and is sent to the database
as SQL. Put every parameter in the first statement.`

The names of the repeated statement are not parameters to any other
feature either: hover, definition, references and rename find no
declaration in it, and a `@name` that only it names is reported by
`datasource_undeclared_placeholder`.

It must NOT flag:

- the first `:PARAMETERS` statement, wherever it stands among the builder
  directives and however many lines its list runs over;
- a `:PARAMETERS` inside a comment (`/* :PARAMETERS sOld := ""; */`,
  `--:PARAMETERS sOld := "";`), which is no statement;
- anything in an SSL file or an SSL-content data source, where
  `parameters_first` and the SSL rules judge the statement.

The finding stands in the header but is made with the SQL-body checks, so
a suppression comment cannot apply (`suppressible: false`); use the
`ssl.diagnostics.rules` override to silence it.

## Examples

### Flags

```ssl
:PARAMETERS sDay := "";
:PARAMETERS nLab := 1;
select SAMPLEID from SAMPLES where LOGDATE = @sDay
```

### Does not flag

```ssl
:DSN := "LimsDB";
:PARAMETERS sDay := "", nLab := 1;
select SAMPLEID from SAMPLES where LOGDATE = @sDay and LAB = @nLab
```

### Does not flag

```ssl
/* :PARAMETERS sOld := ""; */
:PARAMETERS sDay := "";
select SAMPLEID from SAMPLES where LOGDATE = @sDay
```

## Rationale

The second statement looks like a declaration and is not one, and the
first sign of it is a query that fails in the database with the
statement's own text in it. An error on the keyword says which statement
is not read and where its parameters belong. It is an error and not a
warning because the SQL that is sent cannot run: it starts with
`:PARAMETERS` and holds the `;` that ends it.
