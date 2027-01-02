---
id: diag.datasource_sql_unclosed_comment
title: "Comment closed with ';' above the SQL of a data source"
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
config:
  - ssl.diagnostics.rules
severity_overridable: true
suppressible: false
spec_options:
  is_data_source_file: true
tests:
  - internal/providers/datasource_unclosed_comment_test.go
history:
  - date: 2027-01-01
    ref: "issue #421"
    note: >-
      Introduced. A SQL data source under a banner closed with `;`, with
      no header line, was read as SSL: one finding on the banner and four
      on the SQL, none of which named the cause. No data source of the
      production corpus has the shape.
  - date: 2027-01-01
    ref: "maintainer's question after v0.40.0"
    note: >-
      The SQL below the banner is checked too. The banner was the one
      finding, so a `select * from t;` under it did not say that its own
      `;` is refused, and closing the banner brought the next error. Each
      comment closed with `;` is reported, not the first alone.
issues: []
---

## Behavior

A SQL comment ends at `*/`. In a SQL data source with no header (no
builder directive and no `:PARAMETERS`), the comments above the SQL are
sent to the database with it, so a banner closed the SSL way, with a `;`,
is never closed: the SQL below it is part of the comment and the query
fails.

Flags, at error severity, each comment above the SQL of a data source that
is closed with `;` when:

- no `*/` stands anywhere after it;
- a SQL statement follows it: `SELECT`, `WITH`, `INSERT`, `UPDATE`,
  `DELETE`, `MERGE`, `EXEC` or `EXECUTE`, in any letter case, with only
  more such comments, `--` lines and blank lines between;
- nothing in the document makes it an SSL data source
  (feature.diagnostics_pipeline A22).

The range is the comment, with its `;`. The SQL below is checked as it will
be read once the comment is closed, so what is wrong there is reported with
it: a `;` after the statement (`datasource_sql_semicolon`), an undeclared
`@name`, and the other rules of a SQL body. No SSL rule reads it.

It must NOT flag:

- a comment closed with `*/`; one closed with `*/;` has a stray `;`, which
  is `datasource_sql_semicolon`'s;
- a banner closed with `;` above a builder directive or `:PARAMETERS`;
- a comment with a `*/` further down: it is closed there, and what it was
  meant to hold cannot be told from the text;
- an SSL data source, where `;` is what ends a comment;
- a data source that holds only a comment, or a comment with no end at
  all: nothing in it says SQL (`comment_termination` reports the latter).

A SQL body has no SSL comments to suppress with, hence `suppressible:
false`; use the `ssl.diagnostics.rules` severity override.

## Examples

### Flags

```ssl
/* Readings;
SELECT R.WELL, R.DEPTH
FROM READINGS R
WHERE R.DEPTH > 10
```

### Does not flag

```ssl
/* Readings */
SELECT R.WELL, R.DEPTH
FROM READINGS R
WHERE R.DEPTH > 10
```

### Does not flag

```ssl
/* Readings;
:PARAMETERS nDepth := 10;
SELECT R.WELL FROM READINGS R WHERE R.DEPTH > @nDepth
```

### Does not flag

```ssl
/* Readings;
:DECLARE aRows;
aRows := SQLExecute("SELECT WELL FROM READINGS");
:RETURN aRows;
```

### Does not flag

A statement alone is a complete data source.

```ssl
SELECT * FROM READINGS
```

## Rationale

The author writes SSL all day, where `;` ends a comment, and the same
banner is right in an SSL data source. Read as SSL, the file had a finding
on every `table.column` and none on the banner that said what was wrong.

Error, because the query cannot run: a local run of the data source
builder takes closed comments out and leaves this one in the SQL it sends,
its `;` with it. STARLIMS refuses a `;` left in the SQL (`Invalid SQL
statement: remove any misplaced semicolons(;)`), and databases refuse a
comment that is not closed. The banner itself was not tried on a live
STARLIMS server.

The other errors are reported in the same pass because they are the
author's next ones. `;` at the end of the SQL comes from the same habit as
the `;` on the banner, and a file with both used to need two rounds.
