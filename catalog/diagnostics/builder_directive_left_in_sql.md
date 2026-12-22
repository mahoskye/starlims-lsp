---
id: diag.builder_directive_left_in_sql
title: Builder directive the data source builder leaves in the SQL
kind: diagnostic
status: active
authority: authoritative
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
spec_options:
  is_data_source_file: true
tests:
  - internal/providers/fourth_pass_mends_test.go
history:
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      Introduced: the builder takes `:DSN`, `:TABLENAME` and
      `:NULLASBLANK` out of a SQL data source only when the value is one
      word, and a line it leaves goes to the database with the SQL (the
      SSL runner: `near ":NULLASBLANK": syntax error`). Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A second directive of a name, a directive with no `:=` or no
      value, and `:INVARIANTDATECOLUMNS` are judged as the builder lifts
      them; a one-word value with a letter outside ASCII is lifted. Each
      shape compared with the SSL runner's builder. Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      After the SQL and with no header, the file is read as the builder
      reads it: a directive in a SQL comment or string is not flagged,
      and one with no `;` or not in capitals is; `: =` is read as no
      `:=`. Each shape run with RunDS in the SSL runner, and 1,440
      generated files agree with it. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A directive's value before the first :PARAMETERS drew SSL rules
      (dot_property_access for `dbo.T`, bare_logical_operator,
      glued_logical_operator, unknown_token), though the builder drops the
      line (the SSL runner: [[1]]); no SSL rule speaks of a directive's
      value now. Raised by an independent checker.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-eighth pass (C15): a directive with a space after its
      colon (`: DSN := DATABASE;`), which the builder leaves in the
      SQL, got no finding, and made the file read as SSL.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-ninth pass (C16): each directive was looked for in the
      SQL as written, not in what the builder left after taking
      those before it, so `:INVARIANTDATECOLUMNS := DUEDATE` before
      `:DSN := DATABASE;`, whose `;` DSN takes, was clean and RunDS
      failed (`near ":INVARIANTDATECOLUMNS"`).
issues: []
---

## Behavior

In a SQL data source, flags a `:DSN`, `:TABLENAME`, `:NULLASBLANK` or
`:INVARIANTDATECOLUMNS` directive that the data source builder does not
take out of the SQL, at error severity. For each name the builder takes
out the first `:NAME := value;` whose value is one word of letters,
digits and `_`, in any script (`:INVARIANTDATECOLUMNS` takes any text up
to its `;`), and every copy of it written the same; a comment inside is
taken out first. It drops everything before the first `:PARAMETERS`, so
a directive written there is ignored, not sent. Any other goes to the
database with the SQL, and the data source fails:

- a value that is not one word, ranged on the value;
- a directive with no `:=` (`:TABLENAME = item;`) or no value
  (`:DSN := ;`), ranged on the directive;
- a second directive of a name, not written as the first, ranged on its
  keyword.

A header directive with no `;` is left to `missing_semicolon`. After the
SQL, and in a file with no header, the file is read as the builder reads
it: it takes out the SQL comments (`--` to the line's end, `/* */` but not
`/*+ */`), then the first `:NAME := value;` of each name, from anywhere,
a SQL string included, and every copy of it. A directive left after that
outside a string and a comment is flagged on its name: one with no `;`,
one in other case than capitals (`:dsn`), one that is not the first. The
file stays a SQL data source, and a `;` the builder takes out, or that a
flagged directive holds, is no misplaced semicolon.

No SSL rule reports on the value as well, in the header before
`:PARAMETERS` as after it: it is SQL text, not an SSL expression
(`dbo.ORDERS` gets no `dot_property_access`, `a and b` no
`bare_logical_operator`; the SSL runner: [[1]]). The data source's own
rules, a lost `;` and an unclosed string still speak of it.

It must NOT flag:

- a one-word value (`:DSN := DATABASE;`, `:NULLASBLANK := false;`,
  `:TABLENAME := itemé;`);
- a second directive written the same as the first;
- a directive before the first `:PARAMETERS`, which the builder drops
  (`nullasblank_value` says what that means for `:NULLASBLANK`);
- an SSL data source, whose builder reads no directives.

## Examples

### Flags

```ssl
:NULLASBLANK := .F.;
SELECT id FROM item
```

```ssl
:PARAMETERS nA := 1;
:DSN := DATABASE;
:DSN := DICTIONARY;
SELECT id FROM item WHERE id = @nA
```

### Does not flag

```ssl
:NULLASBLANK := false;
SELECT id FROM item
```

```ssl
:DSN := DATABASE;
:DSN := DICTIONARY;
:PARAMETERS nA := 1;
SELECT id FROM item WHERE id = @nA
```

## Rationale

The line reaches the database as SQL, which cannot read it: the SSL
runner gives `SQLite error: near ":NULLASBLANK": syntax error` for
`:NULLASBLANK := .F.;` and the same for `:DSN := my-db;`, for a second
`:DSN` after the `:PARAMETERS`, and for `:TABLENAME = item;`. The value looks
like a setting the builder applies, so nothing else tells the author why
the data source fails.
