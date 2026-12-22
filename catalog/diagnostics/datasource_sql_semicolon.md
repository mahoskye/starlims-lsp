---
id: diag.datasource_sql_semicolon
title: Bare statement separator in a SQL data-source body
kind: diagnostic
status: active
authority: authoritative
schema_ref: module_structure.data_source_modules.file_types.sql_data_source.comments
default_severity: error
severity_overridable: true
suppressible: false
spec_options:
  is_data_source_file: true
tests:
  - internal/providers/sql_mode_test.go
history:
  - date: 2026-08-08
    ref: "issue #154, ssl-style-guide#50"
    note: >-
      Introduced with the SQL data-source semicolon work: the schema
      settles that semicolons inside SQL comments and quoted literals are
      content (never diagnostics), but stays silent on `;` statement
      separators in the body — the data source runs as a single SQL
      command, so a bare `;` is at best platform-dependent and gets an
      advisory warning rather than an authoritative error.
  - date: 2026-09-21
    ref: "issue #249"
    note: >-
      Raised from warning to error and reclassified from advisory to
      authoritative. STARLIMS rejects the document outright with
      "Invalid SQL statement: remove any misplaced semicolons(;)" —
      confirmed against a live server — so the previous "may fail on
      some database platforms" hedge understated it. Also extended to
      stray separators in the header region, which the mask had hidden;
      the test is a separator with no statement before it, rather than
      the `*/;` spelling specifically.
  - date: 2026-10-13
    ref: "issue #269"
    note: >-
      schema_ref corrected to module_structure.data_source_modules.file_types.sql_data_source.comments; the old path stopped resolving
      when the style guide moved these lints under a rules list.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Rationale rewritten to match the Behavior (error: STARLIMS refuses
      the document), replacing a stale advisory-warning paragraph.
      Fences carry inline :PARAMETERS defaults, which a data source
      requires.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      The `;` of a builder directive after the SQL, which the builder
      takes out with it, is not flagged. Raised by an independent
      checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      In a SQL data source with no header, the `;` of a directive after
      the SQL, which the builder takes out, is not flagged either; nor
      is that of a directive flagged as left in the SQL. Raised by an
      independent checker.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-eighth pass (C15): the `;` of a left directive on a
      later line (`:DSN := a b⏎;`) was reported too; it is the
      directive's.
issues: ["ssl-style-guide#50"]
---

## Behavior

SQL-mode data-source rule (the file must be a data source — URI ending in
`.ds` / `.ds.txt`, or `--ds` on the CLI — whose content classifies as SQL
mode; the spec fences run with `is_data_source_file: true`). Reports
every `;` that the SQL lexer sees as punctuation in the SQL body:
outside comments, outside quoted string literals, and — in the hybrid
header-then-SQL shape — past the directive header, whose own `;`
terminators belong to the header statements and never flag.

It also reports a stray `;` in the header region, which the body scan
does not reach: the split masks the header's comments and consumes the
`;` closing a `*/;` banner so the directive scan can proceed
(feature.diagnostics_pipeline A24). Masking is a parsing convenience,
not a verdict that what was masked is harmless, so the unmasked region
is checked separately.

The test there is emptiness, not a spelling: a `;` with no statement in
front of it is stray. A directive's own terminator has content before it
and never flags. That covers every shape the `*/;` pattern would miss —
`*/` with the `;` on the next line, a `;` after a `--` banner, and a
doubled `;;` between directives. A stray `;` is also scanned past rather
than ending the header, since ending it there dropped the directives
into the body and misclassified the document as SSL.

Error severity. The body runs as a single SQL command and STARLIMS
refuses a document containing a stray separator, reporting
`Invalid SQL statement: remove any misplaced semicolons(;)`.

The `*/;` spelling is near-universal in **SSL-mode** data sources (85%
of one production corpus), where the `;` genuinely is the SSL comment
terminator and nothing is wrong. It is correspondingly rare in SQL-mode
documents (2%), which is what a rule that breaks the server at runtime
looks like in a corpus. Mode is therefore load-bearing: this rule never
runs outside SQL mode.

It must NOT flag:

- semicolons inside single-quoted SQL string literals
  (`'all;msoffice->pdf'`) — string content, per the schema's
  sql_data_source comment/literal semantics;
- semicolons inside `--` line comments or `/* ... */` block comments —
  comment content;
- the `;` terminating builder directives or `:PARAMETERS` in the header;
- anything in SSL files or SSL-content data sources — the check runs only
  on SQL-mode bodies.

Suppression comments cannot apply (`@ssl-disable` is an SSL comment form;
a SQL body has no SSL tokens), hence `suppressible: false`; use the
`ssl.diagnostics.rules` severity override (`"datasource_sql_semicolon":
"off"`) to silence it.

## Examples

### Flags

```ssl
update ESIGTYPES set STATUS = 'A';
update ESIGTYPES set STATUS = 'B' where ORIGREC = 2
```

### Does not flag

```ssl
update DOCTYPESCONVERSION
set FORMAT = 'all;msoffice->pdf'
where ORIGREC = 1
```

```ssl
/* examples: 'all;msoffice->pdf' and 'doc->pdf'; keep in sync */
select DOCTYPE from DOCTYPESCONVERSION
where FORMAT = 'all;msoffice->pdf' -- default is 'all;msoffice->pdf'; keep
```

```ssl
:DSN := "LimsDB";
:PARAMETERS pDocType := "";

select DOCTYPE from DOCTYPESCONVERSION where DOCTYPE = @pDocType
```

## Rationale

The style-guide schema
(module_structure.data_source_modules.sql_data_source.comments, section
level authoritative) settles that SQL data sources use SQL comment syntax
and that semicolons inside comments and quoted literals are content with
no syntactic significance — those cases must be silent, where they
previously drove the whole file into SSL parsing and produced token
errors (issue #154). A bare `;` between statements is the other half:
the body runs as a single SQL command and STARLIMS refuses a document
containing a stray separator (`Invalid SQL statement: remove any
misplaced semicolons(;)`; style-guide record datasource_sql_semicolon,
authoritative, error). A runtime refusal is an error, which is why the
rule reports at error severity. Mode detection is what keeps it precise:
the `*/;` banner closer that is correct in an SSL-mode data source is
never judged here.
