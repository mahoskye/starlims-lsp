---
id: diag.datasource_sql_colon_placeholder
title: ":name marker in a SQL data source"
kind: diagnostic
status: active
authority: authoritative
schema_ref: module_structure.data_source_modules.file_types.sql_data_source.body_parameters.syntax
default_severity: error
config:
  - ssl.diagnostics.rules
severity_overridable: true
suppressible: true
spec_options:
  is_data_source_file: true
tests:
  - internal/providers/datasource_colon_placeholder_test.go
history:
  - date: 2026-12-24
    ref: "issue #410"
    note: >-
      New. `:sSection` for a parameter of the header drew no finding,
      where `?sSection?` has datasource_sql_question_placeholder. An error
      by default, so breaking under D16. No file of the production corpus
      writes a parameter this way.
  - date: 2026-12-24
    ref: "follow-up to v0.38.0"
    note: >-
      A marker glued to a keyword a value follows (`LIKE:sSection`), to a
      comment or to `&`, `|`, `^` or `~` is reported too. No corpus file
      gets it.
issues:
  - 410
---

## Behavior

In the body of a SQL-mode data source (DECISIONS.md D15), flags each `:name`
whose name is one of the header's `:PARAMETERS`, in any casing. The range
covers the colon and the name, the message names `@name`, and a preferred
quick fix writes it (feature.code_actions A20). The marker is read with the
SQL lexer. It may be glued to an operator, a comment, `(`, `,` or a keyword
that a value follows and no database takes as a plain name (`LIKE:sSection`,
`THEN:sSection`): `SELECT`, `DISTINCT`, `WHERE`, `HAVING`, `ON`, `BY`, `AND`,
`OR`, `NOT`, `IN`, `LIKE`, `BETWEEN`, `CASE`, `WHEN`, `THEN` and `ELSE`.

It must NOT flag:

- a `:name` that is no parameter of the header: it is the database's own;
- a marker inside a SQL string, a quoted name or a comment, those written
  as `` `name` ``, `$tag$ text $tag$` and `E'text'` included;
- a colon that goes on from what stands right before it: a cast (`a::int`), a
  time or a slice (`12:sA`), a path (`doc:sA`), also into a column whose name
  is a keyword of some database (`date:sA`, `top:sA`, `d.like:sA`);
- a colon after a value, white space between or not: it parts the value
  from the next one (`JSON_OBJECT('k' :sA)`);
- a name that goes on after it, with a dot (`:new.id`, a row's column), a
  `$` or a `#` (`:sA$x`, another name);
- a marker on a builder directive's line, which
  `builder_directive_left_in_sql` speaks of;
- anything in an SSL-mode data source, or in a data source with no header.

## Examples

### Flags

```ssl
:PARAMETERS sSection := "";
SELECT SAMPLE_ID FROM SAMPLES WHERE SECTION_CODE = :sSection
```

### Does not flag

```ssl
:PARAMETERS sSection := "";
SELECT SAMPLE_ID FROM SAMPLES WHERE SECTION_CODE = @sSection AND NOTE <> ':sSection'
```

### Does not flag

```ssl
:PARAMETERS sDay := "";
SELECT SAMPLE_ID, LOGDATE::date FROM SAMPLES WHERE LOGDATE = @sDay AND OWNER = :sOwner
```

## Rationale

The style guide has `@name` as the form of a parameter in a SQL data source
"whatever the database platform" (`datasource_sql_at_name_placeholders`,
authoritative, error): the builder adapts that marker to the database, and
no other. `:name` is what some databases call a bound value, so it reads as
right there, and the parameter it names gets no value. The name must be one
of the header's, since only then is it certain what was meant.
