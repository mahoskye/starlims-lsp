---
id: diag.nullasblank_value
title: ":NULLASBLANK value other than true or false"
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
      Introduced from the reference's data-sources guide: :NULLASBLANK
      takes the words true or false; an SSL literal such as .F. raises no
      error but is ignored. Zero findings on the production corpus.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      The message says what the builder makes of the value: another word
      is read (as on for y, off otherwise); a value not one word before
      :PARAMETERS is ignored; one left in the SQL is
      builder_directive_left_in_sql's error, as the SSL runner's builder
      does. Raised by an independent checker.
issues: []
---

## Behavior

In a data source, flags the value of a `:NULLASBLANK := value;` directive
when it is anything but the single word `true` or `false` (matched without
regard to case), at warning severity, ranged on the value. The message says
what the builder makes of it (the SSL runner's builder): another single
word is read, as on for `y` and as off for any other (`no`, `0`); a value
that is not one word is not read, and where it stands before the first
`:PARAMETERS`, which the builder drops, null-to-blank stays on.

It must NOT flag `true`, `false`, `TRUE` or `False`; nor, in a SQL data
source, a value that is not one word and stands after the first
`:PARAMETERS` or with none: the builder leaves that line in the SQL, which
is `builder_directive_left_in_sql`'s error.

## Examples

### Flags

```ssl
:NULLASBLANK := .F.;
:PARAMETERS sStatus := "A";
SELECT id FROM item WHERE status = @sStatus
```

### Does not flag

```ssl
:NULLASBLANK := false;
:PARAMETERS sStatus := "A";
SELECT id FROM item WHERE status = @sStatus
```

## Rationale

The builder reads one word: `true` (and `y`) as on, any other word as off.
A value it cannot read — most often the SSL literal `.F.` — raises no
error where the builder drops it, before the `:PARAMETERS`, so
null-to-blank stays on and `NULL` values still come back blank. The code
runs, with behavior the author did not ask for, so the severity is warning.
