---
id: diag.sql_suspect_placeholder
title: Template marker stacked inside a placeholder
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: info
config:
  - ssl.diagnostics.infoDiagnostics
severity_overridable: true
suppressible: true
spec_options:
  include_info_diagnostics: true
tests:
  - internal/providers/providers_test.go
  - internal/providers/fp_audit_v034_test.go
history:
  - date: 2026-08-28
    ref: "issue #220 (formatting-review info-tier proposals)"
    note: >-
      Introduced as part of the info-tier SQL advisory batch: seven
      observations the formatter cannot act on, aimed at the
      assistant/LLM consumers the tier serves.
  - date: 2026-10-13
    ref: "issue #255 (catalog audit)"
    note: >-
      Authority corrected style_only -> tool: no style-guide record or
      schema key covers this rule, so it is an LSP product decision. Behavior
      now states that each concatenated piece is judged alone and that
      literal-splice fragments are skipped.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      A string passed to a method of an object that shares a SQL
      function's name (`oX:RunSQL(...)`) is no longer read as that
      function's SQL.
issues: []
---

## Behavior

Flags a `?…?` placeholder whose interior contains a `<<…>>` template
marker (`?'<<username>>'?`) in the first string argument of a
recognized embedded-SQL call — two substitution layers stacked, whose
combined resolution is unverified. One diagnostic per string; the range
covers the string token.
Each string piece of a concatenated argument is judged on its own. A
piece that opens or closes inside a `'…'` literal continued across
concatenation is a fragment, not a statement, so it is left to
`sql_literal_splice` and skipped here.

It must NOT flag:

- a string passed to a method of an object that shares a SQL function's
  name (`oLog:RunSQL("...")`) — it is not the built-in function (D10);
- anything when the info tier is off — the default (all seven SQL
  advisories are tier-gated);
- plain named placeholders (`?sName?`) — the supported shape;
- quoted-literal placeholders (`?'Y'?`, `?'N/A'?`) — an established
  production idiom (271 corpus uses across 99 files) that evidently
  substitutes; only the template-marker stacking is suspect;
- `<<…>>` text outside placeholders.

## Examples

### Flags

```ssl
SQLExecute("insert into t (who) values (?'<<username>>'?)");
```

### Does not flag

```ssl
SQLExecute("insert into t (flag) values (?'Y'?)");
```

### Does not flag

```ssl
SQLExecute("insert into t (who) values (?sUser?)");
```

## Rationale

Corpus-owner ruling during the #217 fix: `?'<<username>>'?` "appears
to be bad code" — the formatter byte-preserves it (never legitimizes or
rewrites), and pointing at it is this advisory's job. The initial
detection draft flagged all quoted placeholders and the corpus overruled
it: 271 legitimate `?'literal'?` uses. Only the `<<…>>` stacking
remains suspect; zero corpus hits, so the rule is a pure tripwire.
Runtime verification pairs with the issue #210 LIMS-environment
session.
