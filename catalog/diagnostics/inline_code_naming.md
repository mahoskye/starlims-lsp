---
id: diag.inline_code_naming
title: ":BEGININLINECODE requires a name"
kind: diagnostic
status: active
authority: authoritative
schema_ref: blocks.inline_code
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-03-21
    ref: "commit cdbfee6 (v0.3.0)"
    note: >-
      Introduced during full alignment with ssl-style-guide, which requires
      inline-code blocks to be named with a bare or quoted identifier
      (schema keywords.inline_code.identifier_required).
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0), commit d744511"
    note: Stable code inline_code_naming assigned.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Rationale cited a schema path that does not exist
      (keywords.inline_code); the requirement lives at
      blocks.inline_code.identifier_required, now the schema_ref.
      authority set to authoritative (reference
      keywords/BEGININLINECODE: the block name is required).
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fiftieth pass (C17): a comment before the name was skipped and
      the head taken as named; the comment takes the head's `;` and
      the SSL runner makes no inline code (GetInlineCode gives "").
      It is unexpected_token's finding now.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fifty-first pass (C18): an empty quoted name (`""`) and a name
      in brackets make no inline code (the SSL runner) and are
      flagged; a word after the name is unexpected_token's.
issues: []
---

## Behavior

Always-on check: flags a `:BEGININLINECODE` keyword whose next significant
token is not a name, in two forms:

- **Missing name** (range on the keyword): the next significant token is
  `;` or the file ends — the block has no name at all.
- **Wrong token type** (range on the offending token): the next significant
  token is neither an identifier nor a string in double or single quotes
  (e.g. a number, or `[R]`).
- **Empty name** (range on the string): `""` or `''`, which the compiler
  does not take: no inline code is made (the SSL runner).

Whitespace between the keyword and the name is skipped. A comment
there runs to its first `;` and takes the head's: no inline code is
made, and unexpected_token reports it.

It must NOT flag when the block is named with a bare identifier
(`:BEGININLINECODE MyBlock;`) or a quoted string
(`:BEGININLINECODE "MyBlock";`) — the two forms the style guide allows.

## Examples

### Flags

```ssl
:BEGININLINECODE;
:ENDINLINECODE;
```

### Flags

```ssl
:BEGININLINECODE 123;
:ENDINLINECODE;
```

### Does not flag

```ssl
:BEGININLINECODE MyBlock;
:ENDINLINECODE;
```

### Does not flag

```ssl
:BEGININLINECODE "MyBlock";
:ENDINLINECODE;
```

## Rationale

The style guide schema marks the name as required
(`blocks.inline_code.identifier_required: true`, forms `bare_identifier`
and `quoted_identifier`, the entry's `schema_ref`), and the reference
(keywords/BEGININLINECODE) states the block name is required; an unnamed
block is invalid, not merely unstyled, hence error severity. Introduced in cdbfee6 with the style-guide alignment pass.
