---
id: diag.redeclare_is_noop
title: Variable re-declared in the same scope
kind: diagnostic
status: active
authority: authoritative
schema_ref: lints.variable_behavior.rules.redeclare_is_noop
default_severity: hint
config:
  - ssl.diagnostics.rules
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-03-28
    ref: "commit be7a174"
    note: >-
      Introduced (checkRedeclaredVariables) in the diagnostics expansion
      that followed the style-guide alignment pass.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0)"
    note: Stable diagnostic code assigned when Code was populated on every diagnostic.
  - date: 2026-10-13
    ref: "issue #269"
    note: >-
      schema_ref corrected to lints.variable_behavior.rules.redeclare_is_noop; the old path stopped resolving
      when the style guide moved these lints under a rules list.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      A list that is missing its `;` ends where unexpected_token reports it
      broken. The rule read on to the next `;` and reported the first name
      of the next statement as declared twice, on its own line.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A name in a default is a use. `:PARAMETERS nLab := 1, nNext := nLab
      + 1;` in a data source reported `nLab` as declared twice; the SSL
      runner's data source builder, built from the compiler's source,
      reads the default as the expression it is.
      Found by an independent checker; the same in v0.35.0.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A parameter named twice in one :PARAMETERS list was said to be ignored;
      the SSL runner binds it to the later argument ([2, 3] for `a, a, b`
      given {1, 2, 3}). The message now says so. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A declaration list no longer ends at a `.T.`, `.F.` or NIL
      default: a name repeated after one gets its hint. Raised by an
      independent checker.
issues: []
---

## Behavior

Flags an identifier in a `:DECLARE` or `:PARAMETERS` statement whose name
(case-insensitive) was already introduced by an earlier `:DECLARE` or
`:PARAMETERS` in the same scope, at the repeated identifier's range, with
the first declaration's line in the message. Scopes are the file's
top-level script body plus one scope per `:PROCEDURE`...`:ENDPROC`;
`:PARAMETERS` names count as declarations, so `:DECLARE`-ing a parameter
again in the same procedure also fires. A name repeated within one
`:PARAMETERS` list is not ignored: it takes the later argument, and the
message says so.

It must NOT flag:

- the first declaration of a name, or distinct names in one `:DECLARE`
  list;
- the same name declared in *different* scopes — two procedures may each
  declare `nCount`, and a procedure may re-use a name declared at script
  level (procedure scopes start empty);
- assignments to an already-declared variable — only identifiers inside
  `:DECLARE`/`:PARAMETERS` statements are examined;
- a name in a default or an initializer (`:PARAMETERS nLab := 1, nNext
  := nLab + 1;` in a data source): from a `:=` to the next comma outside
  brackets the names are uses;
- the statement after a list that is missing its `;` (`:DECLARE nCount,
  nTotal` and then `nCount := 1;`). The list ends where a `,` or `;` was
  due, or at the next keyword; `unexpected_token` reports the missing
  `;` and what follows is not part of the list.

## Examples

### Flags

```ssl
:DECLARE nCount;
:DECLARE nCount;
```

### Flags

```ssl
:PROCEDURE Demo;
:PARAMETERS nCount;
:DECLARE nTotal, nCount;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE First;
:DECLARE nCount;
:ENDPROC;
:PROCEDURE Second;
:DECLARE nCount;
:ENDPROC;
```

### Does not flag

```ssl
:DECLARE nCount;
nCount := 1;
nCount := 2;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE nCount, nTotal
nCount := 1;
nTotal := nCount;
:RETURN nTotal;
:ENDPROC;
```

## Rationale

The schema records `redeclare_is_noop` under `lints.variable_behavior`
(`level: authoritative`): "Re-declaring an existing variable with
:DECLARE is silently ignored — no error, existing value preserved." The
runtime accepts the code and preserves the existing value, so nothing is
broken — but the author probably believed they were getting a fresh
variable. A hint marks the spot without shouting, matching the
silently-ignored runtime semantics. Introduced 2026-03-28 (history).
