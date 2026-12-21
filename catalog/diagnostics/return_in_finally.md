---
id: diag.return_in_finally
title: RETURN inside a FINALLY block
kind: diagnostic
status: active
authority: authoritative
schema_ref: lints.compile_errors.rules.return_in_finally
default_severity: error
config:
  - ssl.diagnostics.rules
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-03-21
    ref: "commit cdbfee6"
    note: >-
      Introduced (checkLoopAndFinallyControl) in the style-guide alignment
      pass that added schema-backed rule enforcement.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0)"
    note: Stable diagnostic code assigned when Code was populated on every diagnostic.
  - date: 2026-10-13
    ref: "issue #269"
    note: >-
      schema_ref corrected to lints.compile_errors.rules.return_in_finally; the old path stopped resolving
      when the style guide moved these lints under a rules list.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A :PROCEDURE or :ENDPROC ends a :TRY left open, so the :RETURN of
      the next procedure is no longer flagged. Raised by an independent
      checker.
issues: []
---

## Behavior

Flags every `:RETURN` token that sits lexically inside a `:FINALLY`
region — from the `:FINALLY` keyword up to the matching `:ENDTRY` — of any
enclosing `:TRY` block, mirroring the SSL compiler's rejection. A
`:PROCEDURE` or `:ENDPROC` ends every block left open before it: a block
cannot hold either (the SSL runner: "Unsupported directive"), and
unclosed_block reports the open one, so a `:RETURN` after it is in no
`:FINALLY`. The same holds for `:LOOP`, `:EXITFOR` and `:EXITWHILE`.

It must NOT flag `:RETURN`:

- in the `:TRY` body or in a `:CATCH` handler (`:CATCH` ends the FINALLY
  region of that TRY level);
- after `:ENDTRY`, or in code with no `:TRY` at all — ordinary procedure
  returns never fire this rule.

## Examples

### Flags

```ssl
:TRY;
    x := 1;
:FINALLY;
    :RETURN NIL;
:ENDTRY;
```

### Does not flag

```ssl
:TRY;
    x := 1;
:CATCH;
    :RETURN NIL;
:ENDTRY;
```

### Does not flag

```ssl
:PROCEDURE GetValue;
    :RETURN 1;
:ENDPROC;
```

## Rationale

The schema lists `return_in_finally` under `lints.compile_errors`
(`level: authoritative`): the STARLIMS compiler rejects `:RETURN` inside
`:FINALLY` outright, so the LSP reports it as an error to surface the
compile failure before check-in. Introduced in the 2026-03-21 alignment
pass (history) verbatim from the schema rule, message ":RETURN inside a
:FINALLY block is rejected."
