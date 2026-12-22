---
id: diag.code_block_structure
title: Code block literal without a bound variable
kind: diagnostic
status: active
authority: authoritative
schema_ref: expressions.code_block_literals.min_parameters
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-03-28
    ref: "commit be7a174"
    note: >-
      Introduced during the diagnostics expansion; sourced from
      ssl-ebnf-grammar.md, which requires at least one parameter between the
      pipes of a code block literal.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; behavior unchanged.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Raised to error: the reference (special-forms/code-block) states
      `{|| ...}` is a compile-time error. The private corpus has zero
      findings, so no valid document changes. authority corrected to
      authoritative: the style-guide record code_block_structure (level
      authoritative) names this rule in enforced_by, so the guide is not
      silent.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A block that never closes is not judged: it is `unclosed_delimiter`'s
      finding alone. While `{|` was being typed, the block was called a
      `{|| ...}` before its parameter list was written.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A line break between the pipes is white space too: `{|` then `| 1}`
      on the next line, which the SSL runner refuses ("Expected IDENT,
      found |"), was not flagged.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A parameter list that holds only a comment (`{| /* c; | 1}`) passed;
      the SSL runner refuses it ("Expected IDENT, found |"). A comment now
      counts as white space there. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      White space or a comment before the first pipe (`{ || 1}`) hid an empty
      parameter list; the SSL runner refuses it ("Expected IDENT, found |").
      Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A code block whose parameter list has no closing '|' (`{|a}`, `{|a
      + 1}`) is reported: the SSL runner refuses it ("Expected |, found
      }"). Raised by an independent checker.
issues: []
---

## Behavior

Flags a code block literal `{|params| expr}` whose parameter list between
the pipes is empty — `{|| expr}`, including whitespace-only variants such as
`{| | expr}`, a tab or a line break between the pipes. Per the SSL grammar, code blocks
require at least one bound variable, and `{|| expr}` does not compile, so
the finding is an error. The range covers the whole code block token.

It must NOT flag:

- code blocks with at least one bound variable (`{|x| x * 2}`);
- array literals and other brace constructs that the lexer does not tokenize
  as a code block (`{1, 2, 3}`, `{}`) — the check only inspects lexed
  code-block tokens, so ordinary braces never reach it.

## Examples

### Flags

```ssl
:PROCEDURE Demo;
	:DECLARE fnGet;
	fnGet := {|| 42};
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Demo;
	:DECLARE fnGet;
	fnGet := {| | 42};
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Demo;
	:DECLARE fnGet;
	fnGet := {|
	| 42};
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE fnDouble;
	fnDouble := {|x| x * 2};
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE aList;
	aList := {1, 2, 3};
:ENDPROC;
```

## Rationale

The SSL grammar (ssl-ebnf-grammar.md, cited at the be7a174 introduction)
requires a bound variable between the pipes, and the reference
(special-forms/code-block) states that `{|| ...}` is a compile-time
error. The rule shipped at warning while the style guide was silent;
issue #255 raised it to error, the severity for a compile error, after
the private corpus showed zero findings — no document that validated
before fails now. The lexer captures a code block as one token, so the
shape test is exact.
