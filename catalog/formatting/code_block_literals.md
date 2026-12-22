---
id: fmt.code_block_literals
title: Code-block literal canonical form
kind: formatter
status: active
authority: authoritative
schema_ref: expressions.code_block_literals
config: []
tests:
  - internal/providers/formatting_test.go
  - internal/lexer/lexer_test.go
history:
  - date: 2026-07-23
    ref: "issue #91"
    note: >-
      Normalization introduced. Code blocks lexed as atomic tokens and
      passed through verbatim before this; the schema's canonical
      `{|params| expression}` form (R42) makes the shape authoritative.
  - date: 2026-10-13
    ref: "issue #255 (catalog audit)"
    note: >-
      The lexer counted braces inside string literals in the body: `"{"`
      swallowed the rest of the file (each format appended another ';')
      and `"}"` ended the literal early. String spans are now skipped.
      The body also takes keyword/literal casing, Me/Base receivers and
      built-in call casing; with commaSpacing off its comma spacing is
      left as written; an empty body gains no stray space; and the
      nested-block bail-out asks the lexer instead of searching for "{|".
  - date: 2026-10-13
    ref: "issue #326"
    note: >-
      A subscript in a body stays glued to its array (`{|aRow| aRow[2]}`),
      and a built-in instantiation's `{` to its class name (`Email{}`), as
      in a statement; the body normalizer used to insert a space before
      `[`.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A comment in a body is read as a comment by the lexer: a brace in
      it neither opens nor closes the block. `{|q| /* a } brace; q+1}`
      ended at the comment's brace, so the comment came back as
      `/* a} brace;` and the rest of the body as a statement of its own.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A `.AND.` or `.OR.` written straight after a name or a number is
      kept as written in a body, as in a statement (fmt.operator_spacing):
      SSL reads `x>=10.AND.x<=20` with `10.` as a number, and the SSL
      runner refuses it. The examples that began from such text now have
      a space before the operator.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A parameter list with an empty item (`{|a,| a}`, `{|,| 1}`) or a
      comment lost the comma, and code the runner refuses ("Expected IDENT,
      found |") ran. Such a literal now passes through as written. Raised by an independent checker.
issues: ["#91", "#326"]
---

## Behavior

A code-block literal canonicalizes to the schema's `{|params| expression}`
form (R42): parameters trimmed and separated by comma-space, exactly one
space after the closing `|`, and the body spaced under the configured
operator/comma rules (with `ssl.format.commaSpacing` off, the body's comma
spacing is left as written). The body takes the same canonical forms as
any statement: keyword and literal casing (`.and.` → `.AND.`, `.t.` →
`.T.`, `nil` → `NIL`, `me:` → `Me:`; fmt.keyword_case) and built-in call
casing (fmt.builtin_function_case). String content inside the body is
preserved verbatim (D7), and so is a comment in the body — braces inside a
comment or a string literal neither open nor
close the code block — and unary signs stay glued to their operands. An
empty body is written `{|params|}` (it does not compile, and
`unexpected_token` says so; the formatter still gives it one form).

Normalization is conservative: a literal that cannot be handled safely — a
missing parameter delimiter, a nested code block, or a multi-line body —
passes through byte-for-byte. The canonical shape must never risk the
literal's meaning.

## Examples

### Before

```ssl
fnAdd := {|a,b|a+b};
fnPred := {|x|x>=10 .AND.x<=20};
```

### After

```ssl
fnAdd := {|a, b| a + b};
fnPred := {|x| x >= 10 .AND. x <= 20};
```

### Idempotent

```ssl
fnT := {|x| x * 2};
fnNeg := {|n| -n};
```

The body takes keyword, receiver and built-in casing; braces inside a
string are string content, and the statement after the literal still
formats normally (issue #255):

### Before

```ssl
fnP := {|o|me:IsReady(o).and.o!=nil .and.len(o)>0};
fnBrace := {|s|s+"{"};
aPair := {1,2};
```

### After

```ssl
fnP := {|o| Me:IsReady(o) .AND. o != NIL .AND. Len(o) > 0};
fnBrace := {|s| s + "{"};
aPair := {1, 2};
```

The bail-outs pass through verbatim — a nested code block and a
multi-line body:

### Idempotent

```ssl
fnOuter := {|x|Eval({|y|y+1}, x)};
fnMulti := {|x|x+
1};
```

A subscript in the body stays glued to its array (issue #326):

### Idempotent

```ssl
:DECLARE fnPick;

fnPick := {|aRow| aRow[2]};
```

## Rationale

The schema names one canonical shape (R42), so the formatter may apply it
mechanically (D12). The atomic-token passthrough predated any decision —
the conformance review (issue #91) surfaced it as an undocumented gap and
the normalize-per-schema option was chosen. The conservative bail-outs
exist because a code block is executable data: a normalization that could
change what `Eval` sees is worse than no normalization.
