---
id: diag.unclosed_delimiter
title: Opening delimiter never closed
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-01-10
    ref: "commit 442fa69 (initial commit)"
    note: >-
      checkUnmatchedDelimiters shipped in the initial commit: stack-based
      matching of () [] {} with three outcomes (unmatched, mismatched,
      unclosed).
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; behavior unchanged.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Catalog audit: one mistake, one finding. A closer that does not
      match the innermost opener now resolves three ways — a matching
      opener deeper in the stack reports the openers above it as
      unclosed_delimiter and resumes there (`Len(aV[1);`, missing `]`); a
      closer with no matching opener anywhere that is followed by the
      innermost opener's own closer is a stray extra, unmatched_delimiter
      with nothing popped (`{a, b}});`); otherwise it is a crossed pair,
      mismatched_delimiter, and the opener is popped (`(1 + 2];`). Each of
      the first two used to produce two errors.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A code block whose braces never balance is reported on its `{`.
      It was the known gap of this entry: the lexer reads such a block to
      the end of the file, and `fn := {|q| q + 1;` with a whole script
      after it validated clean. The lexer now marks the block, and its
      reader has been string-aware since issue #255. It is the one
      finding for that cause: the openers and block keywords whose
      closers the block holds are not reported with it. The reader
      takes a comment in a block as text too, so a brace in one neither
      opens nor closes anything; `{|q| /* a { brace; q + 1}` would
      otherwise have been called unclosed, and it runs.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A `;` inside an open bracket (`Max(a; 2)`, `{a; b}`) got no finding,
      since the closer after it matched; the SSL runner refuses it ("Expected
      ,, found ;"). A `;` now ends the brackets open in its statement, which
      are reported, and the closers written after it for them are taken as
      theirs, so one mistake is one finding. Raised by an independent checker.
issues: []
---

## Behavior

Flags an opening `(`, `[`, or `{` that is never closed — one diagnostic
per unclosed opener, with the range on the opener itself (where the fix
belongs), not at end-of-file. Two paths emit it:

- **End of file**: every opener still open when the file ends.
- **A code block that never closes**: the `{` of a code-block literal
  whose braces do not balance before the file ends. The lexer reads the
  rest of the file as the block's body, so this is the only finding for
  that text; the message says so. It is the only finding for the cause
  too: an opener or a block keyword (`:PROCEDURE`, `:IF`) that stands
  open before the block has its closer inside it and is not reported,
  and `code_block_structure` does not judge a parameter list that is
  still being typed. A brace in a string or in a comment (`/* ... ;`)
  inside a block is text and does not count; a comment with no `;` is
  not one. A comment that runs over the block's `}` to a `;` after it
  does leave the block open, as it does in STARLIMS.
- **Recovery**: when a closer does not match the innermost opener but does
  match one deeper in the stack, every opener above the match is reported
  and matching resumes at the match — so `Len(aV[1);` reports the `[`
  missing its `]` once, and the `(` pairs with its `)`. This mirrors the
  block scanner's recovery (`unclosed_block`).

Always runs; per-rule severity/off is available through
`ssl.diagnostics.rules`.

It must NOT flag:

- balanced delimiters, including nested and mixed kinds;
- a stray closer — that is `unmatched_delimiter`;
- a wrong-kind closer with no matching opener deeper in the stack — that
  is `mismatched_delimiter`, and the opener it consumed is popped rather
  than reported again here;
- code-block literals (`{|x| ...}`) — the lexer consumes a balanced code
  block as a single token, so its braces never reach the matcher; the
  delimiters inside its body are matched on their own
  (feature.diagnostics_pipeline A39). Array literals (`{1, 2}`) do lex as
  brace punctuation and are matched.

## Examples

### Flags

```ssl
nResult := Len(("hello");
```

### Flags

```ssl
:DECLARE aV, n;
n := Len(aV[1);
```

### Flags

```ssl
:DECLARE fnNext, nCount;
fnNext := {|n| n + 1;
nCount := 2;
```

### Does not flag

```ssl
nResult := Len(("hello"));
```

### Does not flag

```ssl
:DECLARE s;
/* an opener ( in a comment;
s := "an opener ( in a string";
```

### Does not flag

```ssl
:DECLARE aValues;
aValues := {1, 2, 3};
```

## Rationale

An opener that never closes corrupts everything that parses after it, so
this is an error. Reporting on the opener rather than end-of-file is the
core UX decision: the cursor lands where the missing closer belongs. The
first fence (from `TestGetDiagnostics_UnmatchedParens`) shows exactly one
finding for `Len(("hello");` — the inner pair matches, only the leftover
opener is reported. The recovery fence (issue #255) is the same principle
from the other side: a missing inner closer used to be reported as a
mismatch on the outer closer plus the outer opener left unclosed.
