---
id: diag.comment_swallows_code
title: Comment runs past its '*/' and swallows the next statement
kind: diagnostic
status: active
authority: authoritative
schema_ref: comments
default_severity: warning
severity_overridable: true
suppressible: true
tests:
  - internal/providers/diagnostics_comment_test.go
  - internal/providers/fp_audit_v034_test.go
history:
  - date: 2026-09-21
    ref: "issue #249"
    note: >-
      Added. c_style_comment_closer covered only the inert `*/;` form;
      the form that actually hides code drew nothing.
  - date: 2026-10-13
    ref: "issue #328"
    note: >-
      On a comment spanning lines the range now ends at the comment's last
      character, on its last line; it used to end on the first line at the
      start column plus the whole comment's length, past that line's end.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      The `*/` inside `/*/` no longer counts as a close. Lines commented
      out with `/*/` or with doubled openers (`/*/*`) were reported as
      swallowed code; on the production corpus they were 240 of the
      rule's 248 findings, and the 8 that remain all hold a real `*/`.
  - date: 2026-12-24
    ref: "issue #406"
    note: >-
      A quick fix ends the comment at its `*/` (feature.code_actions). It
      is not preferred, so Fix All leaves the comment: the swallowed lines
      run once it is applied.
issues:
  - 249
---

## Behavior

An SSL comment ends at the first `;` — never at `*/`. The grammar is
`CommentStatement ::= "/*" {Character} ";"`, and the style guide states
it outright: comments "end at the first semicolon `;`, rather than using
traditional comment delimiters like `*/`".

So a comment closed C-style does not end where its author thinks. It
runs on to the next `;` and takes whatever lies between with it. That
code is inside the comment and never executes, while still reading as
live code to anyone looking at the file.

Fires at warning severity when a comment token contains a closing `*/`
followed by a line that looks like a statement — an assignment, a colon
keyword, or a call. The `*/` in `/*/` is not a closing one: its `*`
belongs to the `/*` before it. The message names the swallowed fragment.
A quick fix, not a preferred one, writes the `;` after the `*/`, and the
lines behind it are code again (feature.code_actions).

It must NOT flag:

- `/* ... */;` — the `;` immediately after the `*/` really does end the
  comment, so nothing is hidden. That inert-but-stylistic form stays
  with `diag.c_style_comment_closer` at info severity;
- a `*/` followed only by banner decoration (`*`, `=`, `-`, `_`, `+`,
  `#`, `~`) before the terminator;
- a comment correctly ended with `;`;
- a statement commented out with `/*/`, or commented out again with more
  openers (`/*/*/* nA := 1;`) — nobody meant a close there, and the author
  wanted the code hidden;
- data-source documents in SQL mode, where `/* ... */` is a genuine SQL
  comment and these rules do not apply.

## Examples

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE nA, nB;
/* banner
*/
nA := 1;
nB := nA;
:ENDPROC;
```

`nA := 1;` is inside the comment. `nB` reads an unassigned `nA`.

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE nA;
/* banner
*/;
nA := 1;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE nA;
nA := 1;
/*/ nA := 2;
/*/*/* nA := 3;
:RETURN nA;
:ENDPROC;
```

## Rationale

This is the dangerous half of the C-style comment confusion, and it was
the half nothing reported. A swallowed `:PROCEDURE` surfaced only as a
puzzling `unmatched_block_end` pointing at a later `:ENDPROC`; a
swallowed `:DECLARE` or assignment surfaced as nothing at all, and the
file validated clean while behaving differently than it reads.

Severity is warning rather than error because the construct is valid
SSL — the author is allowed to write a comment that spans those lines.
It matches `diag.comment_text_after_terminator`, the mirror case where a
`;` inside comment text ends a comment early and turns the remainder
into code; the two together cover both directions of the same mistake.
