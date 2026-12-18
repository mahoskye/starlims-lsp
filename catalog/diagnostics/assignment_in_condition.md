---
id: diag.assignment_in_condition
title: Assignment operator used in a condition
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: warning
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
  - internal/providers/assignment_in_condition_test.go
history:
  - date: 2026-02-02
    ref: "commit 7261172"
    note: Introduced with the gotcha-detection batch (gotcha #9 in gotchas.md).
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0)"
    note: Stable diagnostic code assigned; rule behavior unchanged.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Only a top-level `:=` in the condition flags. A parenthesized
      assignment (`(x := f()) != NIL`, the assign-and-test idiom) and an
      assignment inside a call argument or array literal no longer flag.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A condition missing its `;` was read on to the `;` of the next
      statement, so `:IF nX > 1` followed by `nY := 2;` got this warning
      on the statement's `:=` next to the `unexpected_token` for the
      missing `;`: two problems for one mistake, the second not so. The
      condition now ends at the token `unexpected_token` reports. In the
      scenario suite one file changed
      (`programs/legacy_nightly_purge`, a `:While` missing its `;`): it
      lost this warning in each of its three diagnostics sections.
issues: []
---

## Behavior

Flags the assignment operator `:=` when it appears inside the condition of
an `:IF`, `:WHILE`, or `:CASE` statement — the token span between the
condition keyword and the terminating `;`, or the token
`unexpected_token` reports in that statement, whichever comes first (a
token another rule reports, such as a bare `AND`, does not end the
condition). In SSL, `:=` in that position is
almost always a typo for `=` or `==` comparison, and it silently assigns
instead of comparing. The message names the enclosing keyword
(IF/WHILE/CASE) and the range covers the `:=` token itself; a condition
containing two assignments produces two diagnostics.

It must NOT flag:

- `:=` in ordinary assignment statements outside a condition;
- comparison operators (`=`, `==`) inside conditions;
- the loop-variable initializer of `:FOR i := 1 :TO n;` — `:FOR` is not a
  tracked condition keyword and its `:=` is the only legal way to write
  the loop;
- an assignment inside brackets in the condition — the parenthesized
  assign-and-test idiom (`:IF (oRow := Fetch()) != NIL;`), or an
  assignment inside a call argument or array literal. Only a top-level
  `:=` reads as a mistyped comparison (issue #255).
- the `:=` of the statement after a condition that is missing its `;`
  (`:IF nX > 1` and then `nY := 2;` on the next line). The condition
  ended where the next statement began; `unexpected_token` reports the
  missing `;`, and that is the one problem. A `:=` before that point
  (`:IF nX := 1` with no `;`) is still in the condition and flags.

## Examples

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE nCount;
:IF nCount := 5;
:ENDIF;
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE nMode, nOut;
:BEGINCASE;
:CASE nMode := 1;
nOut := 1;
:EXITCASE;
:OTHERWISE;
nOut := 0;
:EXITCASE;
:ENDCASE;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE nCount;
:IF nCount = 5;
nCount := 6;
:ENDIF;
:ENDPROC;
```

### Does not flag

The parenthesized form is a deliberate assign-and-test.

```ssl
:PROCEDURE Demo;
:DECLARE nCount;
:IF (nCount := DoProc("Count")) > 0;
nCount := nCount - 1;
:ENDIF;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE i, nTotal;
nTotal := 0;
:FOR i := 1 :TO 10;
nTotal := nTotal + i;
:NEXT;
:ENDPROC;
```

### Does not flag

The `:IF` line is missing its `;`. `unexpected_token` reports `nY`; the
assignment on that line is a statement, not part of the condition.

```ssl
:PROCEDURE Demo;
:PARAMETERS nX;
:DECLARE nY;
:IF nX > 1
	nY := 2;
:ENDIF;
:RETURN nY;
:ENDPROC;
```

## Rationale

Assignment-in-condition is a classic silent-corruption bug carried over
from C-family habits, and SSL makes it easier to hit because `=`
(comparison) and `:=` (assignment) differ by one keystroke. Severity is
warning rather than error because the construct is syntactically valid SSL
and could conceivably be intentional — the rule points at the suspicious
token and asks. Parentheses are the conventional way to say "I meant
it", so a bracketed assignment stays silent (issue #255). Introduced with the gotcha batch (commit 7261172); the code
slug was stabilized in PR #3 (v0.4.0).
