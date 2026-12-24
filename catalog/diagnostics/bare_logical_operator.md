---
id: diag.bare_logical_operator
title: Bare AND/OR/NOT instead of .AND./.OR./.NOT.
kind: diagnostic
status: active
authority: authoritative
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
  - internal/providers/colon_logical_operator_test.go
history:
  - date: 2026-01-14
    ref: "commit 567b287"
    note: >-
      Introduced with the first SSL-specific diagnostic batch (exit cases,
      bare logical operators, declare/default usage).
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0)"
    note: Stable diagnostic code assigned; rule behavior unchanged.
  - date: 2026-08-12
    ref: "issue #165"
    note: >-
      Position-blindness retired: the "SSL code never names things after
      logical operators" premise was refuted by WSDL-generated proxy
      classes declaring members named And/Or. The check now fires only in
      expression-operator positions (And/Or between two operands, Not as
      prefix before an operand); declaration lists, member access, and
      assignment targets are identifier slots and never flag.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      authority corrected to authoritative: the style-guide record
      bare_logical_operator (level authoritative) names this rule in
      enforced_by, so the guide is not silent. One finding per bare
      word: direct_procedure_call no longer also reports `AND (`/`NOT (`
      as a call, and unexpected_token no longer reports the operand
      after a prefix bare `Not`.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A bare `Not` after a flagged bare `And`/`Or`, and a bare `And`/`Or`
      after `o.Name`, are flagged at once. They were reported only after
      the first mistake was mended, so Fix All left code the SSL runner
      refuses (`Expected ;, found bC`). Found by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The fix turned `0AND` into `0.AND.`, which SSL reads as the number `0.`
      and a name (glued_logical_operator; the runner: "Expected ,, found AND").
      It now writes `0 .AND.`, which runs. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A bare AND or OR before a bracket string (`s AND [b]`) was an
      unexpected_token, since `[` after a name lexes as a subscript, and had no
      fix. Between two operands it is the operator misspelt, reported and
      fixed; the fixed line runs in the SSL runner. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A bare NOT before a bracket string (`NOT [b] == [b]`) got no finding,
      and Fix All left it: SSL reads it as a subscript of a variable NOT
      ("Variable [NOT] is undefined!"). It is reported unless the file
      declares NOT. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      After a bare AND or OR (or a spaced bare NOT), a `[...]` bracket string was
      read as a subscript, so its words were reported and Fix All rewrote the
      string (`a AND [x AND y] == s` went from True to False in the SSL runner).
      It is a string there now. The name of a :LABEL, :REGION or
      :BEGININLINECODE is no expression: `:LABEL SKIP AND EXIT;` runs, and its
      fix made a label that does not compile. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The fix wrote `.NOT. n == 1` for `NOT n == 1`, which fails in the SSL
      runner; before a comparison it writes `.NOT. (n == 1)`. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A bare NOT before a sign (`:IF NOT -nDelta > 0;`) was not reported; the
      SSL runner reads it as a subtraction from a variable NOT ("Variable
      [NOT] is undefined!"). It is, unless the file declares NOT, and Fix All
      writes `.NOT. (-nDelta > 0)`. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A compact label's text (`:LABELSTEP A OR B;`) was read as an expression,
      as a spaced one's no longer is, and its fix broke the label; and a bare
      AND or OR after .T., .F., NIL or `n++` was unexpected_token with no fix.
      Both mended. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      After a member written with a dot (`o.p AND [x AND y]`), a bare AND
      or OR is the operator misspelt and the bracket after it a string, as
      after any operand: the AND was missed, the string read as code, and
      Fix All rewrote it (the SSL runner: .F. where .T.). Raised by an
      independent checker.
  - date: 2026-12-24
    ref: "issue #406"
    note: >-
      `:AND.` and `:OR.`, the operator opened with a colon, are reported
      as a whole, with a fix. They gave two findings, a stray `.` and an
      unknown keyword or a member, neither of which said what was meant,
      and no fix.
---

## Behavior

Flags an identifier token spelled `AND`, `OR`, or `NOT`
(case-insensitive) used in an expression-operator position. SSL's logical
operators are the period-delimited forms `.AND.`, `.OR.`, `.NOT.`; the
bare words are not operators and the runtime rejects them there. The
message suggests the correct period-delimited replacement, and the range
covers the bare word. Its fix puts a space before the replacement when
the bare word is glued to a number or a name (`0AND` becomes `0 .AND.`),
since `0.AND.` would read as the number `0.`.

Operator position (issue #165):

- `And`/`Or` flag when between two operands — the previous significant
  token can end an operand (identifier, number, string, literal, closing
  `)`/`]`/`}`) and the next can start one (identifier, number, string,
  literal, opening `(`/`{`, prefix `!`/`.NOT.`).
- `Not` flags in prefix position — an operand follows and no operand
  precedes. A bare `And`/`Or` flagged just before it is an operator, not
  an operand: `bB AND NOT bC` has two findings.
- An operand written `o.Name`, which `diag.dot_property_access` reports,
  ends an operand too: in `o.N AND bA` the `AND` is flagged.

Each mistake is reported at once, so Fix All leaves no bare word behind.

`:AND.` and `:OR.` after an operand, the operator with a colon in the place
of its first full stop (`bA :AND. bB`), are the same mistake: one finding
on the whole `:AND.`, whose fix writes `.AND.`. What other rules say of
its pieces is dropped. This holds where the last full stop stands by
itself. In `bA :AND.bB` it is part of the next name, as in the member
access `o:And.Name`, and the findings of the pieces stay.

The bare word is the one finding: `bA AND (bB)` and `NOT (bA)` are not
also reported as calls by `diag.direct_procedure_call`, and in
`:IF Not bA;` the operand after `Not` is not also reported by
`diag.unexpected_token` (issue #255).

It must NOT flag:

- the correct operators `.AND.`, `.OR.`, `.NOT.` — the lexer produces
  operator tokens for these, never identifiers;
- the words inside string literals (e.g. SQL text `"a = 1 AND b = 2"`) or
  inside comments, which are single non-identifier tokens;
- identifiers named `And`/`Or`/`Not` in identifier slots (issue #165):
  `:DECLARE`/`:PARAMETERS` lists, assignment targets (`And := 1`), and
  member access (`oProxy:And`) — WSDL-generated proxy classes really do
  declare such members.

## Examples

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE bReady, bDone;
:IF bReady AND bDone;
:ENDIF;
:ENDPROC;
```

### Flags

Followed by a parenthesis, the bare word is still an operator, not a call.

```ssl
:PROCEDURE Demo;
:DECLARE bReady, bDone;
:IF bReady AND (bDone);
:ENDIF;
:IF NOT (bDone);
:ENDIF;
:ENDPROC;
```

### Flags

Both bare words: the `AND` before `NOT` is no operand.

```ssl
:PROCEDURE Demo;
:DECLARE bReady, bDone;
:IF bReady AND NOT bDone;
:ENDIF;
:ENDPROC;
```

### Flags

A colon in the place of the first full stop.

```ssl
:PROCEDURE Demo;
:DECLARE bReady, bDone;
:IF bReady :AND. bDone;
:ENDIF;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE bReady, bDone;
:IF bReady .AND. .NOT. bDone;
:ENDIF;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE sSql;
/* AND appears in prose and in SQL text below;
sSql := "SELECT 1 WHERE A = 1 AND B = 2";
:ENDPROC;
```

### Does not flag

```ssl
:DECLARE And;
And := 1;
```

### Does not flag

```ssl
:DECLARE oProxy, x;
x := oProxy:And;
```

## Rationale

Bare `AND`/`OR`/`NOT` in an operator position is guaranteed-broken code —
the SSL runtime has no such operators — so this is an error, not a style
nit. The original position-blind identifier scan traded "a theoretical
false positive (a variable literally named `And`)" for zero false
negatives; issue #165 showed the false positive is real (WSDL-generated
proxy classes declare members named `And`/`Or`), so the check narrowed to
operator positions, where the operand-adjacency test keeps every genuine
misuse flagged. The sibling rules that see the same token
(`direct_procedure_call`, `unexpected_token`) defer to this one, so one
typo is one finding (issue #255). Introduced in commit 567b287; the code slug was stabilized
in PR #3 (v0.4.0).
