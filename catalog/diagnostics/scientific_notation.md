---
id: diag.scientific_notation
title: Scientific notation missing its decimal point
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
  - date: 2026-03-28
    ref: "commit be7a174"
    note: >-
      Introduced (checkScientificNotation), transcribing the schema's
      numbers rules (require_decimal_for_scientific, with 7e2 / .5e1 / 9E+1
      as its invalid examples).
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; rule behavior unchanged.
  - date: 2026-07-02
    ref: "issue #47"
    note: >-
      Fix-it wording corrected: suggestions no longer reproduce explicit
      '+' exponent signs, which are themselves invalid SSL — 9E+1 now
      suggests 9.0E1.
  - date: 2026-09-20
    ref: "issue #246 (style guide correction ssl-style-guide#73)"
    note: >-
      An explicit '+' exponent sign is valid SSL after all — verified, and
      the schema's "explicit plus signs are not supported" clause is the
      style guide's error, tracked in ssl-style-guide#73. The lexer now
      folds `9.0E+1` into one number token (it used to stop at `9.0`,
      leaving `E`, `+`, `1` that no rule reported — the LSP was silent on
      the decimal form either way), and suggestions keep the sign the
      author wrote: 9E+1 now suggests 9.0E+1, undoing the #47 sign
      dropping while keeping its point that a suggestion must be valid
      SSL. The decimal-point and leading-digit requirements stand.
  - date: 2026-10-13
    ref: "issue #255 (diagnostics audit, batch B)"
    note: >-
      Audit: the warning severity downgrades a parse failure (see Known
      gaps). The change to error is proposed in issue #291 together with the
      other warning-severity rules unexpected_token defers to.
  - date: 2026-10-13
    ref: "issue #291"
    note: >-
      Raised to error. `7e2` has no production in the grammar's
      NumberLiteral, unexpected_token defers to this rule for the glued
      identifier, and the spaced form `7 e2` was already an
      unexpected_token error — so as a warning the glued form validated as
      `valid: true` for code that cannot compile. Production cost: none
      (0 findings in 6,228 files). Breaking for --validate consumers.
  - date: 2026-12-21
    ref: "feature-assurance decision pass"
    note: >-
      Exponent matching tightened to strictly `e<digits>` or `e±<digits>`
      and shared with `unexpected_token` deferral and `undeclared_variable`:
      bare `2e;` and trailing non-digits like `1e0AND` or `.5evil` no longer
      emit bogus suggestions or validate clean — they fall through to
      `unexpected_token`. Added a preferred quick fix in
      `feature.code_actions`, and removed the stale Known gaps entry for
      #291.
issues: ["#47", "#246", "#291"]
---

## Behavior

Flags number literals that look like scientific notation but are not valid
SSL numbers, in three token shapes (SSL requires a digit, a decimal point,
then the exponent — `7.0e2`, `1.2e-3`). Because the lexer cannot join these
malformed forms into one number token, they surface as a number token
immediately followed (no whitespace) by an exponent identifier:

- **Missing decimal point**: an integer token (no `.`) directly followed by
  an identifier consisting strictly of `e`/`E` plus one or more ASCII digits
  (e.g. `7e2` lexes as `7` + `e2`).
- **Missing decimal point, split exponent sign**: an integer token (no `.`)
  directly followed by a bare `e`/`E` identifier, then `+`/`-`, then integer
  digits, all adjacent (e.g. `9E+1` lexes as `9` + `E` + `+` + `1`).
- **Missing leading digit**: a number starting with `.` directly followed by
  strictly `e<digits>` or bare `e`/`E` + `+`/`-` + integer digits (e.g.
  `.5e1` lexes as `.5` + `e1`, `.5e-2` as `.5` + `e` + `-` + `2`).

The range covers the number token; severity is error for all three
shapes, and the message shows the corrected literal, keeping whatever
exponent sign the author wrote (`9E+1` suggests `9.0E+1`). A preferred quick
fix applies the exact replacement (`feature.code_actions`).

It must NOT flag:

- valid scientific notation such as `7.0e2`, `1.2e-3`, `9.0E1`, and the
  signed forms `9.0E+1` and `1.5e+3` — either exponent sign is valid
  (issue #246), so the lexer folds them into one number token and there
  is nothing glued to report;
- malformed tokens that are not missing-decimal scientific notation, such as
  bare `2e;` (no exponent digits), `1e0AND` (trailing non-digits), or
  `9E+nVar` — `unexpected_token` does not defer those and reports the error
  directly instead of suggesting invalid SSL like `1.0e0AND`;
- a number separated from a following identifier by whitespace or an
  operator — adjacency is the signal;
- ordinary identifiers that merely start with `e`.

## Examples

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE nValue;
nValue := 7e2;
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE nValue;
nValue := 9E+1;
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE nValue;
nValue := .5e1;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE nValue, nSmall, eCount;
nValue := 7.0e2;
nSmall := 1.2e-3;
eCount := nValue + 1;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE nA, nB, nD;
nA := 9.0E+1;
nB := 9.0E-1;
nD := 1.5e+3 * 2;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE nA, nB;
nA := 2e;
nB := 1e0AND;
:ENDPROC;
```

## Rationale

The schema's numbers section (`require_decimal_for_scientific: true`) lists
exactly these invalid examples — `7e2`, `.5e1`, `9E+1` — but defines no
lints slug for them, so the rule is tool-authored. Error severity because
none of these shapes is a number the grammar accepts (`NumberLiteral ::=
IntegerPart [DecimalPart [Exponent]]`): `7e2` is a number glued to an
identifier, which does not compile, and the spaced form `7 e2` is already
an `unexpected_token` error. `unexpected_token` defers to this rule for
the glued form, so this rule must carry the error, or the file validates
as `valid: true` (issue #291).
The fix-it messages themselves suggest only valid SSL (issue #47). An
explicit `+` exponent sign turned out to be valid (issue #246), contrary
to the schema clause this entry transcribed, so suggestions keep the sign
the author wrote: `9E+1` suggests `9.0E+1`. The schema correction is
ssl-style-guide#73.
