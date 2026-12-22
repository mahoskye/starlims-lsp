---
id: fmt.operator_spacing
title: Spacing around operators
kind: formatter
status: active
authority: style_only
schema_ref: null
config:
  - ssl.format.operatorSpacing
tests:
  - internal/providers/formatting_test.go
history:
  - date: 2026-01-10
    ref: "v0.1.0 initial release"
    note: Part of the original document formatter, default on.
  - date: 2026-07-22
    ref: "issue #83"
    note: >-
      Lexer fix: a number no longer consumes a trailing dot, so dot
      operators glued to a numeric literal (`10.AND.`) space correctly
      instead of corrupting the rest of the line.
  - date: 2026-07-22
    ref: "issue #88"
    note: >-
      Operators glued to a preceding operator no longer double the space:
      the previous operator's trailing space is reused.
  - date: 2026-10-13
    ref: "issue #326"
    note: >-
      The invalid `===` / `!==` (which lex as `==`/`!=` then `=`) stay
      glued. Spacing them apart (`== =`) split invalid_operator_sequence's
      one operator into two and added an unexpected_token error.
  - date: 2026-10-13
    ref: "issue #326"
    note: >-
      Source spaces after a unary operator (or before a postfix ++/--) are
      removed, as the behavior already required; a known colon keyword
      glued to its neighbors (`1:TO 5`, `:IF(`, `:RETURN-1`) is spaced, so
      step_spacing no longer fires on formatted output.
  - date: 2026-10-14
    ref: "formatter preview review"
    note: >-
      In a :FOR header, `:STEP`/`:TO` glued to a closing delimiter or a
      name (`Len(aRows):STEP 2`) is spaced and upper-cased as the keyword;
      it lexed as a member access and was left glued.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A `.AND.`, `.OR.` or `.NOT.` written straight after a name or a
      number is kept as written. SSL takes the dot for part of what is
      before it, as the SSL runner shows: `nA.AND.nB` is one undefined
      name and `10.AND.b` reads `10.` then the name `AND.b`, so both
      fail. Spacing them made running code of failing code, which
      `glued_logical_operator` now reports. Issue #83's example,
      `nCount>=10.AND.bReady`, was one of them; it now has a space
      before the operator. Found by an independent checker.
issues: ["#83", "#88", "#326"]
---

## Behavior

With `ssl.format.operatorSpacing` on (default), binary operators —
assignment `:=`, compound assignments, comparison, arithmetic, and the
dot-wrapped logical operators (`.AND.`, `.OR.`) — get exactly one space on
each side. Exceptions:

- `-` / `+` in unary position (after `:=`, an operator, an opening
  delimiter, a comma, a keyword, or at line start) attach directly to their
  operand: `nOffset := -5;`.
- `!`, `++`, `--` attach to their operand and get no spacing treatment.
  A source space between a unary operator and its operand is removed
  (`- 5` → `-5`, `! bR` → `!bR`, `nA ++` → `nA++`), except where gluing
  would re-lex as another token (`! =`, `- -5`) (issue #326).
- A known colon keyword glued to the code around it is set apart by one
  space: `1:TO 5:STEP-1` → `1 :TO 5 :STEP -1`, `:IF(j > 1)` →
  `:IF (j > 1)` (schema `spaces.before_step_keyword`, issue #326). In a
  `:FOR` header the same holds after a closing delimiter or a name, where
  the colon lexes as member access: `:TO Len(aRows):STEP 2` becomes
  `:TO Len(aRows) :STEP 2`, because a `STEP` (or `TO`) followed by an
  operand there can only be the keyword. A property that ends the header
  (`:TO oRange:Step;`) is left alone.
- The member-access `:` is not an operator: it never gains spaces, and
  spaces around it are removed (`oUser : firstName` → `oUser:firstName`).
- No space is inserted before `;` or a closing delimiter, or after an
  opening delimiter.
- A `.AND.`, `.OR.` or `.NOT.` whose leading dot touches a letter, digit
  or `_` before it is kept as written, on both sides: SSL reads the dot as
  part of the name or number (`nA.AND.nB` is one name, `10.` a number),
  so there is no operator to space, and spacing it would change what the
  line does. `glued_logical_operator` reports it. Glued only to what
  follows (`10 .AND.bReady`), the operator is spaced.

Operator characters inside string literals and comments are untouched.

## Examples

### Before

```ssl
nTotal:=nBase+nExtra;
```

### After

```ssl
nTotal := nBase + nExtra;
```

### Before

```ssl
:IF nCount>=10 .AND. bReady;
nCount := 0;
:ENDIF;
```

### After

```ssl
:IF nCount >= 10 .AND. bReady;
	nCount := 0;
:ENDIF;
```

Operators glued to a preceding operator get exactly one space, and the
dot-wrapped logical operators take their canonical uppercase form
(issues #88/#90):

### Before

```ssl
bFlag:=.not.bFlag;
```

### After

```ssl
bFlag := .NOT. bFlag;
```

A dot operator with a space before it and glued to what follows is
spaced on both sides. (Glued to a name or number before it, it is kept
as written: see Behavior.)

### Before

```ssl
:IF nCount>=10 .AND.bReady;
nCount := 0;
:ENDIF;
```

### After

```ssl
:IF nCount >= 10 .AND. bReady;
	nCount := 0;
:ENDIF;
```

Spaces around member-access `:` are removed; unary minus stays tight:

### Before

```ssl
sName := oUser : firstName;
nOffset := -5;
```

### After

```ssl
sName := oUser:firstName;
nOffset := -5;
```

The invalid JavaScript-style `===` and `!==` are left glued, so
`invalid_operator_sequence` reports one operator rather than formatting
creating a second error (issue #326):

### Before

```ssl
:DECLARE bSame;
bSame := 1===1;
```

### After

```ssl
:DECLARE bSame;

bSame := 1 === 1;
```

Unary operators attach to their operand, and a glued keyword is set
apart (issue #326):

### Before

```ssl
:DECLARE nR, bR, i;
nR := - 5;
bR := ! bR;
:FOR i := 1:TO 5:STEP-1;
:NEXT;
```

### After

```ssl
:DECLARE nR, bR, i;

nR := -5;
bR := !bR;

:FOR i := 1 :TO 5 :STEP -1;
:NEXT;
```

## Rationale

Standard readability convention (style_only). The `:` exclusion exists
because spacing member access would change how chains read and collide with
the keyword prefix `:` (see fmt.atomic_property_chains for the wrapping
side of the same decision).
