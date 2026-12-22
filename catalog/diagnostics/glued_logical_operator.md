---
id: diag.glued_logical_operator
title: .AND./.OR./.NOT. glued to the name or number before it
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/glued_logical_operator_test.go
history:
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Added. `b := nA.AND.nB;` and `:IF nA>0.AND.nB>0;` validated clean,
      and formatting spaced them into code that runs; the SSL runner
      refuses both ("Variable [nA.AND.nB] is undefined!", "Expected ;,
      found AND.nB"). Found by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The exemption for a number that has its decimal point already covered
      `.5` too, and the SSL runner reads `.5.AND.` as the number `.5.` and
      fails. A number that starts with its point is now reported; `2.5.AND.`
      and `0.5.AND.` still run and are not. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Line wrapping broke before a glued `.AND.`/`.OR.`, and the split line
      ran where the original failed (the SSL runner: "Expected ;, found AND.2",
      then True). Wrapping now keeps a glued operator as written. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A dot written straight after a keyword (`:IF.NOT.b`, `:RETURN.T.`,
      `:RETURN.5`) was reported for `.NOT.` alone or not at all, and
      formatting spaced it, so code the SSL runner refuses ("Unsupported
      directive :RETURN.T.") ran once formatted. Each is reported now,
      and formatting keeps it. Raised by an independent checker.
issues: []
---

## Behavior

Flags each `.AND.`, `.OR.` or `.NOT.` (any case) whose leading dot is
written straight after a letter, a digit or `_`. SSL reads no operator
there. A name takes the dot and what follows it: `nA.AND.nB` is one name,
undefined when the line runs, and `nil.and.Len(o)` a call to a built-in
named `nil.and.len`. A number takes the dot as its decimal point:
`nA>0.AND.nB>0` reads `0.` and then the name `AND.nB`, and does not
compile. The range covers the operator, and the message says to put a
space before it.

It also flags a dot written straight after a `:` keyword, whatever
follows it: `:IF.NOT.b`, `:RETURN.T.`, `:WHILE.F.`, `:RETURN.5`,
`:FOR i := 0 :TO.5`. SSL reads the dot and what follows as part of the
directive, which it does not know (the SSL runner: "Unsupported directive
:RETURN.T."). The message says to put a space after the keyword. A
label's text (`:LABEL.x`) is its own.

Formatting keeps the operator as written, on both sides
(fmt.operator_spacing), and keeps a keyword glued to the dot after it: a
space there would make code that runs of code that fails, and the author
has not said which they meant.

It must NOT flag:

- an operator with a space before it (`nA .AND.nB`, `10 .AND. b`), glued
  only to what follows, which SSL reads as the operator;
- an operator after a closing delimiter (`(nA > 0).AND.(nB > 0)`,
  `aX[1].AND.b`, `F(x).OR.b`) or after a dot literal (`.T..AND.b`);
- an operator after a number that has its decimal point already
  (`nA<2.5.AND.b`), which takes no second one, unless it starts with
  it: `.5.AND.` is the number `.5.` to SSL and is reported;
- text inside a string or a comment.

## Examples

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE nA, nB, bBoth;
nA := 1;
nB := 2;
bBoth := nA.AND.nB;
:RETURN bBoth;
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE nA, nB;
nA := 1;
nB := 2;
:IF nA>0.AND.nB>0;
	nA := 0;
:ENDIF;
:RETURN nA;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE nA, nB, bBoth;
nA := 1;
nB := 2;
bBoth := nA .AND. nB > 0;
bBoth := (nA > 0).AND.(nB > 0);
bBoth := nA .AND.nB > 0;
:RETURN bBoth;
:ENDPROC;
```

## Rationale

The lexer reads `nA.AND.nB` as a name, an operator and a name, as most
readers would, so every rule and the formatter took it for an operator.
The SSL runner, built from the compiler's source, reads the dot as part of
the name or the number before it. Each shape above was put to the runner:
glued after a name, a whole number or `_` it fails; spaced before, or
after `)`, `]`, `.T.` or a number with a decimal point, it runs.

Error, because the line fails every time it runs, or does not compile.
No quick fix is offered: the space makes the line do something it never
did, and only the author knows whether that was what they meant.
