---
id: diag.createudobject_builtin_misuse
title: CreateUdObject used to construct a built-in SSL class
kind: diagnostic
status: active
authority: authoritative
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-03-21
    ref: "commit cdbfee6"
    note: >-
      Introduced during full alignment with ssl-style-guide: CreateUdObject
      string dispatch is reserved for user-defined :CLASS objects; built-in
      classes must use curly-brace construction.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; behavior unchanged.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      authority corrected to authoritative: the style-guide record
      no_createudobject_for_builtins (level authoritative) names this
      rule in enforced_by, so the guide is not silent. A member method
      that shares the name (`oFactory:CreateUdObject("Email")`) no
      longer flags (D10, issue #258).
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      CreateUdObject("SSLExpando") is told that CreateUdObject() makes
      one, and the fix writes that, where it wrote `SSLExpando{}`, which
      does not compile; the fix writes `Class{…}` only with a
      constructor the reference lists for that many arguments. Raised by
      an independent checker.
issues: []
---

## Behavior

Flags `CreateUdObject("Name", ...)` (case-insensitive function match) when
the first argument is a single string literal whose trimmed content matches
(case-insensitively) a built-in SSL class name (e.g. `Email`, `SSLDataset`).
`CreateUdObject` makes an instance of a script's `:CLASS`: given a
built-in class's name it looks for a script of that name and fails when it
runs (the SSL runner: "There is no script with name"). The message says
what makes one instead: `CreateUdObject()` with no argument for an
`SSLExpando`, otherwise the curly-brace form (`Email{}`). The range covers
the string argument.

Its fix writes only a form that compiles: `CreateUdObject()` for an
`SSLExpando` (`SSLExpando{}` is "Invalid built-in class"), and `Class{…}`
only where the reference lists a constructor that takes that many
arguments (`SSLRegex{}` is "invalid arguments for constructor"); for any
other class it offers none.

It must NOT flag:

- `CreateUdObject` with a string naming a user-defined class or a
  script-path target (`"MyLib.MyClass"` is not a built-in name);
- a non-literal first argument (variable, concatenation, expression) — only
  a single string-literal token is inspected;
- anonymous UDObject construction (`CreateUdObject()` or
  `CreateUdObject({...})`);
- curly-brace construction of built-in classes;
- a member method that shares the name (`oFactory:CreateUdObject("Email")`)
  — the preceding `:` makes it a call on some receiver, and member access
  never warns (DECISIONS.md D10, issue #258).

## Examples

### Flags

```ssl
:PROCEDURE Demo;
	:DECLARE oMail;
	oMail := CreateUdObject("Email");
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE oHelper;
	oHelper := CreateUdObject("MyLib.OrderHelper");
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE oMail;
	oMail := Email{};
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:PARAMETERS oFactory;
	:DECLARE oMail;
	oMail := oFactory:CreateUdObject("Email");
:ENDPROC;
```

## Rationale

The reference (functions/CreateUdObject) reserves CreateUdObject string
dispatch for user-defined `:CLASS` objects; a built-in class name passed
to it is not found (style-guide record no_createudobject_for_builtins), which justifies error severity
(cdbfee6). Precision is kept high by only matching a lone string literal
against the published class inventory — dynamic names are never guessed at.
