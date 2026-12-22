---
id: diag.class_or_script
title: ":CLASS must be the file's first significant statement"
kind: diagnostic
status: active
authority: authoritative
schema_ref: lints.compile_errors.rules.class_or_script
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-03-21
    ref: "commit cdbfee6"
    note: Introduced during the full style-guide alignment pass.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0)"
    note: Stable diagnostic code assigned when every diagnostic gained a Code.
  - date: 2026-10-13
    ref: "issue #269"
    note: >-
      schema_ref corrected to lints.compile_errors.rules.class_or_script; the old path stopped resolving
      when the style guide moved these lints under a rules list.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A :REGION before :CLASS made a class file a script with a misplaced
      :CLASS; the SSL runner builds the class. A region is text, no
      statement. Raised by an independent checker.
issues: []
---

## Behavior

When a file contains a `:CLASS` statement, fires an error on the first
`:CLASS` token unless `:CLASS` is the first significant statement in the
file — a file is either a class definition or a script, never both.
Comments before `:CLASS` are ignored; any code statement before it (a
declaration, an assignment, a procedure) triggers the error.

It must NOT flag:

- files with no `:CLASS` statement (plain scripts);
- `:CLASS` preceded only by comments (file headers are fine).

Additional `:CLASS` statements beyond the first are the province of
`one_class_per_file`, not this rule; this rule reports at most once, on
the first `:CLASS` token.

## Examples

### Flags

```ssl
:DECLARE nCount;
:CLASS MyClass;
```

### Does not flag

```ssl
/* Utility class for report handling;
:CLASS MyClass;
:DECLARE nCount;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE nCount;
	nCount := 1;
:ENDPROC;
```

## Rationale

The schema rule (`lints.compile_errors.class_or_script`, section level
`authoritative`) mirrors the STARLIMS compiler: a file is one of class or
script, never a mix, so `:CLASS` cannot follow script code. Error severity
and authoritative authority match the schema. The comment-header
Does-not-flag fence pins that documentation before `:CLASS` is not
"script code".
