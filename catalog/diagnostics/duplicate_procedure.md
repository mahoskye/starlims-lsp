---
id: diag.duplicate_procedure
title: A procedure name defined twice in one file
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/duplicate_procedure_test.go
history:
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Added. A script, class or SSL data source that defines one procedure
      name twice validated clean; the SSL runner refuses it ("Duplicate
      procedure a"). Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A :PROCEDURE in a :BEGININLINECODE body was taken for a second definition;
      the body is text the script reads (GetInlineCode), and the SSL runner
      runs the file. Inline-code bodies are skipped. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A procedure an :INCLUDEd script also defines was not reported; the SSL
      runner refuses the joined script. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      An include naming a category the workspace lacks was matched to a script
      of that name in another category, and a :PROCEDURE in an included
      script's inline-code body counted; the SSL runner runs both. Raised by
      an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      An SSL data source's :INCLUDE was not read, and an :INCLUDE in a
      procedure, a block or an inline-code body was, though it joins nothing;
      the SSL runner refuses the first and runs the others. Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      The compiler reads letters, digits, '_' and '.' as one procedure
      name: `:PROCEDURE A.B;` is 'a.b' and does not clash with `A` (the
      SSL runner runs it; two `A.B` give "Duplicate procedure a.b").
      Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      The procedures of an included script keep their dotted names too:
      an included `Shared.X` clashes with `shared.x` (the SSL runner:
      Duplicate procedure shared.x) and not with `shared`, which was
      called a clash. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Pass 42: a block keyword in an inline-code body (`:IF .T.;`) counted
      as an open block, so an :INCLUDE after the body joined no script and
      its duplicate went unreported; the body is text up to its closer.
issues: []
---

## Behavior

Flags each `:PROCEDURE` whose name an earlier `:PROCEDURE` of the same
file already took. Names are compared without case, as SSL compares them:
`:PROCEDURE A;` and `:PROCEDURE a;` are the same procedure. The range
covers the second name, and the message gives the line of the first.

`:INCLUDE` compiles the included script into the one that includes it,
at every level, a script or an SSL data source, when it stands outside
every procedure, block, region and inline-code body (in one, it joins
nothing: the SSL runner answers "Invalid method" for a procedure it
would bring in): a procedure this file defines that an included script
defines too is flagged, naming that script (the SSL runner: "Duplicate
procedure shared", whether the include stands before or after). The
server supplies the included procedures; an include that may mean more
than one script, or names a category the workspace lacks, and consumers
without a workspace (`--validate`), give none. A `:PROCEDURE` in an
included script's inline-code body is text, as in this file.

The file does not compile, so every procedure in it is unreachable, not
only the second one.

It must NOT flag:

- two procedures with different names;
- a `:PROCEDURE` inside a `:BEGININLINECODE` body, which is text the
  script reads with `GetInlineCode`, not code it compiles;
- the same name in two files not joined by `:INCLUDE`: each script,
  class or data source has its own procedures.

## Examples

### Flags

```ssl
:PROCEDURE Total;
:RETURN 1;
:ENDPROC;

:PROCEDURE total;
:RETURN 2;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Total;
:RETURN 1;
:ENDPROC;

:PROCEDURE Subtotal;
:RETURN 2;
:ENDPROC;
```

## Rationale

The SSL runner, built from the compiler's source, refuses the file with
"Duplicate procedure a" for a script, a class and an SSL data source.
Error, because the file never compiles. No quick fix is offered: only the
author knows which of the two to keep or what to rename.
