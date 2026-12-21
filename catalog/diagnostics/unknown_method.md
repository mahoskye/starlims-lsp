---
id: diag.unknown_method
title: Me or Base calls a method that is not there
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/unknown_procedure_test.go
  - internal/server/unknown_procedure_test.go
history:
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      New. No rule reported a call to a method that is not there (a
      Request of the round). The SSL runner built from the compiler's
      source refuses a class that calls `Me:Nope()` or `Base:Nope()`
      where no class on the way declares `Nope` ("Invalid method"), also
      in a method that is never run; it runs `Me:IsMethod(...)`,
      `Me:AddProperty(...)`, a method in another letter case, and a read
      or a write of a field. On the
      production corpus the rule reports nothing: 307 classes there
      inherit and include nothing, and hold 702 such calls. A first form
      of the rule also judged a class with parents, read from the
      workspace, and gave three production classes an error for a method
      no file of the corpus declares. Whether those classes compile in
      STARLIMS is not known, and a workspace is not the system; that
      case is `unknown_procedure`'s, a warning.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      GetMethods, GetProperties, ToJson and OverridePropertyHandlers are
      methods every object has: the SSL runner runs each in a class with
      no :INHERIT. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A `Me:` or `Base:` call in an inline-code body is text the class
      reads, not a call: it gets no finding (the SSL runner compiles the
      class). Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A :PROCEDURE in an inline-code body declares no method, and
      `:PROCEDURE B.X` declares `B.X`, no `B`: a `Me:B()` call in such a
      class had no finding, and the SSL runner refuses it ("Invalid method
      in call Base:b()"). Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      `o:_CallBuiltinGetProperty("sX")` and the other methods a
      property handler calls, and `Invoke` and
      `GetDynamicFieldNames`, were reported as no method of the
      class (unknown_procedure's list of methods every object has,
      which this rule shares).
issues: []
---

## Behavior

In a class file, `Me:Name(...)` calls a method of the class. The call is
settled when the class is compiled. In a class with no `:INHERIT` and no
`:INCLUDE` the file is all the class has, and the rule flags the method's
name where the class declares no procedure of that name: the class does
not compile. Names are compared without regard to letter case.

The file is the whole evidence, so the rule runs wherever the file is
read: in the editor and by `--validate`.

A class that inherits or includes is not this rule's. What it reaches is
in other files, and `unknown_procedure` reports, as a warning, a method
that the files of the workspace do not have.

It must NOT flag:

- a method every object has (`AddProperty`, `GetProperty`, `SetProperty`,
  `IsProperty`, `IsMethod`, `InvokeMethod`, `Serialize`, ...: the type
  reference's `object`; and `GetMethods`, `GetProperties`, `ToJson` and
  `OverridePropertyHandlers`, which the SSL runner runs on any object
  and the reference's `object` does not list), nor `Constructor`;
- a field, read or written (`Me:nDays`, `Me:nNew := 2`): a property can be
  added while the code runs, and a write adds one;
- anything in a class with an `:INHERIT` or an `:INCLUDE`, whether or not
  the workspace has the other files;
- `Base:Name()` in a class with no `:INHERIT`, which `base_requires_inherit`
  reports;
- a call on any other receiver (`oOther:Name()`, `Me:oPart:Name()`), which
  is looked up when the line runs (`unknown_procedure` reports the ones the
  workspace settles);
- `Me:Name()` in a file that is no class, or inside a code block;
- a call that is still being typed (no `(` yet).

## Examples

### Flags

```ssl
:CLASS DueRule;

:PROCEDURE Check;
	:PARAMETERS nA;
	:RETURN Me:Tripel(nA);
:ENDPROC;

:PROCEDURE Triple;
	:PARAMETERS nA;
	:RETURN nA * 3;
:ENDPROC;
```

### Does not flag

```ssl
:CLASS DueRule;

:PROCEDURE Check;
	:PARAMETERS nA;
	Me:AddProperty("nLate");
	:RETURN Me:TRIPLE(nA) + Me:nLate;
:ENDPROC;

:PROCEDURE Triple;
	:PARAMETERS nA;
	:RETURN nA * 3;
:ENDPROC;
```

### Does not flag

```ssl
:CLASS DueRule;
:INHERIT Rules.BaseRule;

:PROCEDURE Check;
	:PARAMETERS nA;
	:RETURN Me:Days(nA) + Base:Days(nA);
:ENDPROC;
```

## Rationale

A class that calls a method it does not have cannot be loaded at all, so
every use of the class fails, and the mistake is one letter. The harm of a
false report would be as large: a class called wrong when it compiles. The
rule is an error only where one file is the whole evidence and production
code agrees with the runner, and leaves to a warning everything that has
to be read from other files, and to no rule the fields and receivers whose
answer depends on what the code does when it runs.
