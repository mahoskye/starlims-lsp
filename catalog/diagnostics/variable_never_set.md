---
id: diag.variable_never_set
title: Local variable read and never given a value
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: warning
severity_overridable: true
suppressible: true
config:
  - ssl.diagnostics.neverSetVariables
spec_options:
  check_variables_never_set: true
tests:
  - internal/providers/variable_never_set_test.go
  - internal/server/unknown_script_test.go
history:
  - date: 2027-01-01
    ref: "issue #419"
    note: >-
      Introduced, opt-in. A local that is declared and read was neither
      undeclared nor unused, so the loss of the line that gave it its value
      had no finding.
  - date: 2027-01-02
    ref: "starlims-flywheel issue 5"
    note: >-
      `--validate --assignments` turns it on. Only an editor could.
issues: []
---

## Behavior

Opt-in check (default off, per DECISIONS.md D5), with a setting of its own,
`ssl.diagnostics.neverSetVariables`. Flags a variable that a procedure or a
method declares with `:DECLARE` and reads, when nothing can give it a value.
It is reported once, at its name in the `:DECLARE`; the message names the
line of the first read. A `?name?` marker in a string and a name in a code
block are reads. A variable that is never read is `unused_variable`'s.

Each of these gives a value, anywhere in the procedure:

- an assignment, `:=` or a compound one, to the variable, an element of it
  (`aRow[1] := 2`) or a property (`oRow:name := "a"`), also inside an
  expression or a code block;
- `++` and `--`, the variable of a `:FOR`, and `:DEFAULT`.

It must NOT flag, because a value may come from code it does not see:

- anything in a file with an `:INCLUDE`;
- a variable of a procedure that calls `SetByName`, `ExecUdf`, `LimsType` or
  `LCase`, which take a name or code as text, or that runs a code block held
  in a variable (`Eval(fnA)`, `AEval(aA, fnA)`);
- a name that another procedure of the file, or its top-level code, sets
  without declaring it: a name is looked up through the routines that
  called (DECISIONS.md D22), so that sets this procedure's variable.

It must NOT flag either:

- a parameter, a `:PUBLIC`, a class field, or a variable declared outside
  every procedure;
- a variable whose only reads reach the members of .NET's `String` that ask
  nothing of a value: `Format`, `Empty`, `IsNullOrEmpty`,
  `IsNullOrWhiteSpace`, `Join`, `Concat` and `Compare`.
  `:DECLARE String;` and then `String:Format("{0}", {nA})` is how SSL calls
  them;
- anything in a data source.

Handing the variable on as an argument is a read. The variable holds an
empty string, which no callee can change for the caller. A procedure of
another script that sets the name without declaring it is a known limit.

On the command line `--validate --assignments` turns this on
(feature.cli_contract); `--strict` does not.

## Examples

### Flags

```ssl
:PROCEDURE Send;
:DECLARE sGauge;
DoProc("Note", {sGauge});
:RETURN .T.;
:ENDPROC;
```

### Flags

`=` compares: the statement gives nothing.

```ssl
:PROCEDURE Level;
:DECLARE sState;
sState = ExecFunction("Wells.Level.State", {1});
:RETURN sState;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Send;
:DECLARE sGauge, aRow, oRow, i, nSum, String;
sGauge := "A1";
aRow[1] := 2;
oRow:name := "a";
:FOR i := 1 :TO 3;
	nSum += i;
:NEXT;
:RETURN String:Format("{0}{1}{2}{3}", {sGauge, aRow, oRow, nSum});
:ENDPROC;
```

### Does not flag

```ssl
:INCLUDE Shared.Names;
:PROCEDURE Send;
:DECLARE sGauge;
:RETURN sGauge;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Send;
:DECLARE sGauge;
DoProc("Find");
:RETURN sGauge;
:ENDPROC;
:PROCEDURE Find;
sGauge := "A1";
:ENDPROC;
```

## Rationale

When code is moved into another script, a line such as `sGauge := …` is
easily left behind. The variable is still declared and still read, so every
other check is satisfied, and at run time it is an empty string wherever it
goes.

It is opt-in because a declared variable starts as `""`, and some code
reads one for just that. Of the 4,620 scripts of the production corpus it
reports 30 findings in 19. Most are a value that is lost, `=` written for
`:=` among them; the others hand on a variable left empty on purpose.
