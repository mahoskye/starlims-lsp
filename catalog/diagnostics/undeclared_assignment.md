---
id: diag.undeclared_assignment
title: Assignment to a variable the file declares nowhere
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: warning
severity_overridable: true
suppressible: true
config:
  - ssl.diagnostics.undeclaredAssignments
  - ssl.diagnostics.globals
spec_options:
  check_undeclared_assignments: true
  global_variables: ["gSystemContext"]
tests:
  - internal/providers/undeclared_assignment_test.go
  - internal/server/unknown_script_test.go
history:
  - date: 2027-01-01
    ref: "issue #417"
    note: >-
      Introduced, opt-in. undeclared_variable takes an assignment as what
      makes a variable, so a local with no :DECLARE, and a name misspelt
      on the left of `:=`, had no finding.
  - date: 2027-01-02
    ref: "starlims-flywheel issue 5"
    note: >-
      `--validate --assignments` turns it on. Only an editor could.
issues: []
---

## Behavior

Opt-in check (default off, per DECISIONS.md D5), with a setting of its own,
`ssl.diagnostics.undeclaredAssignments`. Flags a variable that is given a
value with `:=` and that nothing in the file declares: no `:DECLARE`,
`:PUBLIC` or `:PARAMETERS`, no resolved `:INCLUDE`, and no name of
`ssl.diagnostics.globals`. Each name is reported once in a file, in any
letter case, at its first assignment. The range covers the name.

The loop variable of a `:FOR` counts, and so does an assignment in the body
of a code block. The check is file-wide, as `undeclared_variable` is: a
`:DECLARE` in any procedure of the file declares the name.

It must NOT flag:

- an assignment to a property (`oRow:Name := 1`) or an element
  (`aRow[1] := 2`): neither makes a variable;
- a parameter of a code block, assigned in its body;
- a predefined global or a status name (`MYUSERNAME := "x"`), which is
  `global_assignment`'s;
- anything in a file with an `:INCLUDE` that cannot be read: it may declare
  the name (DECISIONS.md D10);
- anything in a data source;
- stored text between `:BEGININLINECODE` and `:ENDINLINECODE`;
- a statement that does not parse on its first line, which has its own
  finding.

`undeclared_variable` is a check apart, about names that are read and never
given a value before. With both on, a name that is read first and assigned
later has a finding at each place.

On the command line `--validate --assignments` turns this on
(feature.cli_contract); `--strict` does not.

## Examples

### Flags

```ssl
:PROCEDURE First;
:PARAMETERS aLines;
:DECLARE nAt;
nAt := 1;
aRow := aLines[nAt][2];
:RETURN aRow;
:ENDPROC;
```

### Flags

A misspelt name makes a second variable.

```ssl
:PROCEDURE Total;
:DECLARE nTotal;
nTotal := 0;
nTotl := nTotal + 1;
:RETURN nTotal;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE First;
:PARAMETERS aLines;
:DECLARE nAt, aRow, oRow;
nAt := 1;
aRow := aLines[nAt];
aRow[1] := 2;
oRow := CreateUdObject();
oRow:wellName := aRow[1];
gSystemContext := "ready";
:RETURN aRow;
:ENDPROC;
```

### Does not flag

```ssl
:INCLUDE Shared.Names;
:PROCEDURE First;
nShared := 1;
:RETURN nShared;
:ENDPROC;
```

## Rationale

The style guide asks for a `:DECLARE` for every local variable. STARLIMS
runs code without one, so the omission is silent, and a misspelt target of
`:=` looks the same: the value goes to a variable nobody reads.

It is opt-in because much working code declares little: on the production
corpus it reports about a third of the scripts, a dozen names in each. A
script can also assign a variable that the script calling it declared,
which one file does not show (DECISIONS.md D10), so the message says
"nowhere in this file" and no more. For the same volume it is no part of
`--strict`, whose budget (feature.cli_contract) it would break.
