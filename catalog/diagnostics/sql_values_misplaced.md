---
id: diag.sql_values_misplaced
title: Values array in the wrong argument of a SQL function
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/sql_values_misplaced_test.go
history:
  - date: 2026-12-24
    ref: "issue #402"
    note: >-
      New. `RunSQL(sSQL, {sId})` passes the values as the connection name
      and fails each time it runs; no rule reported it. An error by
      default, so breaking under D16. On the production corpus 2 of 6,228
      files get it, one call each, `LSearch` and `SQLExecute` with the
      values third; both calls fail when they run.
issues:
  - 402
---

## Behavior

Flags an array literal written in an argument of a SQL function that takes
something else, where the call raises each time it runs:

- a string argument (the connection name of `RunSQL`, `LSelect`,
  `LSelect1`, `LSelectC`, `LSearch`, `GetDataSetEx`, `GetNETDataSet`,
  `GetDataSetXMLFromSelect` and `SQLExecute`, or the statement itself);
- a boolean argument, such as the third of `SQLExecute`;
- `aFieldList`, the second argument of `LSelect` and `LSelectC`, which is
  not implemented and refuses any array.

The message names the argument and says where the function takes the values
of its `?` placeholders: `RunSQL(sSQL,, {...})`, `LSelect(sSQL,,, {...})`.
`SQLExecute` takes none, and the message points at `?sName?` and at the
functions that do. The range is the array literal, with any parentheses
around it. Names are matched without regard to letter case, in code blocks
too.

It must NOT flag:

- the values in their place, or an argument skipped before them;
- the second argument of `LSearch`, the default value, which may be of any
  type;
- `GetDataSet` and the other functions that take the values second;
- a variable or a call in the argument: what it holds is not known here;
- a method or a procedure of the same name (`oDb:RunSQL(...)`).

## Examples

### Flags

```ssl
:DECLARE sStatus, sId;
RunSQL("UPDATE Samples SET Status = ? WHERE Id = ?", {sStatus, sId});
```

### Flags

```ssl
:DECLARE sStatus, aRows;
aRows := LSelect("SELECT Id FROM Samples WHERE Status = ?",, {sStatus});
```

### Flags

```ssl
:DECLARE sStatus, aRows;
aRows := SQLExecute("SELECT Id FROM Samples WHERE Status = ?",, {sStatus});
```

### Does not flag

```ssl
:DECLARE sStatus, sId, aRows, aValues, vName;
RunSQL("UPDATE Samples SET Status = ? WHERE Id = ?",, {sStatus, sId});
aRows := LSelect1("SELECT Id FROM Samples WHERE Status = ?",, {sStatus});
aRows := LSelect("SELECT Id FROM Samples WHERE Status = ?",,, {sStatus});
vName := LSearch("SELECT Name FROM Samples WHERE Id = ?", {"none"},, {sId});
aRows := GetDataSet("SELECT Id FROM Samples WHERE Status = ?", {sStatus});
aValues := {sStatus};
aRows := LSelect1("SELECT Id FROM Samples", aValues);
```

## Rationale

The functions differ in where the values go: second in `GetDataSet`, third
in `RunSQL` and `LSelect1`, fourth in `LSelect` and `LSearch`. The mistake
is easily made, compiles, and shows only when the line runs. An array
literal can never be right in these arguments, so the finding is an error,
and only a literal is judged.
