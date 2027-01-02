---
id: diag.unknown_procedure
title: Call to a procedure the workspace does not have
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: warning
severity_overridable: true
suppressible: true
spec_options:
  workspace_calls.standalone: true
  workspace_calls.missing_procedures: ["Orders.Helpers.Totl"]
  workspace_calls.missing_methods: ["Rules.DueRule:Chek"]
tests:
  - internal/providers/unknown_procedure_test.go
  - internal/server/unknown_procedure_test.go
  - internal/server/dotted_category_folder_test.go
history:
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      New. No rule reported a call to a procedure or a method that is not
      there (a Request of the round). The SSL runner built from the
      compiler's source refuses a script with `DoProc("Nope")` and no
      procedure `Nope` ("Invalid method"); it fails
      `ExecFunction("Cat.Script.Nope")` when the line runs ("Procedure
      'Nope' was not found in script 'Cat.Script'") and `oRule:Nope()`
      likewise ("Method not found"). A warning
      and not an error, and from the workspace only: of 5,505 one-part
      `DoProc` calls in the production corpus's scripts that include
      nothing, one names no procedure of its file, and that file is one
      another script includes, calling a procedure of the script that
      includes it. A file by itself does not show that, so `--validate`
      does not run the rule. A class and a script that are not in the
      workspace, and a field, are not reported: a project often holds one
      part of a system, and a property can be added while the code runs.
      With the whole production corpus as the workspace the server gives
      21 findings in 12 of 6,228 files: 5 for a procedure its script does
      not have, 13 for a method on an object of a class that does not
      have it, 3 for `Me:` in a class whose parent does not have it. They
      are 15 names; in each case the script or class is the one the
      target names, in the folder it names, and no file on the way
      declares the name. Eleven of the names are called in one or two
      files and declared by none.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      The methods a property handler named by
      OverridePropertyHandlers calls to reach the property itself
      (`Me:_CallBuiltinSetProperty`, `_CallBuiltinGetProperty`,
      `_CallBuiltinIsProperty`), and `Me:Invoke()` and
      `Me:GetDynamicFieldNames()`, were reported as no method of the
      class, which does not compile; the SSL runner compiles the
      class and gives ["AB","AB",true]. They are methods every
      object has now, for a call on an object of the class too
      (unknown_method).
  - date: 2027-01-01
    ref: "issue #437"
    note: >-
      A plain folder named as a whole category with a dot counts as that
      category, as the rule already said. `Rain.Days.DaySum.Gone` was not
      judged there.
issues: []
---

## Behavior

Flags four calls that the workspace shows to name nothing. Each fails when
it is reached; the first and the last, per the SSL runner, already when
the file is compiled.

- `DoProc("Name")` with a one-part name, in a script: a procedure of the
  same script, or of a script it includes. Flagged when no such procedure
  is there, every `:INCLUDE` of the script (and what those include) was
  read, and no `:INCLUDE` anywhere in the workspace names this script: a
  script that is included runs as part of the one that includes it, and
  may call that script's procedures.
- `ExecFunction("Category.Script.Name")` or `DoProc(...)` with a target of
  three parts or more, whose category and script name a script in the
  workspace that has no procedure `Name`. Only the category reading counts
  (a script found by its name alone, or by its folder, may be another
  one); every script it names has to lack the procedure; a script that
  includes others is not judged, and neither is a class file
  (`execfunction_class_target`) or a data source.
- `oVar:Name(...)` on a variable whose class the procedure settles (every
  assignment to it is `CreateUdObject("Class", ...)` of one class;
  feature.call_graph), where that class and every class it inherits were
  read, with what they include, and none declares `Name`.
- `Me:Name(...)` or `Base:Name(...)` in a class that inherits or includes,
  where every `:INHERIT` on the way up names exactly one class file of the
  workspace, every `:INCLUDE` of the class and of its ancestors names a
  file that was read, and none of them declares `Name` (for `Base`: none
  of the classes it inherits). One step that cannot be read (a parent that
  is not in the workspace, a name two classes have, a class that inherits
  itself) and nothing is said of the class. A class that inherits and
  includes nothing is `unknown_method`'s, an error.

The range is the target string's content, or the method's name. Names are
compared without regard to letter case.

A file is the one a target names only where the target says it is: a
dotted `Category.Name` whose file is in that category, or, outside the
canonical layout, in a folder of that name. The index also finds a file by
its name alone in any category, which serves navigation; the rule does not
take such a file for the target, and reads a bare name (`:INHERIT
BaseRule;`) as naming nothing it can judge. This holds for the script of a
dotted call, a created object's class, every `:INHERIT` step and every
`:INCLUDE`.

What the workspace says is supplied by the server per document
(`DiagnosticOptions.WorkspaceCalls`, with `ReachedProcedures` for the
script's own includes), read from open buffers where a file is open and
from the index otherwise. Consumers without a workspace (`--validate`,
stdin), a document outside the workspace folders, and the time the
workspace is still being read leave it empty, and the rule is silent. The
reports follow the workspace as the other diagnostics that depend on other
files do (feature.diagnostics_pipeline A35).

It must NOT flag:

- a target whose script or class is not in the workspace (for a script,
  the opt-in `unknown_script`), is there more than once under the name, or
  is there only under another category;
- a two-part target (`Helpers.Total`, `Orders.Helpers`), which has two
  readings;
- a one-part `ExecFunction("Name")`, a target built by an expression, and
  a one-part `DoProc` in a class (`doproc_in_class`);
- a method every object has (`IsMethod`, `AddProperty`, ...; the
  `_CallBuiltinSetProperty`, `_CallBuiltinGetProperty` and
  `_CallBuiltinIsProperty` a property handler calls; `Invoke` and
  `GetDynamicFieldNames`, which compile and fail only when run) and
  `Constructor`;
- `Base:Name()` in a class with no `:INHERIT` (`base_requires_inherit`);
- a field of an object, read or written;
- a call on a receiver whose class is not settled: a parameter, a variable
  assigned anything else, a member of another object.

## Examples

### Flags

```ssl
:DECLARE nTotal;
nTotal := DoProc("AddUpp", {1, 2});
:RETURN nTotal;

:PROCEDURE AddUp;
	:PARAMETERS nA, nB;
	:RETURN nA + nB;
:ENDPROC;
```

### Flags

```ssl
:DECLARE nTotal;
nTotal := ExecFunction("Orders.Helpers.Totl", {1, 2});
:RETURN nTotal;
```

### Flags

```ssl
:DECLARE oRule, bDue;
oRule := CreateUdObject("Rules.DueRule");
bDue := oRule:Chek(Today());
:RETURN bDue;
```

### Does not flag

```ssl
:DECLARE nTotal, oRule, bDue;
nTotal := DoProc("AddUp", {1, 2}) + ExecFunction("Orders.Helpers.Total", {1, 2});
nTotal := nTotal + ExecFunction("Helpers.Totl", {1, 2}) + ExecFunction("Totl", {1, 2});
oRule := CreateUdObject("Rules.DueRule");
bDue := oRule:Check(Today()) .AND. oRule:IsMethod("Chek");
:RETURN bDue;

:PROCEDURE AddUp;
	:PARAMETERS nA, nB;
	:RETURN nA + nB;
:ENDPROC;
```

## Rationale

A call that names nothing is a mistake of one letter, and the editor has
the other file open or indexed. The rule is a warning because the server
sees a workspace, not the system the code runs in: it reports only where
the script or class is there to be read and lacks the name, and says
nothing where the answer could be in a file it does not have. That holds
for a class with parents too, although the runner refuses such a class
outright: the parent the workspace holds may not be the one on the
server.
