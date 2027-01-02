---
id: diag.unknown_script
title: Call to a script the workspace does not have
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: warning
severity_overridable: true
suppressible: true
config:
  - ssl.diagnostics.unknownScripts
spec_options:
  check_unknown_scripts: true
  workspace_calls.missing_scripts:
    - {target: "Orderz.Helpers.Total", category: "Orderz"}
    - {target: "Orders.Helperz.Total", category: "Orders", script: "Helperz"}
tests:
  - internal/providers/unknown_script_test.go
  - internal/server/unknown_script_test.go
  - internal/server/dotted_category_folder_test.go
history:
  - date: 2026-12-24
    ref: "issue #404"
    note: >-
      New, and off by default (D5). unknown_procedure says nothing of a
      target whose script is not in the workspace, since a project often
      holds one part of a system. Where the workspace holds all of it, a
      misspelt category or script is a mistake as a misspelt procedure is.
  - date: 2027-01-01
    ref: "issue #437"
    note: >-
      A script in a plain folder named as a whole category with a dot,
      `Rain.Days/DaySum.ssl`, is found. Each call to it was reported.
issues:
  - 404
---

## Behavior

Opt-in (`ssl.diagnostics.unknownScripts`). Flags the target string of an
`ExecFunction` or `DoProc` with two parts or more that names no script in
the workspace: neither `Category.Script`, `Category.Script.Name`, nor, with
two parts, `Script.Name`. A script's category is the one of the canonical
layout, and outside it the folder that holds the script, named as the whole
category or as its last part (feature.cross_file_resolution). The message
says which part was not found: the category, when the workspace has none of
that name, or the script, when the category is there. The range is the
target string's content. Names are compared without regard to letter case.

Go to definition is more liberal: for `Orderz.Helpers.Total` it goes to the
one `Helpers` there is. The call still fails when it runs, so it is
reported.

What the workspace says is supplied by the server per document
(`DiagnosticOptions.WorkspaceCalls`), from open buffers where a file is
open and from the index otherwise. Consumers without a workspace
(`--validate`, stdin), a document outside the workspace folders, and the
time the workspace is still being read leave it empty, and the rule is
silent. Reports follow the workspace (feature.diagnostics_pipeline A35).

It must NOT flag:

- a target whose script is there and lacks the procedure:
  `unknown_procedure` reports it;
- a two-part target whose first part a script is named for: its second
  part may be a procedure;
- a one-part name, and a target built by an expression;
- a data source or a class (`RunDS`, `CreateUdObject`).

## Examples

### Flags

```ssl
:DECLARE nTotal;
nTotal := ExecFunction("Orderz.Helpers.Total", {1, 2});
```

### Flags

```ssl
:DECLARE nTotal;
nTotal := DoProc("Orders.Helperz.Total", {1, 2});
```

### Does not flag

```ssl
:DECLARE nTotal, sName;
sName := "Orderz";
nTotal := ExecFunction("Orders.Helpers.Total", {1, 2});
nTotal := ExecFunction(sName + ".Helpers.Total", {1, 2});
nTotal := ExecFunction("Orderz", {1, 2});
```

## Rationale

The server sees a workspace, not the system the code runs in. In a
workspace that holds a part of one, every call into the rest would be
reported, so the rule is for those who know theirs is whole. It is a code
of its own, apart from `unknown_procedure`, so that turning it on, or
giving it another severity, leaves the rule that needs no such knowledge
as it is.
