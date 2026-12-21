---
id: feature.document_highlight
title: Document highlight
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/code_block_names_test.go
  - internal/providers/occurrences_test.go
  - internal/providers/document_highlight_test.go
  - internal/server/document_highlight_test.go
  - internal/server/symbol_cursor_test.go
  - internal/providers/class_navigation_test.go
  - internal/server/class_navigation_test.go
history:
  - date: 2026-12-14
    ref: "Phase B (ADR 0058 follow-up)"
    note: >-
      Initial textDocument/documentHighlight reusing scope-aware reference
      resolution and identifier roles with Read/Write classification.
  - date: 2026-12-15
    ref: "v0.34.0 review"
    note: >-
      Follows feature.references: code-block contents are highlighted by
      role, `?name?` placeholders are reads of the variable, and :REGION text
      is not highlighted (A7).
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      Answers with the cursor inside a code block, and classifies writes there
      (A8). It returned nothing, and an assignment in a block was a `Read`.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      In a SQL data source, highlight marks what references list: a
      parameter's declaration and its `@name` placeholders (A9). It
      marked the declaration alone and answered nothing on a
      placeholder, where references had come to list both.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      The cursor is read as references read it (feature.references A30):
      inside the variable of a `?name?` placeholder the variable's
      occurrences are highlighted (A11), where a string was always silent;
      on a word of a `RunDS` or dotted target that only spells a symbol
      nothing is. In a SQL data source the `@` of a placeholder highlights
      as its name does (A10).
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Classes highlight as references list them (A12). A member after `:`
      was always silent, so the calls of a method through `Me` and `Base`
      and the uses of a field were not marked, from the member or from the
      declaration.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A dotted dispatch call (`ExecFunction("Rep.Calc.Total")`) that
      references lists was not marked, from the header, from the call or in a
      file that only calls. Highlight now marks the dotted calls of the file
      that reach the procedure. Raised by an independent checker.
issues: []
---

## Behavior

The server answers `textDocument/documentHighlight` with all in-document
occurrences of the symbol under the cursor, classifying each occurrence as
`Write` (`3`) or `Read` (`2`):

- **Scope & role parity with references:** reuses `FindReferencesWithScope` (same-file,
  `includeDeclaration: true`) so local/parameter scope isolation, file-wide
  shadowing skips, identifier role separation (variable vs procedure vs member),
  case-insensitivity, and `DoProc`/`ExecFunction` dispatch string matching match
  `feature.references` exactly.
- **Write vs Read classification:**
  - `Write` (`3`): `:PROCEDURE` name declarations, `:PARAMETERS` / `:DECLARE` /
    `:PUBLIC` / `:DEFAULT` target declarations, left-hand assignment targets
    (`:=`, `+=`, `-=`, `*=`, `/=`, `^=`, `%=`), `:FOR` loop variables, and
    prefix/postfix `++`/`--` targets, and the parameter list of a code block.
  - `Read` (`2`): all other symbol references and procedure dispatch call sites.
- **Code blocks** (`{|x| ...}`) are read as code: the cursor may be inside
  one, and an occurrence there is classified by the code around it.
- **Classes:** on a method, a field or a class that references follow
  (`feature.references`, "Classes"), the highlights are the references in
  this document: a method's header and its calls through `Me`, `Base` and
  a variable whose class is settled, a field's `:DECLARE` and its member
  uses, the name on `:CLASS` and the creates and inherits of the class,
  whether the cursor is on the declaration or on a site, and whether the
  declaration is in this document or in another. Only this document is
  searched. The name on `:PROCEDURE`, `:CLASS` and in `:DECLARE` and the
  target of an assignment (`Me:nSeen := …`) are `Write`, anything else
  `Read`.
- **Silence rules:** cursor inside a comment, inside a string or a `:REGION`
  body that is not a use, on a member after `:` that reaches nothing the
  workspace declares, or on a keyword/literal/operator
  token (`.T.`, `.F.`, `.AND.`, `.OR.`, `.NOT.`) returns empty/nil. The strings
  that are uses are a 1-part dispatch target and the variable of a `?name?`
  placeholder (`feature.references` A30, A31). Unknown URIs return nil.
- **SQL data sources:** the file is read as references read it
  (`feature.references` A28): the header, and of the SQL the `@name`
  placeholders alone. On a parameter or its placeholder the declaration
  is `Write` and each placeholder `Read`; a word of the SQL, a column
  spelled like a parameter and a `--` comment have no highlight. The `@`
  of a placeholder belongs to its name (`feature.references` A29).
- **UTF-16 positions:** all returned ranges are converted to UTF-16 code units
  at the protocol boundary.

## Acceptance

- A1: Given server initialization, when capabilities are inspected, then `documentHighlightProvider` is advertised as `true`.
- A2: Given a procedure with a local or parameter variable declared, assigned (`:=`/`+=`/`++`), and read, when `textDocument/documentHighlight` is requested on it, then only occurrences inside that procedure are returned, with declarations and mutation targets tagged `Write` and reads tagged `Read`.
- A3: Given a `:PUBLIC` or top-level variable shadowed by a local in one procedure, when `textDocument/documentHighlight` is requested on the top-level variable, then highlights cover top-level and non-shadowing procedures while skipping the shadowing procedure.
- A4: Given a procedure declared with `:PROCEDURE` and called via `DoProc("Name", ...)`, when `textDocument/documentHighlight` is requested on either site, then the declaration is highlighted as `Write` and dispatch calls as `Read`, without highlighting like-named variables or `:Name` member accesses.
- A5: Given a cursor inside a comment, a non-dispatch string, a `:member` access, or a dotted literal/operator (`.T.`, `.F.`, `.AND.`, `.OR.`, `.NOT.`), when `textDocument/documentHighlight` is requested, then no highlights are returned.
- A6: Given a line with non-ASCII and astral characters before highlighted occurrences, or an unopened URI, when `textDocument/documentHighlight` is requested, then ranges align in UTF-16 code units and unopened URIs return nil safely.
- A7: Given a variable used in a `?name?` SQL placeholder and in a code block beside a like-named member, when `textDocument/documentHighlight` is requested on it, then the placeholder and the variable in the block are highlighted as `Read` and the member is not.
- A8: Given the cursor inside a code block, when `textDocument/documentHighlight` is requested on a parameter of the block, then its parameter list is `Write` and its uses in the block are `Read`; on a variable declared outside, every occurrence is returned and an assignment in the block is `Write`; on a member or a string's text there, the result is empty.
- A9: Given a SQL data source `:PARAMETERS sDay := "", nLab := 1;` over `SELECT nLab FROM T WHERE L = @nLab`, when `textDocument/documentHighlight` is requested on `nLab` in the declaration or in `@nLab`, then the declaration (`Write`) and the placeholder (`Read`) are returned, the ranges references return, and the column is not.
- A10: Given a SQL data source `:PARAMETERS sDay := "", nLab := 1;` over `... AND L = @nLab`, when `textDocument/documentHighlight` is requested on the `@` of `@nLab`, then the declaration (`Write`) and the placeholder's name (`Read`) are returned, as from the `n` after it; on the first `@` of `@@nLab`, on an `@` in a string, in a comment, in the header or standing alone, and on an `@` in a script, nothing is returned.
- A11: Given a parameter `sId` used in code, in `SQLExecute("... b = ?sId? ...")` and in a `:REGION` body holding `?sId?`, when `textDocument/documentHighlight` is requested on each letter of the name inside either placeholder, then the highlights are the ones requested on the use in code; requested inside a bare `DoProc("Calc")` target, they are the ones the procedure's header gives.
- A12: Given a class with `:DECLARE nSeen;`, `:INHERIT Rules.BaseRule;` and methods that call `Me:Days(1)`, `Base:Days(2)`, `Me:Twice()` and assign and read `Me:nSeen`, and a script that creates an object of a class and calls it, when `textDocument/documentHighlight` is requested on a method's header, on the method name of a `Me:`, `Base:` or settled-variable call, on a field's name in its `:DECLARE` or in a member use, on the name on `:CLASS`, on a `CreateUdObject` string or on an `:INHERIT` path, then the ranges are exactly the ones references return in that document, with the name on `:PROCEDURE` and `:CLASS`, the field's `:DECLARE` and an assigned member `Write` and every other one `Read`; on a member of a receiver nothing settles nothing is returned.

## Rationale

Document highlight gives immediate visual feedback for variable lifetime,
mutations, and same-file procedure dispatch calls while editing SSL. Reusing the
existing scope- and role-aware reference resolver keeps highlight behavior
strictly consistent with Find References and Rename without introducing a second
symbol matcher.
