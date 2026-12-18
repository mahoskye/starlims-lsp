---
id: feature.rename
title: Rename
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/code_block_names_test.go
  - internal/server/index_freshness_test.go
  - internal/providers/occurrences_test.go
  - internal/providers/identifier_roles_test.go
  - internal/providers/rename_test.go
  - internal/server/cross_file_test.go
  - internal/server/utf16_output_test.go
  - internal/server/server_state_test.go
  - internal/server/symbol_cursor_test.go
  - internal/server/rename_left_calls_test.go
  - internal/server/rename_datasource_callers_test.go
history:
  - date: 2025-12-05
    ref: "vs-code-ssl-formatter#40"
    note: Rename limited to procedure scope for local variables and
      parameters; only :PUBLIC variables and procedure names rename
      file-wide.
  - date: 2026-02-02
    ref: "fb59a52 (v0.2.0)"
    note: textDocument/rename and prepare-rename added — context/symbol
      validation, new-name validation, scope-aware edits via the shared
      reference search.
  - date: 2026-07-02
    ref: "issue #43"
    note: Rename edits no longer touch comments or unrelated strings — the
      shared reference search classifies every match against lexer tokens;
      DoProc/ExecFunction dispatch string targets are still renamed.
  - date: 2026-07-24
    ref: "issue #125"
    note: Cross-file rename for procedure subjects — the single-document
      rule is lifted. Dotted dispatch sites across the workspace are edited
      (last segment only), computed from each file's current content at
      request time. Conservative by design — ambiguous sites are skipped,
      and class-file procedures refuse the cross-file path because
      obj:Method()/Base:Method() call sites are invisible. Prepare-rename
      gains the dispatch-target last-segment carve-out (A4 narrowed to
      non-dispatch strings).
  - date: 2026-08-28
    ref: "issue #184 (expression AST consumers)"
    note: >-
      Identifier occurrences are now classified by role from the
      expression tree (parser.IdentifierRoles): a variable reference, a
      member name, a call callee, a class name, a declared name, or a
      procedure header. Word matching could not separate a variable
      `sName` from the property in `oRec:sName` or from a like-named
      procedure, so this behavior acted on occurrences of a different
      symbol. Positions the tree cannot resolve stay unclassified and
      keep the prior word-match behavior.
  - date: 2026-10-13
    ref: "issues #255, #258"
    note: >-
      Role-aware end to end. The server's procedure-subject choice now
      consults the identifier role, so a member access or a variable
      spelled like a procedure no longer renames the procedure workspace-
      wide (A19); member names are never renameable (A20); a dispatch
      string counts as a procedure occurrence, so a variable rename leaves
      `DoProc("Calc")` alone (A18). Also: rune columns after non-ASCII
      text (A21), file-wide subjects skip procedures that shadow them with
      a local (A22), Rename repeats prepare's string/comment guard (A23),
      and NIL / built-in class names are rejected as new names (A5).
  - date: 2026-10-13
    ref: "issue #307"
    note: >-
      Edit and prepare-rename ranges count UTF-16 code units (A24),
      closing the position-encoding Known gap. Word-match edits carried
      byte columns and token-based ones rune columns, so text before a
      site on the same line could shift an edit; each document's edits
      are now converted against that document's own text, including
      closed files in a cross-file rename.
  - date: 2026-11-27
    ref: "issue #378"
    note: >-
      The dotted literals and operators are rejected as the behavior text
      always required (A25). The word under the cursor was taken without
      its dots, so the `T` of `.T.` and the `AND` of `.AND.` passed for
      identifiers: prepare-rename offered them and a rename rewrote every
      `.T.` in the file. The shared reference search had the same blind
      spot from the other side: renaming a variable spelled `t`, `f`,
      `and`, `or` or `not` also rewrote the dotted token of that spelling
      (A26). The token under the cursor now decides, and a word match
      inside a keyword, literal or operator token is never an occurrence.
  - date: 2026-12-15
    ref: "v0.34.0 review"
    note: >-
      Follows the reference search into code blocks and `?name?`
      placeholders, and stays out of :REGION text, labels, module paths and
      block names (A27, A28), which are not renameable themselves (A29). A
      new name already in use where the symbol is used is refused (A30). A
      procedure can be renamed again before its file is saved, and copies
      outside the workspace or in dot-directories no longer make its callers
      ambiguous (A31).
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      The byte-order mark of a closed file is not counted as a column (A32).
      The edit landed one character late: `Calc;` became `CZed`.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      Works from inside a code block (A33). It was refused there, though a
      rename from outside already edited the uses in the block.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      A class field is not renamed (A34). From its `:DECLARE` the rename
      changed the declaration and left every `Me:field` use, with no
      error: the class then declared a name nothing used.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A SQL data source's parameter is renamed with its `@name`
      placeholders, all or none (A35). The file was read as SSL: a
      `/* ... */` comment in the header took the `:PARAMETERS` line with
      it and only the SQL changed, a comment in the SQL took the rest of
      the query and only the declaration changed, and a column spelled
      like the parameter was renamed with it. An independent checker found
      the first; the other two came with reading the cause. A further
      checker found two more, mended with them: the bare value of a
      builder directive spelled like the parameter was renamed too, and a
      new name that was already an `@name` of the SQL was taken from the
      declaration and refused from the placeholder (A36).
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      In an open document that keeps its byte-order mark, the edit lands
      on the name (A37). On the first line it landed one place to the
      left: `:PARAMETERS sDay, nLab;` became `:PARAMETERS sDay,zNewb;`.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Rename refuses wherever prepare-rename refuses (A39): asked without
      prepare from a comment or a string that spells a procedure, from a
      1-part dispatch target or from the folder or script part of a dotted
      target, it renamed the procedure in every file. A11 changed: the calls
      a rename leaves are no longer left without a word. The server shows a
      `window/showMessage` warning that says how many calls were left and in
      which files (A40). Fewer are left: outside the canonical layout a
      3-part target is told apart by the folder it names
      (feature.cross_file_resolution), so of `Orders/Helpers.ssl` and
      `Lab/Helpers.ssl` the call `Orders.Helpers.Total` is renamed with the
      first. In a SQL data source the `@` of a placeholder starts a rename
      as its name does (A38). The known gap "A data source's callers" is
      withdrawn: `RunDS` passes values by position, a caller writes no
      parameter name, and a rename of the parameter rightly edits the data
      source alone (A41).
issues: ["#43", "#125"]
---

## Behavior

- Rename MUST support: `:DECLARE` variables, `:PARAMETERS` parameters,
  `:PUBLIC` variables, procedure names, and other user-defined identifiers.
  Variables and parameters rename within the current file only; procedure
  subjects extend cross-file through dispatch call sites (below).
- Prepare-rename MUST reject before a new name is requested when the cursor
  is on a keyword, built-in function, built-in class, literal (`.T.`, `.F.`,
  `NIL`), operator, `Me`, `Base`, or `Constructor`, or when the cursor is
  inside a comment or a NON-DISPATCH string literal. The one string
  carve-out: the LAST segment of a dotted `DoProc`/`ExecFunction` target
  string is renameable — prepare returns the segment range and the segment
  as placeholder. Cursor on earlier segments (category/script) still
  rejects: script rename is a file rename, out of scope. 1-part dispatch
  strings also still reject — a same-file rename starts from the
  identifier, not the string.
- A keyword, literal or operator is rejected on every part of its token.
  The letters between the dots of `.T.`, `.F.`, `.AND.`, `.OR.` and `.NOT.`
  are part of the token, not an identifier of their own, exactly as the
  `IF` of `:IF` is. The one position that still renames is a cursor that
  also touches an adjacent identifier (the end of `.NOT.` in
  `.NOT.bDone` is the start of `bDone`): the identifier is the subject.
- Prepare-rename MUST also reject the member name of a `:` access
  (`oRec:Name`): the receiver's type is not resolved, so a rename would
  edit every like-spelled member in the file, built-in .NET properties
  included (D10). `Rename` itself repeats these guards — a request from a
  comment, a string, a member name, or a keyword, literal or operator
  token produces no edits even when the client skipped prepare. The rule
  is whole: wherever prepare-rename answers null, rename answers no edits,
  in this file or in any other. That takes in a 1-part dispatch string,
  the category and script segments of a dotted one, and a word of prose
  that spells a procedure other files call.
- A field of a class (a name its file declares outside every procedure)
  MUST be rejected by prepare-rename and by rename, and rename MUST answer
  an error that says so. Every use of a field is a member access
  (`Me:field` in the class and the classes that inherit it, `obj:field`
  wherever an object of the class goes), which is never renamed, so the
  declaration alone would change. A parameter or local that has the
  field's name is a symbol of its own and renames as any other.
- The new name MUST be validated: a legal SSL identifier (letter or `_`
  first, then alphanumerics/`_`), not a keyword, not a built-in function
  name, not a built-in class name, not `NIL`, and not
  `Me`/`Base`/`Constructor`; otherwise the rename MUST be rejected with no
  edits.
- The new name MUST NOT already name another symbol of the same kind where
  the renamed one is used: a variable in the same scope, a procedure of the
  file, or a parameter of a code block that uses the variable. The two would
  become one symbol. The server answers with an error that names the
  conflict. Changing only the casing of a name is not a conflict.
- Rename and prepare-rename work with the cursor inside a code block
  (`{|x| ...}`). A parameter of the block is renamed in that block only; its
  new name MUST NOT be a name in use in the enclosing procedure, or one a
  nested block would capture. Members, strings, comments, keyword letters
  and built-in functions in a block are refused as they are outside one.
- Labels, class names, `:INCLUDE` / `:INHERIT` paths, and the names of
  `:REGION` and `:BEGININLINECODE` blocks are not renameable: other text
  refers to them by name (`Branch("LABEL Done")`, `GetRegion("Sql")`, a script
  file) where no edit here reaches.
- Edits MUST be scope-aware: renaming a local variable or parameter changes
  occurrences only within its declaring procedure; a same-named local in
  another procedure MUST NOT be touched. `:PUBLIC` variables, script-level
  variables, and procedure names rename file-wide — except inside a
  procedure that declares its own local or parameter of that name, whose
  occurrences belong to that local (definition's precedence, A4).
- Occurrences are classified by identifier role (shared with
  feature.references): a variable and its declarations are one symbol, a
  procedure with its call sites and `DoProc`/`ExecFunction` dispatch
  strings another, and a member name or class name neither. A rename
  edits only occurrences of the subject's own role family. The server's
  cross-file procedure path is taken only when the cursor's role is a
  procedure header, a call callee, or unclassified (a dispatch string).
- Edit ranges are character columns: a non-ASCII character earlier on the
  line never shifts an edit.
- Matching MUST be case-insensitive; every case variant of the old name is
  replaced with the exact casing the user supplied.
- Renaming a procedure MUST also update its `DoProc("Name")` /
  `ExecFunction("Name")` string targets — they are the only legal call
  syntax, so leaving them behind would silently break dispatch.
- Rename MUST NOT modify unrelated string literal or comment content that
  happens to contain the old name. Edits come from the shared reference
  search, which classifies each text match against the lexer tokens: comment
  matches are dropped, and string matches are dropped unless the string is
  the first argument of `DoProc`/`ExecFunction` (case-insensitive) and the
  match spans the entire string content — the dispatch-target case above —
  or the match is the variable of a `?name?` SQL placeholder, which
  `SQLExecute` looks up by name: leaving it behind would break the query.
  A match inside a keyword, literal or operator token is dropped too:
  renaming a variable `t` leaves every `.T.` as it is.
- Procedure renames extend cross-file: dotted `DoProc`/`ExecFunction`
  sites across the workspace whose target resolves UNAMBIGUOUSLY (a single
  resolution candidate, equal to the renamed definition) are edited — the
  last segment only; quotes and category/script segments untouched.
  Ambiguously-resolving sites MUST be skipped — editing a site that might
  target a different same-named procedure would corrupt that call. Dotted
  self-sites inside the definition file are edited too.
- A skipped site is not skipped without a word. When the rename leaves
  one or more calls that have the renamed procedure among their
  candidates, the server answers with the edit and shows a
  `window/showMessage` warning: how many calls were left, of which
  procedure, and each file with its count, named by its path below the
  workspace root. The message is sent with the answer, just before it on
  the wire. A call that resolves to another script alone is not a call of
  this procedure and is not counted. Nothing is shown when nothing is
  left.
- Every cross-file edit MUST be computed from the file's current content
  at request time — open buffers from the live parse, closed files re-read
  from disk — never from indexed positions; a site that vanished on disk
  produces no edit.
- Procedures defined in `:CLASS` files MUST refuse the cross-file path:
  their methods are called from other scripts as `obj:Method()` /
  `Base:Method()`, and rename edits none of those calls, so a
  workspace-wide rename would silently break those callers. References
  lists the ones whose class the code settles (feature.references
  A32); rename does not act on that list. Same-file rename inside the
  class file remains available (its blind spot predates this feature; see
  Known gaps).
- Without a workspace index, rename behaves exactly as the single-file
  contract: a single WorkspaceEdit against the current document.
- Edit and prepare-rename ranges count characters in UTF-16 code units, the
  encoding the server advertises. Each document's edits are converted
  against that document's current text — the open buffer, or the file on
  disk for a closed file — so a character outside the Basic Multilingual
  Plane earlier on the line cannot shift an edit (issue #307).
- In a SQL data source (`feature.diagnostics_pipeline`, the header then
  SQL), a parameter is its declaration in `:PARAMETERS` and each `@name`
  in the SQL. The header is read as the diagnostics read it, so a comment
  among its statements hides nothing; of the SQL only the `@name`
  placeholders are read, the ones `datasource_undeclared_placeholder`
  reads: outside a string and a comment, and not `@@name`. A column or a
  SQL word spelled like a parameter, the text of a string, a commented
  `@name` and a `?name?` (not substituted there) are not uses. Neither is
  the bare value of a builder directive: `:TABLENAME := nLab;` names a
  table.
  Rename from the declaration or from a placeholder edits the declaration
  and every placeholder, whatever its letter case, and nothing else; on a
  column or a word of the SQL there is nothing to rename. A new name that
  is already another parameter or an `@name` of the SQL, declared or not,
  is refused with the error that names it, from the declaration and from
  a placeholder alike; a column's name is free, and so is the parameter's
  own name in other letters. The `@` of a placeholder belongs to its
  name (feature.references A29): prepare-rename on it answers the name's
  range, and the edit leaves the `@` in the SQL.
- A rename of a data source's parameter edits the data source alone.
  `RunDS(sName, aValues)` gives the values by position, in the order of
  `:PARAMETERS`, so no caller writes a parameter's name. A string in a
  caller's array that spells the parameter is a value: in
  `RunDS("Lab.Orders", {{"nLab", 2}})` the first parameter receives the
  array `{"nLab", 2}`.

## Acceptance

- A1: Given `:DECLARE sOutput;` (or a `:PARAMETERS` name) used several times inside one procedure, when the user renames it, then the declaration and every in-procedure occurrence (any casing) are replaced with exactly the supplied new name.
- A2: Given two procedures each declaring a local `sValue`, when the user renames `sValue` inside the first procedure, then no occurrence in the second procedure is modified — matches outside the declaring procedure's scope must not be touched.
- A3: Given the cursor on a keyword, built-in function, or `Me`/`Base`/`Constructor`, when prepare-rename is invoked, then the rename is rejected before a new name can be entered.
- A4: Given the cursor inside a comment or a non-dispatch string literal (including a 1-part dispatch string), when prepare-rename is invoked, then the rename is rejected.
- A5: Given a valid rename target, when the user supplies `IF`, `Len`, `my-var`, `NIL`, or a built-in class name such as `Email` as the new name, then the rename is rejected and no edits are produced.
- A6: Given `:PROCEDURE CalcTotal;` or a `:PUBLIC` variable referenced across the file, when the user renames it, then all file-wide identifier occurrences are updated.
- A7: Given a procedure rename with a `DoProc("CalcTotal")` call present, when the rename executes, then the name inside the dispatch string is updated too (exactly the name, quotes untouched), keeping the call working.
- A8: Given an unrelated string such as `"sName is a variable"` or a comment mentioning the old name, when a rename of `sName` executes, then that string/comment content is NOT edited.
- A9: Given the cursor on the last segment of `ExecFunction("CAT.SCRIPT.CalcTotal")`, when prepare-rename is invoked, then the segment range and `CalcTotal` as placeholder are returned.
- A10: Given a procedure renamed from its declaration with a dotted dispatch site in another (closed) file, when the rename executes, then the WorkspaceEdit spans both files — the caller edit replaces the last segment only, with quotes and the `CAT.SCRIPT.` prefix intact and exactly the supplied casing.
- A11: Given a dispatch site whose target resolves to multiple candidate files, when the rename executes, then that site receives no edit, and when the renamed procedure is one of the candidates the site is counted in the message the server shows (A40).
- A12: Given a procedure defined in a `:CLASS` file, when a rename is requested from its declaration, then edits stay within the class file; when requested from a dispatch string targeting it in another file, then the rename is refused with no edits.
- A13: Given no workspace index, when a procedure rename executes, then the WorkspaceEdit targets the current document only, identical to the single-file behavior.
- A14: Given a dotted dispatch self-site inside the definition file, when the rename executes, then its last segment is edited alongside the declaration and identifier uses.
- A15: Given the cursor on a category or script segment of a dotted dispatch string, when prepare-rename is invoked, then the rename is rejected.
- A16: Given a caller file rewritten on disk after indexing (site moved, no re-index), when the rename executes, then the edit is computed at the site's fresh position from current disk content.
- A17: Given a variable `sName` and a member access `oRec:sName` in the same file, when the variable is renamed, then the member access is NOT edited — a property belongs to the receiver's type, not to the file's variable of that spelling.
- A18: Given a variable `sName` and a `:PROCEDURE sName;` in the same file, when the variable is renamed then the procedure header and its call sites (including a `DoProc("sName")` dispatch string) are NOT edited, and when the procedure is renamed then the variable's declaration and uses are NOT edited.
- A19: Given a workspace index and the cursor on a member access (`oRec:CalcTotal`) or a variable spelled like a procedure of the file, when the rename executes, then neither the procedure header nor any dispatch site in any file is edited — only the subject's own symbol is.
- A20: Given `oA := Email{};` and `oA:Subject := "x";`, when prepare-rename or rename is invoked on the member name `Subject`, then it is rejected and no edits are produced — member names are never renamed.
- A21: Given `sName := "Größe" + sName;`, when `sName` is renamed to `sNew`, then the result is `sNew := "Größe" + sNew;` — edit ranges are character columns, never byte offsets.
- A22: Given `:PUBLIC gCount;` used at file level and a procedure that declares its own `:DECLARE gCount;`, when the public is renamed, then that procedure's local declaration and uses are NOT edited.
- A23: Given a rename request positioned inside a comment or a non-dispatch string (prepare skipped by the client), when the rename executes, then no edits are produced.
- A24: Given an emoji (one character, two UTF-16 code units) before an occurrence on the same line — in the current document, or in a closed caller file reached by a cross-file rename — when prepare-rename or rename runs, then the returned range and every edit start and end at the occurrence's UTF-16 offsets, not one unit early (issue #307).
- A25: Given the cursor on any letter of `.T.`, `.F.`, `.AND.`, `.OR.` or `.NOT.` (either side of the letters, in any casing), when prepare-rename is invoked, then it is rejected, and a rename request at the same position produces no edits — `NIL` and `:IF` behave the same; a cursor at the end of `.NOT.` that is also the start of `bDone` in `.NOT.bDone` still renames `bDone` (issue #378).
- A26: Given a variable spelled like the letters of a dotted token (`t`, `f`, `and`, `or`, `not`) used beside `.T.`, `.F.`, `.AND.`, `.OR.` and `.NOT.`, when the variable is renamed, then its declaration and uses are edited and no dotted token is — the result still compiles (issue #378).
- A27: Given a variable used in a code block beside a like-named member and string (`{|o| o:Total + Total + Len("Total")}`), in `?Total?` placeholders, and spelled like a word of a `:REGION` payload, a label, and an `:INCLUDE` path, when the variable is renamed, then its declaration, uses and placeholders are edited and nothing else is.
- A28: Given a procedure that declares a local of its own name, when it is renamed from its header, then the header and its `DoProc` targets are edited and the local is not.
- A29: Given the cursor on a `:LABEL` name, a `:CLASS` name, a word of an `:INCLUDE` or `:INHERIT` path, or a `:REGION` or `:BEGININLINECODE` name, when prepare-rename or rename is invoked, then it is rejected and no edits are produced.
- A30: Given a procedure with locals `sId` and `sName`, when `sId` is renamed to `sName` (any casing), then the request fails with an error and no edits; renaming it to `SID`, or to a name only another procedure uses, succeeds; renaming a variable to the parameter name of a code block that uses it fails.
- A31: Given a procedure renamed in an open document, saved or not, when it is renamed again, then its dispatch sites in other files are still edited; given a copy of the file under a dot-directory or outside the workspace that was opened and closed, when the procedure is renamed, then its dispatch sites are still edited.
- A32: Given a closed file that starts with a UTF-8 byte-order mark and has an occurrence on its first line, when a cross-file rename edits it, then the edit range counts from the first character after the mark.
- A33: Given the cursor inside a code block, when a variable declared outside it is renamed, then its declaration and every use are edited; when a parameter of the block is renamed, then only that block's parameter list and uses are, and a name the block already uses is refused; a member, string, comment, dotted-literal letter or built-in function there is rejected by prepare-rename and rename.
- A34: Given a class file with `:DECLARE nCount;` outside every procedure and `Me:nCount` in its methods, when prepare-rename or rename is invoked on `nCount` in the `:DECLARE`, then prepare-rename answers null and rename fails with an error that names the field, and no edits are produced; a parameter or local of the same name in a method is renamed as any other, and the `Me:nCount` beside it is left alone.
- A35: Given a SQL data source `:PARAMETERS sDay := "", nLab := 1;` over `SELECT nLab FROM T /* the day */ WHERE N = '@nLab' AND L = @nLab`, with or without a `/* ... */` comment above, before, inside or after the `:PARAMETERS` statement, when `nLab` is renamed from its declaration or from `@nLab`, then the declaration and the placeholder are edited and the column, the string and the comment are not, nor a directive value `:TABLENAME := nLab;` above; rename and prepare-rename on the column `nLab` and on the directive's value answer nothing.
- A36: Given a SQL data source `:PARAMETERS sDay := "", nLab := 1;` over `SELECT A FROM T WHERE D = @sDay AND L = @nLab AND Z = @zzz`, when `sDay` is renamed to `zzz`, `ZZZ` or `nLab` from its declaration or from `@sDay`, then no edit is returned and the error names the new name; renamed to `SDAY`, or to the name of a column, it is renamed.
- A37: Given an open document whose text starts with U+FEFF and declares `nLab` on its first line, when `nLab` is renamed, typed over behind the mark and renamed again, then each edit replaces the name and nothing else, and the mark stays the first character (`feature.diagnostics_pipeline` A40 has the rule for every feature).
- A38: Given a SQL data source `:PARAMETERS sDay := "", nLab := 1;` over `... AND L = @nLab`, when prepare-rename and rename are invoked on the `@` of `@nLab`, then prepare answers the range of `nLab` without the `@`, and the rename edits the declaration and the placeholder's name and leaves the `@`; on the first `@` of `@@nLab`, on an `@` in a string, in a comment, in the header or standing alone, and on an `@` in a script, both answer nothing.
- A39: Given a procedure `Total` with a caller in another file, when rename is invoked without prepare from a comment or a plain string that spells `Total`, from a 1-part `DoProc("Total")` target, from the folder or the script segment of `"Orders.Helpers.Total"`, from a keyword or from a built-in function, then no edit and no error is returned, as prepare-rename answers null at each; from the header and from the last segment of the dotted target both files are still edited.
- A40: Given `Orders/Helpers.ssl` and `Lab/Helpers.ssl` outside the canonical layout, each with a procedure `Total`, and callers `"Orders.Helpers.Total"`, `"orders.helpers.total"`, `"Lab.Helpers.Total"` and three `"Helpers.Total"` in two files, when `Total` of `Orders/Helpers.ssl` is renamed from its header or from a caller, then the two calls that name `Orders` are edited, the call that names `Lab` and the three that name no folder are not, and one `window/showMessage` warning says that 3 calls of `Total` were left, in `Main.ssl (2)` and `Reports/Monthly.ssl (1)`; no message is shown when no call is left; and a call is still left, with the message, where the folder does not settle it: two folders of one name, a folder that holds no such script, a folder further up, and a 2-part target between two scripts of the canonical layout.
- A41: Given a data source `Lab/Orders.ds`, SQL or SSL, with `:PARAMETERS nLab := 1;` and a caller, open or closed, with `RunDS("Lab.Orders", {2})`, `RunDS("Lab.Orders", {{"nLab", 2}})` and `RunDS("Lab.Orders", {"nLab"})`, when `nLab` is renamed in the data source, then the data source alone is edited and no message is shown; references of the parameter list nothing in the caller; and on `"nLab"` in the caller no feature answers.

## Rationale

Scope-limited rename (vs-code-ssl-formatter#40, 2025-12-05) exists because
SSL locals are procedure-scoped: a file-wide textual rename of `sValue`
would corrupt unrelated procedures that happen to reuse the name. Rejecting
at prepare-rename keeps invalid targets (built-ins, keywords, string and
comment interiors) from ever reaching the edit stage, and new-name
validation prevents producing code that cannot parse or that shadows the
330-function built-in inventory. Dispatch strings are updated on procedure
rename for the same reason references counts them (feature.references/A7):
`DoProc("Name")` is the call site, and a rename that breaks every call is
worse than no rename. The flip side — unrelated strings and comments must
stay untouched — was the same context-awareness defect tracked for
references; issue #43 fixed it at the shared reference search (the same fix
resolves feature.references/A9), preserving A7 (dispatch strings ARE
renamed).

Cross-file rename (issue #125) inverts references' liberality: a missed
reference costs a click, a wrong edit corrupts a call site, so only
unambiguous resolutions are written (the issue #125 unambiguous-write
rule) and class-file procedures refuse the cross-file path outright (the
issue #125 class-file gate) — an honest refusal beats a rename that
silently breaks every `obj:Method()` caller it cannot see. Edits are always
recomputed from current content because the index may be stale against
unsaved or external changes; emitting edits from indexed positions could
splice the new name into the wrong bytes.

## Known gaps

- **Placeholders do not start a rename.** A variable is not renamed from
  its `?name?` placeholder, though references, highlight and definition
  answer there: prepare-rename refuses every string but the last segment
  of a dotted dispatch target. A rename from code edits the placeholder.
- **Class-method channel.** `obj:Method()` / `Me:Method()` /
  `Base:Method()` calls are not edited by a rename; the issue #125
  class-file gate refuses cross-file rename for class-file procedures
  rather than break those callers, and a rename from a method's header
  still changes the class file alone and leaves them on the old name.
  References now finds the calls whose class is settled
  (feature.references A32), so the gate is relaxable for those.
- **Include-spliced 1-part calls.** A 1-part `DoProc("Foo")` in an includer
  of the definition file is a genuine runtime call but is out of rename's
  sight (1-part scoping rule) — renaming the procedure breaks it silently.
- **Concatenated dispatch strings.** `DoProc("CAT." + sName)` is never
  edited.
