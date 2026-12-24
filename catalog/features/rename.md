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
  - internal/server/rename_methods_test.go
  - internal/server/included_calls_test.go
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
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A three-part call that names another category is not renamed (A42).
      Navigation finds a script by its name when the named category has
      none (cross_file_resolution A6), and rename took that guess for
      certain: renaming `Core.Helpers`'s `Total` also rewrote
      `"Reports.Helpers.Total"`, a call to a script the workspace does not
      hold. Found by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Scripts joined by `:INCLUDE` are one script to rename (A43). A
      variable a script includes, or that an including script reads, was
      renamed in one file, and the SSL runner then failed with "Variable
      [gCap] is undefined!"; a procedure could take the name of one in an
      included script, and the runner refused the result with "Duplicate
      procedure quad". Found by an independent checker. A rename from a
      dispatch target that names no procedure, or more than one, answered
      null with no reason, and now says which (A44).
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      While the workspace is still being read, a rename of a procedure or of a
      variable declared outside every procedure is refused with the reason. A
      rename right after the server started edited 1 file of 4,001, then 1,413,
      then all of them, with no word that the edit was partial, and the
      :INCLUDE refusal let a shared variable go (the SSL runner: "Variable
      [gLimit] is undefined!"). Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Refused with the reason: a variable renamed to a name a script it
      includes declares (the SSL runner gave [1, 2] where it gave [1, 101]); a
      script-level variable that an included script reads, renamed in the
      includer alone ("Variable [gCfg] is undefined!"); a method renamed to a
      method of its parent, which then took its calls (the runner failed). A
      rename from a dotted call to a name the target script has says why, as
      from the header. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The include check went up one level only, so a procedure could take the
      name of one in a script two includes up ("Duplicate procedure pa" in the
      runner); it now goes through every level. A variable was refused the name
      of a parameter of an included procedure, which is that procedure's own
      (the runner gives the same result); only names declared outside the
      included script's procedures, or :PUBLIC, now count. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The :INCLUDE checks now read one set: the scripts that run with the
      file (what it includes, what includes it at any level, and what each of
      those includes), a bare `:INCLUDE Base;` among them. Before, a bare
      include joined nothing ("Duplicate procedure four" in the runner), and a
      variable shared as a :PUBLIC declared in a procedure, or never declared,
      was renamed in one file ("Variable [gZ] is undefined!"). A name a joined
      script has only as a procedure's parameter, local or name no longer
      refuses: the runner gives the same result. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A procedure of a script a class includes could take the name of a
      method the class inherits, and the parent's `Me:Area()` then reached it
      (the runner gave "Area 99" where it gave "Area 0"); it is refused now.
      Rename and prepare-rename took up to 4.7 s on a workspace where one
      script is included by 1,000 others, blocking every other request; the
      include map is now built in one walk and scripts without the name are
      not parsed, and both take 31 ms at most there. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      An :INCLUDE or :INHERIT whose path stands on the next line, or after a
      comment, was read as no include: a rename the include made unsafe was
      accepted ("Variable [gLimit] is undefined!" in the runner), and a class
      that inherits that way got a false unknown_method error. A procedure
      whose name stands below :PROCEDURE was renamed in its own file alone
      ("Procedure 'Twice' was not found"). The path and the name are now read
      where they stand. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A name on the line after :INCLUDE, :INHERIT, :CLASS or :REGION was read
      as a variable: renaming a variable `Lib` also edited `Lib.Util` there
      ("Action not found" in the SSL runner), and the name itself could be
      renamed. A procedure whose header comment holds its name
      (`:PROCEDURE /* twice; Twice;`) was found inside the comment, so its
      callers were left on the old name. Both are now read from the tokens.
      Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A joined script that read a variable only through a `?name?`
      placeholder, or in a code block, did not stop its rename ("Variable
      [sKey] is undefined!" in the SSL runner after it); both are uses now. A
      `?name?` in a :REGION outside a local's procedure, or outside every
      procedure while a procedure has its own variable of the name, reads the
      variable of whichever procedure runs GetRegion: that rename is refused
      with the reason. An :INCLUDE target now names only the script it
      resolves to, by category first and never a data source, where any
      script or data source of its last part's name was taken: a data source's
      parameter, or a variable of `Core/Helpers` while `Lab.Helpers` is
      included, was refused with a reason that was not so. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A local or parameter that a called procedure reads without declaring it
      was renamed in its own procedure alone, and the callee then failed
      ("Variable [x] is undefined!" in the SSL runner), in one file and across
      :INCLUDE. Such a rename is now refused with the reason. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The refusal of a local a called procedure reads covered only a rename
      started at the local: started at the read, the read alone was renamed and
      the runner failed, or read another value, in one file, in a class and
      across :INCLUDE. A file-wide name is refused too when a procedure with its
      own of the name calls its reader (the runner gives "6/2" for one reader
      called both ways). In the file the refusal now follows calls, so a
      procedure that never reaches the reader, or reaches it only through one
      with its own variable of the name, renames as before (A22). Raised by an
      independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Following calls missed reads the calls do not show: a `?name?` placeholder
      or a code block outside every procedure (read where it runs), a target
      built with `+`, a call in a code block the declarer runs, a :DECLARE after
      a call or after the read, and a caller in another script. Each rename
      broke the code in the SSL runner. The checks for regions and calls became
      one: a free read and a variable it can find may not be split. It also ran
      in time growing with readers times declarers times calls (40 s on 900
      procedures); it now walks the calls once, backwards from the reads (17 ms
      on 900). Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Calls were followed within the file only, from DoProc, ExecFunction of
      three parts, a class made and its parent. The SSL runner broke renames
      reached through `ExecFunction("W.Inner")`, DoProc of another script,
      RunDS of an SSL data source, a script's own code, a parent's method, a
      code block passed down, and a :DECLARE in a branch that did not run; and
      a free read renamed alone, or one another script runs. Each is followed
      or refused now; across files a script's runs are followed at every depth.
      On 600 corpus scripts as a workspace, 452 of 2,998 renames are refused
      (364 before the fourteenth pass), and the slowest takes 159 ms. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A :DECLARE that had not run yet counted as the reader's own variable
      when the reader was in another script (one in a block, or after the
      read); a method called on an object passed in was not followed; a code
      block returned to a caller and run from there was not followed; and a
      parent class whose file starts with a :REGION was no class. The SSL
      runner broke each rename; each is refused now. A :DECLARE in a block
      binds the reads in its own branch. Another script's free reads are
      worked out once, when it is read, so a rename that reaches many
      scripts takes 35 ms on 3,061 files, not 690. On 600 corpus scripts as a
      workspace, 506 of 2,998 renames are refused (35 of them for a method on
      an object of no settled class), and the slowest takes 74 ms. Raised by
      an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A call that went out to another script and came back into the file was
      not followed; nor a code block or `?name?` string a procedure without
      the name passed to one with it, in the file or from another script; nor
      a joined script's region, string or block outside its procedures; and
      another script's top-level :DECLARE counted as run before it had. The
      SSL runner broke each rename; each is refused now. On 600 corpus scripts
      as a workspace, 511 of 2,998 renames are refused, and the slowest takes
      31 ms: a file's index entry is found without parsing its URI again.
      Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A procedure's own variable was renamed though a script it runs brings
      in, with :INCLUDE, a script that reads the name, or brings this one in
      and runs a procedure here that reads it; while the workspace was read;
      and with a reader open and never saved. A block given to Eval refused
      the rename. The SSL runner broke the first three. Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A parent's Me: call that runs a child's override was not followed, nor a
      code block or `?name?` string kept in a variable, a field or an array
      and run in another procedure; the SSL runner broke both after the
      rename. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A method call in a code block, an ExecInternal call, a Me: or Base: call
      in a script a class includes, and an override a child brings in with
      :INCLUDE were not followed; the SSL runner broke each rename. A name
      spelled like a keyword without its colon (`Step`) is renamed now; the
      SSL runner runs it as a variable and as a procedure. Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A variable a built-in reads by its name in a string (IsDefined,
      GetByName, SetByName, GetInlineCode's list), or in code it runs there
      (ExecUdf, LimsType), was renamed and the string left; one ExecUdf could
      run in a region or inline body was renamed; and a method called on what
      is not a whole name, or a dispatch, RunDS or ExecUdf whose target was
      more than one string, was not followed to what it runs. The SSL runner
      showed each break. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      LCase's code strings were not read as code; text a by-name or code
      built-in got as anything but one string was not followed; a procedure
      rename left calls whose target was more than one string without a word;
      and a refusal named a different script on each request, and not the
      :INCLUDE that declared the name. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A variable a script reads by a name built from a string and a
      computed part (`GetByName("nK" + LTrim(Str(n)))`) was renamed, and
      so was one a script run from this file looks up by a name this
      file hands it, or one declared :PUBLIC in a procedure or never
      declared that a script it runs reads; the SSL runner fails each
      renamed run ("Variable [nK1] is undefined!"). Each is refused now.
      A target that is one string a call works on
      (`Lower("Core.Lib.Inner")`) is counted among the calls left.
      Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      Rename slowed with each open document: every check of a file asked
      for a copy of the list of open ones, and what an open document
      runs was read again on each ask. A rename with 300 large documents
      open took 1.4 s and takes 0.37 s.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A variable's new name conflicts where a procedure has it of its
      own and calls, directly or not, one that reads the renamed
      variable free, or where a code block outside every procedure has
      it as a parameter: the SSL runner gave 105 before such a rename
      and 10 after. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A procedure's own variable or parameter renamed to a name that a
      procedure it calls, directly or not, reads free is refused: the
      SSL runner gave 6 before such a rename and 2 after. Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A code block or `?name?` string passed to another script is read
      where it runs, whether or not its writer declares the name; one
      returned to the script's code reads the script's variable; a
      script's own variable may not take a name a script it runs reads
      free; and a new name a built lookup may find is refused. Raised by
      an independent checker; each confirmed in the SSL runner.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A read before its :DECLARE in a script another runs, or in a
      procedure reached through another of its file, is refused; so is a
      procedure's own variable taking the name of a block or `?name?`
      string passed down to it or returned up to it. Raised by an
      independent checker; each confirmed in the SSL runner.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A procedure's own variable is refused, both ways, when code that
      runs where it is run calls a script reading the name: a code block
      written elsewhere, an inline-code body, or a region body or string
      a file runs with ExecUdf of code it does not spell out. A parent's
      method may not take the name of a method a child class has. Raised
      by an independent checker; confirmed in the SSL runner.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A 3-part call naming a script that brings the procedure in with
      :INCLUDE from another category is edited (the SSL runner runs it);
      a procedure's parameter or local may take a name a joined script
      declares (not one it reads undeclared, which code the procedure
      runs would then find); a code block's own parameter is read nowhere
      else and may take a name of the script the block is passed to; a
      new name that is no user name is refused before any other check
      gives a reason. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A 1-part DoProc or ExecFunction call in a script that includes the
      procedure's, at any level, is edited (the SSL runner: 3 before,
      'Invalid method: Total' after a rename that left it); one in
      another joined script is named in the calls-left message. Raised
      by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A rename to a name that is not one is refused with an error that
      says what a name may be, where it answered null; prepare rename
      refuses a dotted target that names a script
      (`ExecFunction("Core.Lib")`), and rename says it names a script.
      Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A one-part `ExecFunction("Name")` is a script's name, never a
      procedure's: the SSL runner's late binding hands every
      ExecFunction name to the script runner, so it never reaches the
      caller's own or included procedures (a script `Total` beside an
      included procedure `Total`: `ExecFunction("Total")` runs the
      script). Only a one-part DoProc names a procedure of the script.
      Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A script variable that a procedure of the script reads, called by
      the script's code after the script declares the name, is renamed
      though another script runs the script (the SSL runner: 4 before
      and after); a call before the declaration, or a :PUBLIC only in a
      procedure that has not run, still refuses (8 before, undefined
      after). The member calls (`o:Total()`) of a class that includes
      the procedure's script are named as calls left. A dotted target
      that may name a script or a procedure counts each. Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A one-part `ExecFunction("Helper")` is followed to the script
      `Helper`, in any category, as a script run from here: a rename of
      a variable it reads undeclared is refused from either side (the
      SSL runner: 6 before, undefined after). A call to a free reader
      made from a code block, wherever it is written, or after a Branch
      that may jump over the :DECLARE, counts as a call before it (18
      and 8 before, undefined after). Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A code block or `?name?` string returned up to a script that runs
      this one, passed down into a script's own code, or crossing
      :INCLUDE refuses a rename on either side: renames of each were
      accepted and broke the code (the SSL runner: 200 before, "Variable
      [nZ] is undefined!" after; 6 before, 200 after). A one-part
      ExecFunction target of more than one string is followed to the
      script of its name and no longer counted as a call left. Raised by
      an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A variable may not take the name a code block or `?name?` string
      reads that a file reaching this one may pass in: through :INCLUDE, a
      script run, a script between, or an inherited method; and a block
      here may not be handed to a block parameter of the new name. Each
      was accepted and broke the code (the SSL runner: 7 before, 2 after).
      Only files that reach this one count, so a name another file reads
      in a block refuses nothing here unless that file runs this one.
      Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Prepare-rename refuses where rename refuses whatever the new name: a
      `?name?` placeholder or a code block that reads the name where it
      runs. It offered the rename, and the editor then asked for a name it
      could not use. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Text run or looked up by ExecUdf, GetByName or LCase that comes from
      another file is followed: a rename to a name such text may hold is
      refused where the text runs (the SSL runner: 107 before, 13 after)
      and where it is handed to an included procedure ("Variable [w] is
      undefined!" after). The refusal for a block that may go up to a
      script running this one no longer says that script has the variable.
      Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A read before a :DECLARE, or before one in a branch, in a procedure
      of a script joined by :INCLUDE took the including script's variable,
      and renaming either side broke the code in the SSL runner. A
      :PUBLIC now binds by its place as a :DECLARE does: a read before it, or outside the procedure it stands in, takes the
      name from what runs the script; and a :PUBLIC of a script run from
      here outlives that run, so a variable of this one of the name is no
      longer renamed apart from it. A block reaching this script through
      one joined to its runner now stops renaming the variable it reads,
      where code that sees it runs a block or SQL text it is handed; and a
      block here is no longer a reason to refuse when no joined script has
      the name. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A :PUBLIC renamed in the script that declares it is refused when a
      script that runs that one, directly or not, names the variable,
      declared or read: the two share it once it has run (the SSL runner:
      7 before, "Variable [gP] is undefined!" after; 7 before, 3 after
      where the runner declares it). ArrayCalc counts among the built-ins
      that run a block they are given (its SORT takes a comparison block;
      3 before, "Variable [nK] is undefined!" after), and a number written
      in such a call is no code from elsewhere. A block a joined or run
      script hands in refuses only where code that sees the variable runs
      what it is handed: one handed back unrun gave 1 before and after. A
      rename with many scripts passing blocks walks what they run once,
      not once each (760 ms to 120 ms for 3,000 scripts and 300 classes).
      Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A :PUBLIC is refused when any script run in the same run as it names
      the old or the new name, or may build it, as well as the scripts
      that run it, and when the script that runs it is joined to this one
      by :INCLUDE; a variable may not take a name a script it runs
      declares :PUBLIC. SortArray counts among the built-ins that run a
      block they are given, and only a name given there may hold one. A
      block an included procedure runs, or one kept in a :PUBLIC by a
      script run earlier, refuses; text handed in refuses the old name
      too. A class's ancestors are worked out once a request: a rename
      with 300 classes in chains of 100 took 2.6 s and takes 57 ms. Raised
      by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A word of a :BEGININLINECODE body was renamed where GetInlineCode
      returns the body as text, without the name in its list, which
      changed the text (the SSL runner: "x nA y", then "x nB y"); such a
      rename is refused now, for a fetch in this script or one that brings
      it in with :INCLUDE. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A `?name?` inside a quoted SQL value of a built-in's whole argument
      is no longer renamed: it is text (the SSL runner: "?nA?7" before and
      after); one in a string joined to others is refused, as the joined
      text may pair the quotes otherwise. Raised by checking an
      independent checker's report.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Pass 41: SQL markers are read over the statement's whole `+` chain
      as the compiler's SqlParamsSsl pattern reads them; a `?` in a quoted
      value or a quote in a marker hid a real marker, and joined SQL could
      quote one. An inline body fetched by another script in the same
      request refuses the rename, the GetInlineCode list keeps case, and a
      new name that is a word of a listed body is refused. The ExecUdf
      exemption, which no rename reached, is gone.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Pass 42: a marker split across joined strings is read in the string
      that holds its name, a name split across them or built from text
      that is not a literal refuses the rename, a spaced span is trimmed
      as the compiler trims it, and quotes text that is not a literal may
      pair refuse it. A GetInlineCode list and the body words it fills in,
      strings and comments included, are renamed together or not at all.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A `? aR[nI, 1] ?` span in SQLExecute was no marker and was
      left, so the SQL failed after the rename (the SSL runner:
      [[5]], then "Variable [nI] is undefined!"); SQLExecute's spans
      are now read as the compiler trims and reads them. Positional
      `?` of RunSQL and LSearch SQL were read as markers, and
      `a=?,STATUS=?` was edited; only SQLExecute reads markers now,
      and text whose use is not seen counts only spans that read as
      an expression. A marker before joined text with an odd quote
      count is no longer refused. A script that registers and then
      fetches its own inline-code body no longer refuses renames in
      another script's body of the same name. A rename and its check
      keep each file's occurrences for the next asks of the request:
      prepare in a script included by a large one took 107 ms and
      takes 28. The index records the variables a script names
      outside its procedures: a rename in a script that includes 400
      others took 480 ms and takes under 15. Raised by an
      independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A script that registered its own inline-code body, then ran
      another before fetching it, was taken to fetch its own; the
      other script may register the name again, and the last
      registration wins (the SSL runner: "x nA y", then "x nB y"). A
      call or :INCLUDE between the two now ends the exception. In
      SQL kept in a variable or returned, a ?...? span trimmed to
      text with a space inside that reads as an expression (`?
      aR[nI, 1] ?`) was left by the rename, and SQLExecute then
      failed ([[9]], then "Variable [nI] is undefined!"); such a
      span is unsure now and refuses the rename. Looking up whether
      each script a run reaches is open copied the list of open
      documents every time: with 300 open, rename took 400 ms and
      takes 30. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      The careful reading of SQL whose use is not seen took any span
      that began and ended as an expression may: positional SQL with
      words between two `?` (`? and b in (select c from t where d =
      ?`) and the words of a message in a :REGION body read as
      markers, and renames the pass-41 record accepted were refused
      (3 of 2,998 in the corpus sample). A span is now a marker
      there only where it parses as an SSL expression, whole; one
      with text that is not a literal in it is still read by its
      first and last character.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-fifth pass (D13): a piece added with `+=` was read as if
      nothing stood before it, so a quote an earlier statement
      opened (`s := "select 'a"; s += "?nA?' as x"`) was not seen
      and the marker was renamed ([["a?nA?"]], then [["a?nQ?"]] in
      the SSL runner); the variable's earlier statements are now
      read. A marker after a quote no literal closes stood before
      joined text that closes it; it is unsure now. A message's
      words between two `?` that parse (`(y/n)`) were renamed where
      the text's use is not seen; such a span that is no plain name,
      element or member refuses the rename. Constant spans (`?'a' +
      nA?`, `?NaN?`) were read as markers, and NaN and Infinity were
      given to a marker's name. A GetInlineCode list was renamed
      with this file's body though a script run between registered
      the body fetched; a fetch that is not surely of this file's
      body now refuses a listed rename.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-sixth pass (D14): the quotes of SQL kept in a variable
      were read along one path of the file's earlier statements, so
      a quote a later statement closes (`s := "select '?nA?"; s +=
      "' as x"`), one joined in front (`s := "select '" + s`), one
      around the variable (`"'k" + s + "' as y"`) or one around a
      loop was missed, and the marker was renamed ([["?nA?"]], then
      [["?nQ?"]]). Kept text whose quotes do not pair, and text kept
      in a variable some statement joins beside an unpaired quote,
      now refuse; read once per file, which also ended a scan that
      made rename and highlight take seconds on thousands of `+=`
      lines (1,131 ms to 92 ms at 4,000). A :LABEL between a file's
      inline body and its fetch now ends the own-body exception (a
      Branch() back to it fetched another script's body), and a
      built-in that runs no code no longer does
      (`SQLExecute(GetInlineCode(...))` was refused). NaN and
      Infinity are refused only for a name that is all of a marker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-seventh pass (D15): a marker whose quotes came from
      anything but a literal of its own variable's statements was
      renamed: text joined through another variable, Chr(39) beside
      a variable or over statements, a quote held in a variable, a
      procedure's or ExecFunction's return, array elements,
      GetRegion bodies, StrTran ([["?nA?"]], then [["?nQ?"]]). Where
      quotes come from is now followed through the file once, to a
      fixed point. `?-nA?` renamed to Infinity gave [[-Infinity]]: a
      sign is passed over. SQLExecute runs a span that is a call
      (`?ExecFunction('Core.R')?`) through ExecUdf: the scripts it
      names are among those the file runs, and SQLExecute of such
      text ends the own-body exception, as does a property read or
      set; a :LABEL ends it only in a file that calls Branch().
      Highlight and references from a marker read the token under
      the cursor alone, not the whole file first (74 ms to 8.5 ms on
      8,000 markers).
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-eighth pass (D16): the quote flow read only `name :=`
      and `name +=`; a quote given to an element or a member, by a
      :DEFAULT, a data source default, AAdd, an assignment in a code
      block, or held by a procedure's parameter the text was passed
      to, was missed, and rename edited a marker the runner reads as
      text ([["?nA?"]] became [["?nQ?"]]). A name in a span's string
      (`?IsDefined('nA')?`, `?ExecUdf('nA * 2')?`) was left ([[1]]
      became [[0]]); SQL joined with `-` was not read as joined.
      Each procedure's own variables are its own, which ended
      needless refusals, and the flow reads a statement again only
      when a variable it reads changes: 4,000 chained statements
      took 14 to 17 s for a rename, now under 0.5 s. A sign before
      NaN or Infinity is refused only where the marker becomes
      `NaN`, `Infinity` or `-Infinity` exactly.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-eighth pass (C15): a procedure named NIL was not renamed
      from its header (no edit, no reason); it is renamed as any
      procedure.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-ninth pass (D17): a quote given to SQL text was not
      followed through a call after :RETURN, :IF, :WHILE or :CASE;
      ExecFunction or Me: calling a procedure of the file; a block
      kept in a variable; an array changed through another variable
      that holds it; SetByName, ExecUdf; a variable an included
      script may set; or text read from the database. `-=` was not
      read as a join, and a marker formed across the spaces `-`
      drops was not seen. Strings in strings of a span were not
      read, and a span that builds a name did not refuse. Each was
      accepted and changed the runner's result. A call naming a
      script no category has, found by its procedure's name alone,
      was renamed. A quote travelling back up 4,000 chained
      statements took 3.2 s; a list of names was re-read for each
      name a change reached, and is no longer read (72 ms).
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fiftieth pass (D18): a marker split inside brackets (`"select
      " + ("?nA" + "?")`), a `?` a built-in gives from its literal
      (`StrTran("select ?nZ", "Z", "A") + "?"`) and a name Left,
      SubStr or StrTran makes for GetByName were renamed past
      ([[5]], then "Variable [nA] is undefined!"). The quote flow
      missed procedures an include brings in, :TO and :STEP, built
      DoProc names, aliases through block and procedure parameters
      and AAdd, LCase and LimsType code, part of a literal and
      decoders. An IIf whose branches pair their quotes and Upper of
      a literal were refused for nothing, and a built marker gave
      the ExecUdf reason. A long statement reading 3,000 variables
      was read again for each (4.5 s; 89 ms). In a flat layout a
      call to a script no file is named for was renamed.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fifty-first pass (D19): nested IIfs read each branch twice per
      level (22 deep took 23 s, now under a millisecond), and
      DoProc, ExecFunction and a procedure's own calls each argument
      more than once; each is read once. A variable ExecFunction,
      RunDS or a CreateUdObject object's method may set (they see
      the caller's variables), one CreateLocal or CreatePublic gives
      text, and one the file never declares, without :INCLUDE too,
      were taken as known; an array given back by IIf, Eval, DoProc
      or GetByName was not followed; StrTran, Replace, Left and
      SubStr may make a whole marker of a literal; a subscript or a
      built-in may leave a `?` another piece closes; a group inside
      a group was opaque. A held ExecFunction target (`sP :=
      "App.Lib.Get"; ExecFunction(sP)`) is the text the file gives
      it, so the script it runs is checked for reads of the name.
      Reading a bracket no longer reads to its end at every
      level, nor an operand the brackets inside its brackets
      again: 3,000 nested IIfs took 10 s, `1 * (1 * (…))` 2^n.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fifty-second pass (D20): code of another script that sees the
      caller's variables (a dotted DoProc, a constructor, a method,
      ExecInternal, a calling code string, a block passed in) makes
      every variable any text; held targets are followed through
      additions, elements, case changes, trims and other variables; a `?` from
      another piece or from text joined where it runs opens or
      closes a marker; arrays are followed through code text and
      list elements; nested calls are read once; prepare-rename
      gives rename's reason.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fifty-third pass (D21): a constructor reached by a class name
      in more than one string, held, or in a block or code text is
      followed; a call of a script by a name the file gives in a way
      rename does not fold refuses a variable rename from or to a
      name a script reads free; calls in SQL markers and arrays in
      brackets are read by the quote flow; a procedure rename counts
      calls by built names; LimsType's code is read for calls;
      reasons name procedures in order; folds are bounded.
  - date: 2026-12-24
    ref: "issue #400"
    note: >-
      A method renamed from its header takes its `Me:`, `Base:` and
      settled-variable calls with it, in every file, and so does a
      procedure of a script a class includes. Only the header changed, and
      the class called a method it no longer had. Calls on a receiver
      nothing settles are named in the message, and so is a class with an
      overriding or overridden method, which keeps the old name.
issues: ["#43", "#125"]
---

## Behavior

- Rename MUST support: `:DECLARE` variables, `:PARAMETERS` parameters,
  `:PUBLIC` variables, procedure names, and other user-defined identifiers.
  Variables and parameters rename within the current file only; procedure
  subjects extend cross-file through dispatch call sites (below).
- `:INCLUDE` joins scripts into one when they run, so a variable another
  script shares through it MUST be refused, by prepare-rename and rename,
  with an error that says so: a name this file uses that a script it
  includes declares, and a name declared outside every procedure of a
  script that another names in an `:INCLUDE`. Renaming either in one
  file leaves the other reading the old name. So is a variable declared
  outside every procedure of a script that a script it includes reads,
  and a variable renamed to a name a script it includes declares: the two
  would be one variable when they run. The scripts that count are those
  run with the file: what it includes, what includes it at any level, and
  what each of those includes, a bare `:INCLUDE Name;` among them. A
  variable they share is one declared outside every procedure, declared
  `:PUBLIC`, or never declared, or read in a procedure before its
  `:DECLARE` has run (a free read, below: the SSL runner gives 11, then
  "Variable [nC] is undefined!" after renaming the including script's);
  a procedure's parameter, its local and its name are its own. A
  variable declared `:PUBLIC` in a procedure, or never declared, is
  refused as one declared outside every procedure is when a script run
  from anywhere in the file reads it; and a variable of the file is
  refused when a script it runs declares one `:PUBLIC` of the name, which
  outlives that run (the runner: 6, the file's read of it), or declares
  the new name `:PUBLIC` (3, then 7); the other way round, a `:PUBLIC`
  lives on through the rest of the run of the script that runs this one,
  or one joined to it by :INCLUDE, so while any script runs this one, a
  `:PUBLIC` here is refused when another script names the old or the new
  name, declared or read, or may build it from strings it runs or looks
  up (7, then "Variable [gP] is undefined!" for a script run after this
  one; 3, then 7 for the runner's own of the new name).
- A method of a class file MUST NOT be renamed to the name of a method of
  a class it inherits: the calls to that method, its own `Me:` calls
  among them, would reach the renamed one. The error says so. Nor MUST
  it take the name of a method a class inheriting it has, at any depth:
  on that class's objects its own method takes the renamed one's calls
  (the SSL runner: "walk!" where it gave "moo!"). A procedure
  of a script a class includes is a method of that class, and the same
  holds for it.
- While the workspace is still being read, a rename whose subject other
  files may use (a procedure, a variable declared outside every
  procedure) MUST be refused, by prepare-rename and rename, with an error
  that says to try again: the edit would reach only the files read so
  far, and the `:INCLUDE` refusal knows only those. So MUST a rename of
  a procedure's own parameter or local: a script not read yet may run
  the procedure and read the name.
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
  edits, and an error that says what a name may be.
- The new name MUST NOT already name another symbol of the same kind where
  the renamed one is used: a variable in the same scope, a procedure of the
  file, or a parameter of a code block that uses the variable. The two would
  become one symbol. The server answers with an error that names the
  conflict. For a procedure, the procedures of the scripts joined to its
  file by `:INCLUDE`, either way and through further includes, are the
  file's too: the joined script would have two of one name. A variable's
  new name also conflicts where a procedure has it of its own (declared,
  a parameter, a `:FOR` variable or a code block's parameter) and calls,
  directly or not, a procedure that reads the renamed variable free, or
  where a code block written outside every procedure has it as a
  parameter: the read finds the variable by its name where it runs, and
  would find the caller's. The other way round, a procedure's own
  variable (declared or a parameter) conflicts with a name that a
  procedure it calls, directly or not, reads free, or that a code block
  written outside every procedure reads, or that a script it runs reads
  without declaring it; so does a variable of the script or a :PUBLIC,
  with a name a script it runs from anywhere reads so. A variable's new
  name conflicts too where text a built-in builds where it runs may name
  it, as the old name does (below). Changing only the casing of a name
  is not a conflict.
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
- SSL looks a name up where the reading line runs: in its procedure once
  that procedure has the name as a parameter or has run a `:DECLARE` of
  it, and otherwise in the procedures that called it, nearest first, then
  the script's own variables (diag.undeclared_variable). A read that is
  not yet the procedure's own is *free*. A `?name?` placeholder of a
  string or a `:REGION`, and a name in a code block, are read where
  SQLExecute, GetRegion or Eval runs them: in a procedure that does not
  have the name, they are free there, as its other reads are; outside
  every procedure, they are free wherever they run. A placeholder or
  code block a procedure that has the name writes may be passed to a
  procedure it calls, or returned to one that calls it and passed on from
  there, and is read where it runs; so may one a procedure that does not
  have the name writes, passed to one that does, unless it is an argument of a
  built-in function, which runs it where it stands (of `Eval`, the first
  argument only: the others go to the block, which may pass them on; not
  `AAdd`, `AFill` or `AIns`, which keep it). One kept in a variable, a
  field or an array, neither passed nor returned, may run under any
  procedure of the file
  (`SQLExecute("…?sId?…")`). A rename MUST NOT put a free read on one
  side of the edit and a variable it can find on the other: the script's
  variable (found by every free read), a procedure's own when that
  procedure reaches the reader, or any procedure's own when the read is
  free wherever it runs. A rename that edits free reads and no variable
  they can find is refused too. Such a rename is refused, saying which.
- In the file a procedure reaches what it calls, and what those call,
  except through a procedure that has its own variable of the name before
  its first call; a `:DECLARE` inside a block (`:IF`, a loop, `:BEGINCASE`,
  `:TRY`) may not run, and hides nothing: it binds the reads after it in
  its own branch, up to the next `:ELSE`, `:CASE`, `:OTHERWISE`, `:CATCH`,
  `:FINALLY` or the block's end, and the procedure's other reads stay
  free. A `:PUBLIC` binds by its place as a `:DECLARE` does, and one in a
  procedure binds no read of the script's own code outside it (the SSL
  runner: 6 before, "Variable [zQ] is undefined!" after renaming a read
  before one). A call is a procedure's name in
  the caller's body, or any word of a string there (`DoProc("Inner")`,
  `ExecFunction("Lab.Dyn.Inner")`, `ExecFunction("W.Inner")`,
  `ExecUdf("Inner()")`); a DoProc, ExecFunction or ExecUdf whose target
  is more than one string reaches every procedure, and a call written in
  a code block is made by any procedure, since the block runs where Eval
  is.
- Across files: a script runs another through ExecFunction or DoProc of a
  dotted target, a one-part ExecFunction (the script of that name, in any
  category), RunDS, an object it makes, and its parent class, and
  what that one runs in turn; a method called on an object of no settled
  class (a parameter) may be any class's of the name, and one on `Me`
  this class's or that of a class inheriting it at any depth, whose
  override runs on its object. A class's methods include the procedures
  of the scripts it brings in with :INCLUDE; in such a script, `Me` is
  the object of a class that brings it in, and `Base` that class's
  parent. `ExecInternal(o, "Step")` is `o:Step()`, and a method a code
  block calls may be any class's, as may one called on what is not a
  whole name (`aObjs[1]:Get()`, `oP:oSelf:Get()`, `Make():Get()`,
  `ExecInternal(aObjs[1], "Get")`). A target its strings make is followed
  as one string is (`"B.Lib." + "Get"`, `("B.Lib.Get")`, `IIf(b, "B.A",
  "B.C")`), a one-part ExecFunction one among them (`("Helper")`,
  `"Help" + "er"`: the script of that name, never a call of a procedure
  left by its rename), one that starts with a string reaches every script or data
  source of a name that start allows (`"B.Lib." + sProc`), and the calls a
  string ExecUdf or LCase runs are made there. Code that runs where it
  is run, not where it is written, makes its calls from any procedure: a
  code block, an inline-code body, and, in a file that runs code it does
  not spell out (`ExecUdf(GetRegion("R1"))`, `ExecUdf(sCode)`), the calls
  written in its region bodies and strings (the SSL runner: 6 before,
  "Variable [nK] is undefined!" after). A script reached
  runs the scripts it brings in with :INCLUDE too, at every level, and
  what they run; one that brings this file in runs it back. A script open
  and never saved is no target the index knows: one that reads the name
  where no variable of its own has it is a refusal. A class's field is
  no variable to its methods: a bare read of it is free. A variable is
  refused when a script it may reach reads the name where no variable of
  its own has it (before a :DECLARE there has run, in a procedure or
  outside every procedure), this file among them when another script
  runs it back, and a procedure's own when a script that runs this one,
  or one joined to it by :INCLUDE, reads the name so (a code block or
  `?name?` string it passes in, or a region it holds, reads that own),
  or passes in a code block or `?name?` string that reads it, whether or
  not that script declares it: the block reads the name where it runs,
  which finds the procedure's own first (the SSL runner: 54 before, 30
  after). The other way round, a variable read in a code block or
  `?name?` string here that may be passed on is refused when a script
  run from here, or joined to this one by :INCLUDE, has a variable of
  the old or the new name (a code block's own parameter among them); no
  variable may take, or keep, the name a block or `?name?` string reads
  that a file reaching this one may pass in: one that runs it, runs a
  script that does, makes an object of its class or of one inheriting
  it, or is joined to any of those by :INCLUDE (the SSL runner: 7
  before, 2 after), where code that sees the variable runs a block or
  SQL text it does not write there (Eval, AEval, AScan, ArrayCalc,
  SortArray, SQLExecute and the other built-ins that take one; only a
  name given there may hold one, no literal), in this file, a script it
  brings in with :INCLUDE, or one it runs: elsewhere no such block can
  reach it (101 before and after). A block or text a script keeps in a
  `:PUBLIC` lasts the rest of the run, so while any script runs this
  one, every such script may hand it in (1, then "Variable [nK] is
  undefined!");
  nor, in one file,
  the name a block or `?name?` string reads that a procedure joined to
  it by a call passes down to it, returns up to it, or keeps, whether or
  not that procedure has the name (29 before, 2000 after; returned, 30
  before, 2001 after). In one file, a block
  a procedure with its own variable writes, split from the script's
  variable of the name, is refused: it may be returned to the script's
  code and run there ("Variable [nC] is undefined!"). Across scripts a
  block or `?name?` string crosses as it does in one file: passed down
  into a script's own code or a procedure's, returned up to the script
  that runs this one, or through :INCLUDE, and it reads the variable of
  the name where it runs. A variable is refused when a script run from
  here, joined to this one, or running it reads the name in a block or
  `?name?` string that may cross; and when a block here that reads it
  may run in a script joined to this one or running it (the SSL runner:
  200 for a block returned from `ExecFunction("Lab.Helper")`, "Variable
  [nZ] is undefined!" after renaming either side; through :INCLUDE, 6
  before and 200 after). From a
  procedure's own, what that procedure and the procedures it calls in its
  file run; from the script's own, what any of its code runs. A rename
  that edits a read this file does not bind is refused when another
  script runs the procedure that reads it, or one of the file that calls
  it, directly or not (or the script itself, for a read outside every
  procedure or for code of it that calls one of them, or any part of a
  class). A read before the :DECLARE that binds it, outside every
  procedure as in one, or in a branch the :DECLARE is not in, is such a
  read (the SSL runner: 5 before, "Variable [zz] is undefined!" after). A procedure of
  a script joined by `:INCLUDE` that reads the name without declaring it
  is refused as before. A target held in a variable is the text the
  file gives it, folded through the variables in it: each value
  assigned to it or to an element of it, a list's elements, Upper,
  Lower or a trim of one, an IIf's branches, and their joins; where the
  file adds to it, text each of those begins. A target from outside the
  file (a parameter, a procedure's return, GetByName or code text, a
  block's parameter, StrTran's text), or one that begins with such text,
  is not followed. A class CreateUdObject names in more than one string,
  held, or in a code block or code text is followed as a script is, its
  Constructor among it. A call whose target folds to no name though the
  file gives it text of its own (`AAdd(t, "App.Lib.Get")`, an alias's
  element, SetByName, a field `Me:sT := "…"`), code ExecUdf, LCase or
  LimsType run that calls a method or is built of pieces that run a
  script (`"ExecFunction('App.Lib." + "Get')"`, a :REGION body), and a
  `?...?` span that calls a method, may run any script, which sees the
  variables of the code that runs it: a variable seen there is not
  renamed from, or to, a name any script of the workspace reads without
  declaring it (the SSL runner: 10, then "Variable [nA] is undefined!").
- A string a built-in reads a variable by is a use of it, and renamed
  with it: the name in `IsDefined`, `GetByName`, `SetByName`, `LKill`,
  `CreateLocal`, `CreatePublic` and `GetInlineCode`'s list, and the
  variables in the code `ExecUdf`, `LimsType` and either branch of `LCase`
  run (the SSL runner looks each up where the call is). Where one of them
  gets text other than one string (`ExecUdf(sCode)`,
  `GetByName(IIf(b, "nA", "nB"))`, `ExecUdf(GetRegion("R1"))`), that text
  is built where it runs and may be any string, :REGION body or
  inline-code body of the file: a name that is a word of one is refused,
  and a script that does so reads each such word for a rename that
  reaches it. So is a name a string may build when joined to other text
  with `+`: one that the last word of a string joined to what follows
  begins (`"nK" + LTrim(Str(n))` builds `nK1`), or the first word of one
  joined to what precedes ends (`s + "K"`). A string held in a variable
  and joined later is not followed. Text such a call runs that a script
  running this one hands in refuses the old name as it does the new (1,
  then "Variable [nK] is undefined!"). A word of a `:BEGININLINECODE`
  body is renamed only where every `GetInlineCode` that may fetch the
  body here has the name in its list, spelled as the body spells it (the
  runner's replacement keeps case): a fetch that returns the body as text
  keeps the word as written, and the rename is refused ("x nA y" before,
  "x nB y" after renaming `nA`). A list's name and every word of the body
  it fills in, wherever the name stands as a word (in a string or a
  comment too, not after a digit), are renamed together or not at all,
  and a list whose body is in no file read here, or whose fetch is not
  surely of this file's body (below), refuses the rename ("x 7
  y", then "x nA y" after renaming the fetcher's variable alone). The compiler keeps inline code for the
  whole request, so a body that another script may fetch, one this file
  runs, one that runs it or one joined to it by :INCLUDE, refuses the
  rename too; a script that registers a body of the name before it
  fetches it, outside procedures and control flow, with no :INCLUDE, no
  :LABEL in a file that calls Branch() (which may arrive there), no
  property read or set (an object's property handlers run code) and no
  call that may run code between them (a procedure, a method, a built-in
  that runs code, a block or text, or SQLExecute of text that is not
  literals alone or whose spans hold a call, which it runs through
  ExecUdf; not Len), fetches its own (a call runs after its arguments:
  `SQLExecute(GetInlineCode("B", {"nA"}))` fetches it first) (the SSL runner: the last
  registration wins, where the statement runs); per **D24**, `GetInlineCode`
  nested inside dynamic contexts (`ExecUdf`, code blocks, SQL `?...?` spans,
  `:REGION`, or `:BEGININLINECODE` bodies) before a top-level `:DECLARE` is
  conservatively refused rather than attempting flow-sensitive clobber proofs.
  And a new name that is a word of a body fetched with the
  old name in its list is refused ("x 1 nA", then "x 1 1"). SQL markers
  are read as the compiler's SqlParamsSsl reads them, over the
  statement's whole `+` chain: `('[^']*')|(\?[^\?]+\?)` from the left, a
  quoted value passed over whole and a marker running to the next `?`,
  trimmed and read: `? aR[nI, 1] ?` reads `aR` and `nI`. Only
  `SQLExecute` reads markers; the SQL of the other built-ins (`RunSQL`,
  `LSearch` and the like) has positional `?` and none (the SSL runner:
  renaming `Status` in `a=?,STATUS=?` made the SQL fail). Text whose use
  is not seen, kept in a variable, is read with care: a span is a marker
  only where it parses as an SSL expression, whole (`? AND B = ?`,
  `?,STATUS=?` and a message's words do not), and one that is not, as
  written, a plain name, element or member (`?nA?`, `?aR[nI, 1]?`,
  `?oR:Id?`) refuses the rename: `? aR[nI, 1] ?`, `(y/n)` in
  "Overwrite? (y/n)?". A span SqlParamsSsl takes for a constant, quoted
  at both ends (`?'a' + Str(nA) + 'b'?`) or `NaN` or `Infinity`, reads no
  name, and rename does not give those two names to a name that is all
  of a marker, or all of it but a sign (the SSL runner: [[5]], then
  [[Infinity]]; [[-5]], then [[-Infinity]] for `?-nA?`); in an index,
  `?aR[NaN]?`, the name is a variable. Joined strings in brackets are
  pieces of the chain too (`"select " + ("?nA" + "?")`), a `-` in them
  dropping spaces from the group's text only. A name wholly in one of the joined strings
  is edited there; one split across them (spaces a `-` drops included:
  `"?n  " - "A?"` reads nA), or built from text that is not
  a literal (`"?" + s + "?"`, or a `?` a built-in gives from its literal:
  `StrTran("select ?nZ", "Z", "A") + "? as x"`), refuses the rename, and so does a marker
  after such text whose quotes it may pair otherwise (`s + "?nA?' as
  x"`); one before it is matched first and stands, unless it follows a
  quote no literal closes (`"'?nA?" + s`). Text joined with `-`, which
  drops the trailing spaces before it, is joined text too, and so is
  text added with `+=` or `-=`. Where a
  quote comes from is followed through the file, around loops and in
  any order of a procedure's statements, each procedure's own variables
  apart: a variable may hold an unpaired quote when a statement gives
  it, an element of it or a member of it (`aS[1] += "'"`, `o:q := "'"`)
  text whose quotes do not pair, from literals, `Chr(39)`, an array
  element, another such variable, a call whose text is not seen here (a
  procedure, a method, ExecFunction, GetRegion, a read of the database
  such as LSearch or SQLExecute) or a built-in given a quote (StrTran,
  SubStr); so may a :DEFAULT, a :PARAMETERS default, AAdd, SetByName,
  CreateLocal or CreatePublic with the variable's name, code ExecUdf runs
  from a string, an
  assignment in a code block, and the arguments a call of a procedure of
  the file passes its parameters, after a statement keyword too
  (`:RETURN DoProc("Use", {"'"})`, `:FOR i := 1 :TO DoProc(…)`), through
  ExecFunction naming it, or `Me:` in a class; a DoProc or ExecFunction
  whose name is built or held may call any of them. Code LCase and
  LimsType run from strings is read as ExecUdf's is. A decoder
  (UrlDecode, HtmlDecode, FromJson, FromXml, MimeDecode) and part of a
  literal (`"'x"[1]`) may give a quote; an IIf gives its branches' quotes
  and Upper, Lower and the trims the quotes of their text. What a call gives a block's parameters
  (`AEval(aQ, {|c| s := c})`) is followed; a block kept in a variable,
  or given to code not seen here, may be given anything. A quote put
  into an element or a member is in every variable that holds the same
  array or object (`b := a; b[1] := "'"`), and so does a block's or a
  procedure's parameter given it, an array AAdd adds it to, or one IIf,
  Eval, DoProc or GetByName gives back, a list's element (`{a}[1]`) or
  code text names (`ExecUdf("a")`). A variable the file never
  declares or gives text may be a caller's or an included script's,
  holding any text, and so may every variable when the file runs code
  it does not hold: ExecFunction or DoProc of another script's procedure
  or of a target that is not one string, RunDS, CreateUdObject,
  ExecInternal, any method (Base:'s and Me:'s among them), a code string
  that calls, a block not written in its call, or, where it joins other
  scripts with :INCLUDE, a procedure it calls by name or by DoProc; in a
  code block too. A procedure
  sees its callers' variables (the SSL runner). A code block's
  parameters are its own names while its body is read. Text joined after
  such text, or into a variable such text may stand before, may stand
  in a quoted value. A
  marker after text whose quotes are not known, in text kept in a
  variable a quote may stand before (`s := "?nA?"; t := "select '"; t +=
  s; t += "' as x"`), in an array literal with an unpaired quote, in a
  built-in's argument beside one holding a quote (`StrTran("…?nA?…", "#",
  "'")`), in a literal StrTran, Replace, Left or SubStr is given (which may
  make a whole marker of it), or in kept text whose own quotes do not
  pair, refuses the
  rename ([["?nA?"]] in the runner, where the quote swallows the marker).
  A `?` with only a name between it and a piece that is not a literal,
  or the start or end of text whose use is not seen, may open or close a
  marker there (`s + "nA? as x"`, `x := "select ?nA"`), and a piece that
  is not a literal may give a `?` of any of its strings unpaired
  (`IIf(b, "?nA", "?nB")`, `{"?"}[1]`): the name is built where it runs,
  and a rename of a name that begins or ends with what the marker shows
  is refused.
  A variable whose text the file does not build (a parameter no call
  here passes text, a :PUBLIC another script sets) is taken to hold a
  value with no quote, and text passed to another script is taken to be
  joined to none. SQLExecute runs a span that is a call: a name a
  string of it gives IsDefined, GetByName and the like, or ExecUdf runs
  (`?IIf(IsDefined('nA'), 1, 0)?`), in a string of such a string too
  (`?ExecUdf('ExecUdf([nA * 2])')?`), is the variable's, and renamed
  with it; a span that builds such text (`?ExecUdf('n' + 'A')?`) refuses
  a rename of, or to, a name its strings may build. A `?name?` inside a
  single-quoted SQL value is text where the chain is a built-in's whole
  argument, and is left (the SSL runner: "?nA?" before and after); where
  text joined at run time may pair the quotes otherwise, the rename is
  refused. A script run
  from this one, or joined to it by :INCLUDE, that builds text may be
  handed it by this one (`ExecFunction("Core.Lib.Get", {"nK"})` where
  Get runs `GetByName(sN)`): a name a string here may build is refused.
  Where the code that sees a variable builds text (its procedure, or one
  that procedure runs, for a procedure's own), the text may come from
  elsewhere: a new name a string may build in a script it runs or is
  joined to, or in a script that runs it, is refused. Text a caller only
  passes on from further up, and text a script run from a caller hands
  back to another it runs, are not followed.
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
- Renaming a procedure MUST also update its `DoProc("Name")` string
  targets — they are the only legal call syntax, so leaving them behind
  would silently break dispatch. A one-part `ExecFunction("Name")` runs
  the script `Name`, not the procedure, and MUST be left as written.
- Rename MUST NOT modify unrelated string literal or comment content that
  happens to contain the old name. Edits come from the shared reference
  search, which classifies each text match against the lexer tokens: comment
  matches are dropped, and string matches are dropped unless the string is
  the first argument of `DoProc` (case-insensitive) and the match spans
  the entire string content — the dispatch-target case above —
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
  the wire. A call whose target is more than one string that names the
  procedure (`IIf(b, "Core.Lib.Inner", "Core.Lib.Other")`, `("Inner")`,
  `"Core.Lib." + "Inner"`, ExecUdf's code, or one string a call works on:
  `Lower("Core.Lib.Inner")`, `{"Core.Lib.Inner"}[1]`) is no call an edit
  can rename, and is counted too; so is one whose target begins the
  procedure's dotted name (`t := "Core.Lib."; t += "Inner"`), and a call
  of a script by a name built where it runs in a file whose strings may
  name the procedure, each once. A call that resolves to another script alone is not a call of
  this procedure and is not counted. Nothing is shown when nothing is
  left.
- Every cross-file edit MUST be computed from the file's current content
  at request time — open buffers from the live parse, closed files re-read
  from disk — never from indexed positions; a site that vanished on disk
  produces no edit.
- **Methods.** A method renamed from its header takes with it the calls
  that references lists as reaching it (feature.references, "Classes"):
  `Me:Name(…)` in the class and the classes that inherit it, `Base:Name(…)`,
  and `oVar:Name(…)` on a variable whose class is settled, in open files
  and closed ones. A procedure of a script a class includes is a method of
  that class, and the same holds for it.
  - A call that reaches a method of the same name in another class, an
    override among them, MUST stay as it is.
  - A call that may reach the method and is not certain to MUST stay, and
    is counted in the calls-left message: one on a receiver nothing
    settles (a parameter, an element, inside a code block,
    `ExecInternal`), one through a class name that more than one file
    answers to, `Me:` in a script that classes include, `Me:` in a
    parent that does not have the method itself, and one a nearer class may
    have from an `:INCLUDE` that names no file of the workspace, or
    several. A call on an object of a
    built-in class (`oMail := Email{};`) is none of them.
  - A class above or below in the line of inheritance that has a method of
    the old name keeps it. Until the rename the nearest one ran on each
    object; after it a call of the new name does not run the other. The
    server says so in a second `window/showMessage` warning that names the
    classes.
  - No dispatch string runs a class's method
    (diag.execfunction_class_target). One that names it is not edited, and
    is counted; a rename that starts in such a string is refused.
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
- A12: Given a procedure defined in a `:CLASS` file and an `ExecFunction` string that names it in another file, when a rename is requested from its declaration, then that string is not edited and is counted in the calls-left message; when requested from inside the string, then the rename is refused with no edits.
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
- A42: Given `Server Scripts/Core/Helpers.srvscr` with a procedure `Total`, no `Reports/Helpers`, and callers `"Core.Helpers.Total"` and `"Reports.Helpers.Total"`, when `Total` is renamed, then the call that names `Core` is edited, the call that names `Reports` is not, and the warning names the file it is in: a script in the canonical layout is in one category only, and the SSL runner answers "Script not found" for the second call.
- A44: Given `Orders/Helpers.ssl` and `Lab/Helpers.ssl`, each with a procedure `Total`, and the calls `"Helpers.Total"` and `"Reports.Helpers.Total"`, when rename is invoked on `Total` in either call, then no edit is returned and the error says the first may be any of 2 procedures and that no procedure in the workspace is the second.
- A43: Given `Core/Consts` with `:PUBLIC gLimit;`, `Core/Use` with `:INCLUDE Core.Consts;` and `nOut := gLimit + 1;`, `Core/Lib` with procedures `Twice` and `Quad`, and `Core/Main` with `:INCLUDE Core.Lib;` and a procedure `Triple`, when `gLimit` is renamed in `Use` or in `Consts`, `Triple` to `Quad` from its header or a dotted call, or `Quad` in `Lib` to `Triple`, then each is refused with an error that names `:INCLUDE`, and prepare-rename on `gLimit` in `Use` answers the error; a variable of `Use` itself, a `:PUBLIC` of a script no one includes, and `Triple` to a free name still rename.
- A45: Given `Rules.Shape` with `:PROCEDURE Area;` and `Me:Area()`, `Rules.Square` that inherits it with `Base:Area()` and `me:AREA()`, and a script whose variable is created as `Rules.Square` and calls `Area()` on it, when `Area` is renamed from its header, with the other files open or closed, then the header and those four calls take the new name and no message is shown; a closed caller that changed on disk since it was indexed is edited where its call is now; and without a workspace index the class's own `Me:` calls are edited.
- A46: Given a `Rules.Round` that inherits `Rules.Shape` and has its own `Area`, when `Area` of `Rules.Shape` is renamed, then `Base:Area()` in `Rules.Round` is edited, its header, its `Me:Area()` and a call on an object of it are not, and one warning names `Rules.Round` as having a method `Area`; renamed from `Rules.Round`, its header, its `Me:Area()` and the calls on its objects are edited, its `Base:Area()` and the parent's calls are not, and the warning names `Rules.Shape`.
- A47: Given calls of `Area()` on a parameter, on a code block's parameter, on `Me` in a parent that has no such method, on an object of a built-in class, and on `Me` in an unrelated class with its own `Area`, when `Area` of the child is renamed, then none of them is edited, and the calls-left message counts the first three and names their files; so it counts a call on a variable that a code block, `SetByName("o", …)` or an assignment within an expression assigns, a call in a class with an `:INCLUDE` that names no file or several of which one has an `Area`, and one in the header of a SQL data source, open or closed.
- A48: Given `:PROCEDURE Total;` in a script a class includes, when it is renamed, then `Me:Total()` in the class and `oVar:Total()` on an object of it are edited, and `Me:Total()` in the included script itself is left and counted.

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
rule). A method's calls are written by the same measure: the ones whose
class the code settles are certain, and the rest are said, since a rename
that leaves a call without a word looks complete (issue #400). Edits are always
recomputed from current content because the index may be stale against
unsaved or external changes; emitting edits from indexed positions could
splice the new name into the wrong bytes.

## Known gaps

- **Placeholders do not start a rename.** A variable is not renamed from
  its `?name?` placeholder, though references, highlight and definition
  answer there: prepare-rename refuses every string but the last segment
  of a dotted dispatch target. A rename from code edits the placeholder.
- **Methods on objects nothing settles.** `oVar:Method()` on a parameter,
  a member, an element or a call's result is left on the old name and
  named in the message ("Methods").
- **Include-spliced 1-part calls.** A 1-part `DoProc("Foo")` in a script
  that includes the definition file, at any level through includes that
  each name one file, and has no `Foo` of its own, is edited, as
  definition and references follow it. One in another script joined to it
  by :INCLUDE is left and named in the calls-left message. A rename does
  not start from such a string.
- **Concatenated dispatch strings.** `DoProc("CAT." + sName)` is never
  edited.
