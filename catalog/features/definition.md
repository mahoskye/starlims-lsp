---
id: feature.definition
title: Go to definition
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/code_block_names_test.go
  - internal/providers/identifier_roles_test.go
  - internal/providers/providers_test.go
  - internal/server/handler_test.go
  - internal/providers/crossfile_test.go
  - internal/server/utf16_output_test.go
  - internal/server/symbol_cursor_test.go
  - internal/server/crossfile_landing_test.go
  - internal/providers/class_navigation_test.go
  - internal/server/class_navigation_test.go
  - internal/server/included_calls_test.go
history:
  - date: 2026-01-10
    ref: "442fa69 / f27f727"
    note: Initial same-file definition for procedures and declared variables,
      case-insensitive.
  - date: 2026-02-02
    ref: "d56cbfe (v0.2.0)"
    note: Scope precedence added — local/parameter declarations in the
      cursor's procedure win over :PUBLIC declarations.
  - date: 2026-02-02
    ref: "15102d6 (v0.2.0)"
    note: Go-to-definition for DoProc/ExecFunction string targets (double- or
      single-quoted), same-file only.
  - date: 2026-07-02
    ref: "issue #41"
    note: Scope fallback restricted — with procedure info available, only
      file-level declarations qualify; another procedure's local resolves
      to null instead of a foreign location.
  - date: 2026-07-02
    ref: "feature.cross_file_resolution"
    note: >-
      Cross-file resolution added: dotted dispatch targets and :INCLUDE
      paths navigate across the workspace; A6 narrowed to 1-part targets
      and unresolvable dotted targets. Same-file behavior unchanged.
  - date: 2026-07-03
    ref: "RunDS navigation PR"
    note: >-
      RunDS string targets navigate to the resolved data-source file
      (A13); 1-part RunDS targets resolve by basename, unlike dispatch
      targets, per feature.cross_file_resolution A16.
  - date: 2026-07-03
    ref: "UDObject member navigation PR"
    note: >-
      Member go-to-definition for shape-inferred UDObject receivers
      (A14-A15): the member navigates to the property's definition (the
      CreateUDObject initializer key or the first `:prop :=`
      augmentation). Shaped receiver + unknown member is null; unshaped
      receivers keep prior behavior.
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
    ref: "issue #266"
    note: >-
      A10 notes that the quoted :INCLUDE form does not compile; resolution still reads it so navigation works while it is being fixed.
  - date: 2026-10-13
    ref: "issues #255, #258"
    note: >-
      1-part dispatch targets are found by the token walk, so a call split
      across lines resolves and a call-shaped comment never navigates
      (A17); procedure locations range over exactly the name; a receiver
      holding a built-in class instance is never treated as a shaped
      UDObject (A18); a word inside a non-dispatch string or a comment
      returns null (A19). Stale "unshaped receivers keep word matching",
      Known gaps, and Rationale text removed.
  - date: 2026-10-13
    ref: "issue #307"
    note: >-
      Location ranges count UTF-16 code units (A20): they carried
      rune columns, one unit early per emoji before the target on
      the same line. A cross-file target is converted against its
      own file's text.
  - date: 2026-11-27
    ref: "follow-up to issue #379"
    note: >-
      A UDObject property declared by an initializer key ranges over the
      name inside the quotes (A21). The range started at the key's
      opening quote, so `{{"Name", 1}}` selected `"Nam`. A property
      learned from `oObj:Name := ...` was already right.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      Member definition looks at the receiver in force at the cursor
      (A22): it could jump to the property of another procedure's
      like-named object.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      Works inside a code block (A23). The lexer keeps a block as one token
      that counted as a string, so every name in it answered null.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      In a SQL data source, definition on a parameter or on its `@name`
      placeholder answers its declaration, whatever comments the header
      holds (feature.references A28 has the reading).
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Going to a procedure in another file lands on its name (A26); it
      landed at column 0 of the header line. The workspace index now holds
      where each procedure's name stands, read with the file. In a SQL data
      source the `@` of a placeholder goes where its name goes (A24). The
      variable of a `?name?` placeholder goes to its declaration (A25), as
      references already listed it; a word of a dotted or `RunDS` target
      that resolves nowhere is no longer looked up as a name of this file.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Classes are followed (A27-A31). The call graph knew what `Me:Name()`,
      `Base:Name()`, a method call on a variable whose class is settled,
      `:INHERIT` and `CreateUdObject("…")` reach, and definition answered
      null on every one of them; a class field (`Me:field`, `oVar:field`)
      went to the statement that first assigned it, as if the object had
      been given the property there. A method call now goes to the name of
      the procedure it reaches, in the class, a script it includes or the
      nearest ancestor; a field to its `:DECLARE`; a class name to the name
      on its `:CLASS` statement. A member is followed only up a chain of
      classes that each resolve to one file. The workspace index keeps the
      place of each class's name and of each field for that.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Definition on the letters of `.T.` or `.AND.` jumped to a variable
      `t` or `and`; it answers nothing there now. Found by an independent
      checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Go to definition on a word of a comment in an :INCLUDE line opened the
      included script; it is prose and answers nothing. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      On a :LABEL, :REGION or :BEGININLINECODE name, the variable of that
      spelling answered; the name is its own, as references reads it, and
      nothing answers now. Raised by an independent checker.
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
  - date: 2026-12-24
    ref: "issue #399"
    note: >-
      A one-part `DoProc` is followed through `:INCLUDE`, by the rule
      rename has. It answered null, and rename edited the call.
issues: ["#41"]
---

## Behavior

- Definition MUST resolve, within the current file:
  - procedure names to their `:PROCEDURE` declaration line, with the range
    covering the procedure name;
  - variable and parameter uses to their `:DECLARE`, `:PARAMETERS`, or
    `:PUBLIC` declaration line.
- The letters of `.T.`, `.F.`, `.AND.`, `.OR.` and `.NOT.` are part of the
  token, not an identifier (rename A25): definition there answers nothing,
  even when a variable has that spelling.
- Procedure names inside the first string argument of `DoProc("Name", ...)`
  MUST resolve to the same-file `:PROCEDURE Name` declaration when one
  exists. A one-part `ExecFunction("Name", ...)` names a script, never a
  procedure, and answers nothing; single-quoted targets
  (`DoProc('Name')`) resolve the same way. Targets are found by the token
  walk shared with feature.references, so a call whose string sits on the
  line after `DoProc(` resolves, and call-shaped text inside a comment
  does not.
- A word inside a comment or a non-dispatch string literal is prose:
  definition returns null for it, even when a declaration of that name
  exists. So is a word of a dotted dispatch target or a `RunDS` target
  that the workspace does not resolve. The one other string that is a use
  is the variable of a named SQL placeholder (`?sId?`), in a string or a
  `:REGION` body: it resolves to the variable's declaration, as
  feature.references lists it among the variable's uses.
- A code block (`{|x| ...}`) is read as code, and so are the blocks inside
  it: a name, a member, a dispatch or `RunDS` target resolves there as it
  does outside. A parameter of the block, or of a block around it, resolves
  to its place in that block's parameter list and hides any variable of the
  same name.
- Matching MUST be case-insensitive (`myproc` finds `:PROCEDURE MyProc`).
- Scope resolution MUST prefer the local declaration: a `:DECLARE` inside the
  current procedure shadows a file-global declaration of the same name; only
  when no local declaration exists may a `:PUBLIC` / file-level declaration
  be returned.
- Definition MUST return null for built-in functions, built-in classes, and
  keywords — they have no navigable source in user code.
- Dotted dispatch targets (`ExecFunction("Cat.Script")`,
  `ExecFunction("Cat.Script.Proc")`, `DoProc("Cat.Script.Proc")`,
  flat-layout `"Script.Proc"`) and `:INCLUDE` paths (bare, dotted, or
  quoted; cursor on the keyword or the path) resolve through the
  workspace resolver (`feature.cross_file_resolution`): 2-part
  category.script targets (outside a canonical layout, the script's parent
  folder and its name) land on the target script's entry point
  (file-level `:PARAMETERS` line), procedure targets land on the
  procedure, includes land on the file. Ambiguous targets return
  multiple Locations, anchored-layout candidates first.
- A procedure in another file is answered as one in this file is: the
  range covers its name on the header, so the caret arrives where
  references, highlight and rename answer. For an open file the name is
  found in its buffer; for a closed one the workspace index holds its
  place, in characters of the file as read from disk, without a
  byte-order mark. A script's entry, an include and a data source have no
  name to land on and are answered at the start of their line.
- In a SQL data source the `@` of a placeholder belongs to its name:
  definition on it goes to the parameter's declaration
  (feature.references A29 has the rule).
- A bare 1-part `DoProc` target is a procedure of its own script. One the
  script does not have is looked for in the scripts it brings in with
  `:INCLUDE`, whose text is part of it: at any level, through includes that
  each name exactly one file and not a class, whose procedures no `DoProc`
  runs. This is the rule rename writes such a call by
  (feature.rename), so the two agree. Nothing else resolves it: a script of
  the workspace that is not included is never the answer.
- `RunDS` string targets (`RunDS("Category.Name")` or `RunDS("Name")`)
  resolve to the data-source file's entry through the workspace resolver's
  data-source rules (`feature.cross_file_resolution` A15-A17). Unlike
  dispatch targets, 1-part RunDS targets resolve cross-file — a data
  source is always a separate file.
- Definition MUST return null when nothing matches — a dotted target
  the workspace cannot resolve, or a non-dotted name with no same-file
  declaration. Resolution never guesses: a resolved script that lacks
  the named procedure is null, not a nearby location.
- The member in `<recv>:<member>` where `<recv>` has a
  CreateUDObject-inferred shape (feature.completion's shape inference)
  navigates to the property's definition: the initializer literal's key
  or the first `:prop :=` augmentation, wherever the shape learned it.
  The range covers exactly the property name: for a key, the name inside
  its quotes (`"`, `'` or `[...]`), never the quotes.
  The receiver is the variable in force at the cursor, never a like-named
  one of another procedure.
  A shaped receiver whose shape lacks the member is null — never a
  fallback to an unrelated same-named symbol. A receiver holding a
  built-in class instance (`oMail := Email{}`) is never shaped, even
  after `oMail:Subject := …`: its members belong to the class (D10).
  Unshaped receivers return null: a member name never resolves to a
  like-named variable or procedure (A16).
- **Classes.** A class the workspace declares is followed from the places
  that use it. The sites are the ones the call graph draws
  (feature.call_graph, class edges), read with the same limits, and the
  field ones beside them:
  - The method name in `Me:Name(…)`, `Base:Name(…)` and `oVar:Name(…)`
    goes to the name on the `:PROCEDURE` the call reaches. `Me` starts at
    the class that holds the call, `Base` at its parent, a variable at the
    class it was created as. From there the method is looked for in the
    class, then in the procedures of the scripts the class file includes
    (`:INCLUDE` puts their text into the class; the scripts those include
    are read too, and a `/*@private;` procedure is followed like any
    other, as a dispatch target is), then in the parent, and so on up: the
    nearest one wins. Names match in any letter case.
  - A member that is not called (`Me:name`, `Base:name`, `oVar:name`) goes
    to the field's name in the `:DECLARE` of the nearest class of the same
    chain that declares it (a name declared outside every procedure of a
    class file). A member no class of the chain declares is read as it was
    before: as a property the code gave the object (above), or not at all.
  - The class named by `:INHERIT Category.Class;` in a class file, and by
    `CreateUdObject("Category.Class")`, goes to the name on that class's
    `:CLASS` statement, with the cursor anywhere in the path or inside
    the string. The name is where references, hover and document highlight
    answer for the class, as a procedure's name is for the procedure; the
    name on `:CLASS` itself answers itself. A `:CLASS` statement that has
    no name yet is answered at its keyword. The target resolves as the
    call graph resolves it (feature.cross_file_resolution, class
    resolution): a name several class files answer to returns every one,
    in the resolver's order, as an ambiguous `:INCLUDE` does, and a name
    no class file answers to returns null.
  - A member is followed only where the class is certain (D10). The
    variable is one whose class is settled: every assignment to it in the
    procedure holding the site (or in the code outside every procedure)
    is a statement that is `CreateUdObject("Class", …)` and nothing else,
    always of one class, it is not a parameter, and no code block, no
    `SetByName` with its name in a string and no assignment within an
    expression assigns it. Each step, to the
    class a variable was created as and to a parent, is taken only when
    the name resolves to exactly one class file; a class met before ends
    the walk, and for `Base:` the class holding the call counts as met. So
    a parameter, a variable created as two classes, two class files of one
    name, a parent that resolves to none or to two, a class that names
    itself as its parent, and `Me:` or `Base:` in a file that is no class
    all answer null for the member (a field then falls to the reading it
    had before). A receiver that is itself a member or an element
    (`a:b:Go()`, `a[1]:Go()`), and a site inside a code block, are not read.
  - An open file is read from its buffer, any other from the workspace
    index, which holds where each procedure's name, each field's name and
    the class's name stand in the file as read from disk. Without a
    workspace index a class still follows `Me:` to its own members.
- Location ranges count characters in UTF-16 code units, the encoding
  the server advertises, converted against the target document's
  current text (the open buffer, or the file on disk), so a character
  outside the Basic Multilingual Plane before the target on its line
  cannot shift the range (issue #307).

## Acceptance

- A1: Given a file with `:PROCEDURE HelperProc;` and a later `DoProc("HelperProc")` (double- or single-quoted), when go-to-definition is invoked on the name inside the string, then the location of the `HelperProc` declaration line is returned.
- A2: Given `:DECLARE counter;` inside a procedure and a later use of `counter`, when go-to-definition is invoked on the use, then the `:DECLARE` line is returned; the same holds for `:PARAMETERS` and `:PUBLIC` declarations.
- A3: Given `:PROCEDURE Helper;` and a dispatch string spelled `DoProc("helper")`, when go-to-definition is invoked, then the declaration is found despite the case difference.
- A4: Given a file-level `:PUBLIC globalVar;` and a procedure-local `:DECLARE globalVar;`, when go-to-definition is invoked on a use inside that procedure, then the local declaration is returned, not the file-level one.
- A5: Given `SQLExecute(...)` or a keyword such as `:IF`, when go-to-definition is invoked on it, then the response is null — built-ins and keywords must not navigate anywhere.
- A6: Given `DoProc("SomeProc")` where neither the current file nor a script it includes defines `SomeProc`, when go-to-definition is invoked, then the response is null, also where another script of the workspace has a `SomeProc`; a dotted target that resolves nowhere in the workspace is null too.
- A7: Given `ExecFunction("Calculate")` with a same-file `:PROCEDURE Calculate;`, when go-to-definition is invoked inside the string, then nothing is returned: a one-part ExecFunction name is a script's.
- A8: Given `ExecFunction("Cat.Script.Proc")` where the workspace contains that script with that procedure, when go-to-definition is invoked inside the string, then a Location in the target file at the procedure's line is returned.
- A9: Given `ExecFunction("Cat.Script")` resolving to a workspace script with a file-level `:PARAMETERS`, when go-to-definition is invoked, then the Location is that script's entry point at the `:PARAMETERS` line.
- A10: Given `:INCLUDE SharedLib;`, `:INCLUDE Cat.SharedLib;`, or the non-compiling quoted form `:INCLUDE "SharedLib";` (which `include_quoted_target` reports) with the cursor on the keyword or path, when go-to-definition is invoked, then the resolved file is returned at line 0.
- A11: Given a dispatch target matching two workspace files (one anchored, one flat), when go-to-definition is invoked, then multiple Locations are returned with the anchored candidate first.
- A12: Given a dotted target differing from the indexed names only by case, when go-to-definition is invoked, then it resolves identically to the exact-case form.
- A13: Given `RunDS("QUERIES.ORDERS")` with a workspace data source `Data Sources/QUERIES/ORDERS.ds`, or `RunDS("Orders")` with a flat `Orders.ds`, when go-to-definition is invoked inside the string, then a Location in the data-source file is returned; a RunDS target resolving nowhere is null.
- A14: Given `oObj := CreateUDObject({{"Name", "x"}});` followed by `oObj:Total := 5;` and later uses, when go-to-definition is invoked on `Name` or `Total` after `oObj:`, then the Location is the initializer key or the first augmenting assignment respectively.
- A15: Given the same shaped `oObj` and go-to-definition on the member in `oObj:Unknown`, when the member is not in the inferred shape, then the response is null — even if an unrelated variable named `Unknown` exists in the file.
- A16: Given the cursor on the member name of `oRec:sName` with a local variable `sName` declared in the same procedure, when definition is requested, then no location is returned — a property is not the like-named local, and no answer beats a wrong one.
- A17: Given `:PROCEDURE Helper;` and a call `DoProc(` whose `"Helper"` string sits on the next line, when go-to-definition is invoked inside the string, then the Location ranges over exactly the name `Helper` on its `:PROCEDURE` line; given `/* see DoProc("Helper") ;` in a comment, then the response is null.
- A18: Given `oMail := Email{};` followed by `oMail:Subject := "x";`, when go-to-definition is invoked on a later `oMail:Subject`, then the response is null — a built-in class instance is not a shaped UDObject.
- A19: Given `:DECLARE sName;` and the word `sName` inside `"sName is bad"` or a comment, when go-to-definition is invoked on that word, then the response is null.
- A20: Given a declaration preceded on its line by an emoji (one character, two UTF-16 code units), when go-to-definition is invoked on a use, then the returned range starts and ends at the declared name's UTF-16 offsets (issue #307).
- A21: Given `oObj := CreateUDObject({{"Name", 1}});` followed by `oObj:Name := 2;`, when go-to-definition is invoked on `Name` in the second statement, then the range covers exactly `Name` inside the key's quotes, not the opening quote; the same holds for `'Name'` and `[Name]` keys and after non-ASCII text earlier on the key's line.
- A22: Given two procedures that each declare `oRow` and assign it their own `CreateUdObject({{"Id", 1}})`, when go-to-definition is invoked on `Id` in `oRow:Id` in either, then the Location is the key in that same procedure.
- A23: Given `fnA := {|nV| nV * nRate + DoProc("Calc", {nV})};` in a file that declares `nV`, `nRate` and `:PROCEDURE Calc;`, when go-to-definition is invoked inside the block, then `nV` resolves to the block's parameter list, also from a nested block or a later line, `nRate` to its `:DECLARE` and `Calc` to its `:PROCEDURE` line; a member, a string's text and a built-in function resolve as they do outside a block.
- A24: Given a SQL data source `:PARAMETERS sDay := "", nLab := 1;` over `... AND L = @nLab`, when go-to-definition is invoked on the `@` of `@nLab`, then the Location is the declaration of `nLab`, as from the `n` after it; on the first `@` of `@@nLab`, on an `@` in a string, in a comment, in the header or standing alone, and on an `@` in a script, the result is null.
- A25: Given `SQLExecute("select a from t where b = ?sId? and c = 'sId'")` or a `:REGION` body holding `?sId?` in a procedure with `:PARAMETERS sId;`, when go-to-definition is invoked on the name inside the placeholder, then the Location is the parameter's declaration, as from a use in code; a bare `DoProc("Calc")` target still goes to `:PROCEDURE Calc`.
- A26: Given `ExecFunction("Orders.Helpers.Total")` and a target file whose `:PROCEDURE Total` is indented, written in another letter case, preceded on its line by `😀`, on CR LF lines, behind a byte-order mark on disk, in a class file, or has its name on the line after the keyword, when go-to-definition is invoked with the target closed, or open with the procedure moved or added and not saved, then the range covers exactly the name in the text the client has, in UTF-16 code units; a workspace symbol for the procedure has the same range; references, document highlight and prepare-rename asked at the range's start answer for the procedure; and a 2-part script target, a `RunDS` target and an `:INCLUDE` are answered at the start of their line.
- A27: Given a class `Rules.DueRule` that inherits `Rules.BaseRule` and a script that assigns `oRule := CreateUdObject("Rules.DueRule");` and nothing else to `oRule`, when go-to-definition is invoked on the method name in `Me:Double(…)`, `Base:Days(…)`, `Me:Days(…)` (inherited), `oRule:Check(…)`, `oRule:Days(…)` or `oRule:DOUBLE(…)`, at the start of the name, inside it or at its end, then the range covers exactly the name on the `:PROCEDURE` of the class or the nearest ancestor that declares it, in UTF-16 code units of the text the client has: with the target closed or open, indented, in another letter case, after `😀` on its line, on CR LF lines, behind a byte-order mark, moved or added in an open buffer and not saved, and with the call itself after `😀`, on CR LF lines or behind a mark; the same holds from a data source written in SSL, and nothing in the SQL of one written in SQL is followed; on the receiver and on the colon the method is not answered.
- A28: Given a class file with `:INCLUDE Lab.More;` where `Lab.More` includes `Lab.Helpers`, and an ancestor that declares `Label` and `Normalize` too, when go-to-definition is invoked on `Me:Normalize(…)`, `Me:Label(…)`, `Me:Extra(…)` or on `Me:Internal(…)` whose procedure stands under `/*@private;`, in the class, in a class that inherits it, or on `oVar:Normalize(…)` of an object of such a class, then the Location is the name of that procedure in the included script, before any ancestor's; `Base:Label(…)` goes to the parent's; and references from the included procedure's header list those calls.
- A29: Given `:INHERIT Rules.BaseRule;` in a class file, or `CreateUdObject("Rules.DueRule")`, `CreateUdObject([Rules.DueRule], {1})` or `CreateUdObject('rules.duerule')` anywhere, when go-to-definition is invoked at the start of the path or the string's content, inside it or at its end, then the range covers exactly the name on that class's `:CLASS` statement, also below a comment, indented, in another letter case, closed or open; on the name of a `:CLASS` statement the answer is that name; a name two class files answer to returns both; a name no class file answers to, and a name built from pieces (`"Rules." + sName`), return null.
- A30: Given the same classes, where `Rules.DueRule` declares `sName` and `Rules.BaseRule` declares `nDays` outside every procedure, when go-to-definition is invoked on the member in `Me:sName`, `Base:nDays`, `oRule:sName` or `oRule:nDays`, then the range covers exactly the field's name in its `:DECLARE`, in the class or the nearest ancestor that declares it, and never a like-named field of another class; on a member no class of the chain declares (`oRule:sNote := "n";`) the answer is the one it was: the statement that first gives the object the property.
- A31: Given `oGiven:Days(1)` on a parameter, `oTwice:Double(2)` on a variable created as two classes, a member of an object whose class name two class files answer to, an inherited member of a class whose parent resolves to no class file or to two, `Base:` in a class that names itself as its parent or round a circle of classes back to itself, a method no class of the chain declares (`o:Gone(1)`, `o:AddProperty("a")`), and `Me:` or `Base:` in a file that is no class, when go-to-definition or hover is invoked on the member, then nothing is answered, while `Me:` to the class's own members still is; in a class file being typed (`:CLASS ;`, `:INHERIT Rules.;`, `Me:` with nothing after it, a call cut off) every position answers without a fault; and with no workspace index `Me:Double(…)` still goes to the class's own procedure, while what another file declares is null.
- A32: Given a script with `:INCLUDE Rules.Lib;` and one that includes that script, neither with a procedure `MaxDays` of its own, and `:PROCEDURE MaxDays;` in `Rules.Lib`, when go-to-definition is invoked inside `DoProc("MaxDays")` in either, in any letter case and with the files open or closed, then the name on that `:PROCEDURE` is returned; in a script that includes `Rules.Lib` and has a `MaxDays` itself, its own is; and through an `:INCLUDE` that names more than one file, or a class file, nothing is.

## Rationale

SSL dispatch is string-based (`DoProc`/`ExecFunction`), so treating those
first-argument strings as navigable call sites (15102d6, v0.2.0) is what
makes definition useful at all in this language; dotted targets resolve
across the workspace through feature.cross_file_resolution, whose
truthful-null rule keeps the answer trustworthy. Local-over-global
preference (d56cbfe) mirrors SSL's actual scoping (variables are
procedure-scoped, `:PUBLIC` is file-global).
Built-ins and keywords return null rather than an error because "no
definition" is the truthful answer — their documentation belongs to hover,
not navigation.

Classes (QA round before v0.36). A method of a class is called by a bare
name after a receiver, never through a dispatch string, so following the
strings alone left a class file with no navigation at all. The sites and
the limits are the call graph's, so the two agree on what a call reaches;
the one difference is that navigation, like `Me:` completion, takes a step
only to exactly one class file, where the graph draws an edge to each
candidate and marks it ambiguous: a drawing can say "one of these", a jump
cannot. A class name is a target of the same kind as an `:INCLUDE` path,
so it keeps that rule: every candidate is returned. The landing place of a
class is the name on `:CLASS` and not the top of the file, for the reason
a procedure lands on its name (A26): the caret arrives where the other
features answer.

The language facts relied on: `Base:` reaches a field (the reference gives
`Base:FieldName`); a member is matched in any letter case; an inherited
method and an inherited field answer on an object from outside the class;
a visibility annotation has no effect in a class
(diag.visibility_annotation); the procedures of an included script are
methods of the class, of its descendants and of its objects, before an
ancestor's of the same name, the included script's own includes with
them. The first is the reference's; the last is recorded for `Me:` by
feature.completion (verified on STARLIMS 12); all of them were run on the
SSL runner of the sibling project, which is built from compiler source
and is not STARLIMS. A bare field name in a method is not the field there
(`Variable … is undefined`), which is why only member sites are field
uses.
