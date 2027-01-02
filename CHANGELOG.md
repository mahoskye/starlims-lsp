# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.40.3] - 2027-01-02

### Added
- **`--validate --assignments`** ([feature.cli_contract](catalog/features/cli_contract.md))
  turns on two checks that only an editor could: `undeclared_assignment`, a
  variable that is given a value and declared nowhere, and
  `variable_never_set`, one that is declared and read and that nothing gives a
  value. Both are warnings, so neither changes `valid` or the exit code.
  `--strict` stays as it was. On the production corpus the flag adds 18,624 of
  the first in 1,487 of 6,228 files and 30 of the second in 19; pick
  one by its `code`. A file with an `:INCLUDE` gets neither.

## [0.40.2] - 2027-01-01

### Fixed
- **A category with a dot in its name is found in plain folders** (#437;
  [feature.call_graph](catalog/features/call_graph.md)). With the files of
  `Rain.Days` in a folder `Rain.Days/`, outside the canonical layout,
  `ssl/callGraph` has shown `CreateUdObject("Rain.Days.Gauge")`,
  `ExecFunction("Rain.Days.DaySum.Of")`, `RunDS`, `:INCLUDE` and method calls
  into it as unresolved since 0.40.0, or joined them to a file of the name in
  a folder `Days/`. Go to definition, rename and completion now prefer the
  folder of the whole name too, and `unknown_script` no longer reports calls
  into it. `unknown_procedure` now reports a procedure that a script or class
  in such a folder does not have, as it does elsewhere.

## [0.40.1] - 2027-01-01

### Fixed
- **The SQL under a banner closed with `;` is checked too**
  ([diag.datasource_sql_unclosed_comment](catalog/diagnostics/datasource_sql_unclosed_comment.md)).
  The banner was the one finding, so `select * from t;` below it did not say
  that STARLIMS refuses its `;` as well, and closing the banner brought the
  next error. All of them are reported at once now, and each comment closed
  with `;`, not the first alone. No file that
  was valid becomes invalid: these already had an error.

## [0.40.0] - 2027-01-01

### Breaking
- **New error `datasource_sql_unclosed_comment`**
  ([diag.datasource_sql_unclosed_comment](catalog/diagnostics/datasource_sql_unclosed_comment.md),
  #421): a SQL data source with no header line whose banner is closed with
  `;`, as in SSL, sends the database a comment that never ends. One that
  validated clean can fail validation now: close the banner with `*/`. No
  data source of the production corpus gets it.

### Added
- **Inlay hints name the parameters of a procedure in another script**
  ([feature.inlay_hints](catalog/features/inlay_hints.md) A17, A19, #422):
  `ExecFunction("Wells.Level.Depth", {"W-01", Today()})` shows `sWell:` and
  `dDay:` before the values, as `DoProc` of a procedure in the same script
  did. The target has to name one procedure or script of the workspace, as
  written. The editor is asked to fetch the hints again when those
  parameters change.
- **`ssl.inlayHints.dispatcherParameters`** (default `true`, A18): `false`
  leaves out the names of `DoProc`'s and `ExecFunction`'s own two
  parameters, which are the same on every call.
- **`ssl/workspaceDiagnostics`: the problems of files that are not open**
  ([feature.workspace_diagnostics](catalog/features/workspace_diagnostics.md),
  #423). A call from a closed file to a procedure that is gone had no
  finding until the file was opened. A client asks for the closed files'
  problems when it wants them, and gets what opening each would publish. The
  answer comes in short parts, so other requests are not held up, and not
  asking for the next part cancels. Nothing is checked unasked.
- **`variable_never_set`, off by default**
  ([diag.variable_never_set](catalog/diagnostics/variable_never_set.md),
  #419): with `ssl.diagnostics.neverSetVariables` on, a variable that a
  procedure declares and reads, and that nothing gives a value, is reported
  at its `:DECLARE`. It finds the assignment left behind when code was
  moved, and a `=` written for `:=`.
- **`ssl/lexicalTokens` says what a string stands in**
  ([feature.lexical_tokens](catalog/features/lexical_tokens.md) A15, A16,
  #420): a `string` token has a `context` with the call and the argument it
  is in, or the assignment it is the value of, the operator that joins it
  with the range of the whole expression, and whether an array is between.
- **`undeclared_assignment`, off by default**
  ([diag.undeclared_assignment](catalog/diagnostics/undeclared_assignment.md),
  #417): with `ssl.diagnostics.undeclaredAssignments` on, a variable that is
  given a value and that the script declares nowhere is reported once, at
  its first assignment. It finds a forgotten `:DECLARE`, and a name misspelt
  on the left of `:=`. `--strict` does not turn it on.

### Fixed
- **A SQL data source under such a banner is read as SQL**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md)
  A31, #421). It was checked as SSL, with findings on every `table.column`
  and none that named the cause; the banner is the one finding now.
- **The call graph no longer draws calls that do not exist**
  ([feature.call_graph](catalog/features/call_graph.md) A27, #418). A
  target whose category or script is not in the workspace was `resolved`
  through its last name alone: `ExecFunction("Wells.DayCount.DryDays")`,
  with no script `DayCount`, led to a `DryDays` in another script, and
  `CreateUdObject("Ice.Gauge")` to every class `Gauge`. Each is now one
  edge to an `unresolved` node. In plain folders `Snow.Gauge` leads to
  `Snow/Gauge.ssl` alone. `RunDS`, `:INCLUDE` and `:INHERIT` targets
  follow the same rule. Go to definition still offers the like-named
  target.

### Changed
- **`script_size_review` leaves the procedures of unit tests uncounted**
  (#425, [diag.script_size_review](catalog/diagnostics/script_size_review.md)):
  a script named `<UnitName>Tests` has one procedure for each case, and the
  style guide exempts it from the count of 12. The 400-line trigger and
  `script_size_ceiling` still apply to it. Where the count does not apply,
  or `maxScriptProcedures` is 0, the message names the code lines alone.
- **CONFIGURATION.md matches the VS Code extension 1.29.0**: §10.2 maps
  `ssl.diagnostics.undeclaredVariables`, `sqlParams` and `unknownScripts`,
  which the extension contributes since 1.29.0, no longer lists them as not
  settable, and says which settings can differ by workspace folder.

## [0.39.0] - 2026-12-24

### Breaking
- **`datasource_sql_colon_placeholder` reports `LIKE:sName`**
  ([diag.datasource_sql_colon_placeholder](catalog/diagnostics/datasource_sql_colon_placeholder.md)):
  a marker glued to a keyword a value follows, to a comment, or to `&`,
  `|`, `^` or `~` was passed over. A SQL data source that validated clean
  can fail validation now: write `@sName`, parted from the keyword
  (`LIKE @sName`), as the quick fix does. No file of the 6,228 in the
  production corpus gets it.

### Fixed
- **Code actions are fast in a file with many findings**
  ([feature.code_actions](catalog/features/code_actions.md) A21). Whether a
  fix brings an error was checked by reading the file twice for each fix in
  it, whatever line was asked about. A cursor move in a file with 400
  `LOOP;` took 6.7 s, and 4 s with 400 `o.name`; it takes 0.04 s and 0.1 s
  now, as Fix All does. A request for every quick fix of such a file takes
  half the time it did. The actions offered are the same.
- **Format Selection put a `;` within a label**
  ([feature.formatting](catalog/features/formatting.md) A24) that goes on to
  the next line, where its first line ends in a number or a string:
  `:LABEL A 1` with `B;` below it. `Branch()` did not find the label then.
  Format Document kept it.

## [0.38.0] - 2026-12-24

### Breaking
- **A new code can fail validation** (D16): `datasource_sql_colon_placeholder`
  ([diag.datasource_sql_colon_placeholder](catalog/diagnostics/datasource_sql_colon_placeholder.md),
  issue #410) reports `:name` in the SQL of a data source where the header
  has a parameter of that name. The marker gets no value there; the form is
  `@name`, whatever the database, and a preferred quick fix writes it. No
  file of the 6,228 in the production corpus gets it.
- **`bare_keyword_statement` reads inline code**
  ([diag.bare_keyword_statement](catalog/diagnostics/bare_keyword_statement.md),
  [D23](catalog/DECISIONS.md)): `EXITFOR;`, `LOOP;`, `RETURN;` and the
  others without their colon are reported in a `:BEGININLINECODE` body too,
  where they fail the same way when `ExecUdf` runs the code. A file that
  validated clean can fail validation now: write the colon. No file of the
  6,228 in the production corpus does. No fix edits the body, as for any
  finding there. D23 and this rule's entry said a body may hold text in
  another language; it has to be valid SSL, and such text belongs in a
  `:REGION`, which is not checked.

### Formatting changes
- **A `*/` left after a comment's `;` stays where it is** (issue #411). In
  `/* text; */` the formatter spaced the closer to `* /`, moved it to a
  line of its own and indented the next statement as its rest. The comment
  is now written as it stands. The finding and its fix take the `* /` of a
  file formatted before as well.

### Added
- Fixes for `comment_text_after_terminator` where only a `*/` is stranded
  (issue #411) and for `datasource_sql_colon_placeholder` (issue #410),
  which is the first fix in the SQL of a data source. Both are preferred,
  so Fix All applies them.

### Changed
- **`/* text; */` gets the right advice** (issue #411,
  [diag.comment_text_after_terminator](catalog/diagnostics/comment_text_after_terminator.md)).
  The message said to remove the `;`, after which the comment runs on into
  the next statement, the script validates and the statement never runs. It
  names the `*/` now, which is what has to go. Each such comment is
  reported: the second of two in a row was silent until the first was
  mended, and one inside an expression or a code block drew
  `unexpected_token` on its `*`. The other rules read the code as it is
  without the `*/`, so an error in the next statement is reported at once,
  and errors that only the `*/` caused are gone: `parameters_first`,
  `default_after_parameters` and `class_or_script` under a header comment,
  `unknown_keyword` on a `:Member` of the next line.

## [0.37.0] - 2026-12-24

### Breaking
- **Two new codes can fail validation** (D16):
  - `sql_values_misplaced`
    ([diag.sql_values_misplaced](catalog/diagnostics/sql_values_misplaced.md),
    issue #402): an array literal in an argument of a SQL function that
    takes a string or a boolean, or as the field list `LSelect` does not
    implement. `RunSQL(sSQL, {sId})` passes the values as the connection
    name and raises each time it runs. The message says where the function
    takes them: `RunSQL(sSQL,, {...})`. On the production corpus 2 of 6,228
    files get it, one call each; both calls fail when they run.
  - `bare_keyword_statement`
    ([diag.bare_keyword_statement](catalog/diagnostics/bare_keyword_statement.md),
    issue #403): `EXITFOR;`, `EXITWHILE;`, `EXITCASE;`, `LOOP;` or
    `RETURN;` without the colon. It compiles as the reading of a variable
    and fails when the line runs. A preferred quick fix writes the colon.
    `undeclared_variable` and `prefer_exitcase` do not report the same
    word. No corpus file gets it.

### Added
- **Settings for each workspace folder** (issue #401). A client that
  announces the `workspace.configuration` capability is asked for section
  `ssl` for each folder, and for each open document outside every folder;
  diagnostics, formatting, inlay hints and semantic tokens go by the
  settings of the document's own folder. A setting the answer does not hold
  keeps the value of `initializationOptions` or
  `workspace/didChangeConfiguration`. A client without the capability sees
  no change.
  **For clients that have it** (VS Code's language client announces it):
  the answer is laid over the settings sent before and is read by the
  server's names
  ([CONFIGURATION.md](docs/configuration/CONFIGURATION.md) §1.1). A setting
  the client calls by another name (`ssl.format.wrapLength` in the VS Code
  extension) is not known in an answer and keeps the value sent before, so
  such a client has to put its answer in the server's shape for that
  setting to differ by folder.
- `ssl.diagnostics.undeclaredVariables` and `ssl.diagnostics.sqlParams`:
  the two checks of `--validate --strict` that had no setting. Off by
  default (issue #405).
- `unknown_script`
  ([diag.unknown_script](catalog/diagnostics/unknown_script.md)), a warning
  that is off by default (`ssl.diagnostics.unknownScripts`): an
  `ExecFunction` or `DoProc` target whose category or script is not in the
  workspace, for a workspace that holds the whole system (issue #404).
- A quick fix for `comment_swallows_code` that ends the comment at its
  `*/`. It is not preferred, and Fix All leaves the comment alone: the code
  behind it runs from then on (issue #406).

### Changed
- **Rename takes the calls of a method with it** (issue #400). A method
  renamed from its header, or a procedure of a script a class includes,
  edits `Me:Name()`, `Base:Name()` and `oVar:Name()` wherever the receiver's
  class is settled, in open and closed files. It changed the header alone.
  Calls on a receiver nothing settles are left and named in the message
  shown, and a second message names the classes that override the method and
  keep the old name.
- **A one-part `DoProc("Name")` is followed through `:INCLUDE`** (issue
  #399): definition, references, hover, the call graph and semantic tokens
  find the procedure an included script has, by the rule rename has. Go to
  definition answered null for calls that rename edited.
- A variable that a code block, `SetByName("o", ...)` or an assignment
  within an expression assigns is no longer of a settled class: definition,
  references, the call graph, `unknown_procedure` and rename do not say
  whose method a call on it runs. No corpus finding changes.
- `bA :AND. bB` and `:OR.` get one `bare_logical_operator` finding on the
  whole operator, with a preferred fix, in the place of two findings on its
  pieces and no fix (issue #406).

## [0.36.0] - 2026-12-22

### Breaking
- **Six new codes can fail validation** (D16):
  - `missing_semicolon`
    ([diag.missing_semicolon](catalog/diagnostics/missing_semicolon.md)): a
    file whose last statement has no `;`. `:RETURN nCount` as the last line
    got no finding and `--validate` called the file valid; the compiler
    refuses it. The finding stands on the statement's last token. A last
    statement that does not parse, or that runs to the end of the file for
    another reported cause (a string, a comment, a bracket or a region with
    no end), is left to that rule. An `:INCLUDE` or `:INHERIT` path at the
    end of the file is such a statement, and so, in a SQL data source, is
    a header statement with no `;` above another header statement
    (`:PARAMETERS nLab := 1` above `:DSN := LIMS;`), which the data
    source builder refuses. On the production corpus 1 of 6,228 files gets
    it.
  - `datasource_repeated_parameters`
    ([diag.datasource_repeated_parameters](catalog/diagnostics/datasource_repeated_parameters.md)):
    a second `:PARAMETERS` statement in a SQL data source. The data source
    is built from the first; the second declares nothing and is sent to the
    database as SQL. Hover, references and rename no longer take its names
    for parameters. No corpus file has one.
  - `unknown_method`
    ([diag.unknown_method](catalog/diagnostics/unknown_method.md)): in a
    class with no `:INHERIT` and no `:INCLUDE`, `Me:Name()` where the class
    has no method `Name`. The SSL runner built from the compiler's source
    refuses such a class, also when the call is never reached. A method
    every object has (`IsMethod`, `AddProperty`, ...), `Constructor` and a
    field are not reported. No corpus file gets it: 307 classes there are
    whole by themselves, with 702 such calls.
  - `glued_logical_operator`
    ([diag.glued_logical_operator](catalog/diagnostics/glued_logical_operator.md)):
    a `.AND.`, `.OR.` or `.NOT.` written straight after a name or a whole
    number. SSL takes the dot for part of what is before it: the SSL
    runner reads `nA.AND.nB` as one undefined name, and `nA>0.AND.nB>0`
    as `0.` and then the name `AND.nB`, which does not compile. Both
    validated clean. Formatting now keeps such an operator as written
    (it spaced it, which made running code of failing code; issue #83's
    example was such a line). No corpus file gets it, and no corpus
    file formats differently.
  - `duplicate_procedure`
    ([diag.duplicate_procedure](catalog/diagnostics/duplicate_procedure.md)):
    a procedure name defined twice in one file, in any case. The SSL
    runner refuses such a script, class or SSL data source ("Duplicate
    procedure a"); it validated clean. A `:BEGININLINECODE` body, which
    is text, is not read. No corpus file gets it.
  - `builder_directive_left_in_sql`
    ([diag.builder_directive_left_in_sql](catalog/diagnostics/builder_directive_left_in_sql.md)):
    in a SQL data source, a `:DSN`, `:TABLENAME` or `:NULLASBLANK` whose
    value is not one word of letters, digits and `_` (`:NULLASBLANK :=
    .F.;`, `:DSN := my-db;`), standing after the first `:PARAMETERS` or
    with none. The data source builder lifts only a one-word value, so
    the line goes to the database with the SQL, which fails (the SSL
    runner: `near ":NULLASBLANK": syntax error`). The server said the
    value was ignored, or nothing. No corpus file gets it.

  **Downstream:** a consumer that lists the codes (a settings enum, a
  rule table) gains eight: these six, and the warnings
  `comment_runs_into_code` and `unknown_procedure` under Added.

### Formatting changes

On the production corpus, 848 of 6,228 files format differently from
v0.35.0 (649 server scripts, 199 data sources): 31,961 lines become 21,351.
Most of it is SQL in a string that no SQL function takes, which is now left
as written. A query held in a variable that a SQL function takes is laid
out as before, which is why fewer files change than under the new default
alone (1,001). With `detectSQLStrings` on, 52 files format differently from
v0.35.0, by the other entries of this list. Code already formatted by
v0.35.0 keeps its SQL layout. No file moves between valid and invalid by
being formatted, and formatting the new output again changes no file.

- **A string is formatted as SQL only where a SQL function takes it**
  ([feature.formatting](catalog/features/formatting.md), A17).
  `ssl.format.sql.detectSQLStrings` is now `false` by default. With it on, a
  message that starts with a SQL verb could be taken for a query:
  `InfoMes("Select Sample, Test, Result from the grid and click Export to
  send them to the customer by e-mail today")` came back split over five
  lines, with `AND`, `TO` and `BY` upper-cased and `e-mail` as `e - mail`.
  `SQLExecute("...")`, `LSearch("...")`, `RunSQL("...")` and the other SQL
  functions are formatted as before. A query held in a variable
  (`sSQL := "select ...";`) that is used for anything else than a SQL
  function is now left as written, also when its line runs
  past the limit; SQL already formatted is not changed back. Set
  `ssl.format.sql.detectSQLStrings: true`, or pass `--detect-sql-strings` to
  `--format`, to have such strings read for SQL as before. A client that
  sends the setting itself keeps what it sends.
- **A comment in a file with Windows line endings gets LF like the rest**
  ([feature.formatting](catalog/features/formatting.md), A10). Code lines
  were written with LF and the line breaks inside a comment over several
  lines stayed CR LF, so `--format --write` left a file with both. The
  same holds for a `--` or `/* */` comment inside a SQL string that is laid
  out again. The line breaks inside a string that is not laid out again
  are part of its value and stay as written. On the
  corpus this changes 1 file more: 15 comment lines lose the CR at their
  end, 4 of them the blanks before it too, as in a file with LF. 8 of the
  6,228 files have CR LF line endings.
- **A byte-order mark is not laid out**
  ([feature.cli_contract](catalog/features/cli_contract.md), A20). `--format`
  put two blank lines between the mark and a `:PROCEDURE` on the first line,
  so `--check` failed a formatted file. No corpus file starts with one.
- **A comment in a code block keeps its braces**
  ([fmt.code_block_literals](catalog/formatting/code_block_literals.md)).
  A brace in a comment inside a block counted for the block's end:
  `{|q| /* a } brace; q+1}` came back with the comment as `/* a} brace;`
  and the rest of the body on a line of its own, and `{` in a comment left
  the file as written. The block is now read to its own `}` and laid out
  as any other. No corpus file has one: all 6,228 format as before.
- **A query held in a variable is formatted when all it is used for is a
  SQL function** ([feature.formatting](catalog/features/formatting.md), A21).
  `sSQL := "select ...";` followed by `SQLExecute(sSQL)` is laid out as
  `SQLExecute("select ...")` is, by default. The variable has to be declared
  in the procedure, be assigned once, by one string literal, and stand
  nowhere else than as the SQL argument of a SQL function. A variable that
  is also shown, returned, tested, joined to more text or added to, or that
  is a parameter or `:PUBLIC`, is left as written, as every other string is
  (A17). Format Selection on the assignment gives the same result.
- **With `detectSQLStrings` on, a message is no longer taken for a query**
  ([feature.formatting](catalog/features/formatting.md), A20). A string no
  SQL function takes must now read as a statement from its first word to
  its last: `SELECT ... FROM`, `INSERT INTO`, `UPDATE ... SET`,
  `DELETE FROM`, with only clauses after the tables and a comparison in
  every condition. "Select one from the list" and "Update the sample status
  and save the record before closing the window" stay as written, on one
  line or over several. Queries are found as before; a string a SQL
  function takes is not put to the test. A short message made of exactly a
  statement's words ("Select date from calendar") can still pass.
- **A column, alias or table spelled like a SQL word keeps its casing**
  ([fmt.sql_in_strings](catalog/formatting/sql_in_strings.md)). With
  `identifierCase: preserve`, which is the default, `select Count, Year,
  Level from Summary` came back as `SELECT COUNT, YEAR, LEVEL`. A function
  name that is not called, and one of eighteen keywords that are also
  everyday names (KEY, DATE, LEVEL, FIRST ...), is now a name where it
  stands as one, and follows `identifierCase`. `COUNT(*)`, `YEAR(d)`,
  `DATEADD(DAY, 1, d)`, `CAST(x AS DATE)`, `NULLS FIRST` and `LEVEL` in a
  `CONNECT BY` query are cased as keywords as before. `UPDATE summary SET
  Level = 2` and `FROM Sequence s` are now taken for SQL at all; they were
  left on one line.
- **A `:BEGININLINECODE` body is written as it stands**, as a `:REGION`
  body is: formatting indented its lines, gave them `;` and indented the
  closer, which changed what `GetInlineCode` returns and what `ExecUdf` of
  it runs. The body ends where the compiler ends it, at the first
  `:ENDINLINECODE` with its `;`: a `/* ... */` line, a quote or a
  `:REGION` in it no longer reads past the closer and indents the code
  after it, a body on the header's line keeps its text, and a body line
  `:ENDINLINECODE` without `;` stays body text.
- **A call chain is not cut where a member is named like a keyword**
  ([feature.formatting](catalog/features/formatting.md), A19). `nPick :=
  oRandom` continued on the next line with `:Next(10);` came back as `nPick
  := oRandom;` and `:NEXT (10);`, two statements where there was one, and
  the lines after them one level out. The chain is kept where the code
  after the member shows what it is: a `(` after a keyword that takes no
  operand, `:=`, `,`, a closing bracket or a further `:Member`. A statement
  that lost its `;` before a keyword line is still repaired, so `oPick` /
  `:Next;` and `oObj` / `:Return(5);` are read as before. `--validate`
  still reports the chain: the lexer reads the word as the keyword.
- **After a string over several lines, the arguments of a call line up
  under its bracket** ([fmt.indent_style](catalog/formatting/indent_style.md)).
  The column was counted over the whole string, so `"..." + IIf(bAll,`
  after a two-line string put the arguments some forty columns too far
  right, and after a longer one indented them one level instead. They now
  align with the first argument on the string's last line, as after a
  one-line string.
- **Format Selection indents code pasted into a block flush left**
  ([feature.formatting](catalog/features/formatting.md), A16). The first
  line of a range kept its place whatever it was, so a body pasted at the
  margin stayed there. A first line indented less than its block's body is
  now put one level in from the line that opens the block, and the rest of
  the range follows. A first line that is indented as its block asks for,
  or more, is laid out exactly as before. So is a line in a block whose
  other statements are flush left too: a file written without indentation
  is not indented one line at a time.

### Added
- **`--format --detect-sql-strings`** turns `ssl.format.sql.detectSQLStrings`
  on from the command line, which reads no settings file.
- **`comment_runs_into_code`: a comment with no `;` that takes the next
  statement with it**
  ([diag.comment_runs_into_code](catalog/diagnostics/comment_runs_into_code.md)).
  A comment ends at the first `;`, so `/* reset the count` followed by
  `nCount := 0;` on the next line makes the assignment comment text: the
  file validated clean and the statement did not run. The comment's first
  line now gets a warning that names the statement and says both ways out.
  It reports a comment over several lines only when its text does not begin
  with code and a later line begins with a keyword or an assignment that,
  up to the comment's `;`, is one whole statement. Prose, headers, lists,
  an example ended with `;` on a line of its own, and code commented out
  under one `/*` are not reported; neither is a swallowed call
  (`DoProc("Send");`), which is left for later. A comment closed with `*/`
  stays `comment_swallows_code`'s. On the production corpus 8 of 6,228
  files get it, once each; no file moves between valid and invalid.
- **`unknown_procedure`: a call to a procedure the workspace does not
  have** ([diag.unknown_procedure](catalog/diagnostics/unknown_procedure.md)).
  A warning, in the editor only, for four calls that name nothing:
  `DoProc("AddUpp")` in a script with no such procedure,
  `ExecFunction("Orders.Helpers.Totl")` where the script `Orders.Helpers`
  is in the workspace without the procedure, `oRule:Chek()` on an object
  whose class is in the workspace, with every class it inherits, without
  the method, and `Me:Chek()` in a class whose parents are all in the
  workspace and have none. With the production corpus as the workspace it
  gives 21 findings in 12 files, for 15 names that no file on the way
  declares. Nothing is said where the answer could be in a file
  the workspace does not have: a script or class that is not there, a
  two-part target, a script that another one includes (it may call that
  script's procedures), a field. Nor of an object in a variable that
  another procedure assigns without declaring it, or that is `:PUBLIC`:
  a called procedure may put another class there. A file open in the
  editor is read as it stands in the editor, and the warnings follow an
  edit to it before it is saved. `--validate` sees one file and does not
  run the rule.
- **`@ssl-disable-next-line` above `/*@private;` reaches the procedure
  line** ([feature.code_actions](catalog/features/code_actions.md), A16).
  An annotation directly above a `:PROCEDURE` and that line count as one
  line for the comment above them, so a problem on the `:PROCEDURE` line
  can be suppressed for that line without a comment between the two,
  which would make the procedure public.
- **Classes in go to definition, hover, references, highlight and
  completion** ([feature.definition](catalog/features/definition.md),
  A27-A31; [feature.hover](catalog/features/hover.md), A33-A35;
  [feature.references](catalog/features/references.md), A32-A34;
  [feature.document_highlight](catalog/features/document_highlight.md),
  A12; [feature.completion](catalog/features/completion.md), A28). The
  call graph knew what a method call reaches and nothing else did: on
  `Me:Name()`, `Base:Name()`, `oRule:Name()`, `:INHERIT Rules.BaseRule;`
  and `CreateUdObject("Rules.DueRule")` definition and hover answered
  nothing, references from a method's header listed the header alone, and
  after `oRule:` completion offered none of the class's members.
  - A method call goes to the name on the `:PROCEDURE` it reaches: in the
    class, in a script the class includes, or in the nearest ancestor
    that declares it. A class name goes to the name on its `:CLASS`
    statement. A field (`Me:sName`, `Base:nDays`, `oRule:sName`) goes to
    its `:DECLARE`; it went to the statement that first assigned it.
  - Hover says what definition lands on: the method with its parameters,
    docblock and class, the class with its parent and file, the field
    with the class that declares it. A class field's own `:DECLARE` no
    longer hovers as a `local variable`.
  - References from a method's header or from any of its calls list the
    header and every call that reaches that procedure, through `Me`,
    `Base` and objects of the class, in open files and closed ones,
    beside the `DoProc` and `ExecFunction` targets. A class lists its
    `:CLASS` name, its creates and its inherits; a field its `:DECLARE`
    and its member uses. Document highlight marks the same places in the
    file.
  - After a variable created as one class (`oRule :=
    CreateUdObject("Rules.DueRule");`), completion offers that class's
    fields and methods, the inherited ones and those of included scripts
    with them, then the properties the script gave the object.

  A member is followed only where the class is certain: `Me`, `Base`, or
  a variable that every assignment in its procedure creates as one class
  and that is no parameter, up a chain of classes that each resolve to
  one file. Anything else answers as before. A class name that several
  class files answer to goes to all of them. Rename is unchanged: it
  still refuses a method call, a class name and a field, and renaming a
  method from its header still edits the header and the calls rename
  already followed, not the `Me:` calls now listed as references.

  **Downstream:** a client that fills the gap itself (a "go to class"
  command, its own member list after an object) can drop it. The list of
  references to a procedure of a class file grows by its method calls.

### Changed
- **Large-file latency and scalability hardened to linear scaling across all LSP and CLI paths.**
  Computing `StringNamesOf` once lazily in `sqlStringsByUse`, memoizing
  `InlineBodyAt`, `allInlineBlocks`, and `inlineFetches`, switching `findProcSpan`
  to binary search, pre-indexing procedure spans and local dispatch targets,
  eliminating `O(P^3)`/`O(P^2)` reachability walks in `callGraph`,
  `splitsABinding`, and `capturesAFreeRead`, sharing read-only `LexShared`
  tokens between `DocumentCache` and providers, and caching uncapped per-document
  diagnostics for unchanged `codeAction` requests removed every super-linear
  bottleneck. On a 20,741-line realistic SSL file: LSP `formatting` drops from
  `>35 s` to `848 ms` (`>41×`), `rangeFormatting` (25 lines) from `>25 s` to
  `187 ms` (`>133×`), CLI `--format` from `>45 s` to `894 ms` (`>50×`),
  `documentSymbol` from `882 ms` to `37.4 ms` (`23.6×`), `semanticTokens/full`
  from `990 ms` to `110.7 ms` (`8.9×`), cursor-move `codeAction` from `422 ms`
  to `5.4 ms` (`78×`), and local SQL `prepareRename`/`rename` from `>25 s`
  timeouts to `1.40 s` / `2.93 s` (strictly linear `~2.0×` from 10.6k to 20.7k
  lines).
- **`:BEGININLINECODE` isolation (D23) and dynamic-rename boundary (D24)**
  ([DECISIONS.md](catalog/DECISIONS.md), [feature.rename](catalog/features/rename.md)).
  `:BEGININLINECODE` bodies are isolated as stored template text across
  diagnostics, workspace indexing, open-file overlays, outline, folding, call
  graph, navigation, completion, inlay hints, signature help, and rename unless
  fetched via `GetInlineCode`. For dynamic-scoping rename safety (D24),
  straight-line top-level `GetInlineCode` fetches of own blocks remain allowed,
  while nested `GetInlineCode` inside dynamic contexts (`Eval`, `ExecUdf`,
  `SQLExecute("?...? ")`, `:REGION`, another `:BEGININLINECODE`) before
  `:DECLARE` is conservatively refused instead of tracking brittle multi-layer
  clobber proofs.
- **Formatting and the outline are faster on large files.** Formatting
  lexes each text once, where it lexed the same text up to sixteen times,
  and a file that is already formatted takes one pass, not two. Finding
  each procedure's name, reading which variable holds which class, and
  finding the queries held in variables no longer grow with the square of
  the file. On a 12,600-line script: format 1.0 s to 0.34 s (0.15 s when
  already formatted), Format Selection 0.20 s to 0.05 s, the outline
  0.23 s to 0.015 s. The output is the same. Checking a file no longer
  grows with the square of its procedures when they hold code blocks
  (2,000 procedures: 0.55 s to 0.18 s), and the outline and procedure
  reading are linear too. Highlight, definition, references and rename
  lex the text once, not up to eight times (at 12,600 lines: highlight
  57 to 24 ms, definition 67 to 14 ms, rename 88 to 36 ms). A document
  that is already formatted gets no edit from Format Document, where it
  got the whole text back, which the editor sent again to be checked.
  After a keystroke, the document just checked is not worked out again
  for the other files' sake, and the call graph is built once until the
  workspace or an open document changes (1.6 s for each request at 6,000
  files). Checking a class file no longer grows with the square of its
  size (20,000 lines: 1.14 s to 0.46 s). The requests at the caret
  classify the file's identifiers once, not up to seven times (rename at
  20,000 lines: 166 to 63 ms, highlight 98 to 40 ms). The lexer
  allocates a quarter of what it did (37 to 20 ms at 20,000 lines). A
  keystroke that changes nothing other open documents read from the
  file, as most do, no longer has them worked out again, and a save of
  unchanged text sends the last findings rather than checking again. A rename
  lexes the text of a `?name?` marker once, where it lexed it each time
  it asked about the file, which it does several times (renames in a
  script that brings in SQL-heavy ones: median 30 to 15 ms). Rename
  keeps each file's occurrences for the rest of the request, and reads a
  string's `+` chain once: prepare-rename in a script a large one
  includes went from 107 to 28 ms. The index records the variables each
  script names outside its procedures, which rename asks of every script
  an `:INCLUDE` joins: a rename in a script that includes 20 SQL-heavy
  ones took 240 ms and takes 1 ms, and with 400, 480 ms and 3 to 14 ms. With
  300 documents open, a rename whose runs reach many scripts took 400 ms
  and takes 30.
- **A format setting outside its documented range is ignored and named**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md),
  A36; [feature.cli_contract](catalog/features/cli_contract.md), A18), as
  a negative one was: `indentSize` 1 to 8, `maxLineLength` 0 to 200,
  `blankLinesBetweenProcs` 0 to 3, and the same for the SQL settings and
  `inlayHints.minParameterCount` (1 to 20). `indentSize: 0` in space mode
  flattened every block. `--indent-size` and `--max-line-length` exit 2
  outside the same ranges. A negative `maxBlockDepth`,
  `maxProcedureCodeLines`, `maxScriptCodeLines`, `maxScriptProcedures`,
  `maxScriptBytes` or `format.maxConsecutiveBlankLines` is refused and
  named too; it turned its check off without a word.
- **Completion in the SQL of a data source offers its parameters and no
  SSL** ([feature.completion](catalog/features/completion.md), A25, A26).
  In the SQL of a SQL data source the full SSL list was offered: keywords,
  functions, snippets. Now nothing is, and after `@` the parameters the
  header's `:PARAMETERS` declares are, each written over what is typed of
  the name. `@` is not a trigger character: the items come with Ctrl+Space
  and while the name is typed. The header, a header statement being typed
  above the SQL, and a data source written in SSL complete as before. No
  SQL words, tables or columns are offered.
- **Ctrl+Space after the colon of an unknown receiver offers nothing**
  ([feature.completion](catalog/features/completion.md), A24). Directly
  after `oOther:` the full list came up, with `Me:Method()` items in a
  class method, and one letter later nothing did. Nothing in that list can
  follow the colon, so the answer is now no items in both places; the same
  holds for `Me:` and `Base:` when no member is known. A known receiver
  lists its members as before.
- **A name in brackets is a call's target, as a name in quotes is**
  ([feature.cross_file_resolution](catalog/features/cross_file_resolution.md),
  A30; [feature.call_graph](catalog/features/call_graph.md), A23;
  [feature.inlay_hints](catalog/features/inlay_hints.md), A15).
  `DoProc([AddUp], {1, 2})`, `ExecFunction([Orders.Helpers.Total])`,
  `RunDS([Orders.GetOrders])` and `CreateUdObject([Rules.DueRule])` were
  skipped as "not legal dispatch syntax". The three kinds of string are one
  kind of value, and the SSL runner of the sibling project calls each of
  them. Definition and hover now follow such a target, references list it,
  rename edits it and keeps the brackets, the call graph draws it, its
  procedure's parameters are hinted, and `execfunction_class_target` reports
  it. `:INCLUDE` is read as before.

### Fixed
- **Formatting keeps a number's exponent and a label's name as written**
  ([feature.formatting](catalog/features/formatting.md), A3). `1e-6`
  became `1e - 6`, which the SSL runner cannot read as a number, and the
  `scientific_notation` error went with it; a wrapped line could be cut
  at the sign too. `:LABEL  SKIP;` became `:LABEL SKIP;`, and a
  `Branch("LABEL  SKIP")` that jumped to it no longer compiled: Branch()
  matches the label text exactly.
- **SQL markers are read as the compiler reads them**
  ([feature.rename](catalog/features/rename.md)): over the statement's
  whole `+` chain, quoted values passed over whole and a marker running to
  the next `?`, trimmed and read (`? aR[nI, 1] ?` reads `aR` and `nI`).
  Only `SQLExecute` reads them: the positional `?` of SQL that `RunSQL`
  or `LSearch` runs are no longer renamed (`a=?,STATUS=?`). A `?` in a quoted value
  (`'a?b'`) or a quote in a marker (`?IIf(n > 1, 'a', 'b')?`) hid a real
  marker from references and rename, and so did a marker split across
  joined strings (`"select ?nA" + "? as x"`). A name split across them, or
  built from text that is not a literal, refuses the rename, and so does
  a marker whose quotes such text may pair otherwise; `Chr(39)` joined in
  is a quote. A `?name?` inside a quoted value is text where the SQL is the
  call's whole argument: `named_sql_param_unsupported` no longer reports
  it, and rename no longer edits it. Where text joined at run time may
  pair the quotes otherwise, rename refuses such a name. SQL built from
  two strings and passed straight to a built-in is no longer taken for a
  string returned elsewhere.
- **Rename follows a `:BEGININLINECODE` body fetched from another script
  in the same run**, by ExecFunction, an object or RunDS, either way, and
  refuses to edit it. A GetInlineCode list and every word of the body it
  fills in are renamed together, words in strings and comments included,
  or the rename is refused: the list was renamed without a body outside
  the variable's scope or in another file. A new name that is a word of
  a body fetched with the old name in its list is refused, and the list
  is read as the runner replaces it, case kept. A script that registers
  its own body of the name before it fetches it, with no call between,
  fetches its own, and no longer refuses a rename in another script's
  body.
- **A comment in an SSL data source's last default is read as the
  builder writes it** ([diag.datasource_default_required](catalog/diagnostics/datasource_default_required.md)):
  `:PARAMETERS nA := /* a;b */ 3;` and the like, which fail when the data
  source runs, are flagged; the `:DEFAULT` line is parsed whole.
- **A SQL data source's directive whose value ends in a dotted name gets
  `missing_semicolon` with no `;`** ([diag.missing_semicolon](catalog/diagnostics/missing_semicolon.md)):
  `:TABLENAME := dbo.T` before the SQL was passed over, and the data
  source failed when it ran.
- **The methods a property handler calls are every object's**
  ([diag.unknown_procedure](catalog/diagnostics/unknown_procedure.md)):
  `Me:_CallBuiltinSetProperty`, `_CallBuiltinGetProperty`,
  `_CallBuiltinIsProperty`, `Invoke` and `GetDynamicFieldNames` were
  errors in a class that compiles.
- **A code block's parameter is its own variable to
  `zero_based_array_index`** ([diag.zero_based_array_index](catalog/diagnostics/zero_based_array_index.md)):
  `{|aB| aB[0]}` is an error where the script's `aB` held a member call's
  value.
- **`.NOT.` on a signed number before a comparison is an error**
  ([diag.parenthesize_negated_comparison](catalog/diagnostics/parenthesize_negated_comparison.md)),
  as on an unsigned one: `.NOT. -1 < 2` raises.
- **Formatting leaves a comment in an SSL data source's `:PARAMETERS`
  list where it stands** ([feature.formatting](catalog/features/formatting.md)).
  `Min(10, /* rows per page; 25),` with a parameter on the next line had
  its comment moved to the end of the line, where its `;` cut the list
  the builder reads, and the data source no longer ran. Such a comment,
  with code after it on its line, is set off by one space.
- **A `?...?` span in SQL whose use is not seen is a marker only where it
  parses as an SSL expression** ([feature.rename](catalog/features/rename.md)):
  SQL words between two positional `?` and the words of a message in a
  `:REGION` body were taken for markers, and some renames were refused.
  Where the use is not seen, a span that is not a plain name, element or
  member (`(y/n)` in "Overwrite? (y/n)?") refuses the rename rather than
  have it edited. A span SqlParamsSsl takes for a constant (`?'a' + nA?`,
  `?NaN?`) reads no name, and `NaN` and `Infinity` are not given to a
  name that is all of a marker, or all of it but a sign (`?-nA?`). Where
  a marker's quotes come from is followed through the file, around loops
  and in any order: from literals, `Chr(39)`, other variables, array
  elements, calls whose text is not seen here, and built-ins given a
  quote (StrTran). A marker that may stand in a quoted value refuses the
  rename. The scripts named in a `?...?` span that is a call, which
  SQLExecute runs, are among those a file runs.
- **A SQL data source's last directive with an empty or unfinished value
  and no `;` is reported** ([diag.missing_semicolon](catalog/diagnostics/missing_semicolon.md)):
  `:TABLENAME :=` above the SQL took the SQL as its value, and nothing
  was said; the builder sends it to the database.
- **Fixes from the fifty-third pass**:
  - rename follows a constructor whose class is named in more than one
    string, held, or written in a code block or code text, as it follows
    a script;
  - a variable is not renamed from, or to, a name a workspace script
    reads without declaring it, when code that sees the variable runs a
    script by a name the file gives in a way rename does not fold
    (`AAdd(t, "App.Lib.Get")`, SetByName, a field), or runs code that
    calls a method or is built to run a script;
  - the quote flow reads calls inside `?...?` spans and arrays in
    brackets;
  - a procedure rename counts, in its warning, calls by a held or built
    name it leaves;
  - LimsType's code is read for the calls it makes;
  - a refusal names the same procedure each time;
  - folding a held target stops at 256 characters and 64 targets (a
    file that doubled its text took 2 GB, and 100 values by 100
    additions 0.8 s a request).
- **Fixes from the fifty-second pass**:
  - on the line after a value, a keyword is read as a member where what
    follows it can only go on from one (`x := o` then `:Default;`,
    `:Return;` or `:Default (21);`), as the SSL runner reads it, and the
    formatter keeps the statement whole; the formatter's own rereading
    of such members is gone;
  - in a `:FOR` head `:TO` and then `:STEP` are keywords wherever they
    are due, glued or not (`:TO nMax:STEP 2` runs): step_spacing reports
    the missing space, not a parse error;
  - an assignment in a subscript (`a[y := 1]`) is accepted, and a member
    of a literal or an operation in brackets (`(NIL):Name`,
    `(1 + 2):Name`) is reported, since it does not compile;
  - a comment between an inline-code name and its `;` is reported; a
    label in an inline-code body is no Branch() target, and a `[...]`
    Branch() target is reported as computed;
  - rename refuses beside a variable that code of another script may
    set: a dotted DoProc, a constructor, any method, ExecInternal, a code
    string that calls, a block passed in, and those calls inside a code
    block;
  - a held dispatch target is followed when the file adds to it, keeps
    it in an element, changes its case or trims it, or passes it through
    other variables; one that begins with text from outside the file is
    not followed;
  - a `?` that comes from another piece, or from text the literal is
    joined to where it runs, opens or closes a marker, so `s + "nA? as
    x"` and IIf branches that both open one refuse the rename;
  - an array handed back through code text (`ExecUdf("a")`) or a list's
    element (`{a}[1]`) is followed;
  - rename beside deeply nested calls is linear: IIf, DoProc and
    StrTran 320 deep took 1 to 3 s and take under 20 ms;
  - prepare-rename gives the reason rename gives;
- **Fixes from the fifty-first pass**:
  - rename no longer stalls on calls nested in calls: 22 IIfs took 23 s
    and now take under a millisecond, and DoProc, ExecFunction and a
    procedure's own calls read each argument once;
  - rename refuses beside a variable another script may set: one
    ExecFunction, RunDS or a CreateUdObject object's method runs, one
    CreateLocal or CreatePublic gives text, or one the file never
    declares or assigns;
  - rename follows an array through IIf, Eval, DoProc and GetByName,
    and refuses where StrTran, Replace, Left or SubStr may make a whole
    `?name?` of a literal, or a subscript or a built-in leaves a `?` that
    another piece closes;
  - after a value, `:LabelText` and any `:Label...` not in capitals are
    members on the next line too, and `o :Default` or `o :Error + 1` on
    the value's line: formatting no longer cuts the statement, and no
    finding is made; `o:LABELID` in capitals is reported;
  - a region or inline-code head the compiler makes no block of is
    reported: a name with `.`, `-`, `$` or a non-ASCII letter, a second
    word, or an empty quoted inline-code name;
  - an `:ENDINLINECODE` inside an inline-code body is body text: no
    rule takes it for the block's end, and no fix or format edits it;
  - an assignment to what is no variable, member or element is
    reported (`1 := 2`, `Len(x) := 2`, `:IF a == 1 .AND. b := 2`);
  - `NIL:Name` is an error, since it does not compile;
  - `a[0.0]`, `a[00]`, `a[-0]` and `a[(0)]` are reported as index 0;
  - a Branch() target must match its label's spacing exactly;
  - rename reads deeply nested brackets in time near their length:
    3,000 nested IIfs took 10 s, and `1 * (1 * (…))` doubled its time
    with each level;
  - a comment after a quoted inline-code name is reported where it
    stands;
- **Fixes from the fiftieth pass**:
  - rename reads a SQL marker in joined strings inside brackets, a `?`
    a built-in gives from its literal, and names Left, SubStr or
    StrTran make, refusing where they hold the old or new name;
  - the quote flow follows procedures an :INCLUDE brings in, `:TO` and
    `:STEP`, DoProc or ExecFunction by a built or held name, arrays
    given to block or procedure parameters or AAdd, LCase and LimsType
    code, part of a literal, and decoders;
  - an IIf whose branches pair their quotes, and Upper of a literal, no
    longer refuse a rename, and a marker built from a variable says so;
  - a statement that reads thousands of variables is read again once
    (4.5 s to under 0.1 s at 3,000);
  - in a flat layout, a call to a script no file is named for is left
    and said, as in the canonical one;
  - `o :Region`, `o :Procedure` and `o :Class` after a value on its line
    are members, in any case: formatting no longer cuts the statement,
    and no block is reported;
  - a region or inline-code name spelled NIL is a name;
  - a comment anywhere in an inline-code head is reported (no inline code
    is made), and the text after it is left as written;
- **Fixes from the forty-ninth pass**:
  - formatting keeps a dotted name in a one-line code block whole;
  - a directive whose `;` an earlier directive takes is reported as
    left in the SQL;
  - `o :Label`, a member, is no longer formatted or fixed into a label;
  - a dotted name split in a declaration list gets no colon fix;
  - one Fix All mends `b AND.o.p` and `b OR.o.r.s`;
  - a label spelled like NIL or a built-in hovers and highlights as a
    label;
  - a comment that takes an inline-code head's `;` is reported, and the
    text after it is no longer formatted as code;
  - rename follows a quote given to SQL text through a call after
    `:RETURN` or `:IF`, ExecFunction or `Me:` calling a procedure of the
    file, a block kept in a variable, an array changed through another
    variable, SetByName, ExecUdf, an included script's variables and text
    read from the database, and refuses where it may stand;
  - `-=` joins SQL text, and a marker formed across the spaces `-` drops
    is seen;
  - names in strings of strings of a `?...?` span are renamed, and a span
    that builds a name refuses;
  - a call to a script no category has is not renamed;
  - a quote travelling back up thousands of chained statements is read
    in linear time (3.2 s to 72 ms at 4,000).
- **More fixes from the forty-eighth pass**:
  - a range format keeps the line of `:ENDREGION` or `:ENDINLINECODE`
    under a head indented past its level;
  - no fix edits an inline-code body on its head's or closer's line;
  - formatting keeps the space before a label's line break;
  - `:REGION R1 /* c */ ;` is no longer given a second `;`, and the
    comment that took the head's `;` is the finding;
  - a procedure named NIL is hovered and renamed as a procedure;
  - a directive left after the SQL is one finding, `: DSN` included;
  - `.AND` before `++`, `--` or a comment gets the closing-dot message;
  - `:CLASS A .B;` and like heads are reported.
- **Fixes from the forty-eighth pass**:
  - rename follows a quote given to an element or member, by a
    `:DEFAULT`, a data source default, AAdd or a code block, or held by
    a procedure parameter the text is passed to;
  - rename edits a name in a SQLExecute span's string
    (`?IIf(IsDefined('nA'), 1, 0)?`) with the variable;
  - SQL joined with `-` is read as joined;
  - each procedure's variables are its own in the quote flow, so a quote
    in one no longer refuses renames in another;
  - the quote flow re-reads only what a change reaches: a rename on 4,000
    chained statements fell from 14 s to under 0.5 s;
  - `?+nA?` renamed to Infinity, and `?-nA?` to NaN, are allowed, as the
    runner reads them as the variable.
- **Fixes from the forty-seventh pass**:
  - a procedure named NIL is a procedure;
  - an `:INVARIANTDATECOLUMNS` after the SQL is read for quoted names, and
    a `?name?` on a directive's line is no marker of the SQL;
  - `b .AND-1` gets the closing-dot message, not a colon fix that hid it;
  - `o:q.r` gets the colon fix, so Fix All mends it in one pass;
  - formatting keeps an empty inline-code body empty when the block's
    name is on its own line.
- **A member named NIL is a name** ([diag.unexpected_token](catalog/diagnostics/unexpected_token.md)):
  `o:NIL := 1` no longer gets "Unexpected ':'".
- **A GetInlineCode list is renamed with this file's body only where the
  fetch is surely of that body** ([feature.rename](catalog/features/rename.md)):
  with a call that may run code, a property read or set (property
  handlers run code), or a `:LABEL` in a file that calls Branch() between
  the body and the fetch, a script it runs may register the body fetched,
  and the rename is refused. A built-in that runs no code does not stand
  in the way, and a call runs after its arguments
  (`SQLExecute(GetInlineCode("B", {"nA"}))`).
- **Highlight and references from a `?name?` marker are faster**: the
  token under the cursor is read alone, not the whole file first (74 ms
  to 8.5 ms on 8,000 markers).
- **Format Selection keeps a `:LABEL` whose text goes on to the next
  line** ([feature.formatting](catalog/features/formatting.md)), as Format
  Document does; it wrote `:LABEL A;`, which no longer compiled.
- **A block keyword in an inline-code body no longer hides an :INCLUDE
  after it** ([diag.duplicate_procedure](catalog/diagnostics/duplicate_procedure.md)).
- **`zero_based_array_index` in a code block is info on a .NET-derived
  variable** ([diag.zero_based_array_index](catalog/diagnostics/zero_based_array_index.md)),
  as the same access outside a block is; it was an error.
- **`:CLASS T.Kid;` is no `dot_property_access`.**
- **Suppress after `:ENDINLINECODE;` suppresses for the file** rather
  than write into the inline-code body; a finding on a line that begins
  inside a multi-line string or comment gets the file form too.
- **`:DEFAULT` takes several pairs**
  ([diag.unexpected_token](catalog/diagnostics/unexpected_token.md),
  [diag.default_on_declare_line](catalog/diagnostics/default_on_declare_line.md)).
  `:DEFAULT nA, 1, nB, 2;` was an error, and the runner gives {1, 2}.
  Every name in it is now checked.
- **A code block may open with a line break or a comment before its
  bars** ([diag.invalid_operator_sequence](catalog/diagnostics/invalid_operator_sequence.md)):
  `AScan(a, {` with `|n| n == 1})` on the next line got two errors.
- **`DoProc(("Helper"), a)` is reported**
  ([diag.doproc_args_not_array_literal](catalog/diagnostics/doproc_args_not_array_literal.md))
  as `DoProc("Helper", a)` is: parentheses change nothing.
- **Rename follows how scripts run each other**
  ([feature.rename](catalog/features/rename.md)): through `DoProc` and
  `ExecFunction` of another script, `RunDS`, objects and parent classes,
  at any depth, and within the file through two-part targets and blocks
  passed down or returned. A method called on an object passed in is
  followed to the classes that have it, and a `:DECLARE` that has not run
  yet binds no read; a call that comes back into the file, and a code
  block passed in from where the name is free, are followed too. A
  rename that would leave a read without its
  variable is refused, saying why. One that reaches many scripts takes
  35 ms on 3,000 files, not 690.
- **`.T.`, `.F.` and `NIL` are values, not keywords, to formatting and
  the checks**: formatting no longer cuts `:RETURN ⏎ .F.;` to `:RETURN;`
  ([feature.formatting](catalog/features/formatting.md)), a misspelled
  `:DEFAULT` target after `.F.` is reported
  ([diag.default_on_declare_line](catalog/diagnostics/default_on_declare_line.md)),
  and `:DECLARE x := .T.;` has one error, not two.
- **A statement that starts with a number, a string, `{` or a value is
  checked** ([diag.unexpected_token](catalog/diagnostics/unexpected_token.md),
  [diag.comment_text_after_terminator](catalog/diagnostics/comment_text_after_terminator.md)):
  `/* Returns the row count; 0 when the table is empty;` was silent.
- **`execfunction_class_target` names no class reached only by a method's
  name** ([diag.execfunction_class_target](catalog/diagnostics/execfunction_class_target.md)):
  `ExecFunction("Lab.Util.Spin")` got the error when `Lab.Util` was
  outside the workspace and a class had a `Spin`.
- **A dispatch target reaches a procedure of a script the named script
  includes** ([feature.cross_file_resolution](catalog/features/cross_file_resolution.md)),
  and renaming it edits the call.
- **The built-in class fixes write only forms that compile**:
  `CreateUdObject("SSLExpando")` becomes `CreateUdObject()`, and `Class{…}`
  is written only with a constructor the class has; the message says
  why CreateUdObject fails.
- **A comment in an SSL data source's default is reported** where the
  `:DEFAULT` line the builder writes for it no longer reads.
- **The keyword case fix leaves a data source helper's `:parameters`**
  where in capitals the builder would take it.
- **Rename refuses a name a caller of a free read has of its own**: a
  script's variable renamed to a name a procedure declares, while that
  procedure calls one that reads the variable, would have the read find
  the procedure's own; and the other way round, a procedure's own
  variable renamed to a name a procedure it calls reads.
- **References answer nothing on a word of an `:INCLUDE` path.**
- **Rename refuses more renames that would change what a code block or
  `?name?` string reads**: one passed to another script or returned to
  the script's code, a script variable taking a name a script it runs
  reads, and a new name a lookup by a built name may find.
- **A closed file whose lines end in CR alone is read in the lines the
  client counts.**
- **Rename refuses a read before its :DECLARE that another script may
  reach**, through the script or through procedures of its file, and a
  variable taking the name of a block passed down to or returned up to
  its procedure.
- **New `builder_directive_left_in_sql` error**: a SQL data source's
  `:DSN`, `:TABLENAME` or `:NULLASBLANK` whose value is not one word, a
  directive with no `:=`, and a second directive of a name, before the
  SQL or after it, go to the database with the SQL; a directive after
  the SQL no longer reads the file as SSL. An SSL data source's
  `:PARAMETERS` item that is not a name and one expression (a comma
  missing) is flagged; `nullasblank_value` says what the
  builder makes of a word. A code block with no closing `|` is reported;
  a `1e2` statement after a comment is left to `scientific_notation`.
- **A one-part `ExecFunction("Name")` names a script**, as the runtime
  reads it, never a procedure: definition, hover, references,
  highlighting, the call graph, inlay hints, completion and rename no
  longer take it for the procedure `Name`, and rename leaves it as
  written. Rename follows it to the script of that name, as a script run
  from here, written as one string or several (`("Helper")`, `"Help" +
  "er"`), and no longer counts such a target as a call left.
- **Rename follows a code block or `?name?` string between scripts**
  ([feature.rename](catalog/features/rename.md)): one returned up to the
  script that runs this one, passed down into a script's own code, or
  crossing `:INCLUDE` reads the variable of its name where it runs, and a
  rename of that variable on either side is refused. Such renames were
  accepted and broke the code (the SSL runner: 200 before, "Variable
  [nZ] is undefined!" after).
- **Formatting leaves a method's string as written**
  ([fmt.sql_in_strings](catalog/formatting/sql_in_strings.md)): a string
  passed to an object's method named like a SQL function
  (`oLog:SQLExecute("select …")`, `o:LSearch(…)`) was laid out as a
  query, which changed what the method was given. A variable that a name
  built from pieces may read (`GetByName("s" + "SQL")`) keeps its string.
- **Class rules read an inline-code body as text**: a `:PROCEDURE`, an
  `:INHERIT` or a `:CLASS` written in one no longer counts as a method, a
  parent or a second class, and `:PROCEDURE B.X` declares no method `B`.
  `unknown_method` and `base_requires_inherit` now report what the SSL
  runner refuses there, and `one_class_per_file` no longer reports a class
  the runner builds. `Me:B.X()` calling such a method is no longer a
  `dot_property_access` error.
- **A member chain may continue after a comment line**
  ([diag.unexpected_token](catalog/diagnostics/unexpected_token.md)):
  `oReq`, then `/* read the body;`, then `:body;` is one statement, as
  the runner reads it.
- **The outline and the syntax tree name a dotted procedure whole**: for
  `:PROCEDURE A.B` the outline selected `:PR` and the tree named `A`.
- **Rename refuses a new name a passed-in block reads**
  ([feature.rename](catalog/features/rename.md)) when the block may come
  from a file that reaches this one: through `:INCLUDE`, a script run, a
  script between, or an inherited method; a code block's own parameter
  of the new name counts too. Each rename was accepted and changed what
  the block read (the SSL runner: 7 before, 2 after).
- **Prepare-rename refuses what rename refuses whatever the new name**
  ([feature.rename](catalog/features/rename.md)): a name a `?name?`
  placeholder or a code block reads where it runs was offered for rename,
  then refused.
- **Rename follows text another script runs**
  ([feature.rename](catalog/features/rename.md)): where `ExecUdf`,
  `GetByName` or `LCase` runs text handed in by a caller, returned by a
  script run from here, or handed to a procedure an `:INCLUDE` brings
  in, a rename to a name that text may hold is refused. Each was
  accepted and changed what the code did.
- **No fix edits an inline-code body**
  ([feature.code_actions](catalog/features/code_actions.md)): the keyword
  fix and Fix All made a data source's inline `:parameters` upper case,
  which the builder then took for the data source's own.
- **A number with a unary plus is a number** to `non_logical_condition`,
  `step_zero_literal` and `mixed_type_operator`: `:IF +2;`,
  `:STEP +0` and `"a" + +1` are now reported, as the runner refuses or
  loops on them.
- **After a member written with a dot**, a bare `AND` or `OR` is reported
  and the bracket after it is a string
  ([diag.bare_logical_operator](catalog/diagnostics/bare_logical_operator.md)):
  `o.p AND [x AND y]` read the string as code, and Fix All rewrote it. A
  dotted chain continued on the next line (`o.p` then `.q`) is fixed by
  one Fix All, and `b .AND b` is reported as the operator missing its
  closing dot, no longer as property access with a fix that wrote
  `:AND`.
- **A statement before the first `:CASE` is an error**
  ([diag.unexpected_token](catalog/diagnostics/unexpected_token.md)): the
  compiler takes only a clause after `:BEGINCASE;`, comments and regions
  aside, and the file had no finding.
- **Rename keeps scripts joined by :INCLUDE apart correctly**: a read
  before a late or branched `:DECLARE` in an included procedure, a
  `:PUBLIC` read before it is declared or declared in a script run from
  here, and a code block reaching a script through one joined to its
  runner now stop a rename that broke the code. A block is no longer a
  reason to refuse where no joined script has the name, or where nothing
  that sees the variable runs a block or SQL text it is handed, the
  script that runs this one included. A `:PUBLIC` is no longer renamed
  alone, to or from a name, where another script run in the same run
  names it, or may build it, and a variable no longer takes a name a
  script it runs declares `:PUBLIC`. A block given to `ArrayCalc` or
  `SortArray`, one an included procedure runs, or one kept in a
  `:PUBLIC`, counts as run there; a literal given to such a built-in no
  longer does. A rename where many scripts pass blocks walks what they
  run once, not once for each. Each rename now works out what the
  workspace's classes hold, and each class's ancestors, once, not once
  for each script it asks about: one with 300 classes in chains of 100
  took 2.6 s and takes 57 ms. A word of a `:BEGININLINECODE` body that
  `GetInlineCode` may return as text is no longer renamed. The index
  reads each file's strings, and which names it declares `:PUBLIC`,
  once, so a rename no longer lexes the files around it again.
- **SSL data sources with notes in the header are read as SSL**: a `--`
  note, or a `/* note;` comment above a later `*/`, no longer makes the
  file SQL and hides its mistakes. A quote inside a quoted
  `:INVARIANTDATECOLUMNS` name is an error, as it breaks the data source.
  A SQL data source's directive value above `:PARAMETERS`
  (`:TABLENAME := dbo.T;`) no longer draws SSL rules: it is SQL text the
  builder takes out.
- **The `:ENDFOR` fix only where a `:FOR` is open**: under a `:WHILE`, or
  with no block open, the fix to `:NEXT`, and Fix All with it, made a new
  error; it is no longer offered there.
- **Formatting keeps a member named like `:Default`**: `o` then
  `:Default(21)` on the next line, or `:Include(…)`, `:Declare(…)` and
  `:Next[1]`, is one statement, no longer cut into `o;` and a keyword.
- **Names with a dot in them are names**: a variable declared as
  `s.Target` or `a.b` is one name to every rule, so `ExecFunction(s.Target)`,
  `V.W:Foo` and a comment before `o.a := 5;` no longer draw false
  findings, and `a.b[0]` or `:STEP 0` on such a loop variable is reported.
  The Suppress fix's own comment no longer draws an error, and
  `invalid_limstypeex_comparison` judges only a side that is the call or
  the literal alone. A misspelt directive before `:PARAMETERS` keeps a
  SQL data source SQL.
- **More mistakes the compiler refuses are reported**: a second `:ELSE`
  in one `:IF`
  ([diag.stray_block_keyword](catalog/diagnostics/stray_block_keyword.md));
  a number with several signs in a condition (`:IF -+1;`); a unary plus
  beside a string in arithmetic (`"a" - +1`); and a single-quoted
  `:INVARIANTDATECOLUMNS` name, now an error, as it breaks the data
  source.
- **Fewer false findings**: a builder directive's value (`:TABLENAME :=
  Base;`) is no longer `base_standalone` or `me_outside_class`. The
  operator fix is no longer offered after a bare run of dots, where it
  wrote a second one.
- **datasource_default_required no longer says a data source fails** for
  a `:PARAMETERS` in a `:REGION` body: it fails only when the data
  source's own list has an inline default.
- **Unary plus is a sign**
  ([diag.unexpected_token](catalog/diagnostics/unexpected_token.md)), as
  the compiler reads it: `x := +5;` is no longer an error, and a
  variable after it is no longer taken for something else, so rename
  from `+nK` leaves a member `o:nK` alone.
- **A SQL string whose last line is a `--` comment keeps its closing
  quote on that line** when more text is joined after it: a line break
  there ended the comment and ran the joined SQL.
- **A dotted :PROCEDURE name is read whole**, as the compiler reads it:
  no dot_property_access on it, and an included one clashes only with
  the same dotted name. An SSL data source default `1e2` gets only
  scientific_notation, and a helper procedure's lower-case `:parameters`
  is no longer the data source's.
- **Rename of a script variable a procedure of it reads** is accepted
  when the script declares the name before it calls the procedure, though
  another script runs it; member calls on a class that includes the
  procedure's script are named among the calls left.
- **Rename edits a 1-part call in a script that includes the
  procedure's**: `DoProc("Total")` in an includer, at any level, is
  renamed with `Total`, and one it cannot be sure of is named in the
  warning. Prepare rename refuses a string that names a script, and a
  new name that is not one is refused with the reason.
- **Directives after the SQL are read as the builder reads them**: a
  directive in a SQL comment or string is no finding, one with no `;` or
  not in capitals is, also in a file with no header, whose directive `;`
  is no longer called misplaced.
- **Rename follows code that runs where it is run**: calls in code
  blocks, inline-code bodies, and regions or strings run with ExecUdf
  count for every procedure; a parent's method may not take a child's
  method name; hover reads a keyword-named variable in a code block, and
  in its parameter list, as the variable. A call such as
  `"Reports.Top.Limit"` whose script includes the procedure from another
  category is renamed with it. A procedure's parameter or local, and a
  code block's own parameter, may take a name another script uses.
- **A region closes where the compiler closes it**: at the first
  `:ENDREGION` that `;` follows, wherever it stands; formatting keeps a
  region opened and closed on one line whole.
- **Suppressing a finding in a data source's parameter list** gives the
  form for the whole file whatever the first default is.
- **Clause-order and :EXITCASE rules** no longer judge a clause by a
  block left open in an earlier procedure; a dotted procedure name is
  read whole.
- **Two fixes keep what they should**: the bare-NOT fix keeps a comment
  before its comparison, and the operator fix on `o.p.AND.b` gives
  `o:p .AND. b`.
- **Fewer untrue findings**: four methods every object has, a :RETURN
  after a :TRY left open in another procedure, a comparison that starts
  with an exponent number, and a :PARAMETERS after a SQL data source's
  body.
- **Formatting a data source leaves a helper's `:parameters` as written**
  where in capitals the builder would take it and fail.
- **More of an SSL data source's `:PARAMETERS` is read as the builder
  reads it**: a quote in a comment that pairs with a string's, a comment
  in a name, and a bracket string holding a quote.
- **Hover answers on a `?name?` placeholder in a :REGION body.**
- **Dispatch completion labels an included procedure with its own
  script**, and counts only the procedures a dispatch reaches.
- **An SSL data source's parameters are read as the builder reads them**:
  from the file's text, with comments, quotes and :REGION bodies as the
  builder sees them, in place of several partial readings that each
  missed a case. A lowercase `:parameters` with no inline default is no
  longer flagged: it runs.
- **References leave out a header whose name is on the next line**, when
  the declaration is not asked for.
- **Dispatch completion offers a script's included procedures**, which a
  target reaches, and counts them, as hover does.
- **A dot glued to a keyword is reported and kept**: `:IF.NOT.b`,
  `:RETURN.T.` and `:RETURN.5` fail in SSL, and formatting no longer
  spaces them into code that runs.
- **A declared name with a dot is a name**: `:DECLARE x.y;` and its uses
  are not reported as property access, and the colon fix is not offered
  where nothing has the name before the dot.
- **Rename refuses more names a script may look up**: a name built from
  a string and a computed part, a name a script this one runs is handed
  in a string, and a `:PUBLIC` declared in a procedure or a name never
  declared that a script it runs reads. A target one string a call works
  on counts among the calls left.
- **Many open documents no longer slow every request**: rename with 300
  open went from 1.4 s to 0.37 s, and checking the open documents again
  after a change lets requests in between documents.
- **Rename answers faster**: the scripts that may run a file are picked
  with a cheap look at each before any is resolved, and a class's
  ancestry is worked out once a request (median 3 ms, p99 16 ms over 2,998
  renames in a 6,000-file workspace, from 7 ms and 18 ms).
- **A compact label's text is no expression to the rules**, a bare AND
  after `.T.`, `NIL` or `n++` is fixed like any other, and a procedure's
  own variable is no longer taken for the script's .NET one.
- **Rename reads `LCase`'s code strings, refuses names text built for
  `ExecUdf` may hold, and counts calls whose target is several strings
  among those it leaves**; signature help stops at the end of a statement.
- **Rename edits a variable named in a string a built-in reads it by**
  (`IsDefined("nK")`, `ExecUdf("nK * 2")`), and follows methods called on
  any value and targets made of several strings
  ([feature.rename](catalog/features/rename.md)).
- **A middle clause inside a closed inner block is reported**, and so is
  a comma in a comment of a data source's `:PARAMETERS`; an empty `:TRY`
  is reported once, and an empty statement no longer moves the
  `:INHERIT` and `:INCLUDE` placement rules.
- **A nested `:PROCEDURE` and a clause after `:OTHERWISE` are reported**
  ([diag.stray_block_keyword](catalog/diagnostics/stray_block_keyword.md)),
  and so is a comma in a comment that cuts a data source's last default;
  formatting keeps a mashed label's text as written.
- **Rename follows method calls in code blocks, `ExecInternal`, and `Me:`
  and `Base:` through scripts classes include**
  ([feature.rename](catalog/features/rename.md)); a name spelled like a
  keyword without its colon is a name to hover and rename.
- **`{ || 1}` with a blank before the pipe, and a statement starting with
  a comma, are reported**; an empty statement no longer makes the next
  procedure's `:PARAMETERS` an error; the fix for `NOT.b` writes `.NOT. b`.
- **Rename follows a parent's `Me:` call to a child's override, and a
  code block or `?name?` string kept in a variable**
  ([feature.rename](catalog/features/rename.md)); hover and definition
  answer nothing on a label or block name.
- **Rename follows `:INCLUDE` in the scripts it reaches**
  ([feature.rename](catalog/features/rename.md)), waits for the
  workspace for every name, and refuses for a reader open and not saved;
  a block given to `Eval` no longer stops it.
- **Only an `:INCLUDE` outside every procedure, block and inline-code
  body joins a script**, as the SSL runner reads it, and an SSL data
  source's includes count for `duplicate_procedure`.
- **A target naming a category the workspace lacks gives no error**
  (`duplicate_procedure`, `execfunction_class_target`), and an included
  inline-code body's `:PROCEDURE` is no duplicate.
- **A procedure that an `:INCLUDE`d script also defines is reported**
  ([diag.duplicate_procedure](catalog/diagnostics/duplicate_procedure.md)):
  the joined script does not compile.
- **A bare `NOT` before a sign is reported**
  ([diag.bare_logical_operator](catalog/diagnostics/bare_logical_operator.md)):
  `:IF NOT -nDelta > 0;` was silent.
- **Formatting keeps `nil` in a label's text as written**
  ([feature.formatting](catalog/features/formatting.md)); uppercased, the
  `Branch()` to it no longer compiled.
- **A keyword and its operand on the next line are one statement**
  ([feature.syntax_tree](catalog/features/syntax_tree.md)), and a
  statement starting with `NIL` has no keyword.
- **A class file whose `:CLASS` follows a `:REGION` is a class**
  ([feature.cross_file_resolution](catalog/features/cross_file_resolution.md)):
  `:INHERIT`, methods and `Me:` completion did not reach it.
- **A comment that cuts a data source's `:PARAMETERS` where `RunDS`
  fails is reported**, in SQL data sources wherever it stands, and a
  `:PARAMETERS` in a region above the data source's own
  ([diag.datasource_default_required](catalog/diagnostics/datasource_default_required.md)).
- **Formatting keeps a comment before a `:REGION`'s `;` where it is**
  ([feature.formatting](catalog/features/formatting.md)): moved, it became
  the region's text.
- **`aRows[0]` is an error again when another procedure's `aRows` held a
  .NET value**, and `a[-1.5]` is reported
  ([diag.zero_based_array_index](catalog/diagnostics/zero_based_array_index.md)).
- **The fix for a bare `NOT` before a comparison writes `.NOT. (a == b)`**
  ([diag.bare_logical_operator](catalog/diagnostics/bare_logical_operator.md)).
- **No completion list on the name a header declares**
  ([feature.completion](catalog/features/completion.md)).
- **An open script that calls itself many times is checked in time**: 2,400
  calls took 6 s a keystroke, now 0.15 s.
- **A `[...]` after a bare `AND`, `OR` or `NOT` is a bracket string**
  ([diag.bare_logical_operator](catalog/diagnostics/bare_logical_operator.md)):
  its words were reported, and Fix All and formatting changed the string.
- **The name of a `:LABEL`, `:REGION` or `:BEGININLINECODE` is no
  expression** ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md)):
  `:LABEL SKIP AND EXIT;` and `:REGION Me;` got errors, and a fix made a
  label that does not compile.
- **A comment inside a data source's last default is reported only where
  the builder fails**
  ([diag.datasource_default_required](catalog/diagnostics/datasource_default_required.md)).
- **An inline-code block between `:CLASS` and `:INHERIT` leaves `:INHERIT`
  in place** ([diag.inherit_position](catalog/diagnostics/inherit_position.md)).
- **Formatting adds no second `;` to a `:BEGINCASE` whose own `;` is on
  a later line** ([fmt.semicolon_enforcement](catalog/formatting/semicolon_enforcement.md));
  the empty statement before the first `:CASE` did not compile.
- **`array_index_whole_number` reads signs on literals**: `a[-4 / -2]` is
  whole ([diag.array_index_whole_number](catalog/diagnostics/array_index_whole_number.md)).
- **The `dot_property_access` fix takes every dot of `o.Name.Length`**
  ([diag.dot_property_access](catalog/diagnostics/dot_property_access.md)).
- **`trailing_skip_commas` is not reported on `Eval`**
  ([diag.trailing_skip_commas](catalog/diagnostics/trailing_skip_commas.md)):
  Eval passes the empty slot on to its code block, and the fix made a
  working call fail.
- **Formatting keeps a comment inside a `:LABEL` statement where it
  stands** ([feature.formatting](catalog/features/formatting.md)); moved
  to the line end it took the `;` along, and `Branch()` no longer found
  the label.
- **Rename refuses to split a procedure's read of a name it does not
  declare from the caller's variable it takes**
  ([feature.rename](catalog/features/rename.md)), started from either
  side, in one file, in a class, across `:INCLUDE` and into scripts it
  runs; the callee failed after the rename or read another value. A
  `?name?` placeholder or code block outside every procedure counts as
  read wherever it runs, and a `:DECLARE` counts from where it stands. In
  one file only a caller that reaches the reader through its calls stops
  the rename.
- **A comment inside the `:CLASS` statement leaves `:INHERIT` in place**
  ([diag.inherit_position](catalog/diagnostics/inherit_position.md)).
- **An empty item in a data source's `:PARAMETERS` is an error**
  ([diag.datasource_default_required](catalog/diagnostics/datasource_default_required.md)),
  and a bare `NOT [b]` is a bare logical operator.
- **A `:REGION` is no statement for the placement rules**
  ([diag.default_after_parameters](catalog/diagnostics/default_after_parameters.md)),
  and two fixes that dropped a comment or glued an operator are not
  offered there.
- **Rename counts a joined script's `?name?` placeholders and code
  blocks, and refuses a variable a `:REGION` elsewhere may read**
  ([feature.rename](catalog/features/rename.md)). An `:INCLUDE` names only
  the script it resolves to, so a data source's parameter, or a variable
  of a same-named script in another category, is no longer refused.
- **`IIf` with more than three arguments is an error**
  ([diag.builtin_excess_arguments](catalog/diagnostics/builtin_excess_arguments.md));
  it was said to drop the surplus, which the compiler refuses.
- **A suppression directive opens its comment**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md));
  one in prose or an inline-code body silenced the file.
- **A `:REGION` is no statement** for exitcase_last_in_branch and
  class_or_script, and `c AND NOT(c)` is no call of a procedure NOT.
- **Rename leaves a name on the line after `:INCLUDE`, `:INHERIT`,
  `:CLASS` or `:REGION`** ([feature.rename](catalog/features/rename.md)),
  and finds a procedure whose header comment holds its name.
- **Go to definition on a comment in an `:INCLUDE` line answers nothing**
  ([feature.definition](catalog/features/definition.md)).
- **Formatting keeps the line of `:ENDREGION` and the text of a label as
  written** ([feature.formatting](catalog/features/formatting.md)). An
  indented `:ENDREGION` changed what GetRegion returns, and a label split
  over lines no longer matched its Branch().
- **A statement after a comment that starts with a keyword name is code**
  ([diag.comment_text_after_terminator](catalog/diagnostics/comment_text_after_terminator.md)):
  `Step++;` was an error.
- **A bare AND before a bracket string is reported and fixed**
  ([diag.bare_logical_operator](catalog/diagnostics/bare_logical_operator.md)).
- **`:INCLUDE`, `:INHERIT` and `:PROCEDURE` written over two lines are
  read as on one** ([feature.rename](catalog/features/rename.md)). A path
  on the next line, or after a comment, was no include to rename,
  navigation or the class rules, and a procedure named below its keyword
  was renamed in its own file alone.
- **A `;` inside an open bracket is an error**
  ([diag.unclosed_delimiter](catalog/diagnostics/unclosed_delimiter.md)):
  `Max(a; 2)` passed.
- **No `;` after a prefix `--`/`++` at a line end**
  ([feature.formatting](catalog/features/formatting.md)); it made code
  that runs fail.
- **`Empty(,)` is not reported as trailing skip commas**
  ([diag.trailing_skip_commas](catalog/diagnostics/trailing_skip_commas.md));
  its fix changed what the call returns.
- **Rename refuses an included procedure the name of a method its class
  inherits** ([feature.rename](catalog/features/rename.md), A43), and
  answers in milliseconds where a script is included by hundreds (it took
  up to 4.7 s and held every other request).
- **Line wrapping keeps a glued `.AND.`/`.OR.`**
  ([diag.glued_logical_operator](catalog/diagnostics/glued_logical_operator.md)).
  A break before it made failing code run.
- **Formatting keeps an empty code block parameter**
  ([fmt.code_block_literals](catalog/formatting/code_block_literals.md)):
  `{|a,| a}` lost its comma and ran.
- **No Suppress comment in a SQL query that opens with a placeholder**
  ([feature.code_actions](catalog/features/code_actions.md)).
- **Rename reads the scripts that run together through `:INCLUDE` as one
  set** ([feature.rename](catalog/features/rename.md), A43), a bare
  `:INCLUDE Base;` among them. A procedure could take a name a bare
  include had, and a `:PUBLIC` declared in a procedure or a variable never
  declared was renamed in one file; a joined procedure's own parameter,
  local or name no longer refuses a rename.
- **`:INCLUDE Base.Lib;` and `:INCLUDE Me;` get no finding**
  ([diag.base_standalone](catalog/diagnostics/base_standalone.md),
  [diag.me_outside_class](catalog/diagnostics/me_outside_class.md)).
- **Suppress in a data source's multi-line `:PARAMETERS`** gives the
  form for the whole file
  ([feature.code_actions](catalog/features/code_actions.md), A13). The
  comment it wrote inside the list ended the list for the builder.
- **`.5.AND.`, an empty inline default, and a code block whose list holds
  only a comment are errors**
  ([diag.glued_logical_operator](catalog/diagnostics/glued_logical_operator.md),
  [diag.datasource_default_required](catalog/diagnostics/datasource_default_required.md),
  [diag.code_block_structure](catalog/diagnostics/code_block_structure.md)).
  Each passed, and the SSL runner fails each.
- **Rename checks `:INCLUDE` through every level, and only the names
  that join** ([feature.rename](catalog/features/rename.md), A43). A
  procedure could take the name of one two includes up, which does not
  compile; a variable was refused the name of an included procedure's
  parameter, which is no clash.
- **Highlight marks dotted dispatch calls**
  ([feature.document_highlight](catalog/features/document_highlight.md)),
  as references lists them.
- **A number with a second decimal point is an error**
  ([diag.unknown_token](catalog/diagnostics/unknown_token.md)). `1.2.3`,
  `10.0.1` and `2.5e1e1` got no finding, and SSL cannot read them.
- **The bare `AND` fix after a whole number runs**
  ([diag.bare_logical_operator](catalog/diagnostics/bare_logical_operator.md)).
  `0AND` became `0.AND.`, a new error; it now becomes `0 .AND.`.
- **A parameter named twice is not called ignored**
  ([diag.redeclare_is_noop](catalog/diagnostics/redeclare_is_noop.md)). It
  takes the later argument, and the message now says so.
- **Suppression comments work in a SQL data source's header**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md)).
- **Rename refuses the names joined scripts and parent classes hold**
  ([feature.rename](catalog/features/rename.md), A43). A variable could
  be renamed to a name a script it includes declares, and the two became
  one; a script-level variable that an included script reads was renamed
  in the includer alone; a method could take the name of its parent's
  method, and with it that method's calls. Each changed what the code
  does in the SSL runner. A rename from a dotted call to a name the script
  has now says why, as from the `:PROCEDURE` line.
- **Rename waits for the workspace to be read**
  ([feature.rename](catalog/features/rename.md)). A rename of a procedure,
  or of a variable declared outside every procedure, in the seconds after
  the server started edited only the files read so far (1 of 4,001 at
  first), with no word that the edit was partial, and let a variable that
  an `:INCLUDE` shares go. It is refused now with the reason until the
  workspace is read. A procedure's own variables rename as before.
- **Formatting no longer fuses the code on either side of a comment it
  moves** ([feature.formatting](catalog/features/formatting.md), A3).
  A comment moves to the end of its line; where it stood it separated the
  code as a space does, and the formatter laid it out as if nothing had.
  `x := a - /*c;-b;` became `x := a--b;`, which does not compile, and
  `a - /*c;--b` became `a---b`, which runs and gives another result (4
  became 3 in the SSL runner). `-b /*c;.OR.` was glued into `-b.OR.`.
- **A data source's plain SSL gets a script's `:DEFAULT` checks**
  ([diag.no_default_statements_in_datasource](catalog/diagnostics/no_default_statements_in_datasource.md),
  [diag.default_after_parameters](catalog/diagnostics/default_after_parameters.md),
  [diag.default_on_declare_line](catalog/diagnostics/default_on_declare_line.md)).
  A second `:PARAMETERS` defaulted by `:DEFAULT`, the fix the server asks
  for, was reported as an error, so no form of the file passed; the SSL
  runner's `RunDS` runs it. A helper procedure's misplaced `:DEFAULT`, or
  one naming no parameter, got no finding; the runner refuses both.
- **`DoProc(sName,)` in a class is reported**
  ([diag.doproc_args_not_array_literal](catalog/diagnostics/doproc_args_not_array_literal.md)),
  as in a script: it raises when it runs. The class exemption is for a
  literal target, which `doproc_in_class` reports.
- **Index 0 on an array or string written in place is reported**
  ([diag.zero_based_array_index](catalog/diagnostics/zero_based_array_index.md)):
  `{1, 2}[0]`, `{{1, 2}}[1][0]` and `"abc"[0]` fail when they run.
- **A file opened with unsaved text updates the other files' problems**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md),
  A49). An editor that restores an unsaved buffer opens the file with
  text that is not on disk; the other open files kept the problems of the
  text on disk until the next change.
- **Hover on a variable named like a procedure shows the variable**
  ([feature.hover](catalog/features/hover.md)), as definition, references
  and rename treat it; it showed the procedure.
- **Hover and rename answer right after a comment's `;`**
  ([feature.references](catalog/features/references.md)): with the caret
  at the start of `nTotal` in `/* set;nTotal := 1;`, they answered
  nothing while definition, references and highlight answered.
- **Rename leaves a call that names another category**
  ([feature.rename](catalog/features/rename.md), A42). Renaming `Total` in
  `Server Scripts/Core/Helpers.srvscr` also rewrote
  `ExecFunction("Reports.Helpers.Total")` when the workspace has no
  `Reports/Helpers`: navigation finds a script by its name when the named
  category has none, and rename took that guess for certain. The SSL
  runner answers "Script not found" for such a call. It is now left, and
  the warning about calls left names its file.
- **With operator spacing off, a code block keeps the spaces its author
  wrote** ([feature.formatting](catalog/features/formatting.md), A22).
  `{|x| x .AND. a}` became `{|x| x.AND.a}`, which SSL reads as one name,
  so the formatted block meant something else. The same operators outside
  a block were left as written.
- **A data source's first `:PARAMETERS` is the data source's**
  ([diag.no_default_statements_in_datasource](catalog/diagnostics/no_default_statements_in_datasource.md),
  [diag.inline_default_outside_datasource](catalog/diagnostics/inline_default_outside_datasource.md),
  [diag.datasource_default_required](catalog/diagnostics/datasource_default_required.md)).
  The data source builder rewrites the first `:PARAMETERS` of an SSL data
  source and leaves the rest as plain SSL. A `:DEFAULT` in a helper
  procedure, which is how plain SSL defaults a parameter, was an error;
  an inline `:=` default on a later `:PARAMETERS`, which does not compile
  ("Expected ;, found :="), was not reported; and a helper procedure above
  the data source's own `:PARAMETERS` was taken for it.
- **Every bare `AND`, `OR` and `NOT` of a condition is reported at once**
  ([diag.bare_logical_operator](catalog/diagnostics/bare_logical_operator.md)).
  In `bB AND NOT bC` the `NOT` was reported only once the `AND` was mended,
  and in `o.N AND bA` the `AND` only once the dot was, so Fix All left code
  the runner refuses. On the production corpus one data source, which had
  24 errors already, gains five.
- **The `expanded` SQL style puts each column on its own line**
  ([fmt.sql_in_strings](catalog/formatting/sql_in_strings.md)), as the
  configuration document shows: a SELECT of several columns came out with
  them all on the SELECT line, as under `canonicalCompact`. A SELECT of one
  column, and a subquery's own columns, stay on the SELECT line.
- **`RunSQL` with a query is flagged when a quoted value says "into"**
  ([diag.runsql_non_dml](catalog/diagnostics/runsql_non_dml.md)): the rule
  read the raw text, so `WHERE NOTE = 'moved into stock'` or a comment
  holding `into` or `update` passed for a statement that writes. It now
  reads SQL words, as the other SQL rules do.
- **A comment with a `;` in a data source's `:PARAMETERS` is reported**
  ([diag.datasource_default_required](catalog/diagnostics/datasource_default_required.md)):
  the builder cuts the list at that `;` and reads the comment as a
  parameter with no default, so `:PARAMETERS nLab := 1, /* the lab;` then
  `nB := 2;` fails when it runs. It got no finding.
- **A script-level `:DEFAULT` is not an error when the data source's
  `:PARAMETERS` stand in a helper above it**
  ([diag.no_default_statements_in_datasource](catalog/diagnostics/no_default_statements_in_datasource.md)):
  the script level is plain SSL then, where the inline form does not
  compile, so either way was an error. The SSL runner runs it.
- **Rename treats scripts joined by `:INCLUDE` as one**
  ([feature.rename](catalog/features/rename.md) A43): a variable a script
  includes, or that an including script reads, is refused with the
  reason, where it was renamed in one file and the code then read an
  undefined variable; and a procedure cannot take the name of one in a
  script joined to its own, which would not compile ("Duplicate
  procedure"). A rename from a dispatch target that names no procedure,
  or more than one, says so (A44); it answered nothing.
- **Hover answers on `.T.`, `.AND.`, `=`, `!=` and `:=`**
  ([feature.hover](catalog/features/hover.md)): they got no hover, and with
  a variable `t` declared, hover and definition on `.T.` answered the
  variable.
- **An array literal can be subscripted**
  ([feature.lexical_tokens](catalog/features/lexical_tokens.md), A6).
  `{"a", "b", "c"}[n]` was read as the bracket string `[n]` and reported
  as an unexpected token; the runner runs it.
- **A code block with a line break between its pipes is reported**
  ([diag.code_block_structure](catalog/diagnostics/code_block_structure.md)),
  as one with a space or a tab is.
- **A class typed into a new file is a class before it is saved**
  ([feature.call_graph](catalog/features/call_graph.md), A18). With the
  file still empty on disk, a call to its method was an unresolved edge,
  and definition, hover and completion after the object found nothing.
- **Completion of a `DoProc` or `ExecFunction` target offers scripts
  only, each procedure with its own script**
  ([feature.completion](catalog/features/completion.md), A8, A9). A data
  source was offered as a script with 0 procedures and hid the script of
  its name, a category of data sources alone was offered, and of two
  scripts named `Helpers` every procedure was said to be in the first.
- **`ReturnLastSQLError()` gives its variable the type `SSLSQLError`,**
  so completion after it lists that class's members. The return type is
  written in backticks in the reference, and was not read.
- **A method call written with white space or a line break at its colon
  is the call** ([feature.call_graph](catalog/features/call_graph.md),
  A24; [feature.completion](catalog/features/completion.md), A21).
  `Me: Days(1)`, `Me :Days(1)` and `oRule` with `:Days(1)` on the next
  line, which the SSL runner runs as `Me:Days(1)`, were no edge in the
  call graph, and completion after `Me: Da` gave the general list instead
  of the class's members.
- **The problems of an open file follow an edit to another open file
  before it is saved**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md),
  A49), as they followed a save: a procedure or a declaration typed into
  a script that others call or include left them with the problems of the
  file on disk until the next save.
- **The `sqlds` snippet names its parameter as `@name`**
  ([feature.snippets](catalog/features/snippets.md), A8). It wrote
  `?sParam1?`, which `datasource_sql_question_placeholder` reports as an
  error in a SQL data source: the template made a file the server called
  invalid.
- **A call whose name is built from pieces is not read as a call of its
  first piece**
  ([feature.cross_file_resolution](catalog/features/cross_file_resolution.md),
  A30; [feature.call_graph](catalog/features/call_graph.md), A22). In
  `ExecFunction("Orders.Helpers." + sName)` the leading literal was taken for
  the whole name: the call graph drew a call to a missing target
  `Orders.Helpers.`, and `DoProc("Add" + sSuffix)` beside a procedure `Add`
  was followed to `Add`, listed among its references, and rewritten when
  `Add` was renamed, which changed the procedure the call reaches. A target
  is now one string literal alone, followed by the argument's `,` or the
  call's `)`; any other first argument names nothing the server reads.
- **A misspelled setting value is ignored and named**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md),
  A36). `"indentStyle": "spaces"` indented with tabs and
  `"builtinFunctionCase": "pascalCase"` switched the casing off, both without
  a word; sent after a good value, they replaced it. A word that is not one
  of a setting's values is now ignored like a value of the wrong type, and
  named on stderr with the values the setting takes: `ssl-lsp: setting
  ignored: ssl.format.indentStyle: expected "tab" or "space", got "spaces"`.
  This holds for `indentStyle`, `builtinFunctionCase`, `sql.style`,
  `sql.keywordCase`, `sql.identifierCase` and the severities in
  `ssl.diagnostics.rules`: the setting, or the rule, keeps the value it
  had.
- **Inlay hints follow a change of their settings at once**
  ([feature.inlay_hints](catalog/features/inlay_hints.md), A16). After
  `ssl.inlayHints.enabled` or `minParameterCount` changed, the editor went on
  showing the hints of the old value until the text changed. The server now
  sends `workspace/inlayHint/refresh`, to a client that announced
  `workspace.inlayHint.refreshSupport`, and only when a value changed.
- **An open document is named as the client spelled it**
  ([feature.cross_file_resolution](catalog/features/cross_file_resolution.md),
  A31). A client that opened `.../Orders%20(old)/Main.ssl` got its problems
  published under `.../Orders%20%28old%29/Main.ssl`, and locations, the keys
  of a rename's edits, workspace symbols and call graph ids in the same
  spelling: to that client a second file. Every answer and notification now
  names an open document as its `didOpen` did. A file the client has not
  open is named in the server's canonical form, as before.
- **A folder renamed outside the editor is followed**
  ([feature.cross_file_resolution](catalog/features/cross_file_resolution.md),
  A32). A client that reports the rename as the old folder deleted and the
  new one created lost every script in it: calls into them went nowhere
  until the server was started again. A created folder is now read as its
  files, on the background worker and without the dot-directories.
- **`Folder.Script` finds a script outside the canonical layout**
  ([feature.cross_file_resolution](catalog/features/cross_file_resolution.md),
  A26-A28). `ExecFunction("Orders.SaveOrder")` now reaches
  `src/Orders/SaveOrder.ssl` in definition, hover and `ssl/callGraph`, which
  showed the script as unresolved. It applies only to a 2-part target nothing
  else resolves, and to exactly one matching script, so targets that resolved
  before are unchanged. An `ExecFunction` that reaches a class file this way
  is now reported by `execfunction_class_target`.
- **Renaming a class field is refused, with the reason**
  ([feature.rename](catalog/features/rename.md), A34). From the field's
  `:DECLARE` the rename changed the declaration and left every `Me:field`
  use, without an error, so the class declared a name nothing used. Member
  names are never renamed, so the field is now refused like one; a parameter
  or local of the same name still renames.

- **A mistake inside a code block is reported**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md),
  A39). A block is one token to the lexer, and no rule looked into it:
  `{|n| n > 1 and n < 5}`, `{|o| o.Name}`, `{|n| Helper(n, 1)}`,
  `{|n| n === 1}`, `{|a| a[0]}` and the like got no problem, where the same
  text in a statement is an error. The rules that can judge an expression by
  itself now judge a block's body, with the same message and severity, and a
  body that is not one expression (`{|n| n n}`, `{|n| n + 1, n + 2}`,
  `{|n|}`) is an `unexpected_token`. The rules that need the file around
  the block are listed in the catalog entry and still do not look inside
  one. No fix edits the text of a block; a finding on an inner line of a
  block over several lines is offered `Suppress '<code>' in this file`
  ([feature.code_actions](catalog/features/code_actions.md), A15).
  Of the 6,228 corpus files two gain findings, four `direct_procedure_call`
  warnings and two `equals_vs_strict_equals` notes, all in blocks; none
  stops validating.
- **A code block that never closes is reported**
  ([diag.unclosed_delimiter](catalog/diagnostics/unclosed_delimiter.md)).
  `fn := {|q| q + 1;` reads the rest of the file as the block's body, and
  the file validated clean whatever followed. Its `{` is now an
  `unclosed_delimiter`, the one finding for it. This was the entry's known
  gap. A brace in a comment inside a block is text, as one in a string is:
  `{|q| /* a } brace; q + 1}` was reported as a stray `}` and more.
  No corpus file has either.
- **`:PUBLIC gCount := 1;` is reported**
  ([diag.declare_initializer](catalog/diagnostics/declare_initializer.md)).
  A `:=` in a `:PUBLIC` list got no problem, though the statement does not
  compile; `:DECLARE gCount := 1;` was reported. No corpus file has the
  shape.
- **A SQL data source's parameter is renamed with its `@name` placeholders,
  all or none** ([feature.rename](catalog/features/rename.md), A35;
  [feature.references](catalog/features/references.md), A28). Rename,
  references, hover and go to definition read the file as SSL. With a
  `/* ... */` comment in the header, rename on `@nLab` changed the SQL and
  left `:PARAMETERS`; with a comment in the SQL it was the other way
  round; and a column spelled like the parameter was renamed with it. They
  now read the header as the diagnostics do, and of the SQL the `@name`
  placeholders alone: a column, the text of a string, a commented `@name`
  and a `?name?` are not the parameter, and neither is the value of a
  builder directive (`:TABLENAME := nLab;`), which was renamed too. A new
  name that is already an `@name` of the SQL is refused with the reason;
  from the declaration it was taken, and two names became one
  ([feature.rename](catalog/features/rename.md), A36). Document highlight
  marks what references list
  ([feature.document_highlight](catalog/features/document_highlight.md),
  A9). A word of the SQL no longer answers hover or rename as if it were
  SSL. The name a caller passes in `RunDS("Cat.Orders", {{"nLab", 2}})` is
  still not edited.
- **A SQL data source's header is read as the data source builder reads
  it** ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md),
  A42-A45). Four shapes were read as SSL, with an error on every `@name`,
  or read wrongly:
  - SQL on the line the header ends on (`:PARAMETERS sDay := ""; SELECT
    ...`, also after a `/* ... */` comment, where
    `comment_text_after_terminator` pointed at the `*/`). The header now
    ends in front of the SQL.
  - A `:PARAMETERS` list with no `;`. The SQL below it was read as more of
    the list. It is now one `missing_semicolon`, and the SQL is checked as
    SQL.
  - A `/* ... */` comment in the list with a `;` in it and a line break
    after that, which ended the list at the `;`.
  - A `--` comment after SQL on its line that holds an `:=` (`FROM T --
    was x := 1`). A `--` that reads as SSL's decrement (`n--;`,
    `Max(a, --n)`) still marks an SSL data source.
- **`redeclare_is_noop` no longer reports a name in a default**
  ([diag.redeclare_is_noop](catalog/diagnostics/redeclare_is_noop.md)):
  `:PARAMETERS nLab := 1, nNext := nLab + 1;` in a data source reported
  `nLab` as declared twice.
- **The rules that need the file around a code block report inside it**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md),
  A41). In a class method `{|q| nTotal := q}` wrote no field and
  `{|q| DoProc("Helper", {q})}` was let through; `{|q| aItems:Count}`,
  `{|q| MYUSERNAME := q}`, `{|q| Branch("SKIP")}` and, with the opt-in
  rules on, an undeclared name, a `?name?` no variable matches and
  `{|q| nCount := "a"}` got no word. Each now gets the finding the same
  text gets in a statement. A block's own parameters are known: one
  named like a field, a global or nothing declared is not reported.
- **A byte-order mark kept in an open document no longer moves the
  answers on its first line**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md),
  A40; [feature.rename](catalog/features/rename.md), A37). A client that
  sends the mark as the first character of the text counts it; the server
  did not, so problems, references and definition on the first line were
  one place to the left and rename wrote over the character before the
  name (`:PARAMETERS sDay, nLab;` became `:PARAMETERS sDay,zNewb;`). The
  mark now takes the place the client counts, no edit removes it or
  writes before it, and no jump or outline entry names the place in
  front of it. Editors that take the mark out of the text they send
  were not affected, and files read from disk are read without it as
  before.
- **More than one byte-order mark at the start is no problem.** A client
  that keeps the mark it read and writes one of its own makes a file that
  starts with two. The second was an unknown token, Format Document put two
  blank lines after the marks, a SQL data source that starts so was read as
  SSL, and a fix at the start of the file was written between the marks.
  Every mark of the run at the start is now an encoding marker, and no edit
  starts before the last of them (feature.diagnostics_pipeline A46). A mark
  anywhere else is still an `unknown_token`, and the message names it:
  `Unknown token: U+FEFF, a byte-order mark that is not at the start of the
  file`. Any character that does not show is named by its code point.
- **A closed file with a byte-order mark, for a client that keeps marks.**
  Definition, references, a rename's edits and the call graph gave the
  places on the first line of such a file one too far left for a client that
  counts the mark. A client that has sent a document with its mark now gets
  them one further right (feature.diagnostics_pipeline A47). Nothing changes
  for a client that sends no mark.
- **A line that ends with CR alone is a line.** The server counted LF only:
  in a file of such lines every problem, reference and edit was on line 0,
  a change typed into it was written at the wrong place, `--validate` named
  every problem on line 1 and `--format` wrote the file out as one line with
  a comment joined to the statement before it. Such a file is now read by
  the lines an editor shows (feature.diagnostics_pipeline A48,
  feature.cli_contract A21). Formatting writes LF, and leaves a CR inside a
  string or a `:REGION` body, which is part of a value.
- **A comment among a SQL data source's header statements no longer hides
  `:PARAMETERS`**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md),
  A38). With `/* ... */` between `:DSN := LIMS;` and `:PARAMETERS`, before
  or after a header statement on its line, or inside the parameter list,
  hover on the `RunDS` target said "No parameters" and `--validate`
  reported a stray `;` and every `@name` as undeclared. A `--` comment
  inside the list was read as a parameter. One corpus data source has such
  a comment; it validates now.
- **Positions after a comment in a SQL data source's header are exact.** A
  comment holding a character longer than one byte (`/* Prüfgröße */`) put
  every finding and token after it on its line too far right, and the fix
  for a lower-case `:parameters` there wrote `:PARAMETERS` over the wrong
  text.
- **Completion keeps the member list while a member name is typed**
  ([feature.completion](catalog/features/completion.md), A21). Asked for
  after `Me:Coun`, the answer was the general list, whose `Me:CountsDay(...)`
  item accepted there wrote `Me:Me:CountsDay(...)`, and `oMail:Su` did not
  offer `Subject`. The list is now the one the colon gave, also with the
  receiver a space or a line away (`oMail` and `:Su` on a continuation
  line). After a receiver nothing is known of, a string or a constructor
  among them, a member name being typed gets no items.
- **The Suppress fix no longer separates `/*@private;` from its procedure**
  ([feature.code_actions](catalog/features/code_actions.md), A14). For a
  problem on the `:PROCEDURE` line it put its comment between the two, and
  the procedure became public. It now writes
  `/* @ssl-disable-next-line <code>;` above the annotation, or adds the
  code to such a comment already there, and the comment covers the
  procedure line from there (A16). The same in a class file. Only for an
  annotation that shares its line with code is the fix `Suppress '<code>'
  in this file`.
- **A `:BEGINCASE` being typed is not reported at its `:EXITCASE;`**
  ([diag.exitcase_last_in_branch](catalog/diagnostics/exitcase_last_in_branch.md)).
  With nothing after `:EXITCASE;` but the end of the file, the end counted
  as a statement after it: "Statement after ':EXITCASE' does not compile",
  at the place behind the `;`, until the next line was typed.
- **One report for an `:IF`, `:WHILE` or `:CASE` condition that is missing
  its `;`**
  ([diag.assignment_in_condition](catalog/diagnostics/assignment_in_condition.md)).
  `:IF nX > 1` followed by `nY := 2;` got `unexpected_token` for the
  missing `;` and, for the statement's `:=`, "Assignment ':=' used in IF
  condition". The condition now ends at the token `unexpected_token`
  reports. A `:=` that is in the condition is reported as before.
- **`docs/ssl-reference/gotchas.md` names a region as SSL does** (gotcha
  #22). Its examples wrote `:REGION "ReportTemplate";`, which does not
  compile and which `--validate` reports; the name is a bare one,
  `:REGION ReportTemplate;`. The summary table listed an info diagnostic
  for `:REGION` that was removed in v0.8.0.
- **Signature help does not count the comma inside a subscript**
  ([feature.signature_help](catalog/features/signature_help.md), A12). In
  `SubStr(aRows[nI, 1], 2, 3)` every argument after the first was shown one
  too far.
- **One report for a declaration list that is missing its `;`**
  ([diag.unexpected_token](catalog/diagnostics/unexpected_token.md)).
  `:DECLARE a, b` followed by `a := 1;` also got `declare_initializer` and
  `redeclare_is_noop` ("already declared", at its own line) for the
  statement after the list. `unexpected_token` is now the only one.
- **A SQL data source keeps its parameters below a comment or a directive**
  ([feature.cross_file_resolution](catalog/features/cross_file_resolution.md),
  A29). With a `/* ... */` or `--` comment, or `:NULLASBLANK := true;`, above
  `:PARAMETERS`, hover on the `RunDS` target said "No parameters" and
  definition landed on line 0. Hover on a `RunDS` or `ExecFunction` target
  now also names the parameters an open file declares before it is saved;
  it showed the saved ones.
- **A byte-order mark no longer changes what the command line answers**
  ([feature.cli_contract](catalog/features/cli_contract.md), A20). With one,
  `--validate` called a correct SQL data source invalid.
- **Format Selection on whole lines stops at the last of them**
  ([feature.formatting](catalog/features/formatting.md), A18). A selection
  that ends at the start of a line, as Shift+Down makes it, also formatted
  that line.
- **The call graph follows procedure names that are not saved yet**
  ([feature.call_graph](catalog/features/call_graph.md), A21). With a
  procedure typed over in an open file, a call to the old name from another
  file was still drawn resolved, to a node on a line that no longer had it.
  It is now unresolved, as definition answers null, and a call to the new
  name is resolved.
- **Signature help does not answer in the SQL of a data source**
  ([feature.signature_help](catalog/features/signature_help.md), A16).
  `SELECT Left(NAME, 2)` got the signature of SSL's `Left`; the function
  there is the database's. A default in the header is answered as before.
- **Signature help finds the call inside a code block**
  ([feature.signature_help](catalog/features/signature_help.md), A13). In
  `AEval(aRows, {|x| SubStr(x[1, 2], 3)})` the cursor in `SubStr` got
  `AEval`, second parameter, and in `fn := {|x| SubStr(x, 1)};` nothing.
  The call in the block is now shown, also in a block inside a block and
  in one over several lines.
- **Signature help in a member call no longer shows a function of the same
  name** ([feature.signature_help](catalog/features/signature_help.md),
  A14). `sName:Replace("a", ` showed the built-in `Replace(sSource, ...)`.
  A member call now gets no signature: the server knows no parameter list
  for a member.
- **Signature help answers inside parentheses that group an expression**
  ([feature.signature_help](catalog/features/signature_help.md), A15). In
  `SubStr((nA + nB), 2)` nothing was shown inside the inner parentheses.
- **Completion answers at the very start of a file that starts with a
  comment** ([feature.completion](catalog/features/completion.md), A22).
  It offered nothing there, where the start of any other line has the
  list.
- **`oRow:` typed above `sText := "a";` no longer offers `sText` as a
  property** ([feature.completion](catalog/features/completion.md), A23).
  Until the line is finished the two lines read as one assignment to a
  property, and completion listed it.
- **Completion with the caret before a kept byte-order mark writes after
  the mark** ([feature.completion](catalog/features/completion.md), A27).
  The items carried no range, so a client wrote them in front of the mark.
  A colon typed directly after the mark now offers the keywords, as at the
  start of any line.
- **Hover names the column the editor shows**
  ([feature.hover](catalog/features/hover.md), A31). `Declared at` counted
  characters, so after an emoji on the line it named a column short of the
  one go to definition lands on. The column is now counted as every other
  position is, in UTF-16 code units, from 1.
- **The `@` of a data source's placeholder belongs to its name**
  ([feature.references](catalog/features/references.md), A29). With the
  caret on the `@` of `@nLab`, hover, definition, references, highlight and
  rename answered nothing; they now answer as on the name. A rename still
  edits the name alone.
- **A word in a comment or a string is not the symbol it spells**
  ([feature.references](catalog/features/references.md), A30, A31).
  References asked from `Calc` in `/* Calc is called twice;` or in
  `"Calc failed"` listed the procedure `Calc`, and a word of a `RunDS`
  target was looked up as a name of the file. Nothing answers there now. The
  strings that are uses still answer: a `DoProc` or `ExecFunction` target,
  and the variable of a `?name?` placeholder, where highlight and go to
  definition now answer too.
- **Rename refuses wherever prepare-rename refuses**
  ([feature.rename](catalog/features/rename.md), A39). A client that sent
  `textDocument/rename` without asking `prepareRename` first could rename a
  procedure in every file from a comment or a string that only spells it,
  from `DoProc("Name")`, or from the folder or script part of a dotted
  target. Such a request now gets no edits.
- **The outline's range of a procedure takes in its `:ENDPROC;`**
  ([feature.document_symbols](catalog/features/document_symbols.md), A11).
  The range stopped at the start of the `:ENDPROC` line, and a region's at
  the start of its `/* endregion;`, so a caret on the ending statement was
  in no symbol. A procedure or region that is not ended yet runs to the end
  of the text. Folding ranges are unchanged.
- **`ssl/lexicalTokens` ends an unended comment or string where
  `ssl/syntaxTree` does** ([feature.lexical_tokens](catalog/features/lexical_tokens.md),
  A14). The token stopped before the line breaks at the end of the text,
  and the tree's node after them; a `:REGION` body stopped before the line
  break ahead of `:ENDREGION`. A token now carries the line breaks it ends
  in. A client that colours by these ranges sees no difference on a line
  that has text.
- **Going to a procedure in another file lands on its name**
  ([feature.definition](catalog/features/definition.md), A26). The answer
  was column 0 of the header line, where references, highlight and rename
  have nothing to answer on an indented header. It is now the name's range,
  as in the same file, for an open file and a closed one; a
  `workspace/symbol` result has the same range. A script's entry, an
  `:INCLUDE` and a data source are answered at the start of their line as
  before.
- **A rename says which calls it left**
  ([feature.rename](catalog/features/rename.md), A11, A40). A call that
  could mean the renamed procedure or another of its name is not edited.
  That was silent; the server now shows a `window/showMessage` warning with
  the number of calls and the files they are in. Fewer calls are left:
  outside the canonical layout, `ExecFunction("Orders.Helpers.Total")` means
  the `Helpers` script in the folder `Orders` when another folder has a
  `Helpers` too, in rename, definition, references and the call graph; both
  were candidates before.
- **A data source's parameter and its callers**
  ([feature.rename](catalog/features/rename.md), A41). The catalog listed as
  a gap that a rename does not edit `RunDS("Lab.Orders", {{"nLab", 2}})`.
  It is no gap: `RunDS` passes its values by position, so no caller writes a
  parameter's name, and the rename rightly edits the data source alone. The
  entry is corrected and the behaviour is pinned by a test.
- **Flat-layout `unknown_procedure`, unterminated `:BEGININLINECODE` quick fixes, and SQL-mode data-source renames**
  ([diag.unknown_procedure](catalog/diagnostics/unknown_procedure.md),
  [feature.code_actions](catalog/features/code_actions.md),
  [feature.rename](catalog/features/rename.md)). Three-part
  `ExecFunction("FlatCat.Helpers.Missing", ...)` calls now report
  `unknown_procedure` in flat (unanchored) workspaces matching the parent folder
  name; quick fixes and `source.fixAll` recover cleanly after an unterminated
  `:BEGININLINECODE` header instead of swallowing the rest of the file; and
  renaming a local variable used in `SQLExecute` now succeeds when the script
  also calls `RunDS` targeting a SQL-mode `.ds` whose `:PARAMETERS` happens to
  share the variable name (SSL-mode `.ds` targets remain conservatively guarded).
- **Live workspace index sync, multi-root folders, and edge formatting/diagnostics**
  ([feature.cross_file_resolution](catalog/features/cross_file_resolution.md),
  [diag.execfunction_missing_quotes](catalog/diagnostics/execfunction_missing_quotes.md),
  [feature.formatting](catalog/features/formatting.md),
  [feature.cli_contract](catalog/features/cli_contract.md)). Eliminated async
  `ReindexAsync` races on `didSave`, `didClose`, and `didChangeWatchedFiles`
  with synchronous index updates and live-overlay reversion; verified dynamic
  `workspace/didChangeWorkspaceFolders`; extended `execfunction_missing_quotes`
  (and quick fix) to `RunDS` and `CreateUdObject` while exempting declared
  dotted variables (`a.b`, `a.v2`); enforced `:ENDINLINECODE;` trailing
  semicolons; fixed code-block operator formatting (`a + ++b`, `! =`,
  `operatorSpacing: false` logical operators), `:LABEL` formatting, multi-BOM
  and bare-CR handling, SQL `expanded` style `CASE`/`TOP`, and
  `--export-signatures` argument handling.

## [0.35.0] - 2026-12-15

The audit fixes release (#387, #388, #389, #390, #391, #392): defects found in
an audit of 0.34.0, in rename, the code actions, SQL formatting, hover, inlay
hints and the server itself, and editor features that now work inside code
blocks. It is a minor release because formatted output changes (D18), so read
**Formatting changes** first.

No diagnostic slug or severity is added, removed or changed. On the production
corpus, 240 false `comment_swallows_code` findings are gone by default, and 9
false `unused_variable` findings with that check on. No finding is new.
`--format` now exits 1 for input that is not UTF-8, which it used to damage.

### Formatting changes

On the production corpus, 501 of 6,228 files format differently from v0.34.0:
2,734 lines become 1,490. Only SQL inside strings changes, and only its
whitespace, line breaks and the casing of names. Formatting stays idempotent.

- A string continued with `+` keeps its closing quote on the last line of the
  text. This is most of the change (419 files).
- `$`, `#` and `@` stay with the token they were written against, and bracketed
  names and operators such as `=>` are not split.
- Names after a `.` or `AS`, and `$name(...)`, keep the author's casing.
- Queries on a temporary table (`#Work`) are formatted.

Each is described under Fixed. To adopt them, reformat in one commit that
contains nothing else and list it in `.git-blame-ignore-revs`.

### Changed
- **Fix All only applies repairs that keep what the script does**
  ([feature.code_actions](catalog/features/code_actions.md)). The fixes for
  `prefer_exitcase`, `unqualified_field_read` and
  `unqualified_field_assignment` are still offered one at a time, but are no
  longer preferred and no longer part of `source.fixAll`. Adding `:EXITCASE;`
  ends a block that runs several matching branches, and adding `Me:` moves a
  method from a local to the class field.
- **Rename refuses a name that is already in use** where the symbol is used,
  with an error that names it. The two symbols used to be merged silently.
- **Labels, class names, module paths, and region and inline-code names are
  no longer renameable.** `Branch("LABEL Done")` and `GetRegion("Sql")` refer
  to them by name and were left behind.

### Fixed
- **The class-field quick fix qualifies every use in the method.** It changed
  only the reported assignment, so later reads lost their variable. It is not
  offered for a `:FOR` loop variable, or when the field is used in a code block
  or a `?name?` placeholder.
- **Quick fixes no longer produce code that does not compile.**
  `SSLRegex("a"):IsMatch("b")` is not rewritten to braces, a comment between
  the arguments of a rewritten call is not dropped, and a data source that
  holds a SQL query but reads as SSL gets no SSL edits.
- **Suppressing `script_size_ceiling` or `script_size_review` works.** It
  inserted a line comment that could not apply, and now inserts
  `/* @ssl-disable ...;` at the top of the file.
- **`doproc_in_class` no longer flags a method named `DoProc`** on another
  object (`Me:oRunner:DoProc("Task")`).
- **Rename, references and highlight find the right occurrences**
  ([feature.references](catalog/features/references.md)):
  - `?sId?` SQL placeholders count as uses of the variable. A rename left them
    behind, which broke the query.
  - Code blocks are read as code. Members and strings inside them are left
    alone, and a block's own parameters hide an outer variable.
  - The text of a `:REGION`, labels, and `:INCLUDE` / `:INHERIT` paths are not
    uses of a variable with the same spelling.
  - Renaming a procedure that declares a local of its own name now renames its
    `DoProc` callers.
- **A second rename reaches callers in other files.** A renamed procedure could
  not be found under its new name until its file was closed. Saving now
  re-indexes the file, and unsaved names resolve too.
- **Copies no longer hide a procedure's callers.** Closing a file from
  `.history`, or from outside the workspace, added it to the index and made
  every call to its procedures ambiguous.
- **`--format` no longer destroys text that is not UTF-8**
  ([feature.cli_contract](catalog/features/cli_contract.md) A17). Each byte
  that was not UTF-8 came out as `U+FFFD` with exit code 0, so `--write`
  overwrote the accented text of a Windows-1252 script for good. Such
  input is now refused in every mode: an error on stderr, the file left
  alone, the other files still formatted, exit code 1. Convert the file to
  UTF-8 first.
- **`--format --write` replaces a file in one step.** It wrote over the
  file in place, so a full disk left the script cut off. Permissions and
  symbolic links are kept.
- **SQL formatting no longer splits a name built with `+`**
  ([fmt.sql_in_strings](catalog/formatting/sql_in_strings.md)).
  `"... FROM log_" + sYear` got a line break before its closing quote,
  which the statement then held in the middle of the table name. The quote
  now stays on the last character when text is joined directly onto it.
- **SQL formatting no longer joins or splits tokens.** It dropped the
  space beside `#`, `$` and `@` (`JOIN #tmp` became `JOIN#tmp`,
  `SELECT @x` became `SELECT@x`) and put spaces inside bracketed names
  (`[Order-Date]`), `=>`, `->>`, `+=`, `0x1F`, `X'1F'`, and the end of a
  nested block comment.
- **SQL keyword casing leaves names alone**: a column after a `.`
  (`t.Key`), a method (`doc.modify(...)`), and an alias after `AS`
  (`AS Level`) keep the author's casing.
- **Prose that ends a word with `?` or starts a list after a period**
  (`"Delete from cart?"`) is no longer formatted as SQL, and neither is
  SPARQL.
- **`ssl.format.operatorSpacing: false` keeps `a - -b` apart in a code
  block.** It wrote `a-- b`, a decrement.
- **Inlay hints name the right parameter after a skipped argument**
  ([feature.inlay_hints](catalog/features/inlay_hints.md) A12).
  `RunSQL(sSQL,, aValues)` labelled the values array `sConnectionName:`.
- **Every element of a `DoProc`/`ExecFunction` array gets one hint**
  (A13). A comma inside a subscript (`{aX[1,2], 5}`) counted as an
  element, and an element that is an array got no hint.
- **Hover shows the variable that is in scope**
  ([feature.hover](catalog/features/hover.md) A28). It showed the first
  declaration of the name in the file, often another procedure's. A name
  that only another procedure declares now has no hover.
- **Member hover, member completion and go to definition after `oX:` use
  the procedure's own `oX`** (A29,
  [feature.completion](catalog/features/completion.md) A20,
  [feature.definition](catalog/features/definition.md) A22). An `Email` in
  one procedure gave its members to a like-named object in another.
- **Hover works inside a code block** (A30). Its parameters show as
  `code block parameter`.
- **A method that shares a built-in's name is no longer read as the
  built-in.** `oRunner:DoProc(...)`, `oLog:RunSQL("..." + sName)`,
  `oCalc:IIF(...)` and the like drew `branch_target_label`,
  `invalid_limstypeex_comparison`, `sql_injection`,
  `execfunction_missing_quotes`, `empty_optional_param_array`,
  `nested_iif`, `complex_sql_placeholder`, `sql_literal_splice` and the
  SQL advisories.
- **`comment_swallows_code` no longer reports lines commented out with
  `/*/` or `/*/*`.** The `*/` inside `/*/` was taken for a close. On the
  production corpus this was 240 of the rule's 248 findings; the 8 left
  all hold a real `*/`. `c_style_comment_closer` likewise leaves `/*/;`
  alone.
- **`nil_method_call` sees guards in parentheses**: `:IF (!Empty(oRow));`
  and `(oRow != NIL) .AND. (oRow:Name == "a")`.
- **Range formatting keeps the indentation of lines that close a block
  opened above the range.** `:ENDIF;` and the statements after it were
  pushed in to the indentation of the first selected line. Of 36,960
  random ranges of already formatted corpus code, 4,084 changed before
  and 2 do now.
- **SQL on a temporary table (`FROM #Work`, `INTO ##Shared`) is formatted.**
  It was not recognized as SQL.
- **A procedure whose name is on the line after `:PROCEDURE` is found.** It
  was missing from the outline, hover, folding and go to definition.
- **`--format` rejects a malformed number** (`--indent-size 4abc`,
  `--max-line-length 90px`) with exit code 2; it read the leading digits.
  It exits 1 when its output cannot be written, where it exited 0 with the
  output cut off.
- **One mistyped setting no longer discards all the others**
  ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md)
  A36). `"indentSize": "4"` left every `ssl.*` setting at its default without
  a word. The bad value is now skipped and named in the server's output. A
  negative indent size is skipped too; it made every format request fail.
- **Diagnostics follow changes in other files** (A35). A document opened
  while the workspace was still being indexed kept its first result, without
  `execfunction_class_target`, until the next edit.
- **Closing a document clears its diagnostics** (A37).
- **A workspace opened through a symbolic link is indexed**
  ([feature.workspace_symbols](catalog/features/workspace_symbols.md) A10).
  Symbol search, go to definition and rename across files found nothing.
- **Deleting a folder removes its files from the index** (A11), when the
  client reports the folder as one event.
- **Rename no longer damages the first line of a closed file that starts with
  a byte-order mark** ([feature.rename](catalog/features/rename.md) A32).
  The edit landed one character late. References had the same shift.
- **`unused_variable` is fast on large scripts.** A 28,000-line script took
  18 seconds with the rule on, and takes 0.4.
- **An expression that chains millions of operators or members no longer ends
  the server** with a stack overflow.
- **Protocol details.** `exit` without `shutdown` ends with code 1. The
  inlay hint and `ssl/*` requests answer "server not initialized" before
  `initialize`. The file watcher is registered only with a client that
  accepts dynamic registration. New text sent under an old version number is
  parsed. An edit past the end of a CRLF line keeps the line ending. Keyword
  completion at the start of a line returns a valid range.
- **Editor features work inside a code block** (`{|x| x * nRate}`), nested
  blocks and blocks over several lines included:
  - Go to definition ([feature.definition](catalog/features/definition.md)
    A23), rename ([feature.rename](catalog/features/rename.md) A33) and
    document highlight
    ([feature.document_highlight](catalog/features/document_highlight.md) A8)
    answered nothing there. A parameter of the block is found in its parameter
    list and renamed in that block only.
  - Calls there get inlay hints
    ([feature.inlay_hints](catalog/features/inlay_hints.md) A14).
  - `DoProc`, `ExecFunction` and `RunDS` calls there count as call sites
    ([feature.references](catalog/features/references.md) A27), so references
    and rename from another file, the call graph and the semantic tokens
    include them.
- **`unused_variable` counts a read inside a code block.** A variable used only
  there was reported as unused.

## [0.34.0] - 2026-12-15

The code actions, document highlight, and selection range release (#386). Adds three standard LSP 3.16 editor intelligence features backed by normative behavior catalog specs, regenerated feature docs, and 106 new provider and server tests (including a 7-case negative-safety suite verifying comments, SQL strings, `:REGION` raw payloads, codeblock literals, and `.ds` SQL bodies are never modified). Nothing in the CLI contract changes under D16: `--validate` and `--format` flags, diagnostic slugs, and severities are unchanged.

### Added
- **`textDocument/codeAction` (`quickfix` and atomic `source.fixAll`)** (#386, [feature.code_actions](catalog/features/code_actions.md)):
  - Advertises `codeActionProvider` with `codeActionKinds: ["quickfix", "source.fixAll"]`.
  - **15 safe preferred quick fixes (`isPreferred: true`):** `keyword_uppercase`, `bare_logical_operator`, `endfor_invalid`, `dot_property_access`, `not_preferred_operator`, `c_style_comment_closer`, `spaced_skip_commas`, `trailing_skip_commas`, `class_instantiation_curly`, `createudobject_builtin_misuse`, same-file `direct_procedure_call` (excluding `:CLASS` methods and self-calls even under severity override), `doproc_in_class`, `unqualified_field_read`, `unqualified_field_assignment`, and `prefer_exitcase`.
  - **Explicit-intent quick fix (`isPreferred: false`):** `equals_vs_strict_equals` (`=` → `==`), excluded from `source.fixAll`.
  - **Inline suppression quick fix (`isPreferred: false`):** inserts or merges `/* @ssl-disable-next-line <code>;` matching line indentation without duplicating codes, excluded from `source.fixAll` and omitted on multi-line literal/comment/`:REGION` interiors and SQL-mode `.ds` headers.
  - **Atomic non-overlapping `source.fixAll`:** aggregates all non-overlapping preferred safe fixes in one `WorkspaceEdit`, dropping conflicting edits so the buffer is never corrupted.
  - Plain SQL `.ds` files emit no SSL actions; hybrid `.ds` files emit header-only fixes while leaving SQL bodies untouched; UTF-16 code-unit ranges and CRLF line endings are preserved.
- **`textDocument/documentHighlight`** (#386, [feature.document_highlight](catalog/features/document_highlight.md)):
  - Scope- and role-aware `Read`/`Write` highlights across variables, parameters, procedures, direct calls, class fields/methods, and `:REGION` names, including end-of-word cursor positions.
- **`textDocument/selectionRange`** (#386, [feature.selection_range](catalog/features/selection_range.md)):
  - AST-backed expand/shrink selection chains using `BuildSyntaxTree` and lexer tokens, including multi-cursor positions and UTF-16 ranges.

## [0.33.1] - 2026-11-27

The editor fixes release (#378, #379, #380). Five defects in the editor
features, each against behavior the catalog already specified. Rename no
longer rewrites `.T.` and the other dotted tokens. A token's extent is
counted in characters, so non-ASCII text in a string no longer misplaces
signature help, hover, completion or a finding's range. `Me:` and `Base:`
list the members of a class written in the workspace. Nothing in the CLI
contract changes: no diagnostic is added or removed, and on the production
corpus every finding is identical.

### Fixed
- **Rename no longer accepts `.T.`, `.F.`, `.AND.`, `.OR.` or `.NOT.`**
  (#378). `prepareRename` with the cursor on the letters of one of these
  answered a range and the letters as the placeholder (`T`, `AND`), and
  `rename` then rewrote every such token in the file: `.T.` became `.Z.`,
  which does not compile. Both now answer null, as they always did for
  `NIL` and as the catalog required. The cause was shared with the
  reference search, so two more things change with it. Renaming a
  variable spelled `t`, `f`, `and`, `or` or `not` used to rewrite the
  dotted token of that spelling as well, and now edits the variable only.
  Find references on such a variable no longer lists the dotted tokens,
  and a request with the cursor on a keyword, literal or operator returns
  nothing. A defect fix under D16
  ([feature.rename](catalog/features/rename.md) A25, A26,
  [feature.references](catalog/features/references.md) A20).
- **Non-ASCII text in a string no longer shifts where the cursor is read**
  (#379). Several lookups took a token's end as its start column plus its
  UTF-8 byte length, against a cursor column counted in characters, so a
  string holding `°`, `µ`, `é` or `ß` reached past its real end by one
  column for each extra byte. Not #307, which was about characters above
  U+FFFF in positions the server sends. Fixed, each now counting
  characters:
  - Signature help: after `Left("25 °C",` the active parameter stayed on
    the first one until more was typed
    ([feature.signature_help](catalog/features/signature_help.md) A11).
  - Hover on a SQL placeholder: after `'°C → µg/L'` in the same string,
    the first four characters of `?sId?` answered null
    ([feature.hover](catalog/features/hover.md) A26).
  - Member completion: a string earlier on the line with more extra bytes
    than there are characters between it and the cursor (a few words of
    Cyrillic, Greek or CJK text) hid the `:`, and `oMail:` listed nothing.
    The text typed so far in a `DoProc`/`ExecFunction` string was cut
    short after a non-ASCII character
    ([feature.completion](catalog/features/completion.md) A13, A14).
  - Diagnostic ranges: `complex_sql_placeholder`,
    `udobject_array_in_clause` and `invalid_sql_param` underlined a
    placeholder to the right of where it is when non-ASCII text stood
    before it in the string, and `datasource_sql_question_placeholder`
    ended past a marker holding such text
    ([feature.diagnostics_pipeline](catalog/features/diagnostics_pipeline.md)
    A34).
  - Go to definition on a UDObject property whose name holds non-ASCII
    text: the target range ended past the name.

  The other places the issue lists compare against identifier and
  operator tokens, which are ASCII, and behaved correctly; they use the
  same character count now. A defect fix under D16: no code is added and
  no finding appears or disappears, only its columns move.
- **`Me:` and `Base:` complete the members of a class written in the
  workspace** (#380). The class name was looked up among the built-in
  classes only. In a class of your own, `Me:` listed nothing when the `:`
  was typed and the whole inventory on explicit invocation, and a class
  named like a built-in one (`:CLASS Email`) listed the built-in's
  members. `Me:` now lists the class's own fields (names declared outside
  every procedure) and methods, the procedures of scripts the class file
  `:INCLUDE`s, and what it inherits up the `:INHERIT` chain; `Base:`
  lists the inherited members, the parent `Constructor` among them. A
  method inserts its call with its parameters as placeholders
  (`Bump(${1:nBy})`). Inherited and included members come from the
  workspace index, or from the open buffer when the file is open, and
  only when the parent or the include resolves to exactly one file: an
  accepted member the class does not have is a compile-time error. Not
  offered, because the behavior has not been run: an included script's
  `/*@private;` and `/*@protected;` procedures, what an included script
  includes in turn, and what an ancestor includes. The test for this
  criterion used `:CLASS Email` and passed either way; it is replaced. A
  defect fix under D16
  ([feature.completion](catalog/features/completion.md) A4, A15-A19).
  **Downstream:** a client needs no change; the items are ordinary
  `Field` and `Method` completions, methods as snippets.
- **Hover on a SQL placeholder answers on every line of a multi-line
  string.** Only the string's first line was searched, so in
  `SQLExecute("select c1` continued on the next line by
  `  from t1 where c2 = ?sId?")`, hovering `?sId?` returned null. A
  placeholder now hovers on whichever line it sits, located by characters
  as #379 requires, and positional `?` placeholders are numbered across
  the whole string. A defect fix under D16
  ([feature.hover](catalog/features/hover.md) A27).
- **Go to definition on a UDObject property declared by a string key
  ranges over the name, not its opening quote.** For
  `oObj := CreateUDObject({{"Name", 1}});`, definition on a later
  `oObj:Name` selected `"Nam`, one character left of the name, for `"`,
  `'` and `[...]` keys alike. A property learned from `oObj:Name := ...`
  was already right. A defect fix under D16
  ([feature.definition](catalog/features/definition.md) A21).

## [0.33.0] - 2026-11-27

The answers release (#372). The questions the last release left open were
run on STARLIMS 12, and this release is what the answers changed. One new
warning, `iif_guard_ineffective`, reports an `IIf` whose test guards
nothing. Existing errors now report five constructs that validated clean
and do not compile or do not run: four `DoProc` call shapes and a quoted
`:INHERIT` parent. One question ends with a decision and no rule (D22). On
the production corpus no file moves between valid and invalid, and the
only new findings are 15 `iif_guard_ineffective` warnings in 11 scripts.

### Added
- **`iif_guard_ineffective`: an `IIf` whose test guards nothing** (#372).
  `IIf` evaluates both value arguments, so in
  `IIf(Empty(aRows), 0, aRows[1, 1])` the element is read when `aRows` is
  empty too, and the call raises instead of returning the default
  (verified on STARLIMS 12, where a query that matches no rows returns an
  empty array). The rule reports a read in the value argument that the
  condition would protect if it were an `:IF`: an element read behind an
  `Empty`, `Len` or NIL test of the same array, and a member read behind a
  NIL test of the same object. A read in the other argument, a test of
  the element itself, and a member read behind an `Empty` test of a
  string are not reported. Warning, on by default: a behavior change
  under D16, so a gate that requires zero findings can see it, and
  `valid` cannot. Production corpus: 15 findings in 11 scripts, 4 of them
  on an aggregate query's result, which is never empty
  ([diag.iif_guard_ineffective](catalog/diagnostics/iif_guard_ineffective.md)).
  **Downstream:** a consumer that lists the codes (a settings enum, a
  rule table) gains one.

### Changed
- **Catalog: rules checked against a run on STARLIMS 12** (#372). Every
  statement shape `unexpected_token` gained in 0.32.0 stops with a compile
  error there. A bare `DoProc` in a method of a class that includes the
  script defining the procedure is still a compile error, and
  `Me:Name(...)` reaches the included procedure, so `doproc_in_class`
  keeps no exemption. Each entry's history records it. No behavior change.
  `iif_guard_ineffective`'s two forms behind a NIL test were run too, and
  both raise.
- **Decision D22: no rule for a script-level variable read in a procedure
  entered by name** (#372). The read fails when nothing up the call stack
  declared the name, and a variable is resolved through the whole call
  stack (verified on STARLIMS 12 across scripts), so one call site cannot
  show whether it is there. On the production corpus a call-site rule
  would have reported 16 procedures, each wrongly or to no use
  ([DECISIONS.md](catalog/DECISIONS.md)).

### Fixed
- **`DoProc("Name",)` fails validation** (#372). A literal one-part name
  followed by a comma and no argument array does not compile (verified on
  STARLIMS 12), and it validated clean. `doproc_args_not_array_literal`
  now reports the comma; the fix is `DoProc("Name")` or
  `DoProc("Name", {...})`. The opt-in `trailing_skip_commas` note no longer
  reports that comma, because its message says the call works. No new
  code. The same run confirmed what the rule leaves alone: an array
  literal in parentheses, a name built by an expression, a dotted name and
  `ExecFunction` all compile with the array in a variable. Production
  corpus: no findings
  ([diag.doproc_args_not_array_literal](catalog/diagnostics/doproc_args_not_array_literal.md)).
- **Two more `DoProc` shapes that do not compile, and one that raises**
  (follow-up to #372). `DoProc("Name", (aArgs))`, a variable in
  parentheses, and `DoProc("Name",, vExtra)`, an empty array slot with
  something after it, stop with the same compile-time error as the forms
  already reported (verified on STARLIMS 12).
  `doproc_args_not_array_literal` now reports both. It also reports
  `DoProc(sName,)`: with the name in a variable the script compiles and
  the call raises when it runs. `trailing_skip_commas` no longer calls
  that comma unnecessary. Confirmed as working and left alone: commas
  after the array, a third argument after it, and an empty array literal.
  No new code. Production corpus: none of these shapes occurs
  ([diag.doproc_args_not_array_literal](catalog/diagnostics/doproc_args_not_array_literal.md)).
- **A quoted `:INHERIT` parent fails validation** (#372).
  `:INHERIT "Category.Parent";` was left unreported because its compile
  behavior was not documented. A class written that way does not compile
  (verified on STARLIMS 12). `inherit_qualified_name` now reports the
  string, in any quote style, and its message gives the statement to
  write. No new code. Production corpus: no findings
  ([diag.inherit_qualified_name](catalog/diagnostics/inherit_qualified_name.md)).

## [0.32.0] - 2026-11-25

The clean-should-compile release (#372, #375). A project that passed
`--validate --strict` did not run, and this release closes the gaps that
were found from it: a new error for a `DoProc` call that does not compile,
and `unexpected_token` findings for keyword statements and declaration
lists that used to validate clean. It also adds `ssl/lexicalTokens`, for a
client that has to tell code from a comment or a string without reading
SSL itself. On the production corpus no file moves between valid and
invalid, the new code reports nothing, and formatted output changes in 3
of 6,228 files, each of which already reports `unclosed_delimiter`.

### Breaking
- **One new code can fail validation** (D16):
  `doproc_args_not_array_literal` (#372). `DoProc("Name", aArgs)`, a
  one-part literal name with its arguments in a variable or built by an
  expression, does not compile: a literal name is bound when the script
  compiles, and that form takes its arguments only as an array literal
  (verified on STARLIMS 12).
  Write `DoProc("Name", {aArgs[1], aArgs[2]})`. A name held in a variable,
  a dotted name and `ExecFunction` are not reported. On the production
  corpus all 5,797 one-part literal calls that pass arguments already
  write them as `{...}`, so nothing there changes
  ([diag.doproc_args_not_array_literal](catalog/diagnostics/doproc_args_not_array_literal.md)).
  **Downstream:** a consumer that lists the codes (a settings enum, a
  rule table) gains one.

### Added
- **`ssl/lexicalTokens`** (#375): where an open document's comments,
  strings and keywords are, as the lexer reads them, for a client that may
  not read SSL itself and has to tell code from text. Kinds are `comment`,
  `string`, `keyword`, `text` (a `:REGION` body) and `codeBlock`; a token
  is reported whole, with a range that may span lines. The answers follow
  SSL's rules: a comment ends at its first `;`, a string has no escapes,
  and the `:` after a receiver is not a keyword. Advertised as
  `capabilities.experimental.ssl.lexicalTokens: 1`
  ([feature.lexical_tokens](catalog/features/lexical_tokens.md), D21).
  The issue asked for these as semantic-token types. They are a request of
  their own because a `string` or `keyword` semantic token would colour
  over the client's grammar.
- **Semantic tokens for the names `:CLASS` and `:LABEL` declare** (#375):
  `class` and `label`, each with `declaration`. `label` joins the legend
  as its last type, so the indices of the others do not move
  ([feature.semantic_tokens](catalog/features/semantic_tokens.md) A18).

### Changed
- **`visibility_annotation_usage` leaves a raise-only helper alone**
  (#371). The style guide prefers procedures without `/*@private;` and
  requires it on a helper that reports failure only by raising. The info
  note used to fire on both, so correct code carried a note that could not
  be cleared. It no longer fires on `/*@private;` when the procedure holds
  a `RaiseError` call that leaves it, one no `:TRY` of that procedure with
  a `:CATCH` encloses. `/*@protected;` and a helper that raises nothing
  itself are still reported, and the message now names the exception. A
  procedure that raises ahead of its own legacy `:ERROR` handler catches
  that raise, so it is not raise-only.
  Production corpus: 5 → 3 findings
  ([diag.visibility_annotation_usage](catalog/diagnostics/visibility_annotation_usage.md)).

### Fixed
- **Junk after a block keyword, and a malformed `:PROCEDURE` header, fail
  validation** (PR #376). `:ENDIF 1;`, `:NEXT i;`, `:ELSE nX := 1;`,
  `:ENDPROC Run;`, `:PROCEDURE 123;` and `:PROCEDURE Run Extra;` all
  validated clean, and so did an `:ENDIF` whose `;` was missing before the
  next statement. The parser carries no expression for these statements,
  so nothing judged what followed the keyword. `unexpected_token` now
  reports the first token after such a keyword that is not its `;`, and
  the first token of a `:PROCEDURE` header that is not the name or the
  `;`. No new code. Production corpus: all 53,343 such keywords and all
  7,488 procedure headers already have the strict shape; one new finding,
  in a file that already failed validation. Found by
  `FuzzFormatRangeStable`, whose failing input is now a regression seed
  ([diag.unexpected_token](catalog/diagnostics/unexpected_token.md)).
- **A malformed declaration list or name header fails validation**
  (PR #376). The same gap, in the other statements the parser does not
  model. `:DECLARE 1;`, `:DECLARE nA nB;`, `:DECLARE nA,;`, `:PUBLIC;` and
  `:PARAMETERS "x";` validated clean, and so did `:CLASS A B;`,
  `:INHERIT;`, `:REGION;` and `:INCLUDE Lib.A Lib.B;`. `unexpected_token`
  now judges a `:DECLARE`, `:PARAMETERS` or `:PUBLIC` list as names
  separated by commas, and reports a missing name or a second word in
  `:CLASS`, `:REGION`, `:INHERIT` and `:INCLUDE`. The name itself is not
  judged, so a dotted name and a name the lexer cannot read whole are
  left alone. Production corpus: one new finding, in a file that already
  failed validation.
- **A name ending in `Base` or `Me` is not the keyword** (PR #376).
  `:INHERIT Rules.Level2Base;` reported `base_standalone`, and
  `:INCLUDE Lib.Round2Me;` reported `me_outside_class`: the lexer splits a
  dotted name at a digit or an underscore, and the last piece read as the
  keyword. No such name occurs on the production corpus.
- **A bracket left open no longer pushes the rest of the file in**
  (#375). A `(`, `{` or `[` that its statement never closed stayed open
  past the statement's `;`, so every later line was laid out as its
  continuation. Range formatting such a line answered for every line to
  the end of the file. A `;` now ends the statement's brackets with it:
  a range on the line is answered for that statement only, and a full
  format keeps the indentation of the statements after it. This changes
  formatted output only for a file that already reports
  `unclosed_delimiter`: 3 of 6,228 files on the production corpus
  ([feature.formatting](catalog/features/formatting.md) A15,
  [fmt.indent_style](catalog/formatting/indent_style.md)).
- **CONFIGURATION.md matches the VS Code extension 1.26.0** (#365): §10.2
  maps `ssl.diagnostics.maxScriptBytes`, which the extension has
  contributed since 1.26.0, and no longer lists it as not settable.

## [0.31.0] - 2026-11-18

Class edges in `ssl/callGraph`, so a client that draws the graph shows how a
project built on classes hangs together: what creates an object, what calls
its methods, and which class inherits which. The request's shape version
stays 1. The CLI and the formatter's output are unchanged.

### Added
- **Class edges in `ssl/callGraph`** (#369): `CreateUdObject` from the
  procedure that creates an object to its class file, `Inherit` from a class
  file to the parent its `:INHERIT` names, and `Method` from the procedure
  holding `Me:Name()`, `Base:Name()` or `oVar:Name()` to the method, in the
  class or the nearest ancestor that declares it. A variable counts only
  when every assignment to it in that procedure is a `CreateUdObject` of one
  class. A class that is not in the workspace is an `unresolved` node. The
  kinds are new and the shape version stays 1, so a client that reads only
  the four call kinds should skip the ones it does not know
  ([feature.call_graph](catalog/features/call_graph.md)).

## [0.30.0] - 2026-11-03

Semantic tokens, so a client that highlights with a TextMate grammar can
colour the names a grammar cannot tell apart. Editors whose theme has semantic
highlighting on will show names differently. The CLI and the formatter's
output are unchanged.

### Added
- **Semantic tokens** (#366): `textDocument/semanticTokens/full` and `/range`
  colour the names a TextMate grammar cannot tell apart: procedures,
  parameters, `:DECLARE` locals, `:PUBLIC` variables (a `public` modifier),
  predefined globals, built-in functions and classes, members, the
  `DoProc` / `ExecFunction` targets that resolve, and undeclared names (an
  `unknown` modifier that agrees with `undeclared_variable`, whether or not
  that check is on). Keywords, strings and comments stay with the grammar. A
  theme with semantic highlighting on will change how names look in editors
  that already use this server
  ([feature.semantic_tokens](catalog/features/semantic_tokens.md), D20).

## [0.29.0] - 2026-11-03

Two custom requests for clients that draw the server's own view of a
script, a size limit, and refreshed element metadata. `ssl/syntaxTree` and
`ssl/callGraph` serve SSL Studio's blocks and graph views and are
advertised under `capabilities.experimental.ssl`. `--validate` gains one
warning code, `script_size_ceiling`, which reports a file over 50 KB. The
CLI flags and the formatter's output are unchanged.

### Added
- **`script_size_ceiling`, warning** (#358): a file over
  `ssl.diagnostics.maxScriptBytes` bytes (default 51,200, which is 50 KB; `0`
  disables it) is past the limit ssl-style-guide sets. Unlike
  `script_size_review`, every file is measured: server scripts, class files
  and data sources (SSL or SQL), test scripts included. The size is the
  file's bytes as the server receives it, line endings included, so a CRLF
  file counts one byte more per line than the same file with LF. It reports
  once, on line 1. In the production corpus, 27 of 6,228 files are over the
  limit.
- **`ssl/syntaxTree`** (#359): the statement-level tree of an open
  document's current parse, with its version, for clients that draw a
  script's structure (SSL Studio's blocks view). Procedures, comment regions,
  `:REGION` blocks, control flow with its branches, statements, comments,
  doc blocks, the banner, blank-line runs and error nodes; the nodes and the
  whitespace between them cover the document exactly
  ([feature.syntax_tree](catalog/features/syntax_tree.md)).
- **`ssl/callGraph`** (#360): scripts, procedures and data sources
  joined by their `DoProc`, `ExecFunction`, `RunDS` and `:INCLUDE` calls,
  resolved as go to definition resolves them, with unresolved targets as
  nodes. Whole workspace, or scoped to a document or procedure, a depth and
  a direction ([feature.call_graph](catalog/features/call_graph.md)).
- Both are advertised under `capabilities.experimental.ssl`, each with the
  version of its result's shape ([D19](catalog/DECISIONS.md)). Neither
  changes the CLI contract.

### Changed
- **`script_size_review` gives the style guide's new advice** (#358): *"Check
  its responsibilities and move each one that stands alone into its own
  script"*, in place of putting regions first. The thresholds and severity
  are unchanged.
- **Element metadata refreshed** from starlims-ssl-reference@27b6931. Hover
  carries the reference's new caveats:
  - `++` and `--` evaluate left to right; using one twice on the same
    variable in an expression depends on that order.
  - String `-` trims only trailing spaces, not a trailing tab.
  - `.NOT.` binds before a comparison: `.NOT. s = "AB"` raises an error on
    a string, so write `.NOT. (s = "AB")`.
  - `.AND.` groups before `.OR.`.

## [0.28.2] - 2026-10-15

A follow-up to the v0.28.1 formatting fix (#355). Formatting no longer adds
a `;` after a stray closing delimiter, and range formatting a keyword line
after code that does not parse agrees with a full format. Nothing in the
CLI contract changes, and no diagnostic changes.

### Fixed
- **A stray closing delimiter no longer gets a `;`** (#355). The #351 fix
  missed a statement that starts with `}`, `)` or `]`, such as the end of a
  C-style block saved as a server script, because the parser forms no
  statement there. The `}` got a `;`, the next line then started a statement
  of its own, and formatting added an error. Found by the VS Code
  extension's corpus harness on v0.28.1: 1 file, 19 → 20 errors. A colon
  keyword line after code that does not parse is now terminated by its own
  code when nothing after it fails to parse, so range formatting the line
  alone agrees with a full format (fmt.semicolon_enforcement).

## [0.28.1] - 2026-10-14

A formatting fix (#351) and a documentation update (#350). Formatting no
longer adds errors to code that does not parse, and CONFIGURATION.md now
maps the VS Code extension 1.25.0's settings. Nothing in the CLI contract
changes, and no diagnostic changes.

### Fixed
- **CONFIGURATION.md matches the VS Code extension 1.25.0** (#350):
  - §10.2 maps the size-review settings (`maxProcedureCodeLines`,
    `maxScriptCodeLines`, `maxScriptProcedures`).
  - It notes that `ssl.diagnostics.rules` is applied by the server only, and
    that `style` no longer offers `compact`.
  - It lists the extension-only settings that never reach the server.
  - The example uses `maxConsecutiveBlankLines: 2`.
  - §4.2 records that step 1 of the `compact` removal shipped in extension
    1.25.0, so the next minor release can drop the alias.
  - The `maxNumberOfProblems` note says the extension's setting is gone.
- **Formatting no longer adds errors to lines that do not parse** (#351).
  Semicolon enforcement put a `;` on every line of code the parser cannot
  accept, such as raw SQL written outside a string. Each line then became
  a statement of its own, so one parse error became one per line. Found by
  the VS Code extension's corpus harness: 2 of 10,170 production files
  gained errors. A line end now gets its `;` only while the code since the
  last terminator parses, so a missing `;` after a statement that parses
  is still added. The lines of such a run that do not parse are left as
  written: no `;`, no re-indent, no respacing, no wrapping and no casing
  change (fmt.semicolon_enforcement).

## [0.28.0] - 2026-10-14

The atoms-of-confusion release (#339, #347). It adds four style rules for
small expression shapes that readers reliably misread. Each shape was
verified on STARLIMS 12, and the style guide set the severities. None is an
error, so nothing in the CLI contract changes. On the production corpus,
the default profile gains 3 warnings.

### Added
- **`parenthesize_mixed_logical`** (warning). An `.AND.` group that is an
  operand of `.OR.` without parentheses: `bA .OR. bB .AND. bC` is
  `bA .OR. (bB .AND. bC)`, and in `.T. .OR. X .AND. Y` neither `X` nor `Y`
  runs. Corpus: 3 findings.
- **`increment_as_statement`** (info; warning on reuse). A `++`/`--` inside
  a larger expression (`aRows[i++]`, `:WHILE ++i <= n;`) is info. It is a
  warning when the statement increments the same variable again or reads it
  (`i++ + i++`, `aSeen[i++] := i;`), because operands evaluate left to right
  and each increment lands before the next is read. Corpus (`--info`): 147,
  135 of them in the `:WHILE ++i <= n` loop idiom.
- **`one_assignment_per_statement`** (info). An assignment whose value a
  larger expression uses (`(n := 5) * 2`, `{n := 1}`, `F(n := 3)`,
  `:WHILE (i += 1) <= n;`). A pure chain (`a := b := v`) and a whole-condition
  assignment (`assignment_in_condition`'s) do not count. Corpus (`--info`):
  446, 444 of them in loop conditions.
- **`prefer_explicit_trim_concat`** (info). String `-` between two known
  strings, which trims the left operand's trailing spaces and appends.
  Suggest `Trim(a) + b`. `s`-prefixed names count only with
  `--hungarian-types`. Corpus: 0.

## [0.27.0] - 2026-10-14

The verified-behavior release. It adds diagnostics for run-time behaviors
verified on STARLIMS 12, applies the style guide's severity decisions, and
adds its new size review triggers. On the production corpus, the default
profile goes from 4,898 to 4,832 findings, and 2 of 6,228 documents that
validated before now fail, both on real defects. Formatted output is
unchanged on the corpus.

### Breaking
- **Four codes can now fail validation** (D16). Three are new error
  codes, and one existing code is now an error:
  - `branch_literal_target` (#321): a `Branch()` target that is not a
    single string literal never jumps. On STARLIMS 12 a computed target
    falls through without an error, even when its text matches the label.
  - `non_logical_condition` (#322): a literal string, number, `NIL`,
    array or code-block literal as an `:IF`/`:WHILE`/`:CASE` condition, or
    as the left operand of `.AND.`/`.OR.`. SSL has no truthy/falsy
    coercion, so these raise at run time.
  - `array_index_whole_number` (#339): an array index that is a
    fractional literal or is computed with `/`. A non-integer index
    raises, and `/` gives a whole number only when it divides evenly.
    Wrap the index in `Integer()`.
  - `comment_text_after_terminator` is an error (#343). It reports a
    comment whose `;` strands the rest of its text as code, once, at
    that `;`.

  The new warning `parenthesize_negated_comparison` (below) also reports
  at error when the negated operand is a string or number literal.

  On the corpus, the three new error codes report nothing, and the
  comment rule's errors fall on two stranded banner lines that
  `unexpected_token` already failed. The two documents that now fail do so
  on `.NOT. 'X' $ s`, which raises on STARLIMS 12, and on a `:PARAMETERS`
  list missing its `;` (#323, under Fixed). **Downstream:** consumers that
  list diagnostic codes (the VS Code extension's slug enum, the MCP
  server) need the six new codes.

### Added
- **`parenthesize_negated_comparison`** (warning, #339). `.NOT. a = b`
  is `(.NOT. a) = b`, because `.NOT.` binds before every comparison. It is
  an error when the negated operand is a string or number literal, which
  always raises. Write `.NOT. (a = b)`. Corpus: 5 findings, which replace 5
  `dollar_string_only` warnings on the same expressions.
- **Size review triggers** (info tier, #344). `procedure_length_review`
  flags a procedure or class method with more than
  `ssl.diagnostics.maxProcedureCodeLines` code lines (default 80).
  `script_size_review` flags a server script with more than
  `ssl.diagnostics.maxScriptCodeLines` code lines (default 400) or more
  than `ssl.diagnostics.maxScriptProcedures` local procedures (default
  12). Blank and comment-only lines do not count. The defaults are the
  style guide's, measured on STARLIMS 12's base layer. Both are prompts to
  review, not limits, so they are hidden by default like
  `max_block_depth`. Corpus (`--info`): 402 and 154 findings.

### Changed
- **`comment_text_after_terminator` reports the unexpected next token**
  (#343). The tool cannot see a `;` inside a comment, only that the next
  token is unexpected:
  - Stranded text that does not parse gets one error at the comment's
    `;`. Before, it got a warning, an `unexpected_token` error and an
    `undeclared_variable` warning per word.
  - A stranded doc line that parses (`Parameters: none`) is caught after
    a single-line comment too.
  - Code after a comment's `;` that parses is valid SSL and is no longer
    reported. Corpus: 67 warnings drop.
- **`undeclared_variable` is silent on a line that does not parse**
  (#343). Prose such as `check the totals;` reports one `unexpected_token`,
  without one warning per word.
- **`dollar_string_only` defers `.NOT. "a" $ s`** to
  `parenthesize_negated_comparison`, which names the cause and the fix.

### Fixed
- **`:DECLARE nCount :DEFAULT 0;` fails validation again** (#323). It
  validated clean after the #255 re-scope of `default_on_declare_line`;
  that rule now flags a `:DEFAULT` inside an unterminated `:DECLARE` list.
  `unexpected_token` flags any other keyword inside a
  `:DECLARE`/`:PARAMETERS`/`:PUBLIC` list, which means the list is missing
  its `;`. Corpus: 1 new finding, a real missing `;`.
- **SQL formatter: a MERGE's `DELETE WHERE` stays together** (#342).
  The `WHERE` used to break to column 0, where it read as a top-level
  clause. It now stays on the `DELETE` line, indented under its `WHEN`, and
  its `AND`/`OR` conditions sit one level past the `DELETE`.

## [0.26.0] - 2026-10-13

The formatter release. A new scenario suite pins what the formatter and
validator produce for 496 realistic inputs, checks every one for
idempotence, whitespace-only changes, intact SQL placeholders, no added
errors and stable format-selection, and found the defects fixed here
(#325–#329).

A side-by-side preview of the new output against v0.25.0 was then
reviewed. That review settled the layout rules this release applies:
- brackets align their contents;
- blank lines separate logical sections;
- a comment that leads embedded SQL sits on its own line;
- MERGE `UPDATE SET` lays out like a plain `UPDATE`.

Format-selection now gives exactly what a full format does. The
diagnostics changes remove false positives and repeated findings without
changing the default profile's results on the production corpus.

Nothing in the CLI contract breaks (D16), but formatted output changes for
most files, so read **Formatting changes** first.

### Formatting changes

This release changes formatted output substantially: on the production
corpus, 3,642 of 6,228 files format differently from v0.25.0. Formatting
stays idempotent and adds no errors.

The largest changes:
- brackets and declaration lists align their contents;
- blank lines separate logical sections;
- embedded SQL packs within the line limit;
- unary operators attach to their operands;
- format-selection now matches a full format.

Each change is listed under Added, Changed and Fixed below. To adopt it:
1. Reformat each codebase in one commit that contains nothing else.
2. Add that commit's hash to `.git-blame-ignore-revs`, so `git blame`
   skips it.
3. Then turn on format-on-save or a `--format --check` gate.

Layout changes ship in announced batches like this one (DECISIONS.md D18).

### Added
- **Scenario suite** (`scenarios/`, #330). Each of 496 `.txtar` files holds
  an SSL input with its expected `--format` output and `--validate`
  diagnostics. The suite runs in `go test` through the CLI's own code
  paths, checks invariants on every input, and ratchets diagnostic-code
  coverage (139 of 141 active codes). `make scenarios-update` regenerates
  the expected sections for review.
- **Reasons on suppression comments.** A rule list may be followed by a
  reason after `--`, `—` or `:`, which matching ignores:
  `/* @ssl-disable-next-line sql_injection -- the table name is a constant;`.
- **Blank lines between sections** (`ssl.format.blankLinesBetweenSections`,
  default on). The formatter inserts one blank line at each boundary
  between logical sections of a body, following the style guide's
  `blank_line_between_sections`:
  - after the declarations;
  - before a control block that follows code, and after its closer;
  - before a section comment;
  - before a procedure's final `:RETURN`.

  It never removes an author's blank lines and adds none at the start or
  end of a body.

### Changed
- **`ssl.format.maxConsecutiveBlankLines` defaults to 2** (was 0,
  disabled). Runs of one or two blank lines are kept; three or more
  collapse to two. The VS Code extension sends its own value (0), so it
  needs a matching default change to pick this up.
- **Brackets align their contents.** Inside an unclosed `(`, `{` or `[`
  whose first item shares the bracket's line, a continuation line aligns
  with that first item:
  `:RETURN {sSampleNo, sMatrix,` then `         sRemarks};`. A bracket
  that ends its line hangs, with its items one level past the line it
  opened on, and a closing delimiter that leads a line returns to that
  line's indentation. When an item would not fit at the aligned column,
  the line wrapper breaks right after the bracket instead, and a bracket
  whose first item sits past half the line limit hangs rather than
  aligning. Continuation lines inside brackets used to sit one fixed tab
  past the statement line whatever the nesting. The formatter now allows
  up to five passes to settle, since nested alignment can take four.
- **Formatter options policy** (DECISIONS.md D18). New formatter options
  are only for compatibility or accessibility, never style preferences.
  New layout rules ship on by default, and layout changes ship in
  announced batches.
- **Wrapped declaration lists align under their first item.** The
  hanging lines of a `:DECLARE`, `:PARAMETERS` or `:PUBLIC` list now line
  up with the list's first item (the statement's indent, then spaces), as
  the style guide's `wrapped_list_alignment` rule requires. They used to
  take one continuation tab (ssl-style-guide#120). This applies to lists
  the source already wrapped and to lists the line wrapper breaks. On the
  production corpus 760 of 6,228 files reformat, and only declaration
  hanging lines move. Three data-source `:PARAMETERS p := "..."` lines
  whose long default no longer fits at the aligned column stay on one
  line.

### Fixed
- **Suppression comment syntax in the docs.** The documented form
  `/* @ssl-disable <rule>; */` left a stray `*/` after the comment, which
  is code and was reported as such, because SSL comments end at `;`. The
  correct form is `/* @ssl-disable <rule>;` (DECISIONS.md D3,
  CONFIGURATION.md).
- **Range formatting no longer corrupts multi-line statements or literal
  text** (#325). Formatting a selection used to treat one line of a
  multi-line statement as a whole statement. It added a `;` mid-statement,
  re-indented continuation lines, and upper-cased a leading `:Replace(...)`
  member call into a keyword. It also indented the interior lines of a
  multi-line string, comment, region body or code block, which changed a
  string's value. The range is now widened to whole statements, literal
  interiors keep their text, and reflowed SQL packs as it does in a full
  format. A range whose formatting never settles is declined, as a
  document is. Range-formatting each line of formatted output used to
  change 5,032 lines in a 577-file production sample; across all 4,620
  scripts it now changes none.
- **SSL formatter defects** (#326):
  - **Missing terminators:** a statement left without `;` before `:ELSE`,
    `:CASE`, `:OTHERWISE`, `:CATCH` or `:FINALLY` is terminated. Those
    keywords were treated as continuations, so the compile error was kept.
  - **Glued `===` / `!==`:** they stay one operator. Formatting split them
    into `== =`, adding an `unexpected_token` error.
  - **`:ERROR` handler bodies:** a block nested in the body keeps its
    depth. A nested `:ENDIF` used to close the handler too.
  - **`:ENDFOR`:** it closes its `:FOR`'s indent, as the validator pairs
    them. Every following line used to sit one level deep.
  - **Code-block subscripts:** a subscript stays glued to its array in a
    code-block body (`{|aRow| aRow[2]}`).
  - **Unary operators:** they attach to their operand (`- 5` → `-5`,
    `! bR` → `!bR`, `nA ++` → `nA++`).
  - **Glued keywords:** a keyword glued to its neighbors is spaced
    (`1:TO 5:STEP-1` → `1 :TO 5 :STEP -1`, `:IF(` → `:IF (`), including a
    `:STEP` or `:TO` glued to a call or name in a `:FOR` header
    (`:TO Len(aRows):STEP 2` → `:TO Len(aRows) :STEP 2`).
  - **Stray semicolons:** they stay on their statement's line instead of
    becoming lines of their own.
  - **Declaration lists started on the next line:** such a list takes one
    continuation level throughout, a comma-led line included.
  - **Procedure boundaries:** a top-level `:PROCEDURE` or `:REGION` after
    script-level code or a class header gets its blank line (schema
    `blank_lines.before_procedure`).

  On the production corpus 475 of 6,228 files format differently, most
  of them from `! Empty(...)` becoming `!Empty(...)`. No file becomes
  non-idempotent, and formatting adds no errors.
- **Embedded SQL formatting** (#327):
  - **Complex placeholders:** `?sPrefix + sSuffix?` keeps its interior
    byte for byte. The reflow respaced it to `? sPrefix + sSuffix ?`,
    which changed the expression SSL binds. Positional `?` markers are
    still never merged.
  - **Line width:** the SQL engine measures the SSL indent it sits at in
    columns, a tab counting `indentSize`. It counted a tab as one, so
    packed lines inside a procedure reached 91–94 columns.
  - **Detection:** statements led by a SQL comment, holding `COLLATE`, or
    naming double-quoted identifiers (`FROM "Orders"`) are recognized as
    SQL and reflowed. A comment that leads the statement sits on its own
    line, with the statement starting on the next.
  - **Queries ending at the limit:** these are reflowed, because the
    fits-inline test now counts the `");` that must stay on the line. The
    statement used to wrap after `:=` instead.
  - **MERGE `UPDATE SET`:** it lays out like a plain `UPDATE`, with `SET`
    ending its line and each assignment on its own line.
  - **Layout:** these now follow the SQL reference:
    - the SELECT item after a multi-line CASE starts a fresh line;
    - a parenthesized predicate group that fits (`AND (a = 1 OR b = 2)`,
      MERGE `ON (...)`) stays on one line;
    - MERGE's `INSERT`/`VALUES` lists take the block layout under their
      `WHEN`.

  On the production corpus 1,024 of 6,228 files format differently, most
  of them from narrower SQL packing. Lines over 90 columns in those files
  fall from 21,492 to 18,200. No file becomes non-idempotent, and
  formatting adds no errors.
- **Diagnostics** (#328):
  - **Multi-line comment ranges:** a diagnostic on a multi-line comment or
    string ends at the token's last character on its last line. It ran
    past the end of the first line.
  - **One finding per typo:** `undeclared_variable` no longer repeats a
    bare `AND`/`OR`/`NOT`, the `e2` of `7e2`, or the segments of an
    unquoted `ExecFunction` path. `execfunction_missing_quotes` covers the
    whole path.
  - **`NIL:ToString()`:** it reports `nil_method_call` alone, not also
    `unknown_keyword` and `unexpected_token`.
  - **Trailing skip commas:** `DoProc("P", {1},,)` no longer counts as
    surplus builtin arguments.
  - **`unused_variable`:** a variable read only inside a complex SQL
    placeholder (`?sPrefix + sSuffix?`, `?Val(nAmount)?`) counts as used,
    and class fields are not reported. Under `--strict` on the production
    corpus the rule's findings fall from 5,629 to 3,944, and every one
    removed is a false positive (class fields in 335 files, placeholder
    reads in 10).
  - **Stray colon:** a lone `:` that starts a statement (`:;`,
    `: IF x;`) is reported by `unexpected_token`.
  - **Script-level message:** `mixed_error_handling_families` names the
    script body for top-level code.
  - **`:ERROR` as an operand:** `LimsString(:ERROR)` is not a handler. The
    catalog no longer calls it a corpus-observed form, and the formatter no
    longer indents after it.

  The default profile's findings on the corpus are unchanged, and no file
  formats differently.
- **Catalog and message drift** (#329):
  - `feature.diagnostics_pipeline` now says data sources require inline
    `:PARAMETERS` defaults, as `datasource_default_required` enforces.
  - `exitcase_last_in_branch` gives `exitcase_after_return`'s severity as
    hint.
  - `hungarian_type_mismatch` writes "an array" and "an object".

## [0.25.0] - 2026-10-13

The drift audit (epic #253). A deliberate re-read of the whole project
against the SSL reference — now verified on STARLIMS 12, which this
release records as the version the LSP models (D17) — the style guide,
and a 6,228-file production corpus. The vendored reference data is
current and carries its provenance; hover, signature help and completion
read built-in documentation from it instead of hand-written text. The
`--validate`/`--format` CLI is now a specified, versioned contract (D16).

Most of the release is what the audit found. New rules report code that
does not compile and was validating clean: misplaced `:EXITCASE`, quoted
`:INCLUDE` targets, missing data-source parameter defaults, unqualified
`:INHERIT`, stray `:CATCH`/`:FINALLY`/`:ELSE`, unmatched `Branch()`
targets. Every catalog entry was re-read; false positives fell sharply
(default findings on the corpus 8,800 → about 4,900, `--strict` 27,666 →
about 11,300), and the formatter no longer alters string or comment
contents. Robustness fixes cover a server crash on emoji, UTF-16
positions, Windows and space-containing workspace paths, and parser
recovery. Several changes are breaking for `--validate` consumers; see
Breaking.

### Breaking
- **`--validate` rejects unknown flags instead of reading them as file
  paths.** A dash-prefixed argument `--validate` does not know now exits
  2, names the flag on stderr, and writes nothing to stdout. Before
  this, a consumer that passed a flag newer than its pinned binary got
  a phantom `{"file": "--new-flag", "valid": false}` entry beside a
  result computed without the flag, and exit 1 told it nothing.
  **Downstream:** a runner must treat exit 2 as a failed call, with
  empty stdout and the reason on stderr. A runner that parses stdout
  unconditionally now sees empty output where it used to see a phantom
  entry. Guards that look for `--`-prefixed `file` entries, like the one
  in the MCP server's diagnose runner, still matter for binaries older
  than this release, but this binary never produces such an entry. Pass
  `--` before any file whose name starts with a dash. `--format`
  already rejected unknown flags, and now honors `--` too (#262).
- **A `--validate` usage error exits 2, not 1.** Calling it with no
  inputs exits 2, matching `--format`, so exit 1 always means "an input
  has errors or could not be read", never "the call was wrong" (#262).
- **`code_block_structure` is an error, and `:INHERIT` placement is a new
  error code.** `{|| expr}` (a code block with no bound variable) is a
  compile-time error according to the reference, but it shipped at
  warning. A `:INHERIT` that does not directly follow `:CLASS` is also a
  compile error, and it reported only as an info-tier `class_member_order`
  note, hidden by default. That case now reports as `inherit_position`, at
  error. Neither appears anywhere in the 6,228-file private corpus, so no
  document that validated before fails now (#255).
- **`unknown_token` and `scientific_notation` are errors, so code that
  cannot compile no longer validates as `valid: true`.** When a statement
  does not parse, `unexpected_token` defers to a more specific rule that
  already names the token, and these two were warnings. A backtick, a
  `?`, or a glued `7e2` therefore produced only a warning, and
  `--validate` returned `valid: true` and exit 0. Both are now errors. A
  `--validate` consumer that gates on `valid` or the exit code sees
  failures where it saw passes before.

  Cost on a 6,228-file production corpus: `unknown_token` fires 70 times
  in 7 files, all genuinely broken code; two more files now fail
  validation. `scientific_notation` fires nowhere. `unknown_keyword` stays
  a warning, because a gap in the keyword list must not fail validation.
  `unexpected_token` no longer defers to it, so an unknown colon form in a
  position the grammar cannot accept is also reported as the parse
  failure it is (#291).

- **New error-severity codes, and one existing code raised to error.**
  Each reports code that does not compile or fails at run time, so a file
  carrying one now validates as `valid: false`: `exitcase_last_in_branch`
  (#265), `include_quoted_target` (#266), `datasource_default_required`
  (reinstated, #263) and `inline_default_outside_datasource` (#264),
  `inherit_qualified_name`, `endclass_invalid` and
  `builder_directive_outside_datasource` (#269), `empty_parameters` and
  `datasource_sql_question_placeholder` (#260), `stray_block_keyword`
  (#292). `named_sql_param_unsupported` moved from warning to error
  (#269). On the 6,228-file production corpus only
  `named_sql_param_unsupported` fires (2 files, both real bugs).
  `global_assignment` moved the other way, error to warning (#260).
  `cmd/starlims-lsp/testdata/error_codes.txt` pins the set.

### Added
- **`exitcase_last_in_branch` (error).** `:EXITCASE` is valid only as the
  last statement directly in a `:CASE` or `:OTHERWISE` branch. A
  statement after it, an `:EXITCASE` nested inside `:IF`, `:WHILE`, `:FOR`
  or `:TRY` within the branch, and an `:EXITCASE` outside any `:BEGINCASE`
  all fail to compile, and none was reported. `prefer_exitcase` still
  counts a nested `:EXITCASE`, so a clause is reported once (#265, #273).
- **`include_quoted_target` (error).** A quoted `:INCLUDE` target, such as
  `:INCLUDE "Common.Helpers";`, does not compile, and it validated clean.
  The target must be an identifier or a qualified identifier. The range
  covers the string, and the message gives the unquoted statement, so a
  client quick fix can unquote it. Go-to-definition still resolves the
  quoted form while it's being fixed (#266).
- **`datasource_default_required` is back (error), scoped to the data
  source's own parameters.** On STARLIMS 12 a data source, in SSL or SQL
  mode, fails when it runs if a script-level `:PARAMETERS` name has no
  inline `:=` default ("No default value for one or more parameters."),
  whatever the caller passes. The rule was removed in v0.16.0 because it
  seemed to flag valid production files. Those were the `:PARAMETERS` of
  procedures defined inside a data source, which are ordinary procedure
  signatures, and they are now skipped (#263, #269).
- **`inline_default_outside_datasource` (error).** `:PARAMETERS sName :=
  "a";` is valid only in a data source. In a script or procedure the
  statement takes names only and doesn't compile. This is the mirror of
  `no_default_statements_in_datasource` (#264).
- **`inherit_qualified_name` (error).** `:INHERIT BaseCounter;` doesn't
  compile: the parent must be named `Category.ClassName`. The rule was
  reserved but never implemented, because the style guide used to accept
  both forms. It no longer does (#269).
- **`endclass_invalid` and `builder_directive_outside_datasource`
  (errors).** `:ENDCLASS`, and `:DSN`/`:TABLENAME`/`:NULLASBLANK`/
  `:INVARIANTDATECOLUMNS` outside a data source, are known invalid forms.
  They were reported as `unknown_keyword` warnings, and now get their own
  codes and messages (#269).
- **`invalid_native_member` (warning).** A colon member that the reference
  documents as raising on an SSL value is reported, such as `aItems:Count`
  (`Invalid property: Count`; use `ALen()` or `:Length`), `aItems:Append()`,
  a wrong-case native member such as `dToday:year`, or any member on a code
  block. The receiver's type must be certain from structure (every
  assignment in its scope agrees), never from its Hungarian prefix, because
  real code labels .NET collections, where `:Count` is valid, with an `a`
  prefix. `++`/`--` on a value that is certainly a string is reported too
  (#267).
- **`--strict`: `invalid_sql_param` agrees with `undeclared_variable`.** A
  variable created by assignment (`sStatus := "A";` with no `:DECLARE`)
  exists at run time, and `undeclared_variable` already treated that
  assignment as a declaration, but `invalid_sql_param` reported every
  `?sStatus?` marker for it. On the production corpus `--strict` reported
  9,478 of these findings; 540 remain.
- **The `--validate` / `--format` CLI contract is written down.**
  `catalog/features/cli_contract.md` specifies the JSON schema, `valid`
  semantics, exit codes, `--stdin`, batching order, every flag, and what
  each profile (`--ds`, `--info`, `--hungarian`, `--hungarian-types`,
  `--strict`) turns on. These are the details that consumers which gate
  or score SSL with the CLI depend on and an editor never sees. Fifteen
  acceptance criteria enforce it, including two pins that fail the
  build at the moment a breaking change is made: the set of codes that
  can make `valid` false, and the JSON field sets. DECISIONS.md D16
  records the versioning policy. A break ships in a minor release under
  `### Breaking`. A new default-on warning or a profile gaining a check
  is a minor release with its corpus delta. Added fields, new flags,
  and false-positive fixes may ship in a patch (#262).
- **Every `--validate` result carries the tool `version`.** It is the
  same value `--version` prints, repeated on each per-input object so a
  consumer's logs show which binary scored them. It is an added field,
  not a wrapper: the top-level array that consumers index is unchanged
  (#262).
- **A false-positive budget for `--strict`, with its first
  measurement.** The targets are at most 1% misfires, meaning findings
  that contradict the profile's own semantics, and at most 1.5
  strict-only findings per document on corpus code that already
  validates. The current baseline misses both: 3.0 findings per
  document across 6,166 documents, about 60% of them from two misfire
  classes. `invalid_sql_param` flags a placeholder whose name the
  script assigns, a name `undeclared_variable` accepts.
  `unused_variable` flags a parameter whose only read is a `?name?`
  placeholder. Without those two classes the residual is 1.21 per
  document. The contract entry records the numbers and the known gaps
  (#262).
- **A short SQL `WHEN` predicate stays on its `WHEN` line.** `AND`/`OR`
  inside a `CASE ... WHEN` condition always broke onto new lines. A
  predicate that fits with its `THEN` now stays inline, as in the style
  guide's example; only one that overflows breaks before each `AND`/`OR`
  (#286).
- **SQL `CASE` lays out the same way in every clause.** Only a `CASE` in
  the SELECT list came out the way the compact SQL reference shows it.
  In `WHERE`, `ORDER BY` and `UPDATE ... SET` the formatter moved `CASE`
  onto its own line at the clause column with `WHEN`/`ELSE` only 2
  under it and `END` back at the clause column — reformatting the
  reference's own `WHERE CASE` example, and in `SET col = CASE` leaving
  `WHEN` left of the assignment it belongs to. A `CASE` nested in a
  `THEN` collapsed back to the outer `CASE`'s column, and a `THEN` value
  was always joined onto its `WHEN` line. Now `CASE` stays where it is
  written, `WHEN`/`ELSE` sit 4 past it, `END` aligns with it, a nested
  `CASE` starts 4 past its `WHEN`, and when any branch would overflow
  with its value inline, every `THEN` value of that `CASE` goes 4 past
  its `WHEN`. A short `CASE` inside an aggregate's argument list
  (`SUM(CASE WHEN ... END)`) stays inline, as in the reference. The
  formatter also no longer alters a token while doing this: `ELSE -1`
  had become `ELSE - 1`, which reads as a subtraction. SQL-mode data
  sources are still passed through by `--format` unchanged — that is
  intended, and `fmt.sql_in_strings` now says so (#271).
- **`--version` names the SSL reference data it was built with.** A
  second line reads `SSL reference data: <repo>@<commit> (<date>)`, from
  a new `internal/constants/data/provenance.json` that every data refresh
  updates. `go test -v ./internal/constants/` logs the same commit and
  how many days old it is. Until now nothing showed the vendored data was
  behind until someone noticed wrong hover text (#254).
- **Four rules from the reference's data-sources guide (#260).**
  - `empty_parameters` (error): `:PARAMETERS;` with no names. A parameter
    list must name at least one parameter, in any file.
  - `datasource_sql_question_placeholder` (error): a `?name?` marker in a
    SQL-mode data source. Parameters there are referenced as `@name`.
  - `nullasblank_value` (warning): `:NULLASBLANK` takes the word `true` or
    `false`. A value such as `.F.` is silently ignored.
  - `invariant_date_columns_quoted` (warning): a quoted
    `:INVARIANTDATECOLUMNS` name keeps its quotes and matches no column.
- **SQL-content checks run on SQL-mode data-source bodies (#294).** A data
  source whose body is plain SQL got only the semicolon and placeholder
  checks. It now also gets `unicode_literal_prefix`, `unjustified_collate`
  (a SQL comment before the statement is the justification) and the
  info-tier advisories that read only SQL text: `sql_comma_join`,
  `sql_legacy_outer_join`, `sql_inconsistent_alias`, `sql_dialect_mix`
  and `sql_select_star`.
- **`equals_empty_string` reports `x = ""`, a comparison that is always
  true.** For strings, `=` is a prefix match that is true whenever the
  right operand is empty, so `:IF sStatus = "";` takes its branch for every
  string value. It was reported only by `equals_vs_strict_equals` at info,
  which is hidden by default. It is now a warning. `"" = x` is a correct
  emptiness test and stays silent, and so does a bare `x = "";` statement,
  which is a mistyped assignment. There are two findings in the private
  corpus, both in conditions (#255).
- **`stray_block_keyword` reports a middle clause keyword outside its
  block.** `:ELSE` outside an `:IF`, `:CATCH` or `:FINALLY` outside a
  `:TRY`, and `:CASE` or `:OTHERWISE` outside a `:BEGINCASE` validated
  clean. Three catalog entries said the placement was "owned by the
  block-structure checks", but no such check existed. It is an error, and
  the owner search stops at the enclosing procedure (#292).
- **`unqualified_field_read` reports a bare read of a class field inside
  a method.** A bare name in a method never reaches the field: it raises
  `Variable [name] is undefined!` or silently reads a caller's or a
  public variable. The existing assignment rule claimed the opposite for
  reads. This is a warning and skips a read that the assignment rule
  already covers. On the production corpus: 26 findings in 5 files, each
  a field read with no local of that name (#260).
- **`--format --ds` treats input as a data source.** It mirrors
  `--validate --ds` for extensionless input such as stdin. `.ds` and
  `.ds.txt` paths imply it (#255).
- **`:REGION`/`:ENDREGION` and `:BEGININLINECODE`/`:ENDINLINECODE` fold.**
  Both are current SSL with multi-line bodies, but neither produced a
  folding range (#255).
- **Go native fuzz targets** for the lexer (`FuzzTokenize`, which also
  checks the token stream is lossless), the structural and expression
  parsers (`FuzzParse`, `FuzzStatementExpressions`), the diagnostics
  pipeline (`FuzzGetDiagnostics`, which checks every range is well-formed)
  and the formatter (`FuzzFormat`, which checks format-twice stability,
  and `FuzzFormatRange`). They are seeded from the idempotence corpus;
  minimized findings live under `testdata/fuzz/` and run with
  `go test ./...` (#256).
- **`ssl.diagnostics.rules` accepts `"hint"`.** A rule can now be remapped
  to Hint severity, alongside `off`, `info`, `warn`/`warning` and
  `error` (#258).
- **The server advertises its position encoding.** The initialize result
  states `positionEncoding: "utf-16"` — the LSP default, now explicit
  (#258).

### Changed
- **Reference data refreshed at release** to starlims-ssl-reference
  `893fd22` (generated by ssl-style-guide `b29ec9b`): `.AND.` operand
  rules, the `Branch()` target description (a computed target never
  matches a label), and caveat text. Diagnostics on the production corpus
  are unchanged.
- **`global_assignment` is a warning** (was an error), and its message no
  longer says the assignment is impossible. The reference says nothing
  makes a predefined global read-only: the assignment succeeds and changes
  the value for every routine that reads it. That is a likely bug, not a
  failure.
- **`Request` and `Response` are never undeclared.** The reference says
  they can be read in any script, so `undeclared_variable` no longer flags
  them outside endpoint scripts (DECISIONS.md D4, amended). Completion
  still offers them only in endpoint scripts.
- **`named_sql_param_unsupported` is an error** (was a warning). A
  `?name?` marker in a positional SQL function fails or binds the wrong
  values at run time. This raises an existing code to error, so a file
  that only had this warning now validates as invalid (#269).
- **Function hover, signature help, and completion now come from the SSL
  reference instead of a hand-maintained copy.** The roughly 2,700 lines
  of curated signatures in `signatures.go` had drifted from the
  reference. The `SQLExecute` hover called its second parameter a
  "friendly name for logging", while the exceptions listed directly
  beneath named the same argument `sConnectionName`. Every type was
  `variant`, and descriptions repeated parameter names back. Signatures
  are now generated from the vendored reference: its parameter names,
  real types (`string`, `boolean or string`, ...), optional or required
  status, documented defaults, and return descriptions. The hover reads
  top to bottom as the call form, what the function does, each
  parameter, what it returns, and then the documented exceptions.
  Signature-help labels, completion snippet placeholders, and inlay hints
  use the same names, so `SubStr` now hints `sSource:` instead of
  `source:`. A test checks every function's names, types, and defaults
  against the vendored JSON. The only hand-written content left is five
  documented overrides, each filling a gap in the extracted data.
  Examples: `CreateUdObject` is shown as its three call forms rather
  than one flat parameter list, and `SortArray` gets back a parameter row
  the extraction dropped. The maximum argument count for every function
  is unchanged, so no diagnostic changes (#252).
- **Keyword, operator, literal, and `Me`/`Base`/`Constructor` hovers
  render the reference.** Each shows the published summary, its syntax
  block, and the reference's caveats and Don't list, replacing one-line
  descriptions that had gone stale. For example, `:PUBLIC` was described
  as call-stack scoped and the `Constructor` hover stated a member order
  that is only a convention. The `=` / `==` / `!=` string semantics now
  come from the reference too: `=` prefix-matches, and `!=` negates
  exact equality, not `=` (#252).
- **Endpoint, SQL-placeholder, and data-source directive hovers were
  corrected against the reference.** `Request`/`Response` no longer claim
  to exist only in endpoint scripts (they do not raise elsewhere), and
  show one merged list of caveats. A `?name?` hover says `SQLExecute`
  binds the variable's value instead of splicing it into the SQL, that an
  array expands to one `?` per element, and that no other SQL function
  substitutes named placeholders. The `:NULLASBLANK` hover warns that
  `.T.`/`.F.` are silently ignored, so write `true`/`false` (#252).
- **The bundled SSL reference data is current again.** Both vendored
  files were re-synced from `starlims-ssl-reference`, which had gathered
  two months of corrections since the last sync (2026-08-07). No element
  was added or removed (still 460). The changes are corrections to
  existing entries: 88 functions (signatures, parameter defaults and
  descriptions, return descriptions), 9 classes, 1 returned object, 4
  keywords, 8 operators, and all 8 core types. 171 elements have revised exception lists, most
  now quoting the exact runtime message. Hover, signature help, and
  completion pick these up directly. Two corrections are worth knowing:
  the `!=` operator hover now says strings compare exactly (it described
  prefix matching before), and `SSLExpando{}` is no longer offered as a
  constructor, because it does not compile (#254).
- **Hover on a core type no longer lists members it does not have.** The
  reference now documents `aValues:Append(x)`, `sValue:IsEmpty()` and the
  like as runtime errors for array, boolean, codeblock, date, netobject,
  number, and string values. Their hover says the type has no
  SSL-defined `:` members and names the function to use for each common
  task (`ALen`, `AAdd`, `Empty`, ...). `object` keeps its member table.
  The inventory generator now fails on a members table it does not
  recognize, so this cannot silently turn into empty rows again (#254).
- **The docs point at the upstream sources of truth.** `AGENTS.md`,
  `README.md`, and `docs/README.md` named a gitignored local
  `dev/ssl-style-guide/` checkout as authoritative, which had gone six
  months stale. They now point at the upstream `ssl-style-guide` and
  `starlims-ssl-reference` repos (#254).
- **The LSP names the STARLIMS version it models.** Decision D17: STARLIMS
  12 as verified by the SSL reference. A diagnostic's compile-error or
  run-time claim is judged against that, a known v11/v12 difference
  reports what fails on either version, and there is no version setting
  (#261).
- **The prose docs match the catalog again.** `AGENTS.md`, the README,
  the docs hub, ARCHITECTURE, ROADMAP, and VISION were brought up to date,
  and every SSL example in `AGENTS.md` was checked against the SSL
  reference. About twenty corrections followed. Among them:
  `CToD("2024-12-25")` returns an empty date under the default date
  format, `Eval` does not run a string, `:INHERIT` and `CreateUdObject`
  need category-qualified names, and `UsrMes` had its arguments reversed
  (#259).
An audit of inherited and legacy behavior (#257). Every compatibility
shim, alias, fallback, and setting was traced to its origin and its
consumers, and given a decision. The full record is in
`docs/reviews/legacy-inventory.md`. No setting, CLI flag, diagnostic
code, or output format changes for either distribution.
- **Two severities move to match the kind of finding (breaking for CLI
  consumers that key on severity).** `trailing_skip_commas` goes from
  hint to info, joining the opt-in advisory tier. Its catalog entry said
  it was hint "like its sibling `empty_optional_param_array`", but that
  sibling, which covers the `{}` form of the same style-guide clause
  ("omit trailing optional parameters"), was already info. It is now
  dropped by default; `--info` or an `ssl.diagnostics.rules` entry brings
  it back. `region_end_mismatch` goes from warning to hint: an orphan
  `/* endregion;` is a comment and has no runtime effect, so it is a
  style finding, not a likely bug. Across 6,228 production files that
  moves 10 findings from warning to hint and drops 32 hints from the
  default output. No file changes `valid` (#255).

- **Catalog authority now mirrors the style guide's rule records.**
  `not_preferred_operator` → `style_only`, `runsql_non_dml` →
  `advisory`, `single_catch` → `authoritative`, `step_spacing` and
  `trailing_skip_commas` → `style_only`. Each entry had been written
  before the style guide grew a record for its rule. `spaced_skip_commas`
  and `trailing_skip_commas` now cite `lints.parameter_skipping_style`.
  The two stay separate rules: they transcribe different clauses of that
  lint and have different fixes (#255).
- **`sql_injection` now judges the whole first argument, not its first
  token.** The rule reads the argument's expression tree. It flattens the
  `+` chain and reports the call when a string literal (SQL text) meets a
  runtime value. Concatenating constants only (`"SELECT …" + " WHERE …"`)
  no longer warns, because no runtime value reaches the SQL. A leading
  `BuildStringForIn(...)` no longer hides a value spliced in later in the
  same chain. A leading call (`Upper(sSql) + "…"`) or a parenthesized
  argument is no longer missed. On a production corpus the default
  surface drops by 50 warnings, all of them constant-only concatenations,
  and 2 real splices are newly caught (#255).
- **`sql_select_star` no longer flags `EXISTS (select * …)`.** An
  existence probe never reads its columns, so the coupling concern does
  not apply. The catalog entry already listed it as a non-goal while the
  code flagged it. These probes were 301 of the corpus's 447 hits. The
  rule is now linked to the schema's `lints.performance.avoid_select_star`
  (#255).
- **Catalog authorities now mirror the style guide.**
  `udobject_array_in_clause` is `authoritative`, as its style-guide
  record says. `sql_literal_splice` is `advisory` (the
  `prevent_sql_injection` record's Bad example is exactly this idiom).
  `sql_comma_join`, `sql_dialect_mix`, `sql_legacy_outer_join`,
  `sql_inconsistent_alias` and `sql_suspect_placeholder` are `tool`,
  because no style-guide record covers them (#255).
- **Catalog authority now mirrors the style guide record for ten
  diagnostics**, and stale severity prose left over from the info-tier
  move is corrected: `me_outside_class` and `mixed_type_operator` are
  authoritative, `missing_otherwise` and `max_params_warning` advisory,
  `max_block_depth`, `mixed_error_handling_families`, `negative_logic`,
  and `nested_iif` style_only, and `nil_in_operations` and
  `nil_not_empty_string` authoritative. No severity changed (#255).
- **The operator type checks run on the expression tree.**
  `arithmetic_type_mismatch`, `dollar_string_only`,
  `code_block_comparison` and `for_numeric_values` used to compare adjacent
  tokens. Their type heuristic read loop-counter names (`i`, `x`, ...) and
  UPPER_SNAKE constants as numbers, so `"A" $ ALLOWED_CODES` flagged. It
  also missed date arithmetic, so `dDue - 1` and `dEnd - dStart` flagged as
  well. Each operand is now a whole subtree, and the pair is judged against
  the reference's operator type tables. The rules newly cover `%`, `^`,
  `**`, same-type pairs the operator rejects (`.T. - .F.`), and the
  `!=` / `<>` / `#` comparisons of a code block, which raise at runtime
  like `==`. Real precedence also surfaces a real bug: `.NOT. "a" $ sList`
  is `(.NOT. "a") $ sList`. In the private corpus, `arithmetic_type_mismatch`
  goes from 26 findings to 10 and `dollar_string_only` from 4 to 5. The `+`
  path (`mixed_type_operator`) is unchanged (#255).
- **`default_on_declare_line` flags a `:DEFAULT` on a name that is not a
  parameter, on any line.** It used to flag only a `:DECLARE` and a
  `:DEFAULT` sharing one line. That always co-fired with
  `default_after_parameters`, misreported a default on a real parameter
  that merely shared the line, and missed the defect everywhere else. The
  slug is unchanged. Corpus: 35 findings, all in one script that already
  fails `default_after_parameters` (#255).
- **`branch_target_label` checks a literal target against the labels in its
  procedure.** A typo such as `Branch("LABEL SKP")` now flags, and so does a
  lowercase `"labelskip"`, because the keyword is uppercase and the match is
  exact. A scope that uses `:INCLUDE` is not judged (#255).
- **`error_handler_structure` checks handler placement.** It now reports an
  `:ERROR;` with nothing before it to protect, a `:RESUME;` with no
  `:ERROR;` in its procedure (which does not compile), and an `:ERROR`
  followed directly by any block boundary. None of these appear in the
  corpus (#255).
- **`invalid_limstypeex_comparison` follows the documented comparison
  semantics.** String comparison is case-sensitive and `=` is a prefix
  match, so `== "numeric"` and `= "String"` now flag, while `= "NUM"` and
  `"STRINGS" = LimsTypeEx(x)` no longer do. `<>` and `#` are checked, and
  inequality findings say "always true". One corpus document gains a
  finding and stops validating: its guard compares against `"String"` and
  can never pass (#255).
- **`base_outside_class` warns rather than errors in a procedure-only
  file**, the include-library tier `me_outside_class` has had since #171
  (#255).
- **`zero_based_array_index` on a .NET collection is an info-tier
  advisory, not a warning.** The style guide prescribes
  `dataSet:Tables[0]`, and every one of the 245 production findings was
  that path, so the default surface was warning on the prescribed form.
  A bare SSL array indexed with `[0]` is still an error. Detection now
  reads the expression tree and checks every dimension: `aRows[1][0]` and
  `aRows[0, 1]` used to be missed (#255).
- **Visibility annotations are judged the way the runtime reads them.**
  Only the exact lowercase `/*@private;` or `/*@protected;` on the line
  immediately before `:PROCEDURE` takes effect. A near-miss spelling, a
  blank line, or another comment in between leaves the procedure public.
  These cases are now `visibility_annotation` warnings, where before they
  got the info-tier "annotation in use" note. `ProcedureInfo.IsPrivate`,
  which hides private procedures from cross-file completion, uses the
  same verdict (#255).
- **`unqualified_field_assignment` sees every write form.** It now reads
  the expression tree instead of scanning for `name :=`. That adds
  `nTotal++`, element writes (`aItems[1] := x`) and the inner targets of
  a chained assignment. A method-local `:PUBLIC` now shadows the field.
  Production: 14 to 15 findings (#255).
- **Rule overrides match keys case-insensitively, and an unrecognized
  value is ignored.** `"Unknown_Token": "OFF"` now configures
  `unknown_token`, as suppression slugs already did. An entry whose value
  is not a recognized severity (a typo such as `"wraning"`) is treated as
  absent: before, it left the severity alone but still exempted an
  info-tier rule from the info gate, so a typo silently turned the rule
  on (#258).
- **`internal_error` is a cataloged diagnostic.** It gained a code
  constant and a `catalog/diagnostics/internal_error.md` entry; until now
  it was a string literal outside the catalog's code-to-entry rule (#258).
- **An unknown flag in first position exits 2 instead of starting the
  server.** `starlims-lsp --valdiate x.ssl` started the language server,
  which then waited on stdin, so a mistyped mode hung the CI job that ran
  it. Any dash-prefixed first argument that is not a mode, `--help`,
  `--version`, `--stdio` or `--clientProcessId` now exits 2 and names the
  argument on stderr. No arguments, `--stdio` (which LSP clients append),
  and `--clientProcessId[=<pid>]` still start the server.
  **Downstream:** an editor configuration that launches the server with
  some other leading flag must drop it (#258).

### Deprecated
- **`ssl.format.sql.style: "compact"`** was already a deprecated alias
  for `canonicalCompact` (#219). It now has a removal plan. First the VS
  Code extension drops it from its enum and migrates stored values. Then
  the next LSP minor release removes the alias. Nothing changes in this
  release. `--format` callers are unaffected: the CLI cannot select a SQL
  style.

### Removed
- **Dead internals, no behavior change.** Removed: the unread `root`
  argument of `Parser.ExtractVariables`, and `style != "compact"` guards
  that could no longer be false after `compact` became an alias. (The
  unread `procedures` argument of `GetSignatureHelpWithProcedures` and the
  unreachable curated signatures are left to #287, which replaces the
  curated signature data with the reference's.)
- **Dead code with no callers:** `lexer.GetTokenAtPosition`, a dead
  first pass in `GetContextAtPosition`, `isIdentifierPattern`,
  `hasSpecificHungarianPrefix`, `isAssignOp`, and the tracked root scratch
  files `count.go` and `.codex-counts.go` (#258).
- **`dev/backfill-catalog`**, the one-shot generator that seeded the
  catalog's first diagnostic entries; the catalog is written by hand now.
  `dev/` was ignored yet held two tracked tools; it now ignores everything
  but `dev/exprcoverage`, the expression-AST coverage harness, which the
  README lists (#258).
- **The formatter no longer changes string, comment or region contents.**
  The blank-line-between-blocks pass (default on) inserted a blank line
  inside multi-line strings, comments and `:REGION` bodies, which changed a
  string's runtime value; the blank-line cap collapsed blank lines there
  too. Both line-oriented passes now skip lines that start inside a
  literal (DECISIONS.md D7).
- **Range formatting reads the whole document.** Formatting a selection
  inside a multi-line comment or `[...]` string could add a `;` that ended
  the comment early. The range now widens to whole tokens.
- **No `;` after a keyword whose operand is on the next line.**
  `:IF` / `bReady;` became `:IF;`, and `:RETURN` / `nX;` changed meaning.
- **Built-in casing leaves member calls alone.** `oS:replace(...)` was
  re-cased to `oS:Replace(...)`; .NET members are case-sensitive.
- **Code-block literals:** a brace inside a string in the body no longer
  opens or closes the literal (`{|x| x + "}"}` ended early, `"{"` swallowed
  the file); `commaSpacing: false` applies inside the body.
- **Wrapping keeps the source's separators** (`commaSpacing` and
  `operatorSpacing` off are honored on wrapped lines), never breaks before
  an end-of-line comment, and stays stable on chained continuations.
- **Idempotence:** a comma before a same-line comment no longer gains a
  space on every other pass, and an unterminated nested bracket string
  (`[[a]`) is left unformatted instead of getting a `;` inside it.
- **Formatting always reaches a fixed point (#311).** A document is
  formatted until its output formats to itself (at most three passes);
  malformed input that never settles is left unchanged rather than
  rewritten differently on every save. Well-formed code is unaffected.

### Fixed
- **The formatter no longer splits a joined label.** `:LABELName;` was
  rewritten as `:LABEL Name;`, which stores different label text, so every
  `Branch("LABELName")` lost its target. On the production corpus, 15 files
  gained `branch_target_label` errors after formatting. The joined form is
  now written verbatim (reference keywords/LABEL.md).
- **`global_assignment` no longer flags qualified members.** A property or
  class field whose name matches a predefined or configured global, such as
  `oSummary:pending := 0;` (`Pending` is a status global) or
  `oContext:MYUSERNAME := ...`, belongs to its object, not to the global.
  It was reported as an error. Members after `:` are now skipped, including
  nested access and comments or whitespace around the colon. A bare
  assignment such as `Pending := 2;` is still reported, with the same range.
- **`undeclared_variable` skips label and block names.** The name after
  `:LABEL`, `:REGION` and `:BEGININLINECODE` is not a variable reference,
  but `--strict` reported it as undeclared (#272).
- **The predefined globals a base installation declares are recognized.**
  `undeclared_variable` knew only `MYUSERNAME`, so reading `CRLF`,
  `UserLang`, `sCC`, `Session` or `PublicConsts` warned under `--strict`.
  The list is now read from a vendored copy of the reference's
  predefined-globals guide. A name the guide says a base installation
  does *not* declare (`CR`, `LF`, `TAB`, `sTab`, `sSQ`, `sDQ`,
  `MYUSERID`, ...) still warns, and the message names the replacement,
  such as `Chr(13)`. `global_assignment` still checks only `MYUSERNAME`
  among them, because the application's own session code assigns the
  others (#270).
- **`unused_variable` counts `?name?` markers.** A parameter read only
  through `SQLExecute` substitution was reported as never used (#270).
- **Catalog `schema_ref`s resolve again.** Thirteen entries pointed at
  style-guide schema paths that had moved (`lints.compile_errors.*` now
  sits under `.rules`, and similar). The style guide's catalog
  cross-check now resolves every reference (#269).
- **Docs no longer call `:REGION` and `:BEGININLINECODE` "legacy".** Both
  are current, supported SSL (bodies stored for `GetRegion()` /
  `GetInlineCode()`). #28 settled that when it removed `region_legacy`,
  but several docs still said otherwise, including one that claimed the
  LSP emits an info diagnostic for `:REGION`. The keyword hover text is
  replaced by the reference's own in #287.
- **CONFIGURATION.md matches the server.** `builtinFunctionCase` defaults
  to `"PascalCase"`, not `"preserve"`. `endpointPatterns` are
  case-insensitive substrings, not globs (the old example could never
  match). `max_block_depth` is info-tier, not a warning. `unusedVariables`
  is a client setting. `signatureHelp.autoTrigger` applies only at
  startup. Section 10 now maps the VS Code extension's setting names to
  server keys instead of presenting server keys as VS Code settings, and
  Appendix A lists all settings.
- `diag.deprecated_keyword` catalog frontmatter: `authority: style_only`,
  `schema_ref: lints.deprecated_keywords`. The style guide owns the rule
  now. Behavior and warning severity are unchanged.
- **Member calls no longer trip built-in rules (D10).**
  `raiseerror_in_catch`, `runsql_non_dml`, and `trailing_skip_commas`
  found calls by scanning for an identifier followed by `(`, so
  `oLog:RaiseError(...)` inside `:CATCH`, a class's own
  `Me:RunSql("SELECT ...")`, or `s:Substring(1,)` all reported as though
  they were the built-in. They now read call sites from the expression
  tree and skip qualified calls. `runsql_non_dml` also lets a statement's
  leading literal alone decide its keyword, so
  `"INSERT INTO t " + "SELECT ..."` is no longer reported as a SELECT, and
  its write-guards see every string piece of the argument (#255).

- **`step_zero_literal` reads the whole step expression.** It checked
  only the first token after `:STEP`, so `:STEP 0 + nInc`, a step of 2,
  reported an infinite loop. The step must now be a zero literal,
  optionally negated (#255).

- **One finding per defect where two rules used to report it.** A
  C-style `PROCEDURE Name(...)` was reported both as
  `procedure_declaration_syntax` and, since the statement grammar
  landed, as `unexpected_token` on the name. `unexpected_token` now
  defers. A spaced skip-comma run that ends a call (`Foo(a, , )`) is left
  to `trailing_skip_commas`, whose fix settles both (#255).

- **Structure findings that were being masked now report.** Statements
  after a duplicate `:FINALLY` were counted as the first `:FINALLY`'s
  body, so an empty first clause escaped `finally_empty`. A second
  script-level `:PARAMETERS` flagged only when another statement came
  between the two lists; it now flags as a second block-level list
  always did. A comment beginning with the letters "region"
  (`/* Regional settings;`) opened a fold region, which also hid a later
  orphan `/* endregion;`; the marker must now be a whole word (#255).

- **A `:FOR` limit glued to `:STEP` gets a pointer at the missing
  space.** With an identifier, call, or subscript limit,
  `:TO nMax:STEP 2` parses `:STEP` as a member of the limit, and the
  header failed with a bare "Unexpected number '2'". `step_spacing` never
  saw that shape, because only a numeric limit leaves `:STEP` lexed as the
  keyword. The `unexpected_token` message now ends
  `(missing space before ':STEP'?)` (#255).

  Measured over 6,228 production files with `--info`, these fixes move
  one finding (a spaced run now left to `trailing_skip_commas`); every
  other position is unchanged.

Two follow-ups were filed rather than changed here. #291: rules that
`unexpected_token` defers to at warning severity (`scientific_notation`,
`unknown_keyword`, `unknown_token`) let a statement that does not parse
validate as `valid: true`. #292: no rule reports a stray `:CATCH`,
`:FINALLY`, or `:ELSE` outside its block.
- **A non-ASCII character in a SQL string could wipe out a file's
  diagnostics.** `udobject_array_in_clause` upper-cased the string and
  then sliced the copy by offsets into the original. Case mapping can
  change byte length: a dotless `ı` is two bytes, and its upper case `I`
  is one. Enough of them before an `IN (?oX:aIds?)` placeholder sliced
  past the end, and the panic guard replaced every diagnostic in the file
  with a single `internal_error`. The lookback now upper-cases ASCII
  only, so offsets stay aligned (#255).
- **Placeholder ranges are right in multi-line SQL strings.**
  `udobject_array_in_clause`, `complex_sql_placeholder` and
  `invalid_sql_param` put the range on the string's first line, at a
  column past its end, wherever the placeholder actually was. Multi-line
  strings are the style guide's layout for SQL, so this was the common
  case, and it also misplaced the extension's quick-fix. The three
  checks now share one helper that follows the string's newlines (#255).
- **`unicode_literal_prefix` no longer flags `'N'`.** The check was a raw
  `\bN'` regex. The quote before `N` counts as a word boundary, so every
  `'N'` flag literal matched, along with `?'N'?` placeholders and `N'`
  text in SQL comments. It now runs on the SQL lexer's token stream: an
  `N` word directly followed by a quoted literal. On a production corpus
  it went from 691 hits to 0; none of the 691 was a real `N'…'` literal
  (#255).
- **`unjustified_collate` ignores `COLLATE` inside SQL literals and
  comments.** It now matches the lexed SQL word rather than a regex over
  the raw string (#255).
- **`sql_literal_splice` no longer counts an apostrophe in a SQL
  comment.** `-- it's fine` read as an open literal. That flagged a
  splice where nothing was concatenated, and it also hid every other SQL
  advisory on that string. Quotes are now counted on the SQL lexer's
  stream, outside comments, and only a piece that is an operand of `+`
  counts as a splice (#255).
- **`sql_inconsistent_alias` no longer reads a `TOP 10` count as a
  column.** `select top 10 col, x as y` treated `10 col` as a bare alias
  and flagged a consistent list. The whole TOP clause (`TOP n`,
  `TOP (n)`, `PERCENT`, `WITH TIES`) is now skipped (#255).
- **`mixed_type_operator` reads the operator's real operands, and stops
  guessing types from elsewhere in the file.** The `+` check looked at
  the token on each side of the operator and typed names from a
  file-wide record of their last assignment, so a `vValue := 0;` in one
  procedure made `vValue + " units"` in another a "numeric + string"
  mismatch, and an assignment *after* a use typed the use. It also read
  constant-style names (`MAX_ROWS`) and loop counters as numeric, and
  flagged `date + number`, the one mixed pairing `+` supports. The rule
  now runs on the expression tree: operands are typed from literals,
  strict Hungarian prefixes, documented builtin return types, and nested
  operations, and nothing is inferred from assignments. Precedence is
  honored (`nCount * 2 + sLabel`), a call on the left is typed as one on
  the right always was (`Upper(sA) + 1`), and `"a" + nCount + "b"`
  reports once rather than twice. Measured over 6,228 production SSL and
  data-source files, 3,723 reports became 108; 3,554 of the removed ones
  were constant-style names typed numeric, and the 68 new ones are
  prefixed names whose type the assignment record had overridden (#255).
- **`max_block_depth` follows the indentation a reader sees.** A
  `:CASE`/`:OTHERWISE` arm counted as a level of its own, so a
  `:BEGINCASE` cost one level more than an `:IF` whose body sits at the
  same indentation, and every `:ELSE`/`:CATCH`/`:FINALLY` body of an
  over-deep block was reported again on top of the block. Branch bodies
  now sit at the depth of the block they continue and are never reported
  themselves: one diagnostic per offending block. On the production
  corpus 3,786 reports became 1,059, with none added (#255).
- **`negative_logic` requires the negation to govern the whole
  condition.** `:IF .NOT. bDone .AND. bReady;` is
  `(.NOT. bDone) .AND. bReady` — unary operators bind tighter than every
  binary one — so swapping its branches cannot remove the negation the
  rule asks to drop. The condition is now read from the expression tree
  (75 of 895 corpus reports) (#255).
- **`nil_in_operations` no longer double-reports a member call on NIL.**
  In `1 + NIL:ToString()` the nearest token to the `+` is NIL, but the
  operand is the member call, which `nil_method_call` already reports.
  The rule now reads operands from the expression tree and fires only
  when the operand is the NIL literal itself. Severity stays `warning`;
  whether a guaranteed runtime failure should be `error` is an open
  question on #255.
- **`mixed_error_handling_families` sees a script's own handler.** Each
  `:PROCEDURE` boundary also closed the top-level span, so a script's
  `:TRY` before its procedures and its `:ERROR;` handler after them —
  where the grammar puts a legacy handler — never met. All top-level
  code is now one span (#255).
- **`nested_iif` reports each nested call once.** At three or more
  levels an inner `IIF` was reported once per enclosing `IIF`, as
  identical diagnostics on one range (#255).
- **`max_params_warning` is ranged on the procedure name**, not on the
  start of the `:PROCEDURE` line (#255).
- **Member access no longer trips `base_standalone` or
  `createudobject_builtin_misuse`.** `oUri:Base` and
  `oFactory:CreateUdObject("Email")` are members of some other object and
  never warn (D10) (#258).
- **One typo, one finding.** `bA AND (bB)` and `NOT (bA)` no longer also
  report as `direct_procedure_call`. The operand after a prefix bare `Not`
  no longer also reports as `unexpected_token`. An `:ENDFOR` that closes a
  `:FOR` no longer leaves `unclosed_block` on the loop. An unquoted
  `ExecFunction(Module.Proc)` path no longer also reports
  `dot_property_access`. `:CATCH` with a missing `;` says so, instead of
  calling the next statement an exception variable (#255).
- **`assignment_in_condition` ignores bracketed assignments.**
  `:IF (oRow := Fetch()) != NIL;` is the deliberate assign-and-test form
  and no longer warns (#255).
- **`dot_property_access` covers call and subscript receivers.**
  `GetObj().Name` and `aRows[1].Name` were only an `unknown_token` warning
  (#255).
- **Catalog audit of the a–l diagnostic entries.** `authority` is
  corrected on 36 entries to match the style-guide record that enforces
  each one, 10 resolving `schema_ref`s are filled in, and stale rationale is
  rewritten. That includes `datasource_sql_semicolon`'s, which argued for a
  warning the rule does not report. Data-source fences now carry the inline
  `:PARAMETERS` defaults a data source requires (#255).
- **One mistake, one finding, across the structural rules (#255).**
  - An empty `:TRY` body is reported once, not twice.
  - `:ENDFOR` no longer also reports its `:FOR` as unclosed.
  - A stray `:ENDIF` inside a procedure is `unmatched_block_end`, as it is
    at top level, instead of "does not match ':PROCEDURE'".
  - A missing inner closer (`Len(aV[1);`) is one unclosed `[`.
  - An extra closer (`{a, b}});`) is one unmatched `}`; each of these
    last two used to produce two errors.
  - An unterminated string after an operand is reported only by
    `unterminated_string`.
- **A leading UTF-8 byte-order mark is no longer an unknown token.**
  Files read from disk by `--validate` reported it, and the formatter
  writes it back unchanged (#255).
- **Dot-style access after a call or a subscript is named as such.**
  `oObj:Get().Value` and `aRows[1].Value` are `dot_property_access` with
  its colon fix-it, not a generic `unknown_token` (#255).
- **Rename and references no longer cross into a different symbol of
  the same name.** With a workspace open, the server chose the
  procedure's cross-file path from the spelling alone. Renaming the
  member in `oRec:CalcTotal`, or a script-level variable named like a
  procedure, renamed the *procedure* in every calling file and left the
  intended name untouched. The choice now uses the identifier's role, as
  the single-file path already did. A dispatch string now counts as a
  procedure occurrence, so renaming a variable `Calc` no longer rewrites
  `DoProc("Calc")` (#255, #258).
- **Member names are no longer renameable.** A receiver's type is not
  resolved, so renaming `oA:Subject` edited every `:Subject` in the file,
  including the built-in property of an `Email{}` object. Prepare-rename
  and rename now refuse a member name. Rename also repeats prepare's
  string and comment guard for clients that skip prepare, and rejects
  `NIL` and built-in class names as new names (#255, #258).
- **Rename and references respect a procedure's own local.** Renaming a
  script-level or `:PUBLIC` variable also renamed another procedure's own
  `:DECLARE` of that name and its uses. Definition already treats that
  local as shadowing the outer name, and rename and references now agree
  (#258).
- **Rename and references use character columns after non-ASCII text.**
  Ranges were byte offsets, so `sName := "Größe" + sName;` renamed to
  `sNew` became `sNew := "Größe" + sNsNew`. Two places matched a
  lower-cased copy of a line and then sliced the original. Case mapping
  that changes byte length (`İ`, `ẞ`) could misplace that slice or panic,
  and both now search the original line (#255, #258).
- **A script that names a missing procedure no longer resolves to another
  script.** When `Cat.Script.Proc` found the script but the script lacked
  `Proc`, the workspace-unique fallback still ran and landed in an
  unrelated script that happened to define `Proc`. Go-to-definition jumped
  there, and rename treated the call site as an unambiguous caller. A
  found script that lacks the procedure now resolves to nothing, as the
  catalog always said (#255).
- **Go-to-definition fixes.**
  - A 1-part `DoProc(` whose string sits on the next line now resolves.
  - `DoProc("Helper")` written inside a comment no longer navigates.
  - A word inside an ordinary string or a comment returns nothing instead
    of jumping to its declaration.
  - Procedure locations now cover the name itself, not a guessed span
    from column 0.
  - The member of a built-in class instance (`oMail := Email{}` followed
    by `oMail:Subject := …`) is no longer treated as a UDObject property
    (#255, #258).
- **Document symbols fixes.**
  - Nested comment regions nest. A procedure inside an inner region used
    to be listed twice, once under each region.
  - Parameter children appear when a bare `:PARAMETERS` lists its names
    on the following lines, and each child now points at its own name
    instead of column 0.
  - A region's selection range now covers its name (#255).
- **Inlay hints skip member calls.** `sName:Replace("a", "b")` is a .NET
  method and `Me:Left(...)` is a class method. Both were labelled with
  the parameter names of the SSL built-in that shares their name (#255).
- **`--format` no longer leaves a marker-free script unformatted.** The
  CLI ran the data-source SQL-mode classifier on every input. That
  classifier treats content with no colon keyword and no `:=` as SQL, so
  a small script such as `usrmes( "hi" ) ;` came back untouched. The
  passthrough now applies only to data sources (#255).
- **Variable completion lists only variables in scope.** It offered every
  declaration from every procedure, duplicates included. It now offers
  the cursor's procedure's locals and parameters, script-level
  declarations, and publics, one item per name (#258).
- **The workspace index skips dot-directories.** Copies of scripts under
  `.git`, `.history`, or `.claude/worktrees` were indexed, so workspace
  symbols listed every procedure twice and cross-file resolution saw
  phantom duplicates. The background walk and watcher events now ignore
  them (#255).
- **Embedded SQL formatting no longer corrupts non-ASCII text.** The SQL
  lexer classified and copied its input one byte at a time, so any
  non-ASCII character outside a quoted literal — an accented identifier,
  a non-breaking space — came back as mojibake once the statement was
  long enough to be reflowed (the `é` of `café` came back as an invalid
  byte followed by `©`). It
  now reads whole UTF-8 sequences and carries invalid bytes through
  untouched. No file in the production corpus hit this shape, which is
  why it went unseen; the formatter fuzz target found it (#256).
- **An unclosed quote or comment inside an SQL string no longer grows the
  file on every format.** The unclosed span swallowed the newline the
  multi-line layout adds, so each pass added a blank line. SQL with an
  unterminated quote, quoted identifier or block comment is now left as
  written (#256).
- **Formatting is idempotent on a further set of malformed or glued
  inputs** found by the formatter fuzz target (feature.formatting A6):
  trailing whitespace before an end-of-file semicolon (`x := 1 ` became
  `x := 1 ;`, then `x := 1;`); an operator glued to a comma, a member
  colon, or a statement break; an operator or comma directly before an
  end-of-line comment; a colon with no receiver (`: a` was joined into a
  keyword the next pass re-read); `: =` joined into `:=`; two words
  separated only by a comment being fused; an end-of-line comment
  followed on the same line by a multi-line comment (the two swapped
  places); a glued `:ENDPROC:PROCEDURE`
  boundary missing its semicolon; continuation indent after a statement
  break inside an unclosed delimiter; and a mashed `:LABELName` followed
  by an operator. None of these occur in the production corpus, whose
  formatted output is byte-identical before and after (#256).
- **Embedded SQL formatting is idempotent on four more malformed
  shapes.** A number followed by a spaced `.` (`0 .A` was joined to
  `0.A`, which the SQL lexer re-read as the number `0.` and re-spaced to
  `0. A`); a lone `?` glued to a following unknown character or `.`,
  which the next pass paired with a later `?` as one placeholder; two
  minus signs joined into `--`, which the next pass read as a line
  comment; and multi-line SQL with an unclosed quote, which gained a
  wrapping line on every pass. A `.` now belongs to a number only before
  a digit or at the literal's end, so a trailing-dot literal such as `1.`
  still reads whole. A placeholder now opens only on a name, a quoted
  expression or the empty `??`. The production corpus formats
  byte-identically before and after, and its diagnostics are unchanged
  (#303).
- **Incremental document sync counts UTF-16 code units.** LSP positions
  are UTF-16, but the server applied edits by rune index, so every edit
  after a character outside the Basic Multilingual Plane (an emoji in a
  comment or string) landed one column late per such character and the
  server's copy of the document drifted from the editor's until the file
  was reopened. Out-of-range positions now clamp as the specification
  directs (#256).
- **Hover, definition and rename no longer crash the server on a line
  with an emoji.** Word lookup bounded the column by the line's byte
  length but indexed its characters, so on `😀x`, or at the end of a line
  holding a string with an emoji, it indexed past the end and panicked —
  and because the request handler did not recover, the whole server
  exited. Every request and notification now runs under a recover that
  logs the stack and answers with an error instead, and a panic while
  parsing a document leaves it a degraded cache entry rather than a dead
  server (#258).
- **Cursor positions after an emoji are read correctly.** LSP positions
  count UTF-16 code units; the server passed them to the providers as
  character indexes, so after a character outside the Basic Multilingual
  Plane the cursor landed one character late per such character. Every
  request position is now converted, as incremental edits already are
  (#256, #258). The ranges the server sends are the other half, below
  (#307).
- **Ranges after an emoji land where they belong.** The ranges the server
  sends — diagnostics, definition and references locations, rename and
  prepare-rename ranges, document and workspace symbols, inlay hints and
  formatting edits — carried character counts, so after a character
  outside the Basic Multilingual Plane each range started one UTF-16 unit
  early: on `sX := "😀" + Len(sY);` a range for `Len` began on `+`. Every
  outgoing position is now converted against its document's text, the
  open buffer or, for a cross-file location or edit in a closed file, the
  file on disk; a line without such characters skips the work. Three
  sources were further off and count characters now too: the reference
  search and the prepare-rename range used byte offsets, and the SQL
  lexer behind the data-source diagnostics counted bytes, so accented
  text before a match also shifted it (#307).
- **Procedure parameters are read from the declaration, not the layout.**
  A procedure's parameter list — used by hover, signature help,
  completion, document symbols, cross-file resolution and
  `max_params_warning` — was empty when the list held an inline comment,
  when a bare `:PARAMETERS` had its names on the following lines, or when
  more than a few comment lines separated `:PROCEDURE` from
  `:PARAMETERS`; inline defaults were counted as names; and a procedure
  with no `:PARAMETERS` took the script's. The names now come from the
  declaration statement (#258).
- **A script's entry parameters are found after leading procedures.** The
  entry-point `:PARAMETERS` that `ExecFunction("Category.Script")` binds
  to may follow `:PROCEDURE` blocks, as `parameters_first` already
  allows; the lookup gave up at the first `:PROCEDURE`, so such a script
  resolved to line 1 with no parameters (#258).
- **A comment inside a statement no longer removes the statement from the
  structure tree.** `:IF bA .AND. /* why;` followed by `bB;` on the next
  line lost its `:IF`, so block depth, folding and symbols saw no block
  there. In a production corpus this hid two `max_block_depth` findings
  (#258).
- **`:ENDPROC` closes its procedure even with a block left open inside
  it.** An unclosed `:IF` made the procedure run to the end of the file
  and nested every later procedure inside it (#258).
- **One unclosed bracket no longer hides the rest of the file from
  expression rules.** A statement ran to the next `;` at bracket depth
  zero, so while typing `Len(sA;` every later statement — and every call
  in it — was swallowed into one span. A `;` can never sit inside
  brackets, so it now always ends the statement (#258).
- **SQL reflow keeps prefixed strings and exponents intact.**
  `N'multi   space'` became `N 'multi   space'`, Oracle `q'[it's]'` was
  split at its inner quote, and `1.5e-3` became `1.5 e - 3`. Each is now
  one token. Non-ASCII text in reflowed SQL is decoded as UTF-8 (shared
  with #306, #256) (#258).
- **A panicking rule no longer discards every other rule's findings.**
  The recovery in diagnostic collection returned only the
  `internal_error`; it now returns everything collected before the
  panicking rule, with suppression, overrides and the info gate applied,
  plus the `internal_error`. The data-source SQL-mode path, lexing and
  parsing are now covered too (#258).
- **Procedure extraction is linear in the document.** Each procedure's
  docblock and visibility lookup scanned every token; a 500-procedure
  document now extracts about three times faster (#258).
- **A region closed by `}:ENDREGION;` is closed.** Only a line-leading
  `:ENDREGION` ended a `:REGION` body, so a template whose last line
  carries the closer ran to the end of the file: `unclosed_block` fired,
  and the code after it was hidden from every rule and from the
  formatter. A complete `:ENDREGION;` now closes the body wherever it
  sits on the line; a mid-line `:ENDREGION` without its `;` is still body
  text (#304).
- **`direct_procedure_call` warns, not errors, when a procedure calls its
  own name.** Shipped product code declares a procedure named after an
  unpublished built-in and calls the built-in from inside it, which
  compiles and works. The call may also be recursion written C-style, so
  it is still reported, at warning, and the message names both readings.
  Calling another procedure in the file is still an error (#304).
- **`comment_text_after_terminator` no longer flags an assignment to a
  keyword-named variable.** After a multi-line comment, a line such as
  `label := ...;` was read as a doc header cut in half and reported
  as an error. A keyword-named word followed by `:=` or a compound
  assignment is a statement (#304).
- **`zero_based_array_index` no longer reports a `:Tables` chain.**
  `ds:Tables[0]`, `ds:Tables[0]:Rows[0]` and the like are the .NET
  DataSet API, which no SSL class shares, and index 0 there is correct.
  They got the info-tier "verify which one this is" advisory, which was
  every `--info` finding of this rule on unmodified product code. Other
  member receivers keep the advisory (#304).
- **`nil_method_call` follows emptiness checks and early returns.** A use
  inside `:IF !Empty(v)` (or `.NOT. Empty(v)`, `v != NIL`), or after
  `!Empty(v) .AND.` in the same condition, was reported although `.AND.`
  short-circuits. A NIL assignment in a branch that ends in `:RETURN` was
  treated as reaching the code after the branch, and one in an `:IF`
  branch as reaching its `:ELSE`. On unmodified product code the rule
  goes from 5 findings to 1 (#304).
- **`undeclared_variable` no longer guesses past an unread `:INCLUDE`, or
  reports a class name.** In a file whose `:INCLUDE` could not be read
  (always the case under `--validate`, which has no workspace), the
  included script may declare any name, and most `--strict` findings in
  such files on unmodified product code were names it does declare. Such
  a file now gets no findings; in the editor, a workspace that resolves
  every include still applies the include closure. Separately, a name
  followed by `{` is a class instantiation (`FormDto{}`), not a variable
  read. Under `--strict` on unmodified product code: 328 findings to 115
  (#304).
- **Cross-file features work on Windows.** The URI-to-path conversion
  kept the slash before the drive letter (`file:///c%3A/x` became
  `/c:/x`), and the path-to-URI one dropped the slash after `file://`
  (`file://C:/x`), so the workspace index found no files at all. One pair
  of helpers now handles drive letters, percent-encoding and UNC paths in
  both directions (#258).
- **Cross-file features work in folders whose names contain a space.**
  VS Code sends `%20`-escaped URIs, and the STARLIMS export layout always
  has a `Server Scripts` folder, but the workspace index keyed files by an
  unescaped URI. Two spellings of one file meant cross-file rename skipped
  call sites, workspace symbols listed an open file twice, closing a file
  indexed it a second time (so dispatch targets turned ambiguous), Delete
  events left the entry behind, and unsaved edits never reached
  go-to-definition. Every URI a client sends is now normalized to the
  form VS Code uses, which is also the form the index builds. An
  `ssl.diagnostics.endpointPatterns` entry is matched against the file
  path as well as the URI, so `Server Scripts/API/` matches as written
  (#258).
- **The 100-diagnostic cap keeps errors.** The cap cut the rules'
  output in the order the rules ran, so a file with 110 warnings from an
  early rule lost an error a later rule reported. Diagnostics are now
  sorted errors first, then warnings, info and hints, each in position
  order, before the cap applies (#258).
- **One unparseable file no longer stops the server from starting.**
  Background indexing had no recover, so a file whose parse panicked
  killed the server on every startup. The panic is now logged and that
  file skipped. File-watcher re-indexing also moved onto the background
  worker: it ran on the request goroutine, so a large checkout held up
  every request until it finished. A Delete now also wins over a
  re-index of the same file that is still running, which could add the
  deleted file back (#258).

## [0.24.0] - 2026-09-21

The strict profile. `--validate --strict` turns on the three checks an
editor withholds because a human mid-edit has names that are
legitimately undeclared or unused — a non-interactive consumer only ever
sees finished code, where each is a defect. It costs 0.2 findings per
file on code that already validates.

Measuring it against production corpora then surfaced eight defects, and
most of this release is those. Two of them broke a stated contract:
formatting was not idempotent (A6), and in one shape grew a file by a
line on *every* pass. Two were silent — a comment closed C-style hides
the next statement, and a misplaced semicolon in a SQL data source is
rejected outright by STARLIMS rather than merely being unwise. The rest
are classification and false-positive fixes found the same way (#249).

### Added
- **`--strict` on `--validate`, enabling the three checks the editor leaves
  off.** `undeclared_variable`, `unused_variable`, and `invalid_sql_param`
  are gated off by default for a good reason — an editor reports them
  continuously while someone is mid-edit, when a name is legitimately
  undeclared or unused for the next few keystrokes. A non-interactive
  consumer never sees that state: an agent or a CI gate is handed finished
  code, where each of the three is a defect. Until now `--validate` had no
  way to say so, because it hardcoded `DefaultDiagnosticOptions()` and the
  three options had no flag.

  Measuring the profile over 1,923 SSL and data-source files put the cost
  at close to nothing on the code that matters: across the 1,509 files
  that validate without errors today, `--strict` adds 320 findings — 0.2
  per file, with 1,324 of them picking up nothing at all and the worst
  single file reporting 20. The volume concentrates instead in files that
  already fail to parse, which is where a consumer wants telling. All
  three are warning or hint severity, so `--strict` never flips `valid`
  or the exit code by itself.

  Each flag keeps one concern, as `--hungarian-types` does: `--strict`
  implies neither `--info` nor the Hungarian checks (#249).

- **A SQL bind whose name collides with an SSL keyword no longer
  misclassifies the document.** Data-source mode detection looks for
  what SQL cannot contain — a `:KEYWORD` token or a `:=` — and
  `WHERE s = :default` produced a `:DEFAULT` keyword token, so a plain
  SQL data source read as SSL. That is the loud direction to get wrong:
  every SQL reserved word in the body then reports as an undeclared
  variable.

  A colon keyword now counts only in statement-leading position — the
  start of the body or just after a `;` — which is where SSL writes them
  and where a bind never is. Binds whose name was not an SSL keyword
  were always safe; the colliding names are safe now too. Verified
  across 1,610 production data sources: no document changes
  classification (#249).

- **`datasource_sql_semicolon` is now an error, and catches the banner
  form it used to mask.** A SQL-mode data source whose banner closes
  `*/;` is rejected by STARLIMS with `Invalid SQL statement: remove any
  misplaced semicolons(;)` — confirmed against a live server. The rule
  previously hedged ("may fail on some database platforms") at warning
  severity, and the banner case was not reported at all: criterion A24
  consumed that `;` as "comment furniture" so the directive scan could
  proceed, and treated masking it as a verdict that it was harmless.

  Masking stays — the header scan needs it — but the unmasked header
  region is now checked separately, so the `;` is reported while the
  split still works. A banner closed with a plain `*/` is clean.

  The test is a separator with no statement in front of it, not the
  `*/;` spelling: the semicolon is what the server objects to, and
  keying on emptiness also catches the shapes a pattern misses — `*/`
  with the `;` on the next line, a `;` after a `--` banner, and a
  doubled `;;` between directives, all of which slipped through
  silently. A stray separator is now scanned past rather than ending
  the header scan, which used to drop the directives into the body and
  misclassify the document as SSL.

  The corpus shows why this went unnoticed: `*/;` appears in 85% of
  SSL-mode data sources, where the `;` genuinely is the SSL comment
  terminator and nothing is wrong, against 2% of SQL-mode ones — the
  distribution you would expect from a form that breaks the server.
  Across 1,610 production data sources the change reports 27
  occurrences in 17 files, taking the count that fail validation from 4
  to 23. Those 19 additional documents were already broken at runtime
  (#249).
- **`comment_swallows_code`: a comment closed C-style hides the next
  statement, and nothing reported it.** SSL comments end at the first
  `;` and at nothing else — the grammar is
  `CommentStatement ::= "/*" {Character} ";"`, so a `*/` is ordinary
  comment text with no closing effect. A comment "closed" that way
  therefore runs on to the next `;` and takes the statement in between
  with it. That code never executes while still reading as live code in
  the editor.

  `c_style_comment_closer` covered only the inert `*/;` spelling, where
  the `;` really does terminate and nothing is hidden. The spelling that
  actually hides code drew nothing: a swallowed `:PROCEDURE` surfaced
  only as a puzzling `unmatched_block_end` at some later `:ENDPROC`, and
  a swallowed `:DECLARE` or assignment surfaced as nothing at all — the
  file validated clean while behaving differently than it reads.

  The new rule reports at warning severity and names the swallowed
  fragment. It does not fire on `*/;`, on banner decoration before the
  terminator, or on SQL-mode data sources, where `/* ... */` is a real
  SQL comment. Measured over 4,842 production files it reports 74
  occurrences across 29 files (0.6%) (#249).

### Fixed
- **The strict trio no longer runs on data-source documents.** A data
  source does not follow SSL scoping: its builder directives take bare
  identifiers as *values* (`:DSN := starlims;` — `starlims` is a DSN
  name, not a variable read), its `:PARAMETERS` carry inline `:=`
  defaults, and its SQL body names columns and keywords that are not SSL
  identifiers at all. With `--strict` every data source therefore
  reported its own directives and SQL keywords as undeclared variables —
  16 findings on a five-line example, against 2 without the flag. The
  three checks are now forced off for a data-source document whatever
  the caller asks for; `checkDataSourceUndeclaredPlaceholders` remains
  the dialect's own placeholder check (#249).
- **Formatting is idempotent again (A6).** Two independent defects broke
  it, both found by formatting a production corpus twice and diffing.

  A SQL string holding an **unterminated `/*`** was reflowed as if the
  opener began a block comment: the remaining lines were swallowed into
  it and a trailing blank line was emitted, so every pass added one more
  line and the file grew *without bound*. Such content is now refused by
  `IsReformattableSQLString` and byte-preserved, alongside the existing
  unbalanced-quote guard it sits next to.

  Separately, an **orphan `*/` after a comment SSL already terminated at
  its `;`** (`/* note;*/`, which lexes as `*` then `/`) got a leading
  space from the operator path that the whitespace path did not give it
  on the following pass, so pass 1 and pass 2 disagreed. An operator
  glued to a comment now takes no leading space, making the two paths
  agree — the same fix shape as #218 for commas.

  Re-measured after both: 0 non-idempotent files across a 300-file SSL
  sample (previously 4) and 1,610 data sources (#249).
- **A data-source banner written in SSL comment style no longer
  misclassifies the document.** `SplitDataSourceHeader` masked only
  terminated `/* ... */` banners, so a `/*` closed by `;` aborted the
  header scan outright: the header came back empty, the builder
  directives fell into the body, and their `:=` read as a strong SSL
  marker. A plain SQL data source under such a banner classified as SSL
  and had its SQL body lexed as SSL — `?name?` placeholders reporting as
  unknown tokens, dotted columns as property access.

  A banner above a directive header is now treated as header furniture
  whatever comment style it uses, and the leading-unterminated-comment
  signal decides only the headerless shapes it was written for: a
  comment-only stub and an SSL data source opening with an unterminated
  comment both still classify as SSL (A16/A22 preserved). The SQL-mode
  decision is now one function shared with the diagnostics pipeline
  rather than duplicated in it. No file in a 1,610-document production
  corpus changes classification; the fix matters for the shape a
  generator can produce (#249).
- **A unary sign is no longer read as arithmetic.** `arithmetic_type_mismatch`
  took the previous significant token as its left operand without asking
  whether the operator had a left operand at all. In `{-1}` that token is
  the array literal's own `{`, which infers as an array, so a negative
  number at the head of an array literal reported "Non-numeric type in
  arithmetic operation '-': array - numeric". `{1, -2}` was unaffected,
  which is why it went unnoticed: only a *leading* sign sat next to the
  brace.

  A sign is now binary only when the previous significant token can end a
  value — an identifier, a literal, or a closing `)`, `]`, `}`. After an
  opening bracket, a comma, an assignment, another operator, or a
  keyword it is unary and no arithmetic finding applies. The fence sits
  below the NIL check so `NIL - 1` keeps reporting under
  `nil_in_operations`, and a genuine binary mismatch such as
  `sLabel - 1` still reports (#249).


## [0.23.0] - 2026-09-20

A small correction release. An explicit `+` sign in a scientific-notation
exponent turned out to be valid SSL, contrary to the style guide, which
is corrected in schema 1.7.2: the lexer now reads `9.0E+1` as one number
instead of leaving its pieces unreported, and `scientific_notation` keeps
the author's sign in its suggestion. It also pins unary plus, which SSL
does not have, as `unexpected_token`'s finding, with a fence and a test
(#244).

### Fixed
- **An explicit `+` exponent sign is valid SSL, and the LSP now reads it.**
  The lexer refused to fold `9.0E+1` into a number, stopping at `9.0` and
  leaving `E`, `+`, `1` that no rule reported: `scientific_notation` only
  handles the shapes lacking a decimal point, and `unexpected_token`
  deferred to it. So the decimal form drew nothing at all, while `9E+1`
  drew a suggestion to drop a sign that was never invalid. Now `9.0E+1`
  and `1.5e+3` lex as one number, `scientific_notation`'s suggestions keep
  the sign the author wrote (`9E+1` → `9.0E+1`), and `unexpected_token`
  defers only for the shapes `scientific_notation` really reports, so a
  well-formed number glued to a stray `E` (`2.0E+nVar`) is reported. The
  style guide's "explicit plus signs are not supported" clause is its
  error, tracked in ssl-style-guide#73; its decimal-point and
  leading-digit requirements stand. (#246)

## [0.22.0] - 2026-09-20

Closes the silence behind issue #240. Four kinds of broken code validated
clean — `:FOR EACH x IN y;`, a line of English prose, `foo bar baz;`, a
statement missing its `;` — because the parser computed that each was
incomplete and nothing surfaced it, and an unterminated string swallowed
the rest of a file without a word. Two always-on errors now report them,
anchored on the offending token or the unclosed opener. The production
corpus shaped both: assignment turned out to be an expression in SSL,
strings turned out to span lines, and the one false positive the corpus
exposed — a call chain continued on the next line — was the lexer's, not
the code's, and is fixed here too.

### Added
- **`unexpected_token` diagnostic** (error, always on): the first token in
  a statement that the SSL statement grammar cannot accept, anchored on
  that token with a message naming it and what was expected
  (`Unexpected identifier 'is' - expected an operator or ';'`). Closes
  the gap behind issue #240, where `:FOR EACH x IN y;`, a line of English
  prose, `foo bar baz;`, and a statement missing its `;` before the next
  line all validated clean: the expression parser already knew each one
  was incomplete and threw the knowledge away. The `:FOR` header is held
  to its one shape (`:FOR i := a :TO b [:STEP c];`) with the expected
  piece named, and `:FOR EACH` gets told SSL has no such form. It is
  declaration-independent — LIMS accepts undeclared variables; what it
  rejects is a token after an expression that is not a valid
  continuation — and it defers to the lexer- and operator-level rules
  that already name the same token, so a mistake is reported once. Being
  an error, it is the first #240 finding that flips `--validate`'s
  `valid` flag. Catalog: `diag.unexpected_token`.
- **`unterminated_string` diagnostic** (error, always on): a string
  literal that reaches end of file without its closing `"`, `'`, or `]`,
  reported on the opening delimiter
  (`Unterminated string literal - expected a closing '"' before end of
  file`). SSL strings span lines — the production corpus closes 18,006
  of them across a line break — so an unterminated one swallows the rest
  of the file by the language's rule, and until now nothing said so: in
  issue #240 the apostrophe in "doesn't" hid a trailing `.` that
  `unknown_token` would have caught and every statement after it. The
  lexer now records whether it saw the closer (`Token.Unterminated`),
  which is the only exact source — a bracket string's text can end in
  `]` and still be open (`[[a]`). Catalog: `diag.unterminated_string`.

### Changed
- **`StatementExprs.Complete` is stricter.** A tree containing an
  `ExprUnknown` (a dangling operator, a broken argument list) no longer
  counts as complete, so tree-driven rules make no claims about it; a
  final statement ending at end of file without `;` now does count as
  complete, and a bare `:RETURN;` yields no statement rather than an
  incomplete one. `StatementExprs` gains `Unexpected` and `Expected`.
- **The expression AST accepts assignment as an expression** in every
  value position — chained (`a := b := c;`), as an array-literal element or
  call argument, as a `:RETURN` value, in a condition — mirroring what LIMS
  compiles (a production corpus of 6,228 files uses the chained form in
  twenty places). The tree carries it as a binary node nesting to the
  right; typing already read a `:=` node as its right-hand value. Only a
  statement's own left-hand side is not a value position, so
  `StmtAssign` classification is unchanged.

### Fixed
- **A call chain continued on the next line is no longer mangled.** The
  lexer decided whether a `:` opens a keyword by looking only at the token
  immediately before it, so in

  ```ssl
  :RETURN txt:ToString()
      :Replace("##TITLE##", sTitle)
      :Replace("##USER##", sUser);
  ```

  each `:Replace` lexed as a keyword: `unknown_keyword` warned on every
  one, and the formatter — worse — recased them to `:REPLACE` and forced
  a `;` after the receiver line, splitting valid code into three broken
  statements. The look-back now skips whitespace and comments to the
  previous significant token, and yields to a real keyword so a lost `;`
  before a line-leading `:IF` still lexes the keyword. The parser and
  formatter treat a line-leading member-access `:` as a continuation
  (one extra indent level, no semicolon before it). Over 6,228
  production files `unknown_keyword` fired 3 times, all this shape.

## [0.21.0] - 2026-08-29

Splits the shared Hungarian gate so a consumer can take the correctness
signal without the convention audit. Measuring the pair over 6,228
production files showed `hungarian_notation` reporting 31,219 names
against `hungarian_type_mismatch`'s 477 — correct reports every one, since
53.6% of that codebase's declared names carry no recognized prefix, but a
65:1 ratio that made the pair unusable together on the LLM-facing surface.
The rules were already independent in logic; only the switch was shared.

### Added
- **`ssl.diagnostics.hungarianTypes` setting and `--hungarian-types` CLI
  flag**, gating `hungarian_type_mismatch` on its own. `--hungarian` and
  `ssl.diagnostics.hungarianNotation` keep enabling both rules.

### Changed
- **`hungarian_notation` and `hungarian_type_mismatch` are gated
  separately.** They were two independent findings sharing one switch, and
  measurement showed why that was wrong: over 6,228 production files the
  convention audit reports **31,219** names against the type check's
  **477** — a 65:1 ratio — because 53.6% of that codebase's 57,647
  declared names carry no recognized prefix. Every one of those reports is
  correct; the codebase simply does not use the convention. But sharing a
  switch forced any consumer wanting the correctness signal to accept a
  whole-codebase naming audit, which for the LLM-facing MCP surface meant
  `hungarian_notation` was >50% of the output in 40% of files and 100% of
  it in 14%.

  The two rules were already independent in logic — the type check only
  ever inspects names that already carry a prefix, so it is silent on
  exactly the code the other floods — so this splits only the gate.
  `ssl.diagnostics.hungarianNotation` no longer enables
  `hungarian_type_mismatch`; use `ssl.diagnostics.hungarianTypes` (or both).

## [0.20.0] - 2026-08-29

A single-feature release, cut so the downstream MCP binaries can reach the
Hungarian checks. `hungarian_type_mismatch` shipped in v0.19.0 gated
behind an editor setting the `--validate` CLI could not reach, which left
it unreachable for the agent and CI callers the CLI exists for; passing
`--hungarian` to a v0.19.0 binary read it as a filename and returned a
phantom failed result. This release makes the flag real.

### Added
- **`--hungarian` flag on the `--validate` CLI.** Enables the two opt-in
  Hungarian checks for that run — `hungarian_notation` (a declared name
  carries no recognized prefix) and `hungarian_type_mismatch` (the type a
  prefix promises disagrees with the assigned expression). Both are gated
  behind the `ssl.diagnostics.hungarianNotation` editor setting, which the
  CLI had no way to reach, so agent skills and CI callers could not get at
  them at all — `hungarian_type_mismatch` shipped in v0.19.0 unreachable
  from the CLI. The flag is orthogonal to `--info`: neither implies the
  other, and without a flag the CLI default matches the editor default.
  The flags are now covered by an acceptance criterion
  (`feature.diagnostics_pipeline` A28); `--info` previously had none.

## [0.19.0] - 2026-08-29

The expression-AST release. Milestone 1 of issue #184 shipped the tree
itself in v0.18.0 with no consumers; this release is what the tree was
for. Two diagnostics graduate from token scanning and Hungarian
guesswork to real call and type analysis, a new opt-in rule turns SSL's
naming convention into an enforceable type annotation, and three
correctness bugs the tree exposed are fixed — one of which, rename
rewriting `oRec:sName` properties and like-named `:PROCEDURE` headers,
silently corrupted code. Identifier resolution moved from lines to
statements, so a bare `:DECLARE` no longer hides every name it declares
from diagnostics, document symbols, rename, and the workspace index.
Every judgment the new typing makes is a definite type or "unknown", and
unknown is never evidence: the operator result matrix comes from the
element inventory rather than hand-written rules, and combinations the
language documents no result for make no claim. Verified against the
6,228-file production corpus — the default diagnostic surface is
unchanged at 8,794 diagnostics across 43 codes, with no panics and no
throughput regression. Issue #184 is closed. Downstream consumers pick
this up via the ssl-style-guide MCP binaries and vs-code-ssl-formatter
extension bumps (scope: vs-code-ssl-formatter#95 — the rule-id enum needs
the new `hungarian_type_mismatch` code).

### Added
- **`hungarian_type_mismatch`** (issue #184, opt-in): cross-checks the type
  a variable's Hungarian prefix promises against the type its assigned
  expression actually produces — `nCode := SubStr(sText, 1, 4)` stores a
  string in a number-named variable, `:DEFAULT bFlag, ""` gives a boolean
  a string default. SSL's naming convention encodes a type annotation on
  every variable; with an expression tree that annotation is enforceable,
  which is the stronger `CheckHungarianNotation` #184 proposed. Shares the
  existing `ssl.diagnostics.hungarianNotation` setting (default off) and is
  separately silenceable through `ssl.diagnostics.rules`. Both ends demand
  definite evidence, so anything partial stays silent. Corpus measurement
  over 4,620 production files: 459 hits in 272 files (5.9%).

- **Coarse expression typing** (`internal/providers/expr_types.go`,
  issue #184): literals, operator results, and builtin return types from
  the element inventory, with an opt-in mode that additionally reads
  Hungarian prefixes on identifiers and member names as type evidence.
  Every judgment is a definite type or "unknown", and unknown is never
  treated as evidence — an expression that cannot be resolved makes no
  claim rather than a guess. Binary operator results come from the element
  inventory's documented type matrix rather than hand-written rules, so a
  combination the language documents no result for (`aList + sText`,
  `nCount * sText`) makes no claim; assuming string concatenation there
  cost 94 false positives in the first corpus run.

- **`parser.StatementKind`**: `StatementExprs` now names the statement
  shape it came from (assignment, `:DEFAULT`, `:FOR` header, condition,
  `:RETURN`, bare expression), so consumers can tell them apart without
  re-reading tokens.

- **Formatter regressions inherited from vs-code-ssl-formatter**
  (`internal/providers/extension_regressions_test.go`). The extension
  removed its fallback TypeScript formatter — a corpus run showed it was
  non-idempotent on 18% of files and appended stray semicolons to SQL in
  `.ds` documents — making formatting LSP-only. That suite encoded real
  user bug reports, so the scenarios not already covered here were
  carried over: keyword casing inside an array subscript, no token
  merging across line breaks in a multi-line SQL string, an end-of-line
  comment not swallowing the next statement, wrapped lines never
  starting with a comma, qualified `Table.Column` never split on wrap,
  and semicolon enforcement across the whole block-opener family. Cases
  where this formatter deliberately differs (statement consolidation,
  comma-list wrapping with visual alignment, blank lines between `:CASE`
  arms) are recorded in the same file as decisions rather than gaps.

### Changed
- **`builtin_excess_arguments` and `format_arg_not_array` now run on the
  expression AST** (issue #184). Both rules shipped on token scanning and
  Hungarian guesswork and recorded the expression tree as their upgrade
  path; they are the tree's first diagnostic consumers.
  `parser.CollectCalls` builds a call-site index — callee, receiver, and
  argument subtrees — once per document, and `collectDiagnostics` shares
  it across every call-shaped rule.
  - `builtin_excess_arguments` now excludes a method call by it *being* a
    method call at any receiver shape (`aDocs[1]:Left(...)`,
    `GetDoc():Left(...)`), and takes each surplus argument's range from
    its own subtree.
  - `format_arg_not_array` types both sides instead of matching tokens: a
    receiver is any expression inferring to a string
    (`AllTrim(sTpl):Format`, `Me:sTemplate:Format`), and the second
    argument is judged by inferred type rather than having to be a single
    token — so `sA + sB`, `AllTrim(sA)`, `Len(sA)`, and `nCount > 3` flag
    where they were previously unprovable and silent. Identifiers now
    need a documented Hungarian prefix to claim a type, so `xThing`,
    `vThing`, and loop counters are unknown rather than presumed scalar.
  Both changes are output-identical on the 6,228-file production corpus
  (97 and 0 hits, before and after), and end-to-end `--validate`
  throughput is unchanged within run-to-run noise.

### Fixed
- **Rename rewrote unrelated symbols that merely shared a name** (issue
  #184). Rename and reference search matched identifiers by word, so
  renaming a variable `sName` also edited the property in `oRec:sName`
  and a `:PROCEDURE sName;` header — silently corrupting code the user
  never meant to touch. Go-to-definition on a member name jumped to the
  like-named local, and hover reported the local's declaration for it.
  Identifier occurrences are now classified by role from the expression
  tree (`parser.IdentifierRoles`): variable reference, member name, call
  callee, class name, declared name, or procedure header. Occurrences
  playing a different role than the symbol under the cursor are not
  references to it. Positions the tree cannot resolve stay unclassified
  and keep the prior word-match behavior, so coverage does not regress.

- **Declarations were resolved by line, so a bare `:DECLARE` hid every name
  it declared** (issue #184). `ExtractVariables` read a declaration's names
  out of an AST node grouped by line, and the undeclared check's
  declaration-site exemption asked whether a declaring keyword sat on the
  *same line*. A declaration written as

  ```ssl
  :DECLARE
      sDebugSQL,
      sSQL;
  ```

  therefore registered none of its names and exempted none of them, so
  every name flagged itself at its own declaration. Names and binding
  spans now come from `parser.CollectDeclarations` /
  `parser.DeclarationSpans`, which read the statement through its
  terminating `;`. On the production corpus this was 241 of 2,060
  `undeclared_variable` hits (11.7%); afterwards no flagged name appears
  on a declaration line anywhere in its own file. Declared names also feed
  document symbols, rename, the workspace index, and every name-shaped
  diagnostic, so the loss was not confined to one check.

- **`builtin_excess_arguments` crashed on a surplus run ending in skipped
  argument slots.** `Left(sText, nA, nB,,)` indexed the argument list at
  -1 while building the diagnostic range and panicked; the pipeline's
  panic recovery turned that into a single `internal_error` diagnostic,
  so the file lost its real diagnostics. Argument ranges now come from
  the argument subtrees, which are always well-formed.

- **Semicolon enforcement skipped bare `:BEGINCASE`.** It was the only
  block opener that never got a semicolon: the token after it is always
  `:CASE` or `:OTHERWISE`, both continuation keywords, so the lookahead
  in `needsSemicolonAtLineEnd` bailed out before deciding. `:BEGINCASE`
  takes no operand, so it is a complete statement on its own and is now
  terminated regardless of what follows — matching `:IF`, `:TRY`,
  `:WHILE`, and `:PROCEDURE`, and the `:BEGINCASE;` form the catalog
  documents throughout. No corpus impact (0 of 6,228 files change; real
  code already writes the semicolon) and full-corpus idempotence is
  unaffected.

## [0.18.0] - 2026-08-28

The production-corpus release. A private, production-representative
corpus of 6,228 STARLIMS server scripts and data sources became the
project's standing test bed, and this release is what it produced:
twelve new diagnostics from the runtime-verification issue batch
(#185–#200), the opt-in **info severity tier** for assistant/LLM
consumers (with seven new SQL advisories and four advisory
reclassifications), an adversarial formatting review
(docs/reviews/2026-08-28) whose every finding was fixed — comment
preservation, spliced-literal byte-preservation, ODBC escape atomicity,
and full-corpus idempotence (1,008 unstable files → 0) — plus the
corpus-owner-decided SQL conventions (identifier case preserved by
default, `compact` retired, `standard` reworked) and milestone 1 of the
expression-level AST (#184). Final formatter harness: zero panics, zero
content mutations, zero formatting-introduced diagnostics, zero
non-idempotent files. Downstream consumers pick this up via the
ssl-style-guide MCP binaries and vs-code-ssl-formatter extension bumps
(scopes: vs-code-ssl-formatter#95, ssl-style-guide#59 — one new
required setting, `ssl.diagnostics.infoDiagnostics`, plus
`ssl.format.sql.identifierCase`).

### Changed
- **SQL style decisions from the formatting review (#219,
  corpus-owner-decided).** Four convention changes:
  - `ssl.format.sql.identifierCase` added (`preserve` | `lower` |
    `upper`), default **preserve** — force-folding identifiers is
    dialect-conditional (it breaks queries on SQL Server case-sensitive
    collations) and rewrote the corpus's uppercase house style; the old
    always-lowercase behavior is now the `lower` opt-in. Double-quoted
    identifiers and ODBC escape interiors are preserved regardless.
  - The `compact` SQL style is retired: accepted as a deprecated alias
    for `canonicalCompact` (its half-multiline output was internally
    inconsistent).
  - The `standard` style now respects `maxLineLength` (proactive
    wrapping, previously 130+ column predicate lines) with fixed
    one-level continuation indent instead of open-paren alignment
    (DECODE arms no longer drift to column ~70).
  - A rewrite of a detected-SQL string always takes the rule-F
    multi-line form — never an in-place padded single line — so the
    string's runtime value changes only when real relayout happens.
  - canonicalCompact: the SELECT item following a multi-line group
    (DECODE/CASE/window) starts a fresh continuation line, keeping the
    alias with its block instead of packing after the closing paren.

### Fixed
- **SQL formatter: ODBC escapes and placeholders are atomic (#217).**
  Three related defects: (1) the closing `}` of an `{fn …}` escape glued
  to a following token (`}AS owner`, `}itemid` — invalid SQL on both
  target DBMSs); (2) a `?…?` placeholder whose interior holds quoted
  content was fragmented by the SQL lexer and respaced — such spans
  (including suspect corpus patterns like `?'<<username>>'?`) are now
  byte-preserved as atomic placeholders, neither legitimized nor
  rewritten; (3) case-folding reached inside escapes — ODBC type names
  were lowercased as identifiers (`SQL_VARCHAR` → `sql_varchar`) and
  scalar-function casing depended on inventory membership. Inside
  `{…}`: the marker is canonical lowercase, the function name after
  `{fn` and `SQL_*` tokens are uppercase, and every other interior
  token keeps the author's casing.
- **Formatter is idempotent over the entire production corpus (#218).**
  Format-twice differed on 1,008 of 5,136 corpus files; now zero. Five
  root causes, each with a pinned regression: (1) comma-before-closer
  spacing — the no-whitespace path wrote `,, )` while the whitespace
  path suppressed to `,,)`, oscillating forever; (2) wrap fragments of a
  line that is already a continuation indented one deeper than the
  stream formatter's fixed continuation level and were flattened back
  on the next pass; (3) trailing commas at delimiter depth 0 now count
  as statement continuations, so wrapped `:DECLARE`/`:PARAMETERS` lists
  keep their indent; (4) space before a captured end-of-line comment
  compounded with the flush's two-space separator; (5) the wrap engine
  now ignores end-of-line comments when classifying the next line,
  matching the stream formatter. The sweep also surfaced a content
  hazard, fixed here: **SQL `--` line comments in reflowed strings now
  always end their output line** — the reflow was gluing following code
  into the comment (`-- note` + `NOT EXISTS` → the DBMS reads the
  predicate as comment text).
- **Formatter: multiple end-of-line comments on one line all survive
  (#215).** The pending-EOL-comment slot merged by clobbering, silently
  deleting all but the last comment (`x := ""; /*old; /*note;` lost
  `/*old;`). Production corpus: 2 files were losing deliberately kept
  commented-out code.
- **Formatter: concatenation-continued SQL character literals are
  byte-preserved (#216).** Detected-SQL strings with an unbalanced
  single-quote count end (or begin) inside an open `'` literal continued
  across concatenation; reflowing them injected whitespace/newlines into
  literal content — malformed `{d '…'}` ODBC date escapes, `IN ('`/
  `LIKE ('` patterns gaining whitespace. 403 corpus files were exposed;
  such fragments now pass through untouched.
- **Formatter: trailing-whitespace trim no longer reaches inside
  multi-line string literals.** The post-pass trimmed line-ends inside
  string content (343 corpus files), violating the string-bytes
  contract; it now skips line-ends that fall within string, code-block,
  and region-body tokens.
- **Formatter: no forced semicolon after a bare declaration keyword.** A
  line ending in `:PARAMETERS` (list on continuation lines) received a
  forced `;`, truncating the statement and orphaning the list — one
  corpus file materialized five `default_after_parameters` errors from
  formatting alone. `:PARAMETERS`/`:DECLARE`/`:PUBLIC`/`:DEFAULT`/
  `:INCLUDE`/`:INHERIT` now count as non-statement-ending keywords.

  Corpus effect of the four fixes: formatting introduces **zero** new
  error-severity diagnostics (was 1 file), zero string-content
  mutations, and non-idempotent files drop 1,008 → 807.

### Changed
- **The info severity tier is now opt-in** (`ssl.diagnostics.infoDiagnostics`,
  default off; `--validate --info` on the CLI). Info diagnostics are
  repositioned as advisory detail — style observations and idiom notes
  aimed at assistant/LLM consumers and teams that want the full picture —
  and are dropped by default so the everyday surface stays
  errors/warnings/hints. A rule explicitly listed in
  `ssl.diagnostics.rules` always shows regardless of the gate (including
  rules remapped *to* info); that is also the per-rule promotion path.
  Hints are not gated.
- **Advisory rules moved into the info tier.** Four long-standing rules
  reclassified from warning/hint to info because they are observations,
  not actions: `max_block_depth` (complexity threshold),
  `limit_public_vars` (shared-state stance, fires on every `:PUBLIC`),
  `max_params_warning` (API-shape threshold), and `negative_logic`
  (readability preference). Together with the nine already-info rules
  and this release's additions, the tier holds eighteen rules —
  enumerated in CONFIGURATION.md §5.8.
- **`nil_method_call` understands qualification (#207).**
  `Me:oClient := NIL` no longer registers the bare member name, a
  `:`-qualified occurrence (`Me:oClient:Send()`) no longer matches
  tracked locals, and tracking resets per procedure — a teardown can no
  longer poison the whole file. Eliminated the production corpus's
  single largest false-positive class (1,391 hits, 7.3% of the run).

### Added
- **Seven info-tier SQL advisories (#220).** Observations about embedded
  SQL that the formatter cannot act on, detected over the SQL lexer's
  token stream (comments and character literals can never false-trigger)
  and all gated by `ssl.diagnostics.infoDiagnostics`:
  `sql_comma_join` (pre-ANSI comma joins — 486 corpus statements),
  `sql_legacy_outer_join` (Oracle `(+)`), `sql_inconsistent_alias`
  (mixed `AS`/bare aliases in one SELECT list), `sql_literal_splice`
  (a `'…'` literal continued across concatenation — the formatter's
  byte-preserve class and the injection surface; suggest `?param?`),
  `sql_dialect_mix` (Oracle-only and MSSQL-only idioms in one
  statement), `sql_select_star`, and `sql_suspect_placeholder`
  (a `<<…>>` template marker stacked inside `?…?`; plain `?'Y'?`
  quoted-literal placeholders are an established idiom — 271 corpus
  uses — and never flag).
- **Expression-level AST (#184, milestone 1).** New lazy expression parser
  in `internal/parser` (`ParseExpression`,
  `ExtractStatementExpressions`): precedence-climbing over the existing
  token stream, grammar-faithful to `ssl-ebnf-grammar.md` (power
  right-associative, unary binds tighter than power, member/call/
  subscript/instantiation as postfix, skipped arguments explicit,
  assignment-in-group idiom supported). Nothing runs during structural
  parsing — trees are built on demand, and unresolvable regions degrade
  to `ExprUnknown` silently. Corpus validation: 98.8% of 41,848
  expression-bearing statements across 3,300 SSL files parse complete in
  0.6s (remaining misses are non-SSL fragment content in documentation
  corpora). `dev/exprcoverage` measures this and is the regression
  harness for future grammar work. No diagnostic behavior changes yet —
  consumers arrive in later milestones.
- **`c_style_comment_closer` (#208 discussion).** Info-tier note on
  comments closing `*/;` — valid, purely stylistic (SSL never sees the
  `*/`; the `;` is the real terminator), but the `*/` encodes a wrong
  mental model of where SSL comments end. The first rule designed for
  the opt-in info tier.
- **`step_zero_literal` (#199).** Warns on a `:FOR` loop whose `:STEP` is a
  provable literal zero (`0`, `0.0`, `-0`) — the loop variable never
  advances, so the loop cannot terminate once entered. Variable or
  expression steps are left alone.
- **`exitcase_after_return` (#190).** Hints on an `:EXITCASE` that
  immediately follows a branch-level `:RETURN` inside a `:BEGINCASE` —
  the `:RETURN` already leaves the procedure, so the `:EXITCASE` is
  unreachable. A common generated/refactored pattern given the guidance
  to end every `:CASE` with `:EXITCASE`.
- **`mixed_error_handling_families` (#191).** Warns when a procedure
  combines the legacy `:ERROR;`/`:RESUME;` marker statements with
  structured `:TRY`/`:CATCH` — the legacy handler can intercept a raised
  error before the `:CATCH` sees it. Statement-position detection only:
  `:ERROR` in expression position (`LimsString(:ERROR)` in a handler, a
  corpus-observed pattern) does not count as the legacy family.
- **`runsql_non_dml` (#195).** Warns on a `RunSQL` call whose SQL begins
  (after stripping leading SQL comments) with `SELECT` or `WITH` — the
  result is silently discarded; use a result-returning API instead.
  `SELECT ... INTO` and `WITH`-wrapped DML are recognized as writes and
  left alone.
- **`unicode_literal_prefix` (#196).** Info tier: notes `N'...'` Unicode
  literal prefixes in embedded SQL.
- **`unjustified_collate` (#197).** Info tier: notes `COLLATE` in
  embedded SQL when no comment directly precedes the containing
  statement.
- **`trailing_skip_commas` (#193).** Hints on skip-commas immediately
  before a call's `)` — the runtime NIL-pads missing trailing arguments,
  so they add nothing. Interior skips (positional placeholders) and array
  literals are untouched.
- **`spaced_skip_commas` (#193).** Info tier: notes `, ,` skip-comma
  pairs written with whitespace between them; the adjacent `,,` form is
  the preferred style. Promote via `ssl.diagnostics.rules` for the
  originally proposed warning severity.
- **`format_arg_not_array` (#194).** Warns when `sFmt:Format` receives a
  provably scalar second argument (or more than two arguments) — Format
  takes ONE array holding every replacement value. Hungarian-heuristic on
  both sides; `String:Format` (.NET, legitimately variadic) is excluded.
- **`visibility_annotation_usage` (#198).** Info tier: notes every
  effective `/*@private;`//`/*@protected;` annotation for teams that
  prefer procedures unannotated; never double-reports annotations the
  always-on `visibility_annotation` rule already flags.
- **`builtin_excess_arguments` (#200).** Warns on a builtin call passing
  more arguments than the element inventory's signature accepts — the
  SSL compiler silently drops the surplus (never evaluated), so wrong
  arity survives indefinitely. Variadic and unknown-arity builtins never
  flag; `:`-qualified method calls are excluded.
- **`invalid_limstypeex_comparison` (#187).** Errors on a comparison
  (`=`, `==`, `!=`, either operand order) between `LimsTypeEx(...)` and a
  string literal outside its fixed result set (NIL, STRING, NUMERIC,
  LOGIC, DATE, ARRAY, CODEBLOCK, OBJECT, SSLVALUE) — such a guard is
  provably dead; the chronic bug is `"NUMBER"` for `"NUMERIC"`.

## [0.17.0] - 2026-08-12

A real-world-corpus false-positive batch: a validation run over ~5,200
stock SSL files surfaced eight false-positive classes (issues #164–#171),
all fixed here. The headline change makes `:REGION` bodies opaque at the
lexer — alone responsible for 27% of corpus validation failures. Also
emits stable rule codes in `--validate` JSON output (PR #172). Downstream
consumers pick this up via the ssl-style-guide MCP binaries and
vs-code-ssl-formatter extension bumps.

### Added
- **Stable rule codes in `--validate` JSON output.** Each diagnostic in the
  CLI's JSON now carries its `code` slug alongside severity and message, so
  corpus tooling can bucket failures by rule.

### Changed
- **`:REGION` bodies are opaque payload (#164).** The lexer captures
  everything between `:REGION <name>;` and a line-leading `:ENDREGION` as a
  single raw token: region bodies are stored text retrieved via
  `GetRegion()`, not SSL, so no diagnostic ever fires on them and the
  formatter passes them through verbatim. Stock scripts wrapping
  HTML/JS/XML/SQL templates in regions — 27% of corpus validation failures —
  now validate clean. An unclosed region still reports `unclosed_block`.
- **`direct_procedure_call` severity is tiered (#167).** Calling a
  `:PROCEDURE` declared in the same file keeps the error (dispatch bypass is
  provable); an unknown bare callable warns instead — it cannot be
  distinguished from a vendor built-in missing from the published inventory
  (`SetLocationSQLServer`, `LimsCleanUp`, `SetAMPM` in stock scripts, the
  largest post-region corpus bucket at 90 files).
- **`me_outside_class` warns in include-library files (#171).** A classless
  file consisting solely of `:PROCEDURE` blocks is the shape of an
  `:INCLUDE` library compiled into a class, where `Me` is valid at runtime —
  such files warn instead of erroring. Any top-level statement restores the
  error.
- **`zero_based_array_index` tracks .NET derivation (#166).** A variable
  whose most recent assignment comes from a colon member call or a
  `LimsNetConnect`/`LimsNetCast` result (`aBytes := oInt:ToByteArray();`)
  downgrades a later `[0]` to the .NET warning introduced in #152. A
  non-.NET reassignment restores the error.

### Fixed
- **`bare_logical_operator` on identifiers named And/Or/Not (#165).** The
  check was position-blind; WSDL-generated proxy classes really do declare
  members named `And`/`Or`. It now fires only in expression-operator
  positions (`And`/`Or` between operands, `Not` as prefix) — declaration
  lists, assignment targets, and member access never flag.
- **Comments ended statements in placement checks (#170).** A comment token
  mid-statement reset statement tracking in `default_after_parameters` and
  `parameters_first`, so a multi-line `:PARAMETERS` list with inline
  comments "ended" at the first comment and the following `:DEFAULT` (or the
  remaining parameters) flagged. Only `;` ends a statement now.
- **`parameters_first` contradicted `include_early` (#168).** `:INCLUDE`
  counted as a top-level statement, flagging the include-then-parameters
  pattern the style guide itself prescribes. It is a paste-time directive
  and is now placement-transparent. `:BEGININLINECODE ... :ENDINLINECODE`
  is also modeled as a scope: a named inline-code block's leading
  `:PARAMETERS` is judged against the block, not the script.
- **`global_assignment` ignored in-file declarations (#169).** A declared
  local case-insensitively colliding with a status keyword (loop variable
  `iS` vs `IS`) flagged, as did system-init scripts assigning the `:PUBLIC`
  global they just created. An in-file `:DECLARE`/`:PARAMETERS`/`:PUBLIC`
  declaration now suppresses the check for that name.

## [0.16.0] - 2026-08-08

A SQL data-source hardening batch: two new data-source diagnostics, an
inverted `.ds` classifier so SSL checks stop firing on SQL, and a cluster
of false-positive fixes for qualified names, class-method dispatch, and
.NET indexing. Downstream consumers pick this up via the ssl-style-guide
MCP binaries and vs-code-ssl-formatter extension bumps.

### Added
- **`datasource_undeclared_placeholder` diagnostic (ssl-style-guide#51/#53).**
  A `@name` placeholder in a SQL-mode data-source body with no matching
  `:PARAMETERS` declaration warns — it is not substituted and fails when the
  query executes. Structural exclusions keep `@@` system functions, declared
  placeholders (any casing), `@name` inside string literals and SQL comments,
  and `DECLARE`-scripted bodies silent.
- **`datasource_sql_semicolon` diagnostic (#154).** A bare `;` outside
  comments and string literals in a SQL-mode data-source body warns: the body
  runs as a single SQL command, and `;` statement separators are not part of
  the data-source format and may fail on some database platforms. Honors rule
  overrides; never fires outside data-source files.

### Changed
- **`.ds` files classify as SQL by default (#153).** SQL-vs-SSL detection was
  inverted. A data-source file is now SQL unless its body (directive /
  `:PARAMETERS` header split off) carries a strong, SQL-exclusive SSL marker —
  a non-directive colon keyword, a `:=` assignment, or a leading unterminated
  `/*` comment. The former structural-SQL detector rejected valid queries it
  could not distinguish from English prose (a SELECT list with implicit column
  aliases, `col alias`), leaking SSL diagnostics like `bare_logical_operator`
  onto legitimate SQL `and`. Genuine SSL data sources keep the full diagnostic
  set.
- **Zero-based indexing on .NET objects is a warning, not an error (#152).**
  The pattern is valid against .NET collections, so it no longer blocks as an
  error.

### Removed
- **`datasource_default_required` rule (#147, ssl-style-guide#48).** The
  data-source builder accepts `:PARAMETERS` without inline `:=` defaults
  (`:PARAMETERS sName, nCount := 10;` is valid), so the rule is gone — no
  default-related diagnostic fires on a defaultless data-source parameter.

### Fixed
- **`undeclared_variable` false positives on declaration names (#149, #155).**
  The qualified base name in `:INHERIT Category.ScriptName;` (#149) and the
  class name in `:CLASS Name;` (#155) were flagged as undeclared variables.
  Both are declarations, not variable uses — same skip-until-semicolon
  exemption as `:INCLUDE` paths — and no longer flag; ordinary undeclared
  identifiers still do.
- **`dot_property_access` on `:INHERIT` qualified names (#149).** The dots in
  an `:INHERIT Category.ScriptName;` base name are path separators, not
  property access, and no longer flag.
- **`doproc_in_class` on qualified script references (#151).** A qualified
  `DoProc`/`ExecFunction` dispatch to a script procedure from a class method no
  longer reports a spurious compile error — only genuinely class-targeted
  dispatch does.
- **SQL-mode classification robustness (#148, #154).** SQL data sources now
  stay SQL-classified when a column or table name collides with a SQL
  builtin-function name (`set FORMAT = …`, `delete from FORMAT`), when SQL
  comments or quoted literals contain semicolons (`'all;msoffice->pdf'`), and
  when a banner comment precedes the builder-directive header or the file is
  comment-only — cases that previously fell back to SSL parsing and drew false
  diagnostics.

## [0.15.0] - 2026-08-07

Clears the whole open-issue backlog (#132, #138–#143) in one batch:
three new diagnostics — including the first cross-file one — two
formatter fixes, data-source parity for the `--validate` CLI, and an
element-data refresh carrying the upstream error-handling doctrine.
Downstream consumers pick this up via ssl-style-guide#34 (MCP binaries,
`ssl_diagnose --ds` wiring) and vs-code-ssl-formatter#90 (extension).

### Added
- **`raiseerror_in_catch` diagnostic (#142).** From the RaiseError
  placement doctrine (ssl-style-guide#36): a `RaiseError(` call whose
  nearest enclosing `:TRY` section is a `:CATCH` block warns — the error
  handler must not become the thing that crashes. Raise-only helpers,
  `:TRY`-body raises, and nested handlers stay silent.
- **`execfunction_class_target` diagnostic (#143).** Cross-file check:
  an `ExecFunction` dispatch string that resolves through the workspace
  index to class files only errors — class files have no script entry
  point and their methods are not invokable this way
  (ssl-style-guide#42). Conservative by design: any resolution mix with
  ordinary scripts stays quiet, and workspace-less consumers
  (`--validate`) skip the check.
- **Element data refresh.** Vendored reference/meta pick up the
  error-handling and logging sweeps: RaiseError/GetLastSSLError/CATCH
  doctrine content in hover, ExecFunction and DoProc class-file caveats,
  operator titles with symbols, corrected RunSQL return semantics
  (caveats coverage 363→400 elements, best practices 409→458).
- **`:DECLARE` initializer diagnostic (#138).** `:DECLARE x := 1;` was
  silently accepted even though authoritative SSL permits only a
  comma-separated identifier list — class-level "constants" declared
  this way are never assigned at runtime. Each inline `:=` in a
  `:DECLARE` statement is now an error (`declare_initializer`), in
  every context: procedure locals, script level, class fields, and
  data-source files.
- **`--validate --ds` flag.** Declares stdin content a data-source
  document, since piped input has no `.ds` extension to detect; SQL-mode
  suppression and the data-source rule set then apply.

### Changed
- **`prefer_exitcase` accepts `:RETURN` terminators (#139).** A `:CASE`/
  `:OTHERWISE` clause whose final statement is `:RETURN` no longer
  demands an unreachable `:EXITCASE`. Final-statement position only — a
  conditional `:RETURN` mid-clause still flags, since fall-through past
  it remains possible.

### Fixed
- **SQL formatter: `KEEP (DENSE_RANK ...)` (#132).** `KEEP` now cases as
  a keyword, the compound stays glued to its aggregate with contents
  inline (the WITHIN GROUP treatment), and a following `OVER (...)`
  window spec anchors at the aggregate's column instead of a broken
  continuation line.
- **SQL formatter: split SQL-string assignments converge (#140).** A
  line break between `:=` and a detected SQL string, or between the
  string and its `;`, was preserved forever, so layout depended on how
  the input happened to be split. Those seams now rejoin before layout:
  short SQL lands inline (`sSQL := "SELECT 1";`), long SQL reflows to
  the canonical rule-F shape. Non-SQL strings keep their line breaks.
- **`--validate` false positives on `.ds` files (#141).** The CLI fed
  tokens straight to diagnostic collection, bypassing the SQL-mode
  data-source classification the editor path already had — so every SSL
  check fired on the SQL body of `.ds` files (`dot_property_access` on
  `table.column` names, bare `AND`/`OR`, missing semicolons). The CLI
  now routes through the same classification: plain-SQL data sources
  produce no diagnostics, and the hybrid `:PARAMETERS`-then-SQL shape
  keeps checks on its header only. This also fixes the downstream
  `ssl_diagnose` MCP tool once it picks up this release.

## [0.14.1] - 2026-07-25

### Changed
- **Element data refresh.** The vendored element reference and metadata
  pick up the reference-content fixes from starlims-ssl-reference#16:
  nine expanded summaries and five newly parseable return descriptions
  now show in hover and member completion.

### Added
- **Third-party notices.** `THIRD-PARTY-NOTICES.md` collects the license
  texts of the 19 Go modules statically linked into the release
  binaries; `make notices` regenerates it, and releases attach it
  alongside the binaries automatically.

## [0.14.0] - 2026-07-25

Cross-file references and rename complete the cross-file milestone
(#125); the element reference catches up to the canonical source with
drift guards so it can never silently go stale again (#123); and the
OVER() window-spec layout lands per spec (#122). All work shipped
through adversarially-reviewed specs, and the release itself passed a
four-reviewer deep review (9 pre-tag fixes, including two
corruption-class rename bugs caught before any user hit them).

### Added
- **Cross-file rename (#125 Phase B).** Renaming a procedure — from its
  declaration, an identifier use, or the last segment of a dotted
  dispatch string (prepare-rename now allows exactly that segment) —
  produces a WorkspaceEdit spanning the definition file and every
  caller. The write side is conservative where references are liberal:
  only sites that resolve unambiguously to the renamed procedure are
  edited (last segment only; quotes and prefixes untouched), every edit
  is recomputed from the file's current content at request time (open
  buffers live, closed files re-read from disk — never indexed
  positions), and procedures in `:CLASS` files refuse the cross-file
  path because `obj:Method()`/`Base:Method()` callers are invisible.
  Without a workspace index, rename is unchanged. Catalog entry amended
  (A9–A16 + Known gaps).
- **Cross-file references (#125 Phase A).** Find-references on a
  procedure now returns dotted `DoProc`/`ExecFunction` call sites across
  the workspace — requested from the declaration, an identifier use, or
  the call-site string itself. A token-based call-site extractor feeds
  the workspace index for candidate discovery; every candidate re-runs
  the same dispatch resolution go-to-definition uses (degradation chain,
  uniqueness gate, open-document overlay), so the two features cannot
  disagree. Dotted self-sites inside the definition file — previously
  invisible — are included. `DispatchTargetAt` is now token-walk based,
  so multi-line dispatch calls resolve from the cursor too. Variables
  stay single-file; without a workspace index, behavior is unchanged.
  Catalog entry amended (A10–A14 + Known gaps).
- **Returns-category objects in the element inventory (#123).** The
  vendored element reference and meta JSONs are refreshed from
  starlims-ssl-reference (446 → 460 elements): 12 returns-category
  objects (HttpClient, HttpResponse, SoapClient, SSLRequest,
  SSLResponse, …) and the `Request`/`Response` special forms now reach
  the LSP as `GeneratedReturnsObjectDetails` (+ their meta via
  `LookupMeta`). The generator now fails on any totals key it doesn't
  handle, so an upstream category can no longer be dropped silently.
- **Returns-object member surface (#123).** Hover on a returns-object
  name (`HttpResponse`, `SoapClient`, …) renders its summary, members,
  and element meta like classes do. In endpoint files, `Request:` /
  `Response:` complete from their backing `SSLRequest`/`SSLResponse`
  member sets and the ambient hover now renders from published data;
  outside endpoint files those identifiers stay ordinary variables.
- **Typed-receiver inference (#123).** Variables assigned from producer
  chains — `oClient := WebServices{}:CreateHttpClient()`, follow-on
  hops like `oResp := oClient:GetResponse()`, class constructor
  literals, and class-returning builtins (`GetConnectionByName`) — now
  get member completion and member hover for the class or returns
  object they hold. A typed receiver's unknown member hovers as null,
  never an unrelated symbol. File-global, last-write-wins, mirroring
  UDObject shape inference; cross-procedure propagation deferred.
- **Vendored-data drift guards (#123).** A new test compares both
  vendored JSONs byte-for-byte against a sibling ssl-style-guide
  checkout (skips when absent) and always cross-checks internal totals
  against the generated inventory; CI now verifies `go generate` is a
  no-op on every push.

### Fixed
- **77 broken class-method names in completion (#123).** 42 method rows
  used the `method` JSON key and emitted empty names (invisible to
  completion — all of WebServices' methods among them); 35 more carried
  paren signatures that flowed verbatim into completion insert text
  (inserting e.g. `IsRunning(vBatchId)` literally). Method names are
  now normalized to the bare name at generation time.
- **OVER() window-spec layout (#122).** Long window specs now follow
  sql-canonical-compact-reference §3.1: a space before the paren
  (`OVER (`), each clause (PARTITION BY / ORDER BY / ROWS / RANGE) on
  its own line indented 4 past the window function's column, and the
  closing `) AS alias` on its own line at the function's column. Short
  specs stay fully inline (S48) — previously every spec broke, with a
  glued `OVER(`, a fixed indent unrelated to the function's position,
  and the closer glued to the last clause.

## [0.13.0] - 2026-07-22

Formatter hardening release: every finding from the adversarial
conformance review against the style-guide schema and
sql-canonical-compact-reference is closed (issues #81–#104, #118–#119;
full report in `docs/reviews/2026-07-22-formatter-conformance-review.md`).

### Fixed
- **Corruption-class bugs.** Bracket-quoted SQL strings reflowed with `[`
  as the closing delimiter, destroying the file on the next format (#81).
  English strings containing SQL trigger words ("Select the samples from
  the rack and update…") were detected as SQL and rewritten — detection
  now rejects prose shapes, and only argument 0 of a SQL function is ever
  a SQL candidate (#82). A number literal consumed the dot of a glued
  dot-operator, corrupting later tokens on the line (`nA>=10.and.nB<=20`
  → `nB< = 20`) (#83). Formatting mangled SQL-mode data sources
  (semicolons injected, `:bind` variables re-cased); both formatting and
  diagnostics now recognize the hybrid directive-headed
  `sql_data_source` shape — directives keep their checks, the SQL body
  is left alone (#84, #104).
- **Idempotence (feature.formatting A6).** Over-long atomic strings grew
  a blank line on every format pass (#85); wrapped operator continuations
  lost an indent level on reformat (#86); unterminated strings gained a
  stray semicolon per pass (#87); glued operator pairs double-spaced
  (#88). Format-on-save is now a fixpoint, enforced by a 42-fixture
  format-twice harness and catalog After-fence stability checks (#103).
- **SQL canonical-compact conformance.** INSERT column lists and VALUES
  use block style — no more stranded closing paren (#93); DECODE pairs
  align under the first argument (#94); MERGE multi-line ON conditions
  align under the first condition and UPDATE SET keeps its first
  assignment inline (#95); chained CTEs break to column 0 (#96); long
  `||` concatenations wrap with the operator leading (#97); INSERT ALL
  branches format uniformly with the source SELECT at column 0 (#118);
  `WITHIN GROUP` is a compound clause and `ON OVERFLOW` is no longer
  mistaken for a join ON (#119).
- Range-formatting a mixed tab/space selection no longer dedents the
  block to column 0 (#98); postfix `++`/`--` statements receive semicolon
  enforcement (#99); a statement written after a standalone comment on
  the same line moves to its own line (#101).

### Changed
- **Wrap engine rebuilt** (#89). Line wrapping is now a whole-line
  post-format pass with a conformance guarantee: a line exceeds
  `maxLineLength` only when a single atomic token cannot fit. Breaks land
  after commas, after `:=`, or before binary operators (operator leads
  its continuation); subscripts are atomic like member-access chains; the
  92–107-column overshoots, split subscripts, and inner-call breaks of
  the old streaming wrapper are gone. Continuation lines sit exactly one
  level past the statement line (lexical), including after a trailing
  `:=` or operator.
- **Schema-canonical forms normalize by default** (DECISIONS.md D12).
  Dot logical operators uppercase (`.and.` → `.AND.`) and `me`/`base`
  receivers canonicalize to `Me`/`Base` (#90); code-block literals take
  the `{|params| expression}` shape (`{|a,b|a+b}` → `{|a, b| a + b}`),
  with conservative pass-through for anything unsafe to rewrite (#91);
  `ssl.format.builtinFunctionCase` defaults to `"PascalCase"` — built-in
  call sites take the documented casing out of the box, `"preserve"`
  remains available (#92). **Downstream note:** clients that declare
  their own default for `builtinFunctionCase` (the VS Code extension)
  must flip it to match.
- Output line endings are LF-only per the style-guide schema; CRLF input
  is normalized (documented as feature.formatting A10).

### Added
- **CLI modes** (#100): `starlims-lsp --format --write` (in place),
  `--check` (CI gate: exit 1 listing unformatted files), and
  `--indent-style` / `--indent-size` / `--max-line-length` / `--no-sql`
  flags.
- Catalog entries `fmt.keyword_case` and `fmt.code_block_literals`;
  DECISIONS.md D11 (the formatter reflows, it does not rewrite) and D12;
  SQL layout authority explicitly delegated to
  `sql-canonical-compact-reference.md`, with its ambiguities filed
  upstream (ssl-style-guide#19) (#102).
- Test infrastructure (#103): the idempotence corpus with a ratcheted
  known-failures list, exact want/got assertions replacing the older
  contains-only checks (net −246 lines), and a table-driven SQL layout
  helper.

## [0.12.0] - 2026-07-22

Same-file `DoProc` hover and SQL-mode data sources (spec:
`catalog/features/hover.md` A17-A18,
`catalog/features/diagnostics_pipeline.md` A10-A12).

### Added
- **Same-file dispatch hover.** Hovering the procedure-name string in
  `DoProc("Proc", {...})` — or a bare 1-part `ExecFunction` target —
  shows the local procedure's docblock hover (description, parameters,
  returns, declaration location), matched case-insensitively. Mirrors
  go-to-definition's same-file semantics for 1-part targets; dotted
  targets keep the cross-file workspace path (#78).

### Fixed
- **No SSL diagnostics on plain-SQL data sources.** A `.ds`/`.ds.txt`
  document whose content is a plain SQL statement now produces zero
  diagnostics — SQL's `table.column` qualified names were false-flagging
  `dot_property_access`, with more noise from bare `AND`/`OR` and
  missing-semicolon checks. Content is classified with the formatter's
  structural SQL detection (leading SQL comments tolerated); SSL-mode
  data sources keep their full diagnostic set (#77).

## [0.11.0] - 2026-07-03

`:` member access on shape-inferred UDObjects (spec:
`catalog/features/hover.md` A15-A16, `catalog/features/definition.md`
A14-A15).

### Added
- **Member hover.** Hovering the member in `oObj:Prop`, where `oObj` has
  a CreateUDObject-inferred shape (initializer literals, `:prop :=`
  augmentation, `:clone()`, cross-procedure propagation — issues #7/#19),
  shows the property's name, inferred value type, receiver, and
  definition line. Closes the long-standing "property access after `:`
  has no hover" gap.
- **Member go-to-definition.** The member navigates to where the shape
  learned the property: the `CreateUDObject` initializer key or the
  first augmenting assignment.

### Changed
- On a shaped receiver, an unknown member now returns null for hover and
  definition (truthful null) instead of potentially matching an
  unrelated same-named symbol. Unshaped receivers are unchanged.

## [0.10.0] - 2026-07-03

Cross-file milestone follow-ups: `RunDS` navigation and `:INCLUDE`-aware
diagnostics (spec: `catalog/features/cross_file_resolution.md` A15-A19).

### Added
- **RunDS data-source navigation.** Go-to-definition and hover inside
  `RunDS("Category.Name")` strings resolve to the workspace data-source
  file, landing on its file-level `:PARAMETERS` line. Bare
  `RunDS("Name")` resolves by basename too — unlike dispatch targets, a
  data source is always a separate file.
- **`:INCLUDE`-aware diagnostics.** `:INCLUDE` is a full-splice textual
  paste, so variable names declared by resolved include targets
  (`:DECLARE`/`:PUBLIC`/`:PARAMETERS`) now count as declared in the
  including file for `undeclared_variable` and `invalid_sql_param`.
  Transitive with a cycle guard; ambiguous targets contribute the union
  of their candidates; open included files use their live buffer.
  Without a workspace index, behavior is single-file as before.

### Changed
- **Script/data-source partition.** `DoProc`/`ExecFunction`/`:INCLUDE`
  resolution no longer returns `.ds`/`.ds.txt` files; `RunDS` resolution
  returns only them.

## [0.9.0] - 2026-07-03

The cross-file navigation release (milestone 1 of the cross-file plan;
normative spec: `catalog/features/cross_file_resolution.md`).

### Added
- **Cross-file go-to-definition.** Dotted `DoProc`/`ExecFunction` targets
  and `:INCLUDE` paths (bare, dotted, or quoted; cursor on the keyword or
  the path) jump across the workspace: `ExecFunction("Cat.Script")` lands
  on the target script's entry-point `:PARAMETERS`,
  `"Cat.Script.Proc"` on the procedure, includes on the file. Ambiguous
  targets return multiple locations, canonical-layout candidates first.
- **Cross-file hover.** Dispatch-target strings become the second
  string-context hover exception (after SQL placeholders): resolved
  targets show the procedure's signature/docblock with a
  "defined in `Cat.Script`" origin, or the entry-point summary for
  2-part targets; `:INCLUDE` statements hover with the resolved script's
  summary.
- **Segment-aware dispatch-string completion.** Inside
  `DoProc("…")`/`ExecFunction("…")`: same-file procedures plus workspace
  category names before any dot (the deliberate noise floor), a
  category's scripts after `Category.`, and a script's procedures after
  `Category.Script.` or flat `Script.` — with `/*@private;` and
  `/*@protected;` procedures excluded. `.` remains a non-trigger
  character.
- **Workspace script identity.** Files under canonical export anchors
  (`Server Scripts/CATEGORY/`, `Applications/APP/MODULE/Server Scripts/`,
  `Data Sources/CATEGORY/`) resolve as `Category.Script`; anything else
  degrades gracefully to basename matching plus a workspace-unique
  procedure-name fallback — flat checkouts navigate without the export
  tree. All matching is case-insensitive.

### Changed
- Workspace index now carries procedure docblocks, visibility flags,
  script identity, and entry-point parameters (workspace-symbol search
  behavior unchanged).
- Docblock extraction no longer loses the docblock when a
  `/*@private;`/`/*@protected;` annotation sits between it and
  `:PROCEDURE`.
- Definition responses may return multiple locations for ambiguous
  cross-file targets (single-location responses keep the previous wire
  shape).


## [0.8.0] - 2026-07-02

The behavior-catalog release: every diagnostic rule, LSP feature
contract, and formatter decision now has exactly one normative entry
under `catalog/`, enforced by executable specs in `go test ./...`.
When code and catalog disagree, the build fails. The full 118-entry
review surfaced and fixed the issues below (#25-#48).

### Added
- **Behavior catalog** (`catalog/`): one entry per behavior with
  machine-checked frontmatter, executable Flags/Does-not-flag fences
  run through the real diagnostics pipeline, formatter Before/After
  golden pairs, and feature acceptance criteria traced to Go tests via
  `[spec <id>/A<n>]` tags. Cross-cutting decisions in
  `catalog/DECISIONS.md`; generated `docs/reference/DIAGNOSTICS.md`
  and `docs/STATUS.md` are staleness-checked.
- **`region_end_mismatch` diagnostic** (warning): flags a
  `/* endregion;` with no open `/* region;` to close — previously the
  orphan marker was silently ignored while folding mis-paired.
- **`ssl.diagnostics.unusedVariables` setting** (#48): the opt-in
  unused_variable check was only reachable programmatically; it now
  has a client-facing toggle.
- **Constructor signature help over LSP** (#40): `Email{` now serves
  the class's constructor signatures on the wired token-based path;
  the dead text-based entry point was deleted.
- **DoProc/ExecFunction array parameter hints** (#46): a lone
  string-literal first argument resolving to a same-file procedure
  hints the argument-array elements with that procedure's parameter
  names — previously documented but stubbed.
- **Orphaned-prose comment signal** (#25): a terminated `/*` comment
  followed (no paragraph break) by a line starting with two adjacent
  bare identifiers — the signature of comment prose stranded as code —
  now warns, covering both multi-line comments and a `;` on the
  comment's first line. All settled issue-#6 false-positive guards
  preserved.
- **CI workflow** (#29): gofmt, vet, and the full test suite (catalog
  conformance included) on every push and PR.

### Fixed
- **Folding** (#26, #27): unclosed `:PROCEDURE` folds to end of file
  like other unclosed blocks (was a degenerate single-line range);
  single-line procedures and region pairs produce no range. Region
  pairing semantics confirmed: the canonical closer `/* endregion;`
  takes no name and closes the innermost open region (LIFO); trailing
  text on a closer is prose.
- **`include_in_procedure` mis-tag** (#30): the in-procedure
  `:INCLUDE` check emitted `include_early`'s code, making the two
  situations inseparable in `ssl.diagnostics.rules`.
- **Member-access false positives** (#32): `oSvc:Email(...)` no longer
  flags `class_instantiation_curly`; `oObj:Me` no longer flags
  `me_outside_class` — identifiers preceded by member-access `:` are
  member names.
- **Definition** (#41): the scope fallback no longer surfaces another
  procedure's local for an out-of-scope name.
- **References** (#42, #43): `includeDeclaration: false` is honored
  from use sites, not just the declaration line; matches no longer
  leak into comments or unrelated string literals. DoProc/ExecFunction
  dispatch strings remain matches (and rename keeps updating them —
  now normative).
- **Document symbols** (#44): `selectionRange` covers exactly the
  procedure name, not the `:PROCEDURE ` keyword prefix.
- **Workspace symbols** (#45): open `:CLASS` documents report their
  procedures as Method (6), matching the index's classification.
- **Formatter** (#33-#39): blank lines between procedures normalize to
  the configured count instead of accumulating, and land above an
  attached doc comment instead of detaching it; `builtinFunctionCase`
  no longer rewrites inside strings and comments; space before a comma
  is removed; standalone comments indent to block depth instead of
  column 0; `maxConsecutiveBlankLines: 0` actually preserves source
  blank runs; the final statement at EOF gets its semicolon;
  `trimTrailingWhitespace: false` is honored.
- **Signature help**: commas inside an array-literal argument no
  longer advance the enclosing call's active parameter index.
- **`scientific_notation` fix-it** (#47): suggestions no longer
  reproduce invalid explicit `+` exponent signs (`9E+1` now suggests
  `9.0E1`).

### Removed
- **`region_legacy` diagnostic** (#28): its premise was wrong —
  `:REGION`/`:ENDREGION` are current, supported SSL (GetRegion body
  capture); the construct the style guide dropped was C#-style
  `#region`. Any `ssl.diagnostics.rules` override for the slug becomes
  a harmless no-op.
- **Three never-implemented diagnostic codes** (#31):
  `identifier_too_short` (would contradict the style guide's blessing
  of loop counters), `return_from_constructor` (covered by
  `constructor_return_value`; bare `:RETURN;` is legal),
  `inherit_qualified_name` (the schema accepts both base-name forms —
  nothing to flag). Catalog entries preserved as `status: removed`.

## [0.7.7] - 2026-05-13

Picks up the ssl-style-guide changes from upstream commit `386d57e`
(2026-05-13 sync) and incorporates them into the LSP.

### Added
- **`unqualified_field_assignment` diagnostic.** Warns when a class
  method assigns to a bare identifier matching a `:DECLARE`d class
  field. In SSL a bare LHS creates a method-local — it does NOT write
  to the field — so the field stays unchanged and the user has a
  silent footgun. The fix is `Me:fieldName := ...` (or `Base:` for an
  inherited field). Suppressed when a method-local `:DECLARE` or
  `:PARAMETERS` entry of the same name shadows the field. Covers `:=`
  and the compound forms (`+=`, `-=`, `*=`, `/=`, `^=`, `%=`).
- **`Request` / `Response` endpoint ambients.** SSL endpoint scripts
  run with two pre-injected runtime identifiers in scope. A new
  `ssl.diagnostics.endpointPatterns` workspace setting (list of
  case-insensitive path substrings) plus a leading-docblock
  `Endpoint:` marker (scanned in the first ~30 lines) activate
  endpoint mode. In endpoint files the ambients no longer trigger
  `undeclared_variable`, hover surfaces their documentation, and
  completion offers them. In non-endpoint files behavior is unchanged:
  using `Request` / `Response` still flags as undeclared (which it
  should — they fail at runtime there).
- **Forward-looking docs note for `.NET` method dispatch on built-in
  types** (`docs/features/completion.md`). When the LSP eventually
  grows type-aware member completion or unknown-member diagnostics
  on `:` access, receivers typed `string` / `number` / `date` /
  `array` / `boolean` / `netobject` must be treated as .NET
  passthrough rather than flagged. Tracked in #22.

### Changed
- **Terminology: `:CLASS DECLARE` slots are "fields", not
  "properties".** Doc-comment fix on the `Me:` / `Base:` completion
  context description. The rest of the LSP's user-facing "property"
  usage already correctly refers to built-in class accessors,
  SSLExpando, AddProperty, and CreateUdObject members.

## [0.7.6] - 2026-05-13

### Fixed
- **Issue #14 — `equals_vs_strict_equals` false positive on `!=`.**
  The diagnostic that warned about `!=` with a string operand has been
  removed: `!=` is the well-defined exact-match negation operator in SSL
  and using it (e.g. `:IF oCurrent:status != "Done";`) is a valid,
  non-misleading pattern. The companion warning on bare `=` string
  comparisons (suggesting `==`) is unaffected. Reported in
  vs-code-ssl-formatter#78.
- **Issue #16 — Wrap no longer splits `oVar:property`.** The line-wrap
  rule for long lines treated the member-access `:` as an ordinary
  punctuation boundary, so `someFunc(oVar:propertyName, …)` could be
  broken into `oVar:\n    propertyName`. `canWrapBefore` now refuses to
  split immediately before or after a TokenPunctuation `:`, keeping the
  receiver and member glued together. Reported in
  vs-code-ssl-formatter#76.

### Added
- **Issue #15 — Blank line between sibling control-flow blocks.** A new
  post-format pass inserts a blank line between adjacent
  `:IF` / `:WHILE` / `:FOR` / `:BEGINCASE` / `:TRY` blocks at the same
  indent so a wall of closely-grouped blocks reads as distinct units.
  Gated by the new `blankLineBetweenBlocks` formatting option (default
  `true`). Reported in vs-code-ssl-formatter#77.
- **Issue #17 — Procedure docblock surfaces in hover and completion.**
  The parser now attaches the leading `/* … ;` comment block that
  precedes each `:PROCEDURE` to its `ProcedureInfo`, parsing
  `Description:`, `Parameters: name - desc` lines, and `Returns:` into a
  structured `ProcedureDoc`. Hover and completion documentation panels
  weave these in alongside the existing parameter list. Reported in
  vs-code-ssl-formatter#75.
- **Issue #18 — In-script procedure name completion inside DoProc /
  ExecFunction strings.** The completion handler previously suppressed
  all suggestions when the cursor was inside a string literal. It now
  detects when that string is the first argument of `DoProc(…)` or
  `ExecFunction(…)` and offers procedures defined in the current
  document, inserting just the bare name (no DoProc snippet). Reported
  in vs-code-ssl-formatter#74.
- **Issue #19 — UDObject property tracking augments and propagates.**
  `BuildUDObjectShapesWithProcedures` extends shape inference with two
  new passes: property assignments (`oVar:newProp := …`) add `newProp`
  to oVar's shape (creating an implicit shape if none existed), and
  `DoProc("Bar", {oFoo, …})` propagates oFoo's shape to Bar's first
  parameter so completions inside the callee see the same property set
  the caller built up. Passes iterate to fixpoint so shapes built up in
  one procedure flow through to its callees. Reported in
  vs-code-ssl-formatter#73.

## [0.7.5] - 2026-05-08

### Fixed
- **Issue #11 — `:` trigger should only suggest keywords when ':' begins a
  new token.** Previously, completing after an unknown identifier (e.g.
  `foo:`) fell through to the keyword inventory, producing a noisy popup
  in member-access positions. The trigger-character branch in
  `handleCompletion` now checks the character immediately before the typed
  `:` and returns an empty list unless it is whitespace or start-of-line.
- **Issue #12 — `:` trigger no longer produces `::KEYWORD` on accept.**
  Keyword completions returned for a `:` trigger now carry an explicit
  `TextEdit` whose range covers the typed `:`, so accepting `:IF` always
  yields exactly `:IF` regardless of editor word-boundary heuristics.

## [0.7.4] - 2026-05-06

### Added
- **Issue #7 — UDObject shape inference + `clone()` propagation.** The server
  now scans `<var> := CreateUDObject({{"key", val}, ...})` assignments and
  infers a property shape for the LHS variable. `<var>:clone()` calls
  inherit that shape on the new variable. Property completions fire on
  `oVar:` member access for any variable with a tracked shape. Coarse value
  types (`string`, `boolean`, `number`, `array`) are surfaced in the
  completion detail.

### Changed
- **Issue #8 — completion auto-trigger trimmed to `:` only.** `,`, `.`, and
  `(` were removed; they fired completions during normal typing
  (list/decimal/expression entry, function-call argument lists) and
  Enter-selected the wrong token. `:` is the sole remaining trigger because
  it is both the SSL keyword prefix (`:DECLARE`) and the member-access
  operator (`obj:prop`). On a `:` trigger with no context-aware match
  (Me/Base, built-in class, or shaped variable), the server returns only
  keyword completions — no procedures, variables, or snippets. The full
  inventory is reserved for explicit `Ctrl+Space` invocation.
- **Issue #9 — signature help auto-trigger is now opt-in.** The popup no
  longer reappears on every keystroke inside a call by default. Set
  `ssl.intellisense.signatureHelp.autoTrigger: true` to restore the previous
  behavior. Hover and explicit invocation (`Ctrl+Shift+Space`) work
  regardless of the setting.

### Fixed
- **Issue #6 — false positive on `comment_text_after_terminator` across a
  paragraph break.** The multi-line "broken-out keyword" heuristic now
  suppresses when there's a blank line or another standalone comment between
  the suspect comment and the alleged code text. The original positive case
  (mid-comment stray `;` immediately followed by a bare keyword) still fires.

## [0.7.3] - 2026-05-02

### Fixed
- **Issue #55 — `ssl.globals` setting was being ignored.** Settings sent via
  `initializationOptions` weren't applied until the first
  `workspace/didChangeConfiguration`, so workspace-level globals never made
  it to diagnostics. Initialization now applies the option payload directly.
- **Issue #56 — `:INCLUDE` deep paths flagged as undeclared.** Identifiers in
  `:INCLUDE File_Helpers.FileWork;` were being typed as `dot_property_access`
  and run through the undeclared-variable check. Diagnostics now skip dotted
  segments that appear as the operand of `:INCLUDE`.
- **Issue #63 — confusing wording on `equals_vs_strict_equals`.** Reworded to
  lead with what the user is doing right ("`!=` is exact-match negation")
  before explaining the asymmetry, instead of reading like `!=` is being
  flagged as wrong.
- **Issue #64 — inline SQL formatter mangled single-line SQL.**
  `FormatSQLInString` now leaves short single-line SQL strings alone, and
  when wrapping IS required it keeps the opening `"` glued to the preceding
  `:=` / `(` / `,` and the closing `"` on the line that owns the trailing
  punctuation.

### Fixed (SQL formatter regressions, rules A–F)
Six pinned regressions in the SQL formatter and surrounding string
formatting, surfaced by user-reported fixtures:
- **Rule A** — every `JOIN` starts a new line.
- **Rule B** — `AND`/`OR` inside a `CASE`-in-`SELECT` indents past `WHEN`.
- **Rule C** — projections never split from their `AS` alias; long
  projections move to their own line on overflow instead.
- **Rule D** — argument-list wraps hang-indent under the opening `(`.
- **Rule E** — closing `"` stays attached to trailing args.
- **Rule F** — opening `"` stays on the assignment line.

### Internal
- Test fixtures pin all six SQL formatter regression rules so future changes
  surface deviations in CI.

## [0.7.2] - 2026-05-01

### Fixed
- **Initialized-handler deadlock on Windows.** The `initialized` notification
  handler synchronously called `client/registerCapability` to register file
  watchers, but glsp dispatches notifications on the same goroutine that
  reads incoming messages — so the server blocked waiting for a response on
  the goroutine that would have to deliver it. Manifested as
  `fatal error: all goroutines are asleep - deadlock!` and
  `Cannot call write after a stream was destroyed` on the client. The
  registration now runs in a background goroutine. The bug had always been
  theoretically broken; v0.7.0 evidently shifted Windows timing enough to
  make it deterministic.

## [0.7.1] - 2026-05-01

### Fixed
- **Panic recovery in diagnostic collection.** Wrapped `collectDiagnostics`
  in `recover()` so any panic in a diagnostic check surfaces as a single
  `internal_error` diagnostic plus a stack trace in the LSP output channel
  — the editor stays usable and bug reports include actionable detail
  instead of the server process dying.
- **Static linking for the host (linux-amd64) build.** The host build was
  linking against the build runner's glibc; cross-compiled targets were
  already static. All targets in the Makefile now build with
  `CGO_ENABLED=0`, so users on systems with older glibc no longer hit
  silent startup failures.

## [0.7.0] - 2026-05-01

### Added
- **`procedure_declaration_syntax` rule.** New error-level diagnostic that
  catches two common procedure-declaration typos:
  - `PROCEDURE Name(...)` (missing leading colon) — previously misfired
    `direct_procedure_call` on the procedure name. The new rule explains
    the actual problem: definitions are `:PROCEDURE Name;` (colon prefix,
    trailing semicolon, no parens; arguments via `:PARAMETERS`).
  - `:PROCEDURE Name(...)` — parens after a valid keyword. Same fix, same
    message.

### Changed
- **`mixed_type_operator` no longer false-fires** on three common patterns
  the v0.6.0 inferencer mishandled:
  - **Uppercase-leading identifiers.** `DCUparseCat` (capital `D` is the
    start of an acronym) was being read as a `d`-prefixed Hungarian date.
    Type inference now requires a strict-case lowercase prefix before an
    uppercase rune; the lenient match still drives the `hungarian_notation`
    enforcer rule.
  - **Indexed access (`arr[i]`).** Was typed as the array, not the element.
    Now treated as opaque element type — no warning.
  - **Member access (`Me:Foo`, `obj:bar`).** Same opaque treatment.
  Regression-guard: `"abc" + 5` still emits the warning, so the rule isn't
  silenced for genuine literal mismatches.
- **`class_member_order` no longer enforces Constructor position.** Real
  legacy classes routinely place the constructor first; the rule now only
  enforces `:INHERIT` < `:DECLARE` < methods.
- **Paren-aware top-level operator scan in `inferExpressionType`.** Operator
  splits now respect parenthesis depth so expressions like `(a + b) * c`
  type correctly.

### Removed
- **`skipped_param_spacing` rule.** Pure stylistic noise about whether
  `{a, , b}` should be `{a,,b}`. Removed; the slug is gone from
  recognized-rule lists.

## [0.6.0] - 2026-04-30

### Added
- **Per-element documented exceptions surfaced in hover.** Function and class
  hovers now include the documented `## Exceptions` table, `## Caveats`, and
  `Don't` lists straight from ssl-docs (vendored at
  `internal/constants/data/ssl-element-meta.json`). Hovering `ExecFunction`,
  for example, now shows the canonical exception messages
  ("Please provide at least one parameter for ExecFunction" /
  "Wrong parameters for {functionName}") inline with the signature.
- New `constants.LookupMeta(name)` runtime accessor for the metadata index.
  The data is `go:embed`-ed into the binary; no external file lookup at
  runtime. Diagnostic checks can call `LookupMeta` to quote canonical
  exception text or weight checks against documented per-element caveats —
  this PR only wires hover; future PRs can route exceptions into specific
  diagnostics.

### Tests
- `TestGetHover_FunctionExceptions` pins the canonical exception text on
  ExecFunction hover so accidental loader regressions surface in CI.

## [0.5.0] - 2026-04-30

### Added
- **Server-side per-rule severity overrides.** New
  `DiagnosticOptions.RuleOverrides` (a slug -> severity map) drops or remaps
  diagnostics by `Code`. Recognized values: `off` (drop), `info`, `warn`,
  `warning`, `error`. Wired into `ssl.diagnostics.rules` from client
  initialization options and configuration changes; the override is applied
  inside `collectDiagnostics` so every consumer (LSP `publishDiagnostics`,
  `--validate`, future tooling) honors it uniformly.
- **Suppression comments.** Two forms recognized in source:
  - `/* @ssl-disable <slug>[, <slug>...]; */` — file-scope: silences every
    matching diagnostic in the document.
  - `/* @ssl-disable-next-line <slug>[, <slug>...]; */` — line-scope: silences
    matching diagnostics on the line directly after the comment.
  Slug `*` matches any code (full silence). The set of recognized slugs is the
  one defined in `internal/providers/diagnostic_codes.go`.
- **Three new formatting options** (close the gap with the VS Code extension's
  client-only fallbacks):
  - `TrimTrailingWhitespace` (default `true`) — strips trailing space/tab from
    every formatted line.
  - `MaxConsecutiveBlankLines` (default `0` = no cap) — caps runs of blank
    lines at the configured count.
  - `BuiltinFunctionCase` (`"preserve"` default, `"PascalCase"` to canonicalize)
    — rewrites built-in function call sites to the published inventory casing
    (e.g. `len(x)` -> `Len(x)`). User-defined identifiers and non-call uses
    are untouched.
  Wired through from `ssl.format.{trimTrailingWhitespace, maxConsecutiveBlankLines, builtinFunctionCase}`.
- **`constants.CanonicalFunctionNames()`** helper — lowercase->PascalCase map
  over the full inventory; used by the casing rewriter and available to other
  consumers.

### Tests
- `TestRuleOverrides_DropAndRemap` — pins drop + remap behavior for `off` /
  `info` and verifies unknown override values pass through unchanged.
- `TestSuppressionComments_FileScopeAndNextLine` — pins file-scope and
  next-line suppression and the `*` wildcard.
- `TestFormat_TrimTrailingWhitespace`, `TestFormat_MaxConsecutiveBlankLines`,
  `TestFormat_BuiltinFunctionCase_PascalCase` — pin each post-format pass.

## [0.4.0] - 2026-04-30

### Added
- **`Code` field on `providers.Diagnostic`** populated at every emit site and
  propagated to `protocol.Diagnostic.Code` over the LSP wire. Clients can now
  identify findings by stable slug instead of message text — enabling reliable
  quick-fix code actions, suppression comments, and per-rule severity
  overrides. Where `ssl-style-guide.schema.yaml` defines a `lints` rule slug
  the code uses that slug verbatim (e.g. `parameters_first`,
  `prefer_exitcase`, `udobject_array_in_clause`, `exitfor_in_finally`);
  parser/lexer-level findings get slugs derived from the producing check
  function. The full list lives in `internal/providers/diagnostic_codes.go`.
- **Tests** assert that every emitted diagnostic carries a non-empty `Code`
  and pin a few representative codes via spot-checks, so accidental rename
  regressions are caught.

### Fixed
- **`InitializeResult.serverInfo.version`** now reflects the build-time
  version string instead of a stale hardcoded `"0.2.0"`. The `version`
  variable in `internal/server/server.go` is now overridden via
  `server.SetVersion` from `cmd/starlims-lsp/main.go`, which already pulls
  the version from `-X main.version=...` (set by the Makefile from
  `git describe --tags`). Previously the LSP reported "0.2.0" to clients
  on the wire even when the binary was actually 0.3.0.

## [0.3.0] - 2026-05-01

### Added
- **SSL element reference integration** — the canonical inventory now lives at
  `internal/constants/data/ssl-element-reference.json` (vendored snapshot from
  `ssl-style-guide`) and is consumed via `go generate` to produce per-category
  `internal/constants/generated_*.go` files. New `cmd/gen-inventory` codegen
  tool replaces hand-curated keyword/operator/function/class lists with the
  published reference (446 elements: 38 keywords, 32 operators, 3 literals,
  8 types, 29 classes, 6 special forms, 330 functions).
- **Class hover** now enumerates published constructors, properties, and
  methods drawn from the reference. Operator hover now appends the
  `type_behavior` table (e.g. `+=` shows number/string/date combinations).
  New hover for the 8 core SSL value types (`array`, `boolean`, `codeblock`,
  `date`, `netobject`, `number`, `object`, `string`) showing runtime type,
  supported operators, and members. New hover for the 6 special forms
  (`access-modifiers`, `base`, `code-block`, `code-organization`,
  `constructor`, `me`) showing canonical syntax blocks.
- **Constructor signature help** when the cursor is inside `<ClassName>{...}`
  built-in instantiation. Each constructor form appears as a separate
  signature, with parameter descriptions sourced from the reference.
- **Context-aware completions** in the LSP completion handler
  (`internal/server/handler.go`). When the cursor sits in a recognized
  context the server returns a focused list instead of the full inventory:
  - `<BuiltInClass>{` — constructor signatures (snippet form) for that class
  - `Me:` / `Base:` inside a `:CLASS Foo;` file — `Foo`'s methods and properties
  - `<BuiltInClass>:` — that class's methods and properties
  - Any other context falls back to the existing full completion list
- **`GetClassMemberCompletions(className)` / `GetClassConstructorCompletions(className)`**
  exported helpers in `internal/providers/completion.go` are wired into the
  server-side completion dispatcher (see context-aware completions above)
  and are also available to other consumers.
- **Class-name collision diagnostic** warns when `:CLASS Foo;` declares a
  user class whose name shadows a built-in (Email, SQLConnection, etc.).
- `--export-signatures` JSON now includes `classes[].constructors`,
  `classes[].properties`, `classes[].methods`, and a top-level `operators`
  array with `type_behavior` rows.

### Changed
- **Built-in class inventory grew from 22 to 29.** The published reference
  exposes `CDataColumn`, `CDataColumns`, `CDataField`, `CDataRow`,
  `SQLConnection`, `SSLError`, and `SSLSQLError` as user-facing classes.
  These were previously hidden by the LSP's exclusion list as
  "return-only/internal" types but are documented in ssl-docs.
- **Built-in function inventory shrank from 354 to 330.** The published
  reference no longer documents the legacy/licensing helpers `LPrint`,
  `TraceOn`/`TraceOff`, `SqlTraceOn`/`SqlTraceOff`, `StationName`,
  `UndeclaredVars`, `In64BitMode`, `NetFrameworkVersion`,
  `GetExecutionTrace`, `SetLocationOracle`/`SetLocationSQLServer`,
  `GetForbiddenAppIDs`/`GetForbiddenDesignerAppIDs`, and the licensing
  helpers (`IsFeatureAuthorized`, `IsFeatureBasedLicense`, `IsDemoLicense`,
  `GetLicenseInfoAsText`, `ResetFeatures`, `GetInstallationKey`,
  `GetFeaturesAndNumbers`, `GetNumberOfInstrumentConnections`,
  `GetNumberOfNamedConcurrentUsers`, `GetNumberOfNamedUsers`). Calls to
  these names now show "unknown function" diagnostics.
- `SSLClassNames` and `SSLFunctionNames` derive from generated data; the
  hand-maintained legacy/excluded/supplemental machinery is gone. Curated
  function signatures with rich parameter descriptions remain in
  `signatures.go` and are overlaid on top of the generated inventory.

## [0.2.0] - 2026-03-03

### Added
- **CLI Validation Mode** (`--validate`) - Validate SSL files from the command line with structured JSON output
  - File-based validation: `starlims-lsp --validate script.ssl`
  - Stdin support: `echo '...' | starlims-lsp --validate --stdin`
  - Designed for agent skills, CI pipelines, and programmatic use
- **Gotcha Diagnostics** - 7 new diagnostic checks for common SSL mistakes:
  - Direct procedure calls without DoProc/ExecFunction (Gotcha #1)
  - Zero-based array indexing detection (Gotcha #5)
  - Named SQL parameters (`?name?`) in functions that don't support them (Gotcha #7)
  - Dot notation for property access instead of colon (Gotcha #8)
  - Assignment operator (`:=`) in IF/WHILE/CASE conditions (Gotcha #9)
  - Parentheses for class instantiation instead of curly braces (Gotcha #15)
  - Missing quotes in ExecFunction procedure name arguments
- Helper functions for identifier pattern matching in diagnostics
- Comprehensive tests for all gotcha diagnostic checks
- MIT License and project disclaimer
- Comprehensive documentation (DOCUMENTATION.md)
- `.golangci.yml` for standardized linting
- `.editorconfig` for consistent formatting
- Benchmark tests for lexer and parser (small/medium/large document sizes)
- Test coverage for `FindReferences` with `includeDeclaration=false`
- Edge case tests for block depth diagnostics
- `ssl.diagnostics.globals` configuration for declaring pre-defined global variables that cannot be reassigned

### Changed
- Improved `FindReferences` to properly respect `includeDeclaration` parameter
- Enhanced region pattern regex to better handle SSL comment syntax
- Added safety guards for edge cases in block depth diagnostics
- Updated VS Code extension reference to `vs-code-ssl-formatter`
- Improved code documentation with explanatory comments
- Strengthened test assertions in formatting and handler tests
- Replaced magic numbers with named constants in tests
- Updated gotchas.md with LSP detection status for all documented gotchas
- Improved `checkTokenErrors` to skip dot property patterns (avoids duplicate diagnostics)

### Fixed
- Block depth diagnostic no longer uses hardcoded character position
- Region name extraction handles trailing semicolons correctly
- Test for `SSLExpando` class instantiation now uses correct `{}` syntax

### Removed
- **`ssl-validator` standalone binary** - Consolidated into `starlims-lsp --validate`

## [0.1.0] - 2026-01-10

### Added
- Initial LSP server implementation
- **Completion** for keywords, built-in functions, classes, procedures, and variables
- **Hover** information for keywords, functions, classes, and user-defined symbols
- **Signature help** for built-in functions
- **Go to Definition** for procedures and variables
- **Find References** for all symbols
- **Document Symbols** (outline) for procedures, variables, and regions
- **Workspace Symbols** (open documents only)
- **Diagnostics** including:
  - Unclosed block detection (`:IF` without `:ENDIF`, etc.)
  - Unmatched parentheses and brackets
  - Block nesting depth warnings
  - Opt-in Hungarian notation warnings
- **Document formatting** for SSL and embedded SQL
- **Range formatting** support
- **Folding Ranges** for procedures, regions, and comments
- **Code Snippets** for common SSL patterns
- Cross-platform builds (Linux, macOS, Windows)
- Configuration via `workspace/didChangeConfiguration`

### SQL Formatting Styles
- `standard` - Simple clause breaks per style guide (default)
- `canonicalCompact` - Balanced with indented AND/OR and smart wrapping
- `compact` - Minimal breaks, fits on fewer lines
- `expanded` - Each column/condition on own line

[Unreleased]: https://github.com/mahoskye/starlims-lsp/compare/v0.40.3...HEAD
[0.40.3]: https://github.com/mahoskye/starlims-lsp/compare/v0.40.2...v0.40.3
[0.40.2]: https://github.com/mahoskye/starlims-lsp/compare/v0.40.1...v0.40.2
[0.40.1]: https://github.com/mahoskye/starlims-lsp/compare/v0.40.0...v0.40.1
[0.40.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.39.0...v0.40.0
[0.39.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.38.0...v0.39.0
[0.38.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.37.0...v0.38.0
[0.37.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.36.0...v0.37.0
[0.36.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.35.0...v0.36.0
[0.35.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.34.0...v0.35.0
[0.34.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.33.1...v0.34.0
[0.33.1]: https://github.com/mahoskye/starlims-lsp/compare/v0.33.0...v0.33.1
[0.33.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.32.0...v0.33.0
[0.32.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.31.0...v0.32.0
[0.31.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.30.0...v0.31.0
[0.30.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.29.0...v0.30.0
[0.29.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.28.2...v0.29.0
[0.28.2]: https://github.com/mahoskye/starlims-lsp/compare/v0.28.1...v0.28.2
[0.28.1]: https://github.com/mahoskye/starlims-lsp/compare/v0.28.0...v0.28.1
[0.28.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.27.0...v0.28.0
[0.27.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.26.0...v0.27.0
[0.26.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.25.0...v0.26.0
[0.25.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.24.0...v0.25.0
[0.24.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.23.0...v0.24.0
[0.23.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.22.0...v0.23.0
[0.22.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.21.0...v0.22.0
[0.21.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.20.0...v0.21.0
[0.20.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.19.0...v0.20.0
[0.19.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.18.0...v0.19.0
[0.18.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.17.0...v0.18.0
[0.17.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.16.0...v0.17.0
[0.16.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.15.0...v0.16.0
[0.15.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.14.1...v0.15.0
[0.14.1]: https://github.com/mahoskye/starlims-lsp/compare/v0.14.0...v0.14.1
[0.14.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.13.0...v0.14.0
[0.13.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.12.0...v0.13.0
[0.12.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.11.0...v0.12.0
[0.11.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.10.0...v0.11.0
[0.10.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.9.0...v0.10.0
[0.9.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.8.0...v0.9.0
[0.8.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.7.7...v0.8.0
[0.2.0]: https://github.com/mahoskye/starlims-lsp/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/mahoskye/starlims-lsp/releases/tag/v0.1.0
