# Open findings

What checking has found and nobody has mended, worst first
([how it is ranked](README.md#how-harm-is-ranked)). An entry goes when its
mend is in, with a test and, for something a developer relies on, a break in
`dev/breaks/breaks.go`.

**Seen by** says how sure it is: *server* was done against the built server
or the command line, *report* comes from a checker's run and has only been
compared with the code since.

## Round of 2026-12-17, before the release after v0.35.0

All thirteen tasks, on a copy of SSL Studio's `examples/due-dates` and on
SSL written for the round. Three checkers, none told what the others or the
round had found. Every entry below was done again against the built server
before it was written down. Two `P1` were mended in the round: a class field
renamed from its `:DECLARE` changed the declaration only (rename A34), and
formatting rewrote an English message that starts with a SQL verb as SQL
(formatting A17: a string is read for SQL only where a SQL function takes
it, unless `ssl.format.sql.detectSQLStrings` is turned on). One is open,
because the maintainer has to choose first.

### P1

- **The always-on rules do not look inside a code block.**
  `fnA := {|n| n > 1 and n < 5};`, `{|o| o.Name}` and `{|n| Helper(n, 1)}`
  get no problem; the same `and`, `.Name` and `Helper(1, 1)` in a statement
  are errors (`bare_logical_operator`, `dot_property_access`,
  `direct_procedure_call`). *Should:* the three rules name no exemption for
  code blocks, as `nested_iif` and others do. *Seen by:* server. *Not seen:*
  STARLIMS refusing them in a block. *Where:* the rules read lexer tokens and
  a block is one token. *To choose:* whether a block's text is in the rules'
  reach, and whether a fix may then edit it (Fix All is tested never to).

### P2

- **A file with Windows line endings is formatted into one with both.**
  Code lines get LF; the line breaks inside a multi-line comment or string
  stay CR LF. Every script with a header comment is one. *Should:*
  formatting A10, "the output uses LF exclusively". *Seen by:* server and
  `--format --write`. An editor that normalises line endings hides it; the
  command line does not. A CR inside a string is part of its value, so A10
  may be the thing to change for strings.
- **Format Selection on whole lines also formats the line after.** A
  selection from 2:0 to 4:0 (lines 2 and 3, as Shift+Down makes it) returns
  an edit that runs to the end of line 4; with a body pasted at another
  indent, the `:ENDPROC;` after the selection is moved. *Should:* formatting,
  "MUST leave text outside the requested lines untouched". *Seen by:* server.
  *Where:* `handleRangeFormatting` passes the end line whatever its
  character; an end at character 0 is the line before.
- **Completion asked for after a letter is typed forgets the colon.** After
  `Me:` the list is the class's members; after `Me:Coun` (Ctrl+Space) it is
  the general list of 535, and `CountsDay` there inserts `Me:CountsDay(...)`,
  which gives `Me:Me:CountsDay(...)`; `Base:De` gives `Base:Me:Describe()`;
  `oMail:Su` does not offer `Subject`. *Should:* completion A4 and "the same
  list answers explicit invocation there". *Seen by:* server. *Not seen:* an
  editor accepting the item. *Where:* `contextAwareCompletions`,
  `internal/server/handler.go`, matches only a colon directly before the
  cursor.
- **The Suppress quick fix disconnects a `/*@private;` annotation.** For a
  problem on a `:PROCEDURE` line it puts its comment between the annotation
  and the procedure, and the server then says the procedure stays public.
  *Should:* code actions refuse a fix whose comment would corrupt something.
  *Seen by:* server. *Where:* `buildSuppressionAction`.
- **Signature help counts the comma inside a subscript.** In
  `SubStr(aRows[nI, 1], 2, 3)` every argument after the first is one too
  far. *Should:* signature help, "counting top-level commas only". *Seen
  by:* server. *Where:* `findFunctionContextFromTokens` tracks `(` and `{`,
  not `[`.
- **One missing `;` after `:DECLARE` or `:PARAMETERS` gives two reports
  that are not so.** `:DECLARE a, b` then `a := 1;` gets the right
  `unexpected_token`, and also `declare_initializer` and `redeclare_is_noop`
  ("already declared, first declared at line 3", its own line). *Should:*
  `unexpected_token`, "one finding per cause". *Seen by:* server.
- **A SQL data source in the documented order shows "No parameters".** With
  a header comment or `:NULLASBLANK := true;` above `:PARAMETERS`, hover on
  the `RunDS` name says so and definition lands on line 0. *Should:* hover
  A14, cross-file A15. *Seen by:* server. *Where:*
  `ExtractTopLevelParameters` stops at the first other keyword.
- **A byte-order mark makes `--validate` call a correct data source
  invalid,** with `unknown_token` or `datasource_sql_semicolon`, exit 1; and
  `--format --check` fails a formatted script that has one. *Seen by:*
  command line. The workspace index reads such files rightly.
- **The call graph keeps a procedure the unsaved text no longer has.** With
  `AddUp` typed over as `SumUp` and not saved, definition from a call to
  `AddUp` is null and the graph still draws the call resolved, to a node on
  the line that now says `SumUp`. *Should:* call graph A6, cross-file A12.
  *Seen by:* server. *Where:* `resolve`, `internal/server/call_graph.go`,
  asks the index without the open documents.

### P3

- **A rename asked from a comment or a string that spells a procedure
  renames the procedure,** when the client skips prepare-rename (which
  answers null there). *Should:* rename A23. *Seen by:* server.
- **`exitcase_last_in_branch` at the end of a file with nothing after the
  `:EXITCASE;`,** while a `:BEGINCASE` is being typed. *Seen by:* server.
- **A missing `;` after an `:IF` or `:WHILE` condition adds a false
  `assignment_in_condition`** on the next statement. *Seen by:* server.
- **The outline range of a procedure stops at column 0 of its `:ENDPROC`
  line.** *Should:* document symbols, "`:PROCEDURE` through `:ENDPROC`".
  *Seen by:* server.
- **`ssl/lexicalTokens`: a comment or string with no end stops before the
  final newline;** `ssl/syntaxTree` runs the same node to the end.
- **Signature help in a member call answers with the built-in function of
  the same name** (`sName:Replace("a", `). The catalog is silent.
- **`oRow:` typed above `sText := "a";` offers `sText` as a property** of
  the object, until the line is finished. *Should:* completion A3, A6.
- **A target built by concatenation is drawn as a call to a missing
  target** (`ExecFunction("Orders.Helpers." + sName)`). *Should:* call
  graph, "only targets written as a string literal are calls".
- **A setting value that is misspelled is taken without a word.**
  `indentStyle: "spaces"` gives tabs; `builtinFunctionCase: "pascalCase"`
  switches the casing off. A wrong type is reported; the command line
  refuses the same value.
- **After an inlay hint setting changes, the server does not ask the editor
  to fetch hints again.** A new request answers rightly.
- **Answers use the server's spelling of a file address.** A client that
  writes `(` or lower-case escapes gets `%28` and upper case back, in edits
  and in the address problems are published under. *Says otherwise:*
  cross-file A21, "the URIs in responses are the client's own spelling".
  VS Code and SSL Studio spell as the server does.
- **A folder renamed outside the editor and reported as two folders is
  lost:** the old files go, nothing under the new folder is read. Reported
  file by file, as SSL Studio does, it follows. *Not seen:* what VS Code
  sends.
- **After a string that spans lines, the arguments of a call continued on
  later lines are indented one tab,** where after a one-line string they
  are aligned under the call's parenthesis: `sSQL := "select ...` over
  several lines, then `" + IIf(bAll,` and the two arguments on their own
  lines. The catalog is silent. *Seen by:* `--format`. Two corpus files
  have the shape.
- **`docs/ssl-reference/gotchas.md` calls `:REGION "ReportTemplate";`
  correct and `--validate` reports it.** One of the two is wrong.

### Requests

The catalog describes each of these, so none is a defect. The first two do
the harm of a `P1`.

- **A rename skips a caller it cannot tell apart, without a word.** With
  `Helpers.ssl` in two folders, renaming `Total` in one leaves
  `ExecFunction("Orders.Helpers.Total")` as it was, and that call then goes
  to the other script (rename A11, "skipped silently").
- **Formatting cuts a call chain in two when the continued member is named
  like a keyword:** `nPick := oRandom` / `:Next(10);` becomes two
  statements. The lines carry errors before formatting too
  (`diag.unknown_keyword` names the shape it cannot tell apart).
- **With `ssl.format.sql.detectSQLStrings` turned on, a message that
  starts with a SQL verb can still be rewritten as SQL.** Of 34 long
  everyday messages, 2 on one line and 5 over two lines; of 38 short ones
  over two lines, 20. The setting is off by default for this reason, and
  the catalog says so (fmt.sql_in_strings).
- **A query held in a variable is not formatted by default,** also when
  its line runs past the limit: `sSQL := "select ...";` then
  `SQLExecute(sSQL)`. The server could follow a variable whose only use is
  the first argument of a SQL function.
- **A bracket string is not a call target.** `DoProc([AddUp])` is not
  followed, listed or renamed. The code says it is not legal dispatch
  syntax; no source for that was found.
- **Going to a procedure in another file lands at column 0,** where
  references, highlight and rename answer nothing (definition A8 asks for
  the line only). In the same file the landing is on the name.
- **Classes are known to the call graph and not to navigation.** Definition,
  hover and references do not follow `Me:Method()`, `Base:Method()`,
  `obj:Method()`, `:INHERIT` or a class name, and nothing is offered after
  an object that came from a class.
- **With `identifierCase: preserve`, a reflow still upper-cases column
  names that are SQL words** (`Count`, `Year`, `Level`).
- **Format Selection does not indent a body pasted flush left** (formatting
  A16: the first line keeps its place).
- **No rule reports a call to a procedure, method, field or class that is
  not there,** nor a comment with no `;` that takes the next statement with
  it.

### The tests

`go run ./dev/breaks` breaks each thing in its list, one at a time, and
each is noticed by the test named for it. Three were noticed by no test when the
round began and have one now: a request the server advertises and does not
register (`TestEveryAdvertisedRequestIsAnswered`), a file opened under
another spelling of its address (`TestOtherSpelling_IsTheSameFile`), and a
three-part call in another letter case (the old test passed through the
unique-procedure fallback;
`TestResolveDispatch_CaseInsensitive_PathNotOnlyProcedure`).

### Not checked

- STARLIMS itself: whether code a rule lets through runs there.
- A real editor. Every answer was read off the wire; what VS Code does with
  it was reasoned, not seen.
- Hostile input: huge files beyond 7,000 lines, broken bytes, the fuzzers.
- More than one workspace folder, and `--export-signatures`.
- On Windows the suite ran from programs built on Linux and passed, but for
  two tests of `internal/constants` that look for the build machine's path;
  the tasks themselves were not done there, only `--validate` and
  `--format` on a path with a space and an accent.
- `golangci-lint`, whose installed build is older than the Go this
  repository needs.
- The production corpus, but for one count: how many files format
  differently under the new `detectSQLStrings` default
  (`docs/reviews/corpus-baseline.md`). No task was done on it.
- SSL Studio sends `detectSQLStrings: true` itself (its copy of the
  server's defaults), so the new default does not reach it until that copy
  is changed.

## Known before the first round

These are described by the catalog, so they are requests and not defects.
They are here so that a round does not report them again.

- **A rename does not reach every call.** Calls that come in with
  `:INCLUDE` and methods called through `Me` or on a variable keep the old
  name ([feature.rename](../../catalog/features/rename.md)).
- **A one-part `DoProc` does not look in included scripts.**
  `DoProc("MaxWalkDays")` in a script that has `:INCLUDE
  DueDates.DueDateConstants` resolves in the same file only, so definition
  is null and the call graph shows it unresolved
  ([feature.cross_file_resolution](../../catalog/features/cross_file_resolution.md)).
- **One set of settings for every workspace folder.** A document is checked
  by the settings last sent, whichever folder holds it.
