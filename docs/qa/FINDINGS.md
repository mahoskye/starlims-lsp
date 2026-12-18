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

The nine `P2` of the round were mended after it, each with a test and a
break: mixed line endings after formatting (formatting A10), Format
Selection reaching the line after whole lines (formatting A18), completion
forgetting the colon while a member name is typed (completion A21), the
Suppress fix disconnecting `/*@private;` (code actions A14), signature
help counting the comma of a subscript (signature help A12), two false
reports after a declaration list with no `;` (unexpected_token), a SQL
data source with a comment or a directive above `:PARAMETERS` showing "No
parameters" (cross-file A29), a byte-order mark on the command line (CLI
contract A20), and the call graph keeping a procedure the unsaved text no
longer has (call graph A21). Each was done again against the built server
after its mend.

A fourth checker, not told what the mends were for, then tried the nine
changed behaviours. Four gaps next to the mends were mended with them: a
`--` or `/* */` comment in a SQL string laid out again kept its CR
(formatting A10); a member name typed a space or a line from its receiver,
or after a string or a constructor, got the general list (completion A21);
in a class file the Suppress fix took the whole-file form although the
annotation has no effect there (code actions A14); and hover on a `RunDS`
or `ExecFunction` target named the saved file's parameters while
definition followed the open buffer (cross-file A29). What it found that
was there before the mends is below, marked *checker 4*.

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

- **`:PUBLIC a := 1;` gets no problem.** Nor does `:PUBLIC a, b := 1, c;`.
  `:DECLARE a := 1;` gets `declare_initializer`, and `:PUBLIC a = 1;` and
  `:PUBLIC a b;` get `unexpected_token`. *Should:* unexpected_token leaves
  a `:=` in a list "to the rule that names them" (`declare_initializer`,
  `inline_default_outside_datasource`), and neither names `:PUBLIC`.
  *Seen by:* `--validate` (checker 4). *Not seen:* what STARLIMS does with
  it.
- **In a SQL data source, a `/* ... */` comment between or after the
  directives hides `:PARAMETERS`.** `:DSN := LIMS;` / `/* note */` /
  `:PARAMETERS sDay := "";` gives "No parameters" on hover, definition on
  line 0, and `--validate` reports `datasource_sql_semicolon` at the `;`
  of `:PARAMETERS` and each `@name` as undeclared. So does the comment
  after `:DSN := LIMS;` on its line. The same with `/* note;` or `--`, and
  the comment at the top of the file, are read rightly (cross-file A29
  names that order). *Seen by:* server (checker 4). *Not seen:* a data
  source written so, or STARLIMS taking one.

### P3

- **Signature help inside a code block answers for the call around the
  block.** In `AEval(aRows, {|x| SubStr(x[1, 2], 3)})` the cursor in
  `SubStr` gets `AEval`, parameter 1; in `fn := {|x| SubStr(x, 1)};` it
  gets nothing. *Should:* signature help, "the innermost enclosing call's
  signature MUST be shown". A block is one token, as in the `P1` above.
  *Seen by:* server (checker 4).
- **A file whose line ends are CR alone is not read as lines.**
  `--format` leaves the CR inside a comment and joins the comment to the
  statement before it; over LSP lines are counted by LF only, so a client
  that takes CR as a line end gets ranges one line short. *Should:*
  formatting, "Output uses LF line endings". *Seen by:* `--format`
  (checker 4). *Not seen:* an editor that sends such text.
- **In a document that starts with a byte-order mark, the whole-file
  Suppress fix writes its comment before the mark,** which then stands in
  the text as an `unknown_token`. Over LSP only; an editor takes the mark
  off before it sends the text. *Seen by:* report (checker 4, once).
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
- **A file that came with CR LF keeps it inside a string over several
  lines,** after formatting too, so such a file still has both kinds. The
  line break is part of the string's value (formatting A10).
- **Ctrl+Space directly after the colon of a receiver nothing is known of
  answers the full set,** with `Me:Method()` items in a class method
  (completion: "the full set on explicit invocation"). One letter later
  the answer is no items (completion A21).
- **A problem on a `:PROCEDURE` line under `/*@private;` can be
  suppressed for the whole file only** (code actions A14): the line form
  looks at the line directly below it, where the annotation has to stand.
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
- The tasks on Windows. The suite ran there from programs built on Linux
  and passed, all eight packages, with the nine `P2` mended; of the tasks
  only `--validate` and `--format` were done, on a path with a space and
  an accent, and on a file with CR LF and one with a byte-order mark.
- The mends with format settings other than the defaults, and whether a
  client that does not allow for it writes `::RETURN` when the `:RETURN`
  item is accepted after `:RETU` (the item has no text edit).
- `golangci-lint`, whose installed build is older than the Go this
  repository needs.
- The production corpus, but for two counts: how many files format
  differently under the new `detectSQLStrings` default, and under the
  line-ending and byte-order-mark mends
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
