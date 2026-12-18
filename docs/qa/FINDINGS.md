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
it, unless `ssl.format.sql.detectSQLStrings` is turned on). A third was mended
after the round, below.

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

The `P1` and the two `P2` that were open after that are mended too, each
with a test and a break. What STARLIMS does with each shape was asked of
the SSL runner built from the compiler's source, with SSL written for the
question; the earlier Designer runs hold nothing on any of the three, and
none of them has been run in STARLIMS itself.

- **The rules look inside a code block** (diagnostics pipeline A39, code
  actions A15). The finding named three rules; 35 of 37 mistakes tried
  were reported in a statement and not in a block. The runner refuses
  `and`, `.Name` and a direct call in a block as it does in a statement.
  The rules that can judge an expression by itself now judge a block's
  body, and a body that is not one expression is an `unexpected_token`.
  Chosen with it: no fix edits the text of a block, and a finding on an
  inner line of a block over several lines is offered the whole-file
  Suppress.
- **`:PUBLIC a := 1;` is a `declare_initializer`.** The runner refuses it
  with the error it gives `:DECLARE a := 1;`.
- **A `/* ... */` comment among a SQL data source's header statements is
  transparent** (diagnostics pipeline A38, cross-file A29). The runner's
  data source builder takes comments out before it reads the directives,
  and gives the same parameters and SQL with the comment as without.

A fifth checker, not told what the mends were for, tried the three. What
it found was mended with them: the fix for `trailing_skip_commas` edited
the text of a block and took a comment with it; after a comment holding a
character longer than one byte, every position on a data source's header
line was late, and the keyword fix wrote over the wrong text (there before
the mend for a comment at the top of the file); a comment before
`:PARAMETERS` on its line, two comments on a line, a comment in the list
of a second statement on a line and a `--` comment in the list still hid
the parameters; the rules for SQL strings, literal types, `Me` and `Base`,
delimiters and unreadable tokens were not among those run on a block; and
every block cost a pass over the whole file. Its pairs led to one more: a
code block that never closes read the rest of the file as its body and
got no problem at all, the known gap of `unclosed_delimiter`, now
reported on the block's `{`. What is still open from it is below, marked
*checker 5*.

A sixth checker then tried the reworked header reading and the block
rules. Mended with them: a comment over lines that opens after another on
its line still hid `:PARAMETERS`; a never-closed block came with the
`:PROCEDURE` and the `(` around it reported as unclosed too, and with
`code_block_structure` while `{|` was being typed; and a brace in a
comment inside a block counted for the block's end, where the runner
evaluates `{|q| /* a } brace; q + 1}` and `{|q| /* a { brace; q + 1}`
alike. It also found one that was there before the round: in a SQL data
source with a `/* ... */` comment in its header, rename changed a
parameter's `@name` in the SQL and left its declaration, or the other way
round. Rename, references, hover and definition read the file as SSL,
where a comment runs to the next `;`. Reading the cause showed two more of
its kind: a comment in the SQL hid the placeholders after it, and a column
spelled like the parameter was renamed with it. The four now read the
header as the diagnostics do and, of the SQL, the `@name` placeholders
alone (rename A35, references A28).

A seventh checker tried that reading on 77 data source shapes at every
position. Mended with it: the bare value of a builder directive spelled
like a parameter (`:TABLENAME := nLab;`) was renamed with the parameter; a
new name that was already an `@name` of the SQL was taken from the
declaration and refused from the placeholder (rename A36); and document
highlight marked less than references listed (document highlight A9). The
runner settled two of its questions: of two `:PARAMETERS` statements it
reads the first and sends the second to the database as SQL, and a default
may name an earlier parameter (`nNext := nLab + 1` becomes
`:DEFAULT nNext, nLab + 1;`). What is open from it is below, marked
*checker 7*.

It also found one that was there before the round, for every kind of
file: a byte-order mark kept in an open document. A client that sends
U+FEFF as the first character of the text counts it, and the server gave
it no place, so every answer on the first line was one place to the left
and rename wrote over the character before the name
(`:PARAMETERS sDay,zNewb;`). The server now holds white space where the
client holds the mark, so every feature names the client's positions, and
no edit starts before the mark (pipeline A40, rename A37). Checked over a
real connection: 7,191 requests on eight documents, each asked with and
without the mark, at every position.

A fourth independent check (*checker 8*), of marked documents alone and
not told what was changed, found no P1: about 4,400 positions on 85
files against the same text without the mark, 1,327 random ranges, and
480 change steps in which the server's text never left the client's. It
found one P2, mended: the outline, a jump to a script, the call graph and
a problem that covers the file still named the place before the mark,
where typing pushes the mark into the file, and with the caret there
nothing answered. The server now names the place after the mark and
answers at the place before it as at the place after. A range of lines
from the first also lost that line's indentation with the mark in front;
mended with it. What is open from it is below.

### P1

None open.

### P2

- **The rules that need the file around a code block do not look inside
  it.** In a class, `{|q| DoProc("Helper", {q})}` gets no
  `doproc_in_class` and `{|q| nTotal := q}` no
  `unqualified_field_assignment`; `{|q| Branch("SKIP")}` gets no
  `branch_target_label`; `{|q| aItems:Count}` no `invalid_native_member`,
  where the type comes from the variable; `{|q| MYUSERNAME := q}` no
  `global_assignment`. The opt-in rules `undeclared_variable`,
  `invalid_sql_param` and `hungarian_type_mismatch` are silent in a block
  too. *Should:* the same finding as in a statement; the catalog names
  these as not run (diagnostics pipeline, code-block bodies), so the
  server says nothing untrue of itself, and a developer still gets no
  word. *Seen by:* server (checker 5). *Where:* a body is judged by
  itself, and these rules read the class's methods and fields, the
  file's labels or its declarations.

### P3

- **Signature help inside a code block answers for the call around the
  block.** In `AEval(aRows, {|x| SubStr(x[1, 2], 3)})` the cursor in
  `SubStr` gets `AEval`, parameter 1; in `fn := {|x| SubStr(x, 1)};` it
  gets nothing. *Should:* signature help, "the innermost enclosing call's
  signature MUST be shown". A block is one token, and signature help does
  not look into it as the rules now do. *Seen by:* server (checker 4).
- **In a block, `"abc":Nope()` gets `unexpected_token` without the
  `unknown_keyword` a statement gets with it.** One finding for the text
  either way. *Seen by:* server.
- **At the very start of a file that starts with a comment, completion
  offers nothing;** at the start of a comment anywhere else it offers its
  list, and so it does in the same file with a byte-order mark kept in
  front. *Seen by:* server (the comparison for pipeline A40; checker 8).
- **A second byte-order mark right after the first is an unknown token,
  and formatting then puts two blank lines after the marks;** a SQL data
  source that starts so is read as SSL. A client that keeps the mark and
  also saves with one makes this file. The catalog speaks only of a mark
  at the start. *Seen by:* server (checker 8).
- **The unknown-token problem for a stray byte-order mark shows the mark
  itself between its quotes,** which reads as `Unknown token: ''`. *Seen
  by:* server (checker 8).
- **A jump into a closed file that has a byte-order mark on disk names
  its very start.** Ranges in a file read from disk are counted without
  the mark (references A25, rename A32); a client that keeps the mark
  when it opens the file lands in front of it. Not looked at further.
  *Seen by:* server (checker 8 did not reach it; read from the catalog).
- **Completion with the caret before a kept byte-order mark inserts
  there:** the items carry no range, so the client writes at the caret,
  in front of the mark. Typing there does the same without the server.
  *Seen by:* server (checker 8).
- **Of two `:PARAMETERS` statements in a SQL data source the second is
  followed as a declaration.** Hover on its `@nLab` says "parameter
  variable", references and rename take it for one, and
  `datasource_undeclared_placeholder` says, rightly, that `@nLab` has no
  declaration: the runner reads the first statement only. Nothing reports
  the second statement itself. *Seen by:* server (checker 7).
- **`redeclare_is_noop` on a default that names an earlier parameter**
  (`:PARAMETERS nLab := 1, nNext := nLab + 1;`): the `nLab` in the default
  is a use, and the runner accepts it. *Seen by:* server (checker 7); the
  same in v0.35.0.
- **Hover's "Declared at" counts characters, not the editor's columns:**
  after `/* 😀😀 */` on the line it names column 34 where definition
  answers column 36. *Seen by:* server (checker 7).
- **On the `@` of a placeholder nothing answers;** hover, prepare rename
  and references start at the first letter of the name. For `?sId?` hover
  answers on every character (hover A26). *Seen by:* server (checker 7).
- **References asked from a word inside a comment or a string answer that
  word's symbol,** in a data source header and in a script alike. *Seen
  by:* server (checker 7); the same in v0.35.0.
- **A SQL data source is read as SSL, with errors that are not so,** when
  the `;` after `:PARAMETERS` is missing, and when its lines end in a bare
  CR. *Seen by:* server (checker 7); the same in v0.35.0.
- **With SQL on the header's own line after a comment**
  (`:PARAMETERS sDay := ""; /* c */ SELECT ...`), the file is read as SSL,
  as it is without the comment, and `comment_text_after_terminator` points
  at the `/` of `*/`. *Seen by:* server (checker 6).
- **In a data source header, a `/* ...` comment over lines inside the
  `:PARAMETERS` list with a `;` in it ends the list at that `;`.** It is
  read the SSL way, as the catalog has it for a comment closed by `;`.
  *Seen by:* server.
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

- **A `--` comment in the middle of a line that holds `:=` makes a SQL
  data source an SSL one:** `SELECT A FROM T -- was x := 1` gets
  `unknown_token` on each `@`. A `--` comment at the start of a line, a
  `/* */` comment and a string do not (pipeline A26: "a mid-line `--`
  (SSL decrement territory) does not suppress marker detection").
  *Seen by:* server (checker 7).
- **Completion in the SQL of a data source offers SSL,** and none of the
  file's parameters after `@`. *Seen by:* server (checker 7).
- **Renaming a data source's parameter does not edit its callers.** The
  name a caller passes, `RunDS("Lab.Orders", {{"nLab", 2}})`, is a string
  in another file and stays as it was; nothing reports the pair as naming
  no parameter. *Seen by:* server (checker 6's rename script).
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
