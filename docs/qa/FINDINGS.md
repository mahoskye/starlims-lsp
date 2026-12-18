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
with a test and a break. What the language does with each shape was asked
of the SSL runner built from the compiler's source, with SSL written for
the question; the earlier Designer runs hold nothing on any of the three.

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

Everything that was open after that, one `P2`, 31 `P3` and 16 requests,
was then gone through in one pass. Each mend has a test that failed
before it, a criterion or a rule entry in the catalog, a break in
`dev/breaks/breaks.go` and a line in the changelog, and was done again
against the built server. What the language does with a shape was asked
of the SSL runner, with SSL written for the question.

- **Mended:** the `P2` (the rules that read the file around a code block
  now report inside it, pipeline A41), 30 of the `P3` and 14 of the
  requests. The changelog lists them one by one.
- **New rules, from the requests.** `missing_semicolon` and
  `datasource_repeated_parameters` (errors), `comment_runs_into_code`
  (warning), `unknown_method` (error) and `unknown_procedure` (warning).
  The last two answer "no rule reports a call to something that is not
  there". The runner refuses a class that calls `Me:Nope()`, and a script
  with `DoProc("Nope")` and no such procedure; a missing procedure of
  another script and a missing method of another object fail when the
  line runs. Only a class that inherits and includes nothing gets the
  error: with the production corpus as the workspace, three classes with
  a parent call a method no file declares, and whether those compile in
  STARLIMS is not known. Everything read from other files is a warning.
- **Classes in navigation** (definition A27-A31, hover A33-A35,
  references A32-A34, highlight A12, completion A28). Definition, hover
  and references follow `Me:Name()`, `Base:Name()`, a method called on an
  object whose class the code settles, a class name after `:INHERIT` and
  in `CreateUdObject`, and a field to its `:DECLARE`; completion after
  such an object offers the class's members. A step is taken only to
  exactly one class file. Rename is as it was: asked at every position of
  a four-file class workspace before and after, the answers are the same.
- **Checked again by two independent checkers,** who were not told what
  had changed: one on problems, fixes, formatting, data sources and the
  command line, one on navigation, completion, rename, files that change
  and classes. What they found in this pass's own work is mended, each
  with a test that fails without the mend:
  - a member call with white space or a line break at its colon
    (`Me: Nope()`, `oRule` then `:Chek()` on the next line) was no call to
    the rules for missing methods, navigation, the call graph or
    completion (call graph A24, completion A21); the runner runs it as
    the call written together;
  - a variable that another procedure assigns without declaring it, or a
    `:PUBLIC` one, was taken to hold the class its own procedure made,
    and `unknown_procedure` reported a method that the runner finds
    (call graph A20);
  - the problems of an open file did not follow an unsaved edit of
    another (pipeline A49);
  - `--validate` put a finding on the first line of a data source with a
    byte-order mark one column too far (CLI A20);
  - a rule given a misspelled severity went back to its default
    (pipeline A36);
  - `missing_semicolon` passed over an `:INCLUDE` or `:INHERIT` path at
    the end of the file, and a data source header statement with no `;`
    above another header statement (pipeline A43).
- **Not reproduced:** the whole-file Suppress fix writing before a
  byte-order mark. The mark's mend (pipeline A40) took it away.
- **Left as it is, with the reason:**
  - A file that came with CR LF keeps it inside a string over several
    lines. The break is part of the string's value (formatting A10).
  - Renaming a data source's parameter does not edit its callers. There
    is nothing to edit: the runner binds the values of `RunDS` by
    position, and a `{"name", value}` pair is one array value (rename
    A41).
  - A field that is not there, and a class or a script that is not in the
    workspace, get no report. A property can be added while the code runs,
    by an assignment or `AddProperty`, and a project often holds one part
    of a system.

### P1

None open.

### P2

- **A data source in SSL with two `:PARAMETERS` statements that both give
  defaults gets no problem;** the runner refuses it through `RunDS`
  ("Expected ;, found :="). One rank lower for input nobody writes by
  accident. As in the last release. *Seen by:* `--validate`, runner
  (checker).

### P3

Found while the others were mended, and not mended.

- **Completion inside a code block answers nothing** (`x := {|y| };` with
  the caret in the body). The lexer's test for "inside a string" counts a
  block. *Seen by:* report (the mender of the completion entries).
- **In a SQL data source whose header follows a `/* ... */` comment,
  completion offers nothing on the first header line.** Without the
  comment it offers the header's keywords. *Seen by:* report.
- **A SQL data source with a banner closed the SSL way and a `/* */`
  comment in its SQL is reported for the wrong cause:** `/* Orders;` then
  `:DSN := LIMS;`, `:PARAMETERS nLab := 1;` and
  `SELECT A /* all */ FROM T` gets `comment_termination` on the comment in
  the SQL. The file is broken, and in another way: the runner's data
  source builder takes everything from the banner's `/*` to the first `*/`
  for one comment, so the header and the `SELECT` are gone and the SQL
  sent is `FROM T`. Without the comment in the SQL the file is valid and
  built whole. The `sqlds` snippet writes such a banner. *Should:* one
  report on the banner that says so. *Seen by:* `--validate`, runner.
- **Completion with the caret before a kept byte-order mark answers with
  an edit range that does not hold the caret** (0:1 to 0:1 for a caret at
  0:0), which the protocol asks for. What an editor does with it was not
  seen. *Seen by:* report.
- **Hover answers on the `?` marks of `?sId?`,** where references,
  definition and highlight answer on the letters of the name only. *Seen
  by:* report.
- **`ssl/syntaxTree` gives an `error` node for the SQL of a data source,**
  where `ssl/lexicalTokens` gives none. *Seen by:* report.
- **`Me:` completion, and so completion after an object of a class, does
  not offer the procedures of a script an ancestor includes, of an include
  of an include, or a private included one,** which definition follows.
  *Seen by:* report (the mender of class navigation).
- **A member call inside a code block is not followed** (`{|x|
  Me:Check(x)}`), and neither is `Me:` in a script that only a class
  includes. *Seen by:* report.
- **A bare use of a field's name inside a method is listed with the
  field's `:DECLARE`** by references and highlight, as before. The runner
  says a bare name there is not the field ("Variable is undefined"), and
  `unqualified_field_read` reports it. *Seen by:* report.
- **The words of an `:INCLUDE` or `:INHERIT` path are read as a
  variable, field or procedure of the same spelling** by definition,
  hover, references and highlight (`:INHERIT Gone.Parent;` beside
  `:DECLARE Parent;`); the references entry says such words never are
  (its behaviour text). Rename
  refuses there, so no edit results. As in the last release. *Seen by:*
  editor (checker).
- **Prepare rename accepts a script segment of a target
  (`ExecFunction("Orders.Other")`) and a method of a class named in a
  dotted target, and rename then answers nothing,** with no reason given
  (rename A12, A15). As in the last release. *Seen by:* editor (checker).
- **A `CreateUdObject` inside a code block is not followed** by
  navigation or the call graph, as the member calls there are not.
  *Seen by:* editor (checker).
- **Highlight lists less than references** on a method called on an
  object, when the same file names the method in a dotted target string.
  *Seen by:* editor (checker).
- **Format Selection in a CR LF document returns an edit whose end counts
  the CR of the last line, and LF line ends in its text.** VS Code
  normalises line ends and would not show it; reasoned, not seen in an
  editor. As in the last release. *Seen by:* editor (checker).
- **A reflow of SQL breaks the line at the `FROM` inside
  `EXTRACT(YEAR FROM d)`,** and a one-line `exec dbo.Proc ...` is not laid
  out. Both as in v0.35.0. *Seen by:* report.

### Requests

The catalog describes each of these, so none is a defect.

- **A call chain continued on the next line with a member named like a
  keyword is reported as three errors:** `nPick := oCount` then
  `:Next(10);`. The runner runs it. Formatting no longer cuts the chain in
  two (formatting A19), and the lexer still takes the keyword, so that a
  statement which lost its `;` before a keyword is reported
  (`diag.unknown_keyword` names the shape as the one it cannot tell
  apart). No corpus file has it. Giving the lexer the formatter's reading
  would mend it for every feature. *Seen by:* `--validate`, runner.
- **`keyword_uppercase` is an error, and the runner accepts `:if`,
  `:EndIf` and `:Return`.** The rule stands on earlier Designer runs, and
  the runner disagrees with them; which of the two is right about
  lower-case keywords is open. *Seen by:* report.
- **A comment with no `;` that takes a call with it is not reported**
  (`/* send the feed` then `DoProc("Send");`): `comment_runs_into_code`
  reports a swallowed keyword or assignment only, since comments that end
  by naming a call are common. On the corpus the rule as it stands gives 8
  findings in 8 files.
- **Rename cannot start from a `?name?` placeholder** (a known gap in
  `feature.rename`).
- **An alias without `AS` after a bare column is not taken for SQL** by
  `detectSQLStrings` (`select o.amount total from orders o`).
- **`unknown_method` leaves `Me:ToString()` and `Me:clone()` alone,**
  which the runner refuses in a class: the type reference lists both as
  members of every object.
- **In a data source written in SSL, `unexpected_token` is off,** so a
  header statement that lost its `;` before the next statement passes;
  the catalog's reason ("their bodies are SQL") holds for SQL data
  sources only.
- **`missing_semicolon` offers no fix that writes the `;`,** only
  Suppress.
- **A misspelled rule name in `ssl.diagnostics.rules` is ignored without
  a word on stderr,** where a misspelled value is named.
- **Explicit completion while a keyword is typed** (`:DECL`) gives items
  with `insertText ":DECLARE"` and no range; whether an editor then writes
  `::DECLARE` depends on its word rule. Not seen in an editor.

### The tests

`go run ./dev/breaks` breaks each thing in its list, one at a time, and
each is noticed by the test named for it. Three were noticed by no test when the
round began and have one now: a request the server advertises and does not
register (`TestEveryAdvertisedRequestIsAnswered`), a file opened under
another spelling of its address (`TestOtherSpelling_IsTheSameFile`), and a
three-part call in another letter case (the old test passed through the
unique-procedure fallback;
`TestResolveDispatch_CaseInsensitive_PathNotOnlyProcedure`).

One weakness of the test client is known and not mended: `testClient.send`
in `internal/server/server_state_test.go` reads every notification as a
`publishDiagnostics`, and would fail on a `window/showMessage`.

### Not checked

- A real editor. Every answer was read off the wire; what VS Code does with
  it was reasoned, not seen.
- Hostile input: huge files beyond 7,000 lines, broken bytes, the fuzzers.
- More than one workspace folder, and `--export-signatures`.
- The tasks on Windows. The suite ran there from programs built on Linux
  and passed, all eight packages, with everything above mended (one test
  of the pass built a folder name Windows refuses, and was mended); of the
  tasks only `--validate` and `--format` were done, on a path with a space
  and an accent, and on files with CR LF, CR alone, one and two byte-order
  marks, a class that calls a method it does not have, and a last
  statement with no `;`.
- The mends with format settings other than the defaults, and whether a
  client that does not allow for it writes `::RETURN` when the `:RETURN`
  item is accepted after `:RETU` (the item has no text edit).
- `golangci-lint`, whose installed build is older than the Go this
  repository needs.
- The production corpus, but for counts
  (`docs/reviews/corpus-baseline.md`): which files format differently and
  whether formatting moves any between valid and invalid, which get a
  different list of problems from `--validate`, and what the two rules
  for missing calls report with the corpus as the server's workspace. No
  task was done on it.
- Time and memory on a large workspace, beyond this: the server answered
  the opening of each of the 6,228 corpus files, with the corpus as its
  workspace, in 27 seconds together. The index now also keeps what class
  navigation needs; its size was not measured.
- The new rules and class navigation in SSL Studio or any other editor.
  A consumer that lists the diagnostic codes gains five.
- SSL Studio sends `detectSQLStrings: true` itself (its copy of the
  server's defaults), so the new default does not reach it until that copy
  is changed.

## Known before the first round

These are described by the catalog, so they are requests and not defects.
They are here so that a round does not report them again.

- **A rename does not reach every call.** Calls that come in with
  `:INCLUDE` and methods called through `Me` or on a variable keep the old
  name ([feature.rename](../../catalog/features/rename.md)). References
  lists the method calls since the round of 2026-12-17; rename does not
  act on that list yet.
- **A one-part `DoProc` does not look in included scripts.**
  `DoProc("MaxWalkDays")` in a script that has `:INCLUDE
  DueDates.DueDateConstants` resolves in the same file only, so definition
  is null and the call graph shows it unresolved
  ([feature.cross_file_resolution](../../catalog/features/cross_file_resolution.md)).
- **One set of settings for every workspace folder.** A document is checked
  by the settings last sent, whichever folder holds it.
