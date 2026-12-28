# Checking that the language server works

How `starlims-lsp` is checked before a release, and what is checked. It is
the process SSL Studio adopted in its ADR 0061, fitted to a server: there the
tasks are done in the running app, here they are done through a real client
connection and the command line. What has been found and not mended is in
[FINDINGS.md](FINDINGS.md).

The [catalog](../../catalog/README.md) stays normative. It says what should
happen when that is in doubt. It is not the list of what to check.

## The rules

1. **Everyday tasks come first.** A round starts by doing the tasks below
   against the built server, as an editor does: `initialize` with a
   workspace, `didOpen`, `didChange` as typing sends it, then the requests,
   each sent as a full client sends it. After each, look at the answer and,
   where an edit came back, at the text with the edit applied.
2. **A test counts when it notices a break.** `dev/breaks/breaks.go` breaks
   one thing a developer relies on and names the test that has to fail.
   `go run ./dev/breaks` proves it. A test that carries a criterion's tag,
   and passes, proves nothing of that criterion.
3. **A claim runs out with its code.** The text a break replaces has to
   stand in its file exactly once. When that code is rewritten, the suite
   fails until somebody has looked at the break again.
4. **Findings are ranked by harm** to somebody writing SSL, and a report has
   at most 12. What did not fit is one line at its end.
5. **Three passes at most,** then the maintainer decides what is next.
   Hostile input (huge files, broken bytes, the fuzzers) is a round of its
   own, with a limit agreed first.
6. **A round covers what changed:** the tasks the changes since the last
   release touch. Before a release that follows no round, it covers them all.
7. **No report beyond the findings.** A round ends with FINDINGS.md brought
   up to date.

## How harm is ranked

| Rank | What it means |
| --- | --- |
| `P1` | An edit the server returns loses text or changes what the code does, or the server says that code which fails in STARLIMS is fine. |
| `P2` | A task cannot be finished, or the server says something that is not so. |
| `P3` | The task can be done, with a detour or a doubt. |

- An edit is a format, a rename, a quick fix or Fix All. "Changes what the
  code does" is judged on the text after the edit, not on the edit's intent.
- "Fails in STARLIMS" covers only what an always-on rule claims to catch. A
  mistake no rule claims is a request, not a finding.
- A false report on correct code is `P2`: the developer either changes good
  code or stops believing the list.
- A defect that needs input nobody would write by accident is one rank lower.
- A server that stops answering is ranked by the task it stops.

## The tasks

Use a copy of SSL Studio's `examples/due-dates`, or SSL written for the
round. Never use code from a work project. Each task is done when what it
says can be seen in the server's answers. The word in brackets is its name in
`dev/breaks/breaks.go`.

1. **Open a project (`open`).** Start the server on the project and open a
   script. Its problems arrive, the outline lists its procedures, folding
   and semantic tokens cover it, and a workspace symbol search finds
   `AddWorkingDays` before and after the file is opened.
2. **Write a procedure (`write`).** In a new script, type a procedure with
   parameters, an `:IF` and a call to a built-in function, one character at
   a time, taking what completion offers. Hover says what the function
   does, signature help follows the argument being typed, inlay hints name
   the arguments, and the text is valid SSL at the end. While a statement is
   half typed, the server keeps answering and reports only what is wrong.
3. **Read the problems (`problems`).** Make the common mistakes a rule
   claims: `AND` for `.AND.`, a missing `;`, a block left open, a string
   left open, an array read at index 0. Each is reported once, at the place
   it is made, and goes when it is mended. A suppression comment and a
   severity setting change what they say they change. A mistake no rule
   claims (a read of a field that is not there) is a request.
4. **Mend with a quick fix (`fix`).** In a script with mistakes that have a
   fix (bare `AND`, a keyword in lower case), take the quick fix for one
   problem and Fix All for the rest. The text after each is valid, does
   what it did before, and the problems left are the ones whose fix would
   change what the script does, or that have none.
5. **Format (`format`).** Format a script, a selection, and a script that is
   half written. Only whitespace, line breaks and the casing the settings
   name change; formatting twice changes nothing more; SQL in a string still
   says the same.
6. **Follow a call (`follow`).** From a call go to its procedure, find its
   other callers from where the cursor lands, and find the same calls in the
   call graph: for `DoProc`, `ExecFunction` in its two and three part forms,
   `RunDS` and `:INCLUDE`. A target that does not exist goes nowhere.
7. **Rename (`rename`).** Rename a local variable that another procedure
   also uses, a parameter, and a procedure other files call (`Combine`).
   With the edit applied, every use has the new name, nothing else has
   changed, and the project has no new problems. What cannot be renamed
   safely (a class field, a name already in use) is refused with a reason.
8. **Keep up with the files (`stay-current`).** Change a script without
   saving, save it, change it outside the editor, add a file, delete one,
   and rename a folder, reporting each file as SSL Studio does. Definition,
   references, the call graph and the problems of other open files follow
   each step.
9. **Work with a class (`class`).** In `DueRule` and `RushDueRule`: complete
   after `Me:` and `Base:`, find the class's method calls and its parent in
   the call graph, and see the class's own mistakes reported. Go from
   `Me:Method()`, `Base:Method()` and a method called on an object made
   with `CreateUdObject` to the method, from a class name to the class,
   and from a field to its `:DECLARE`; references lists the same calls.
10. **Work with a data source (`data-source`).** Open a SQL data source and
    one written in SSL. Problems, formatting and `RunDS` navigation treat
    each as what it is, and its parameters are known where it is called.
11. **Check and format from the command line (`cli`).** Run `--validate`
    and `--format` on files and on stdin, with `--strict`, `--check` and
    `--write`. The exit code, the JSON and the files on disk are what
    [the contract](../../catalog/features/cli_contract.md) says.
12. **Change the settings (`settings`).** Change a rule's severity, a format
    option and the inlay hint threshold while a script is open, at start and
    later. What is shown follows at once, and a setting that is wrong is
    reported without the others being dropped.
13. **Draw the structure (`structure`).** Ask for `ssl/syntaxTree` and
    `ssl/lexicalTokens` of a script, a class and a half-written script.
    Every character of the text is in the tree once, and each token is
    where the text has it.

## A round

1. **Scope.** `git log <last tag>..HEAD` names what changed, and so the
   tasks. Read the open findings for them.
2. **Prove the tests.** `go run ./dev/breaks`. `MISSED` is a finding. For
   what the change adds, write the break first, see it missed, then write
   the test. A run compiles in a build cache of its own, kept to about
   10 GB (`-cache-gb`) and removed at the end. Only the build without a
   break is kept, for the next run to start from.
3. **Do the tasks,** against a build of the branch.
4. **Have it checked by somebody else,** who did not make the change, may
   change nothing, and is not told what was found.
5. **Do again** what the checker reports before believing it. Read the
   catalog entry before calling anything a defect: what the entry describes
   is at most a request.
6. **Mend** `P1` in the round, test first. Write the rest down.
7. **Before a release, run the suite on Windows.** CI runs on Linux only,
   and the people who write SSL work on Windows. Test programs built with
   `GOOS=windows go test -c` run there from each package's folder. The two
   tests of `internal/constants` that read the build machine's path pass
   when the repository is unpacked on the Windows machine at the path it
   was built at (`/tmp/x/lsp` on Linux is `C:\tmp\x\lsp` there).
