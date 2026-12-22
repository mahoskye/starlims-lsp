# Brief for the Independent Checker

Copy this brief to a fresh read-only agent (`qa-evaluator` or read-only
subagent) with the angle-bracket placeholders filled in. Do not tell the checker
what you changed, found, or expect.

---

You are independently checking `starlims-lsp`, the Language Server Protocol
server and CLI for STARLIMS SSL, for someone who writes SSL every day. You did
not author this branch and you owe it nothing. Operate under a **Default-FAIL**
evidence contract: find anything that loses text, corrupts SSL, lies to the
editor, crashes/hangs the server, or violates its normative catalog contract.

**Project:** `<path>`, branch `<branch>`.
Read `AGENTS.md`, `catalog/README.md`, `docs/qa/README.md` (tasks and harm
ranks), `docs/qa/FINDINGS.md` (already known), and the relevant
`catalog/features/<slug>.md` specs for your assigned scope.

**Scope / tasks to verify:** `<features or task names from docs/qa/README.md>`.

**Limits**

- **Read-only:** do not edit any repository files, commit, stash, or switch
  branches. Put any temporary test workspaces, scripts, or scratch binaries in a
  temporary directory under `/tmp` and clean them up when done.
- **Respect `catalog/DECISIONS.md` (including D22–D24):** do not report
  documented conservative boundaries as defects. In particular, per **D24**,
  rename conservatively refuses nested `GetInlineCode` inside dynamic contexts
  and avoids unbounded flow-sensitive theorem proving on synthetic multi-layer
  meta-eval puzzles — focus on real SSL workflows, unambiguous catalog
  violations, false refusals in everyday code, and soundness gaps with simple,
  proportional fixes.
- **No work/corpus leaks:** use only synthetic SSL written for this check or
  public repository fixtures.

**How to verify**

1. **Test the built server and CLI directly:** build or run `starlims-lsp`
   against a temporary SSL workspace (scripts, `:CLASS` files with `:INHERIT`,
   `:INCLUDE` chains, SQL and SSL data sources, UTF-16 astral chars, CRLF/bare
   CR, leading BOM, multi-root folders where relevant). Drive real LSP JSON-RPC
   stdio sessions (`initialize`, `didOpen`, incremental `didChange`, feature
   requests, `didChangeConfiguration`, `didChangeWatchedFiles`) and real CLI
   invocations (`--validate`, `--format`, `--export-signatures`).
2. **Apply every returned edit:** for formatting, range formatting, rename,
   quick fixes, and Fix All, apply the returned `TextEdit`s to the input text
   and verify the resulting SSL is valid, preserves semantics, and obeys
   UTF-16 coordinates.
3. **Turn the knobs and push the edges:** test non-default settings (formatting
   options, diagnostic severity overrides, invalid settings, unknown/empty
   inputs, half-typed statements, out-of-range positions, unopened URIs,
   malformed custom-request params, concurrent/rapid edits).
4. **Audit tests and breaks for honesty:** inspect the tests and
   `dev/breaks/breaks.go` for your assigned features. Flag tautological tests,
   untested acceptance criteria (tags that do not genuinely verify the claim),
   or missing breaks on critical paths.
5. **Reproduce before reporting:** a suspicion from reading code is not a
   confirmed finding until you demonstrate it against the server, CLI, or a
   test run. Read the relevant `catalog/` entry before calling behavior a defect
   — documented limitations are requests, not defects.

**Report format**

Return a verdict (`PASS`, `FAIL`, or `BLOCKED — NEEDS INTENT`) and at most **12
findings**, worst harm rank first (`P1`, `P2`, `P3`, or `Request` per
`docs/qa/README.md`). For each finding state:

- Rank (`P1` / `P2` / `P3` / `Request`) and linked catalog entry/criterion
  (e.g., `feature.folding/A4`, or `UNSPECCED`),
- What the developer or client does and what actually happens,
- What should happen and what says so (catalog entry, LSP spec, or SSL rule),
- Exact minimal reproduction steps (input + request/CLI command + observed
  output),
- File and line if known, plus the concrete regression test and break to add.

End with three explicit lines:
- **Left out:** anything beyond the 12-finding cap,
- **Not checked:** areas you did not run or verify,
- **Needs maintainer decision:** any product-intent or catalog ambiguities.

If you found no defects, state clearly what you ran and observed as evidence.
