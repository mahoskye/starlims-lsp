---
name: starlims-lsp-qa
description: >-
  Assures and checks starlims-lsp against its normative behavior catalog,
  scenario invariants, mutation breaks, pairwise settings, real LSP/CLI wire
  behavior, and independent fresh-context verification. Use when running a QA
  round, auditing or hardening any LSP/CLI feature, verifying changes before
  release, or checking whether tests genuinely catch regressions. Replaces the
  generic feature-assurance spec layout in this repository.
---

# Assuring starlims-lsp

This skill wires together the repository's existing assurance machinery —
[`catalog/`](../../../catalog/README.md), [`scenarios/`](../../../scenarios/README.md),
[`dev/breaks/`](../../../dev/breaks/breaks.go), and
[`docs/qa/README.md`](../../../docs/qa/README.md) — with pairwise knob testing
and fresh-context independent verification.

In this repository, **`catalog/` is the normative feature spec** (not
`docs/features/*.md`, which are explanatory guides). Never duplicate catalog
contracts into `docs/features/` or invent parallel `REQ-*` tables alongside
`catalog/features/<slug>.md` (`A1..An`).

## 1. Settle the Scope & Read the Normative Oracle

- For a branch or release check: inspect `git log <last-tag>..HEAD` (or
  `git diff --stat main...HEAD`) to identify the touched features and tasks.
  For a full sweep, cover all 22 `catalog/features/*.md` entries and all 13
  tasks in `docs/qa/README.md`.
- Read:
  - `docs/qa/README.md` (the 13 everyday tasks, rules, and `P1`/`P2`/`P3` harm ranks),
  - `docs/qa/FINDINGS.md` (open findings, requests, and explicitly unchecked areas),
  - the relevant `catalog/features/<slug>.md` (and any touched
    `catalog/diagnostics/*.md` or `catalog/formatting/*.md` entries).
- **Privacy / data boundary:** never commit or embed STARLIMS code from work
  projects or private corpora in tests, scenarios, or reports. Use synthetic SSL
  or public fixtures.

## 2. Verify Deterministic Backing (Catalog, Scenarios, Breaks, Knobs)

Run the repository's full deterministic checks first:

```bash
go test -race ./...
make catalog-check
make scenarios
```

Then prove that tests genuinely fail when features break:

```bash
# Scoped to a git ref or one task:
go run ./dev/breaks -changed v0.35.0
go run ./dev/breaks -task format

# Full mutation-break suite (use -jobs for speed):
go run ./dev/breaks -jobs 4
```

Rules for test backing:

- **`MISSED` is a finding:** a `[spec feature.<slug>/A<n>]` citation that still
  passes when the behavior is broken proves nothing.
- **Break-first ratchet:** for every newly added behavior, hardened thin-coverage
  feature, or mended defect, add a `Break` in `dev/breaks/breaks.go`, verify it
  is `MISSED` (or fails without the fix), add the deterministic test, and verify
  `go run ./dev/breaks` reports `noticed`.
- **Break real behavior:** break what an SSL author or LSP client observes
  (handler wiring, guard conditions, range/UTF-16 math, diagnostic checks,
  formatting edits) — never a test-only helper.
- **Pairwise settings & CLI flags:** whenever a feature exposes 3+ interacting
  settings or CLI flags (formatting options, diagnostic rules/overrides, CLI
  profiles), cover pairwise combinations deterministically rather than defaults
  only.
- **Edge & hostile inputs:** cover empty files, incomplete/half-typed code,
  UTF-16 astral characters, leading UTF-8 BOM, LF/CRLF/bare-CR line endings,
  multi-root workspaces, and malformed JSON-RPC parameters.

## 3. Exercise the Built Server & CLI on the Wire

Unit tests alone do not prove the shipped binary works end to end. Build the
real binary and test it over real JSON-RPC stdio and CLI invocations in an
isolated temp directory:

```bash
make build
```

- **LSP wire checks:** start `./bin/starlims-lsp --stdio` and drive real
  `initialize` → `initialized` → `textDocument/didOpen` → incremental
  `didChange` (typing character by character) → feature requests (`hover`,
  `completion`, `signatureHelp`, `inlayHint`, `definition`, `references`,
  `documentHighlight`, `rename`, `prepareRename`, `codeAction`, `formatting`,
  `rangeFormatting`, `documentSymbol`, `workspace/symbol`, `foldingRange`,
  `selectionRange`, `semanticTokens/full`, `semanticTokens/range`,
  `ssl/syntaxTree`, `ssl/lexicalTokens`, `ssl/callGraph`,
  `ssl/workspaceDiagnostics`) →
  `workspace/didChangeConfiguration` → `workspace/didChangeWatchedFiles` →
  `shutdown` / `exit`.
- **Apply every returned edit:** for formatting, rename, quick fixes, and Fix
  All, apply the returned `TextEdit`s to the document text and inspect the
  resulting SSL — "changes what the code does" is judged on the text after the
  edit, not on the edit's intent.
- **CLI checks:** exercise `--validate`, `--format`, and `--export-signatures`
  on files, directories, and stdin with `--strict`, `--info`, `--check`,
  `--write`, `--json`, and invalid flags/inputs against `feature.cli_contract`.
- Clean up any temporary workspaces when done.

## 4. Independent Fresh-Context Verification

Never grade substantial work yourself. After deterministic checks and wire
verification pass, spawn an independent read-only checker (`qa-evaluator`
subagent, or a fresh read-only agent) using
[`references/checker.md`](references/checker.md) with only the scope, tasks, and
branch filled in.

- Do **not** tell the checker what you changed, found, or expect.
- The checker must not edit files, commit, or mutate repository state.
- **Reproduce before believing:** re-run every finding the checker reports
  against the built binary or CLI, and compare it against the normative
  `catalog/` entry (behavior documented by the catalog is a request, not a
  defect).

## 5. Decide, Ratchet, and Stop (Hard 3-Pass Cap & D24 Circuit Breaker)

- **Unambiguous `P1` and in-scope `P2` defects:** write a failing test first,
  add a matching break in `dev/breaks/breaks.go`, apply the minimal clean fix,
  and re-verify the affected task and breaks.
- **Product-intent or catalog ambiguities:** pause and ask the maintainer before
  changing normative behavior or editing a catalog contract. Never silently
  weaken a criterion to make a test pass.
- **D24 decidability circuit breaker:** SSL dynamic scoping (`ExecUdf`, `Eval`,
  `SQLExecute`, `GetByName`, `GetInlineCode`) is statically undecidable
  ([`catalog/DECISIONS.md`](../../../catalog/DECISIONS.md) **D24**). Never
  loop past Pass 3 chasing synthetic multi-layer meta-eval puzzles, and never
  add complex flow-sensitive dataflow or clobber trackers when a small
  conservative refusal suffices. If a checker keeps generating ever-deeper
  dynamic-rename combinations inside the same feature, stop immediately and
  escalate to the maintainer rather than starting Pass 4+.
- **Remaining `P3` defects and requests:** record them accurately in
  `docs/qa/FINDINGS.md` (or fix if explicitly in scope).
- **Hard 3-pass cap:** run at most **three fix→verify passes** per QA session
  (even if the checker returns new edge-case findings on Pass 3). After Pass 3,
  stop, record any remaining edge cases in `docs/qa/FINDINGS.md`, and hand them
  to the maintainer for a scope/policy call.

## 6. Finish

- If any `catalog/` entry changed, run `make generate-docs` and confirm
  `make catalog-check` passes.
- Update `docs/qa/FINDINGS.md` so open findings, mended items, and unchecked
  areas reflect current truth.
- Report to the user in this order:
  1. **What was found** (worst harm rank first),
  2. **What was mended** (with test and break proof),
  3. **What was not checked** (explicitly — never claim unverified coverage, and
     never cite raw test counts as proof).
