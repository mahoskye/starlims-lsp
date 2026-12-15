---
id: feature.code_actions
title: Code actions (quick fixes and source.fixAll)
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/code_actions_test.go
  - internal/server/code_actions_test.go
history:
  - date: 2026-12-14
    ref: "Phase B (ADR 0058 follow-up)"
    note: >-
      Initial textDocument/codeAction implementation covering safe preferred
      quickfix edits, explicit-intent quickfixes, @ssl-disable-next-line
      suppressions, and atomic non-overlapping source.fixAll.
issues: []
---

## Behavior

The server answers `textDocument/codeAction` with `CodeAction` items carrying
`WorkspaceEdit` changes against the open document, advertising
`codeActionProvider` with `codeActionKinds: ["quickfix", "source.fixAll"]`:

- **Safe mechanical quick fixes (`quickfix`, `isPreferred: true`):** offered
  when a diagnostic intersecting the requested range has an unambiguous,
  semantics-preserving repair backed directly by the lexer/parser:
  - `keyword_uppercase`: uppercases the colon keyword (`:if` → `:IF`).
  - `bare_logical_operator`: wraps bare `AND`/`OR`/`NOT` in dots (`.AND.`, `.OR.`, `.NOT.`).
  - `endfor_invalid`: replaces `:ENDFOR` with `:NEXT`.
  - `dot_property_access`: replaces `.` with `:` (`oObj.Prop` → `oObj:Prop`).
  - `not_preferred_operator`: replaces `<>` or `#` with `!=`.
  - `c_style_comment_closer`: removes C-style `*/` so the comment closes cleanly with `;`.
  - `spaced_skip_commas`: tightens whitespace between skip-commas (`{a, , b}` → `{a,, b}`).
  - `trailing_skip_commas`: removes trailing skip-commas before `)`.
  - `class_instantiation_curly`: converts built-in class `Name(...)` to `Name{...}`.
  - `createudobject_builtin_misuse`: converts `CreateUdObject("BuiltIn")` to `BuiltIn{}` (and `CreateUdObject("BuiltIn", {args})` to `BuiltIn{args}` when the second argument is an array literal).
  - `direct_procedure_call`: when NOT inside a `:CLASS` method, the diagnostic is an error and NOT a self-call inside a same-named procedure (refused even if `ssl.diagnostics.rules` overrides severity to `"error"`, since self-calls may wrap an uncataloged vendor built-in), and the callee matches a procedure defined in the same file, converts `Proc(args)` to `DoProc("Proc", {args})` (or `DoProc("Proc")` with no args).
  - `doproc_in_class`: inside a `:CLASS` method, converts single-part literal `DoProc("Method")` / `DoProc("Method", {args})` to `Me:Method()` / `Me:Method(args)`.
  - `unqualified_field_read` and `unqualified_field_assignment`: prepends `Me:` to the unqualified class field reference.
  - `prefer_exitcase`: inserts an indented `:EXITCASE;` at the end of the `:CASE` / `:OTHERWISE` branch.
- **Explicit-intent quick fixes (`quickfix`, `isPreferred: false`):** offered
  when the repair changes behavior the author might have intended (currently
  `equals_vs_strict_equals`: replacing `=` with `==`). Excluded from `source.fixAll`.
- **Suppression quick fix (`quickfix`, `isPreferred: false`):** offered for
  every coded SSL diagnostic except `internal_error` (and omitted in SQL-mode
  data-source headers, where inserted SSL comments do not round-trip through
  header splitting, as well as on interior lines of multi-line string, comment,
  region-body, or code-block tokens where inserting a comment would corrupt the
  literal and cannot suppress the diagnostic). Inserts
  `/* @ssl-disable-next-line <code>;` matching the target line's indentation
  (or merges `, <code>` into an existing `@ssl-disable-next-line` comment
  directly above the line without duplicating an already-listed code). Excluded
  from `source.fixAll`.
- **`source.fixAll`:** aggregates all non-overlapping preferred safe fixes
  across the entire document into one `WorkspaceEdit` (`kind: "source.fixAll"`).
  When two safe edits overlap, the earlier edit wins and the conflicting edit is
  dropped so applying the action can never corrupt the buffer. Returns no
  `source.fixAll` action when no safe fixes apply.
- **Filtering & boundaries:** `context.only` filters returned kinds (supporting
  exact and hierarchical prefixes such as `source` matching `source.fixAll`).
  Plain SQL data-source bodies emit no SSL code actions. All emitted edit ranges
  use UTF-16 code units.

## Acceptance

- A1: Given server initialization, when capabilities are inspected, then `codeActionProvider` advertises `codeActionKinds` containing both `quickfix` and `source.fixAll`.
- A2: Given diagnostics for `keyword_uppercase`, `bare_logical_operator`, `endfor_invalid`, `dot_property_access`, `not_preferred_operator`, `c_style_comment_closer`, `spaced_skip_commas`, and `trailing_skip_commas`, when `textDocument/codeAction` is requested over each range, then each returns a preferred `quickfix` whose applied edits eliminate that diagnostic cleanly.
- A3: Given diagnostics for `class_instantiation_curly`, `createudobject_builtin_misuse`, same-file `direct_procedure_call`, `doproc_in_class`, `unqualified_field_read`, `unqualified_field_assignment`, and `prefer_exitcase`, when `textDocument/codeAction` is requested, then each returns a preferred `quickfix` whose applied edits produce valid STARLIMS 12 SSL clearing the diagnostic.
- A4: Given an `equals_vs_strict_equals` diagnostic, when `textDocument/codeAction` is requested, then a non-preferred `quickfix` replacing `=` with `==` is offered and is NOT included in `source.fixAll`.
- A5: Given any coded diagnostic (other than `internal_error`), when `textDocument/codeAction` is requested, then a non-preferred `quickfix` inserting `/* @ssl-disable-next-line <code>;` (matching line indentation and merging without duplicate codes) is offered, is excluded from `source.fixAll`, and suppresses the diagnostic when applied.
- A6: Given a document with multiple safe diagnostics plus explicit-intent findings, when `source.fixAll` is requested, then a single atomic `WorkspaceEdit` applies all non-overlapping preferred safe fixes across the document while omitting non-preferred fixes and suppressions, and returns empty when no safe fixes exist.
- A7: Given `context.only` set to `["quickfix"]`, `["source.fixAll"]`, or `["source"]`, when `textDocument/codeAction` is requested, then only matching action kinds are returned, and `quickfix` actions include only diagnostics overlapping the requested range.
- A8: Given a plain SQL data source (`.ds`) or a line with astral/non-ASCII UTF-16 characters before a diagnostic, when `textDocument/codeAction` is requested, then plain SQL produces no SSL actions and non-ASCII edit ranges align accurately in UTF-16 code units.
- A9: Given a `direct_procedure_call` inside a `:CLASS` method, a self-call warning (`SeverityWarning`), or an unknown procedure name, or `createudobject_builtin_misuse` with a non-array second argument, or `spaced_skip_commas`/`trailing_skip_commas` containing an inline comment, when `textDocument/codeAction` is requested, then NO unsafe rewrite action is offered.

## Rationale

`starlims-lsp` already locates 154 SSL diagnostics with exact lexer and parser
precision. Exposing deterministic fixes through standard LSP
`textDocument/codeAction` gives every editor client (`Ctrl+.` lightbulb) and
agent workflow instant, zero-token mechanical repairs without duplicating any
SSL parsing in clients (SSL Studio ADR 0003). Separating preferred safe fixes
from explicit-intent fixes and suppressions guarantees `source.fixAll` is safe
to run automatically.
