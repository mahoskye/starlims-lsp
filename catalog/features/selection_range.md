---
id: feature.selection_range
title: Selection range
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/selection_range_test.go
  - internal/server/selection_range_test.go
history:
  - date: 2026-12-14
    ref: "Phase B (ADR 0058 follow-up)"
    note: >-
      Initial textDocument/selectionRange backed by BuildSyntaxTree and lexer
      tokens for AST-aware expand/shrink selection.
issues: []
---

## Behavior

The server answers `textDocument/selectionRange` with one `SelectionRange`
parent chain per requested cursor position, built directly from the document's
lexer tokens and `BuildSyntaxTree` syntax tree (`feature.syntax_tree`):

- **1:1 position mapping:** for N input positions, returns exactly N
  `SelectionRange` chains in matching order.
- **Progressive expansion:** from innermost to outermost, skipping duplicate
  ranges so every `Parent.Range` strictly contains its child's `Range`:
  1. Inner string content (excluding delimiters, when the cursor sits inside a
     non-empty quoted string literal).
  2. Token at cursor (identifier, literal, operator, keyword, string, comment).
  3. Enclosing syntax-tree nodes from deepest to shallowest (header or
     statement → branch → control-flow/region block → procedure).
  4. Full document range.
- **Robustness & UTF-16:** handles empty documents, blank lines, comments,
  cursor past EOF, and malformed/unclosed blocks without panicking, and emits
  all ranges in UTF-16 code units.

## Acceptance

- A1: Given server initialization, when capabilities are inspected, then `selectionRangeProvider` is advertised as `true`.
- A2: Given a request with multiple cursor positions, when `textDocument/selectionRange` is called, then the response contains the exact same count of `SelectionRange` items in matching order, and every `Parent.Range` strictly encloses its child `Range`.
- A3: Given a cursor on an identifier inside a statement inside an `:IF` branch inside a `:PROCEDURE`, when `textDocument/selectionRange` is called, then the chain expands through token, statement, branch/if block, procedure, and full document.
- A4: Given a cursor inside a quoted string literal `"SELECT 1"`, when `textDocument/selectionRange` is called, then the chain includes the inner string content before the full quoted literal and its enclosing statement.
- A5: Given a cursor on a comment, blank line, EOF, unclosed block, or line with astral/non-ASCII characters, when `textDocument/selectionRange` is called, then a valid strictly nested UTF-16 selection chain is returned without panicking.

## Rationale

Smart expand/shrink selection (`Shift+Alt+Right` / `Shift+Alt+Left`) lets SSL
authors select statements, `:IF`/`:CASE`/`:TRY` branches, and whole procedures
with keystrokes instead of manual dragging. Backing it directly on
`BuildSyntaxTree` and lexer tokens guarantees consistency with Blocks view,
folding, and formatting.
