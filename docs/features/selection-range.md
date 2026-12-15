# Selection Range (`textDocument/selectionRange`)

> **Authority:** the normative contract for selection ranges is [`catalog/features/selection_range.md`](../../catalog/features/selection_range.md).

`starlims-lsp` advertises `selectionRangeProvider: true`, powering AST-aware expand/shrink selection (`Shift+Alt+Right` / `Shift+Alt+Left`) from the document's lexer tokens and `ssl/syntaxTree` statement tree.

## Expansion Hierarchy

For each requested cursor position, the server returns a strictly monotonically enclosing chain:

1. Inner string contents (excluding quotes/brackets) when the cursor is inside a closed non-empty string literal.
2. Token under the cursor (identifier, literal, keyword, operator, string, or comment).
3. Enclosing syntax-tree nodes from deepest to shallowest (header/closer → statement → branch → control-flow or region block → `:PROCEDURE`).
4. Full document range.

Empty documents, blank lines, unclosed blocks, and past-EOF positions always return a valid UTF-16 range chain without panicking.
