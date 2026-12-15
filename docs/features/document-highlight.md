# Document Highlight (`textDocument/documentHighlight`)

> **Authority:** the normative contract for document highlight is [`catalog/features/document_highlight.md`](../../catalog/features/document_highlight.md).

`starlims-lsp` advertises `documentHighlightProvider: true` and highlights every in-document occurrence of the symbol under the cursor with `Read` (`2`) and `Write` (`3`) classification.

## Behavior

- **Scope and role parity:** reuses `FindReferencesWithScope` so local/parameter isolation, `:PUBLIC`/top-level shadowing skips, case-insensitivity, and variable/procedure/member role separation match Find References.
- **Write (`3`) occurrences:** `:PROCEDURE` declarations, `:PARAMETERS` / `:DECLARE` / `:PUBLIC` / `:DEFAULT` target declarations, assignment targets (`:=`, `+=`, `-=`, `*=`, `/=`, `^=`, `%=`), `:FOR` loop variables, and prefix/postfix `++`/`--`.
- **Read (`2`) occurrences:** all other symbol reads and same-file `DoProc`/`ExecFunction` dispatch string targets.
- **Silence rules:** cursors inside comments, non-dispatch strings, dotted cross-file dispatch targets, `:member` accesses, keywords, operators/literals (`.T.`, `.F.`, `.AND.`, `.OR.`, `.NOT.`), or plain SQL data sources return no highlights.
