# Code Actions (`textDocument/codeAction`)

> **Authority:** the normative contract for code actions is [`catalog/features/code_actions.md`](../../catalog/features/code_actions.md).

`starlims-lsp` advertises `codeActionProvider` with `codeActionKinds: ["quickfix", "source.fixAll"]`, giving editor clients (`Ctrl+.` lightbulb) and automated tools deterministic, lexer/parser-backed repairs with zero heuristic guessing.

## Action Categories

1. **Preferred safe quick fixes (`quickfix`, `isPreferred: true`):**
   - `keyword_uppercase`: uppercase colon keywords (`:if` → `:IF`).
   - `bare_logical_operator`: wrap bare `AND`/`OR`/`NOT` in dots (`.AND.`, `.OR.`, `.NOT.`), and mend `:AND.` / `:OR.`.
   - `bare_keyword_statement`: write the missing colon (`EXITFOR;` → `:EXITFOR;`).
   - `endfor_invalid`: replace `:ENDFOR` with `:NEXT`.
   - `dot_property_access`: replace `.` with `:` (`oObj.Prop` → `oObj:Prop`).
   - `not_preferred_operator`: replace `<>` or `#` with `!=`.
   - `comment_text_after_terminator`: remove a `*/` left after the comment's `;` (`/* text; */` → `/* text;`).
   - `datasource_sql_colon_placeholder`: write `@` for the colon of a parameter in a SQL data source (`:sId` → `@sId`).
   - `c_style_comment_closer`: strip C-style `*/` so the comment closes with `;`.
   - `spaced_skip_commas`: collapse whitespace between skip-commas (`{1, , 3}` → `{1,, 3}`), refused if a comment sits inside the span.
   - `trailing_skip_commas`: remove trailing skip-commas before `)`, refused if a comment sits inside the span.
   - `class_instantiation_curly`: convert built-in class `Name(...)` to `Name{...}`.
   - `createudobject_builtin_misuse`: convert `CreateUdObject("BuiltIn")` / `CreateUdObject("BuiltIn", {args})` to `BuiltIn{}` / `BuiltIn{args}` (only when the second argument is an array literal `{...}`).
   - `direct_procedure_call`: in non-`:CLASS` scripts when the diagnostic is an error, NOT a self-call inside a same-named procedure (even if `ssl.diagnostics.rules` overrides severity to `"error"`), and the callee is a procedure defined in the same file, convert `Proc(args)` to `DoProc("Proc", {args})` (or `DoProc("Proc")`).
   - `doproc_in_class`: inside `:CLASS` methods, convert single-part literal `DoProc("Method", {args})` to `Me:Method(args)`.
2. **Explicit-intent quick fixes (`quickfix`, `isPreferred: false`):**
   - `equals_vs_strict_equals`: replace prefix `=` with exact `==`.
   - `prefer_exitcase`: insert an indented `:EXITCASE;` at the end of the `:CASE` or `:OTHERWISE` branch. A block written to run several matching branches would stop at the first one.
   - `comment_swallows_code`: insert `;` after the `*/`, so the comment ends there. The statement it hid runs from then on.
   - `unqualified_field_read` / `unqualified_field_assignment`: prepend `Me:` to every bare use of the field in the method. Not offered for a `:FOR` loop variable, or when the field is used in a code block or a `?name?` placeholder.
   - All excluded from `source.fixAll`: each can change what the script does.
3. **Line suppression (`quickfix`, `isPreferred: false`):**
   - Offered on every coded diagnostic except `internal_error` (omitted in SQL-mode `.ds` headers and on interior lines of multi-line string, comment, region, or code-block tokens where inserting a comment would corrupt the literal).
   - Inserts `/* @ssl-disable-next-line <code>;` matching the target line's indentation, or merges `, <code>` into an existing `@ssl-disable-next-line` comment directly above without duplicating codes. For `script_size_ceiling` and `script_size_review` it inserts `/* @ssl-disable <code>;` at the top of the file. For a problem on a `:PROCEDURE` line that has `/*@private;` or `/*@protected;` directly above it, the comment goes above the annotation and covers the procedure line from there: a comment between the two would make the procedure public. Excluded from `source.fixAll`.
4. **Fix All (`source.fixAll`):**
   - Aggregates all non-overlapping preferred safe fixes across the entire document into one atomic `WorkspaceEdit`. Conflicting edits are dropped (earliest edit wins).

A call followed by a member access or subscript (`SSLRegex("a"):IsMatch("b")`) gets no brace rewrite, and neither does a call whose rewrite would drop a comment.

## Data Sources & UTF-16

Plain SQL data sources emit no SSL code actions; hybrid data sources (SSL directive header + SQL body) emit SSL quick fixes only for header diagnostics (re-lexing the masked header so leading SQL `/* ... */` banners are handled cleanly) and omit `@ssl-disable-next-line` suppressions that cannot round-trip through header splitting. All edit and diagnostic ranges are encoded in UTF-16 code units.
