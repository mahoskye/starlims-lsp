---
id: feature.code_actions
title: Code actions (quick fixes and source.fixAll)
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/fix_check_test.go
  - internal/providers/datasource_colon_placeholder_test.go
  - internal/providers/stranded_closer_test.go
  - internal/providers/code_actions_safety_test.go
  - internal/providers/code_actions_test.go
  - internal/providers/suppress_above_annotation_test.go
  - internal/server/code_actions_test.go
  - internal/providers/bare_keyword_statement_test.go
  - internal/providers/colon_logical_operator_test.go
  - internal/providers/comment_close_fix_test.go
history:
  - date: 2026-12-14
    ref: "Phase B (ADR 0058 follow-up)"
    note: >-
      Initial textDocument/codeAction implementation covering safe preferred
      quickfix edits, explicit-intent quickfixes, @ssl-disable-next-line
      suppressions, and atomic non-overlapping source.fixAll.
  - date: 2026-12-15
    ref: "v0.34.0 review"
    note: >-
      source.fixAll limited to repairs that keep what the script does.
      `prefer_exitcase`, `unqualified_field_read` and
      `unqualified_field_assignment` are no longer preferred: the first ends
      a multi-match block early, the others move a method from a local to the
      class field (A3, A10). The field fix qualifies every bare use in the
      method, or is refused (A11). A call with a member access or subscript
      applied to it gets no brace rewrite, and a rewrite that would drop a
      comment is refused (A9). Size findings are suppressed for the file,
      since no line comment reaches them (A12). A data
      source that classifies as SSL but holds a bare SQL statement gets no
      actions (A8): the edits rewrote the query.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      The suppression fix for a problem on a `:PROCEDURE` line put its
      comment between a `/*@private;` annotation and the procedure, which
      leaves the procedure public. There the fix is the file form (A14).
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      The rules now report inside a code block
      (feature.diagnostics_pipeline A39). A finding on a line inside a
      block that began on an earlier line is offered the file form of the
      suppression (A15): a comment above that line would stand inside the
      block. No automatic fix edits the text of a block (A8).
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A problem on a `:PROCEDURE` line under `/*@private;` could be
      suppressed for the whole file only (A14 as written the day before):
      the line form looks at the line directly below it, where the
      annotation has to stand. An `@ssl-disable-next-line` comment directly
      above the annotation now covers the `:PROCEDURE` line as well (A16),
      and the fix writes it there (A14 rewritten), in a class file too.
      The style guide's own layout has the procedure's header comment
      directly above the annotation (`ssl_server_script_style.md`), so a
      comment there leaves the annotation in force. The SSL runner does
      not model visibility annotations and could not be asked. The file
      form stays for an annotation that shares its line with code.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      In a data source, the Suppress fix for a finding on an inner line of
      its :PARAMETERS wrote a comment inside the list, whose `;` ends the list
      for the builder ("No default value for one or more parameters"). It now
      gives the form for the whole file, as for a code block (A15). Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A SQL data source whose query opens with a placeholder
      (`SELECT @nA AS v`) was read as SSL by the code actions, and Suppress
      wrote an SSL comment into the SQL, where it never closes: the query
      returned nothing in the runner. A placeholder now opens a SQL statement
      there, and no SSL fix is offered. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The DoProc rewrite dropped a comment between the procedure's name and
      its `(`, and the dot fix on `o.p.AND..T.` glued `.AND.` to the member, a
      new error. Neither is offered in those places now. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      The NOT fix kept no comment between NOT and its comparison, and
      Fix All on `o.p.AND.b` gave `o:p. .AND. b`, which the SSL runner
      fails. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      In a data source, the suppress fix on a later line of a
      :PARAMETERS or :DEFAULT list gives the form for the whole file
      whatever the first default is: the list runs to its first ';',
      where a `.T.`, NIL or `.AND.` default had ended it early and the
      comment went inside (RunDS: 2 before, "No default value for one or
      more parameters" after). Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      No fix edits an inline-code body, as none edits a code block: it is
      text the code reads. The keyword fix and Fix All made a data
      source's inline `:parameters` upper case, which its builder then
      took for the data source's own (the SSL runner: RunDS 1, then
      "Expected ;, found :="), and changed what GetInlineCode returns.
      Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      The fix for a word operator with its dots lost is not offered after
      a bare run of dots (`o.b.OR..NOT.b`): it wrote `.OR.. .NOT. b`,
      still an unknown token. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Suppress on this line, for a finding in code after
      `:ENDINLINECODE;`, wrote the comment into the inline-code body
      (GetInlineCode gained it in the SSL runner); it is the file form
      now, as it is for a line that begins inside a multi-line string,
      comment or region body, which had no suppression. Raised by an
      independent checker.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-eighth pass (C15): an inline-code body on the line of
      its head or its closer (`:BEGININLINECODE Q; SELECT … AND …`)
      took fixes and Fix All, which the body-line guard did not
      reach ([[1]], then "near \".\": syntax error"); the guard goes
      by position now.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-ninth pass (C16): keyword_uppercase's fix and Fix All
      wrote `o :Label` as `o :LABEL` ("Expected ;, found LABEL"); a
      `:Label` after a value is a member and gets no keyword
      finding. Fix All needed two passes for `b AND.o.p` and `b
      OR.o.r.s`: the operator fix takes the dot of `.o.` too, and a
      name after `.o.` whose o the file has takes the colon.
  - date: 2026-12-21
    ref: "feature-assurance decision pass"
    note: >-
      Added preferred safe quick fixes for `execfunction_missing_quotes`
      (quoting clean standalone unquoted namespace paths across
      `ExecFunction`, `DoProc`, `RunDS`, and `CreateUdObject`, refusing
      built-in/declared receivers and malformed dot segments) and
      `scientific_notation` (`7e2` → `7.0e2`, `9E+1` → `9.0E+1`,
      `.5e1` → `0.5e1`). Hardened `dot_property_access` colon fix to walk
      back across preceding `.member` chains so undeclared `A.B .C` never
      gets a colon fix, while allowing D4 ambients `Request`/`Response`.
  - date: 2026-12-24
    ref: "issues #403 and #406"
    note: >-
      Fixes for `bare_keyword_statement` (the colon) and for `:AND.` and
      `:OR.`, both preferred, and for `comment_swallows_code` (the `;`
      after the `*/`), not preferred.
  - date: 2026-12-24
    ref: "issues #410 and #411"
    note: >-
      Preferred fixes for `comment_text_after_terminator` where only a
      `*/` is stranded, and for `datasource_sql_colon_placeholder`, the
      first fix in the SQL of a data source.
  - date: 2026-12-24
    ref: "follow-up to v0.38.0"
    note: >-
      The check that a fix brings no error (A13) read the file twice for
      each fix of the file, on every request: a cursor move took 6.7 s
      where 400 `LOOP;` had no colon, and 4 s with 400 `o.name`. The fixes
      of source.fixAll are checked together now, which takes 0.04 s and
      0.1 s (A21). On the production corpus, as it is and with such
      mistakes put in, every action is the same as before.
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
  - `bare_logical_operator`: wraps bare `AND`/`OR`/`NOT` in dots (`.AND.`, `.OR.`, `.NOT.`), and gives `:AND.` and `:OR.` the full stop their colon stands for.
  - `bare_keyword_statement`: writes the colon (`EXITFOR;` → `:EXITFOR;`).
  - `endfor_invalid`: replaces `:ENDFOR` with `:NEXT`, where the
    innermost open block is a `:FOR`.
  - `dot_property_access`: replaces `.` with `:` (`oObj.Prop` → `oObj:Prop`).
  - `not_preferred_operator`: replaces `<>` or `#` with `!=`.
  - `c_style_comment_closer`: removes C-style `*/` so the comment closes cleanly with `;`.
  - `comment_text_after_terminator`: where only a `*/` is stranded after the comment (`/* text; */`), removes it, with a `;` behind it that would be left as a statement of its own.
  - `datasource_sql_colon_placeholder`: writes `@` for the colon (`:sId` → `@sId`).
  - `spaced_skip_commas`: tightens whitespace between skip-commas (`{a, , b}` → `{a,, b}`).
  - `trailing_skip_commas`: removes trailing skip-commas before `)`.
  - `class_instantiation_curly`: converts built-in class `Name(...)` to `Name{...}`, where the reference lists a constructor taking that many arguments.
  - `createudobject_builtin_misuse`: converts `CreateUdObject("BuiltIn")` to `BuiltIn{}` (and `CreateUdObject("BuiltIn", {args})` to `BuiltIn{args}` when the second argument is an array literal), where the reference lists a constructor taking that many arguments; `CreateUdObject("SSLExpando")` to `CreateUdObject()`.
  - `direct_procedure_call`: when NOT inside a `:CLASS` method, the diagnostic is an error and NOT a self-call inside a same-named procedure (refused even if `ssl.diagnostics.rules` overrides severity to `"error"`, since self-calls may wrap an uncataloged vendor built-in), and the callee matches a procedure defined in the same file, converts `Proc(args)` to `DoProc("Proc", {args})` (or `DoProc("Proc")` with no args).
  - `doproc_in_class`: inside a `:CLASS` method, converts single-part literal `DoProc("Method")` / `DoProc("Method", {args})` to `Me:Method()` / `Me:Method(args)`.
  - `execfunction_missing_quotes`: wraps a clean single-line unquoted namespace path standing alone as the first argument of `ExecFunction`, `DoProc`, `RunDS`, or `CreateUdObject` in double quotes (`RunDS(Orders.GetPending)` → `RunDS("Orders.GetPending")`). Refused when the range spans multiple lines, contains whitespace/comments/quotes, or is followed by an expression rather than `,` or `)`.
  - `scientific_notation`: replaces a malformed scientific-notation literal with the valid SSL form (`7e2` → `7.0e2`, `9E+1` → `9.0E+1`, `.5e1` → `0.5e1`).
- **Explicit-intent quick fixes (`quickfix`, `isPreferred: false`):** offered
  when the repair changes behavior the author might have intended. Excluded
  from `source.fixAll`:
  - `equals_vs_strict_equals`: replaces `=` with `==`.
  - `prefer_exitcase`: inserts an indented `:EXITCASE;` at the end of the `:CASE` / `:OTHERWISE` branch. Without it, later matching branches also run, which a multi-match block relies on.
  - `comment_swallows_code`: writes the `;` right after the `*/`, so the comment ends where it seems to. The statement behind it, which has not run so far, runs from then on.
  - `unqualified_field_read` and `unqualified_field_assignment`: prepends `Me:` to every bare use of the field in the method, so that writes and reads keep naming the same thing. Refused when one of those uses cannot be qualified: a `:FOR` loop variable, a use inside a code block, or a `?name?` SQL placeholder.
- **Refused rewrites:** the fixes of `bare_logical_operator`,
  `bare_keyword_statement`, `comment_text_after_terminator` and
  `comment_swallows_code` are not offered
  where the edited code would have an error the code did not have. A call followed by a member access or subscript
  (`SSLRegex("a"):IsMatch("b")`) gets no brace form, because `Name{...}`
  cannot carry one directly. The fix for a bare `NOT` before a comparison
  keeps a comment between them, with the parenthesis after it (`.NOT. /*
  c;⏎ (a == 2)`); and the fix for a word operator glued to a member
  (`o.p.AND.b`) gives the member's last dot to the operator, `o.p .AND.
  b`, whose member fix gives `o:p .AND. b`, but after a bare run of dots
  (`o.b.OR..NOT.b`, two operators' dots run together) it is not offered,
  as `.NOT.` written there leaves `..` standing; and a call rewrite that would drop a comment
  written between the arguments is not offered.
- **Suppression quick fix (`quickfix`, `isPreferred: false`):** offered for
  every coded SSL diagnostic except `internal_error` (and omitted in SQL-mode
  data-source headers, where inserted SSL comments do not round-trip through
  header splitting, as well as on interior lines of multi-line string, comment,
  or region-body tokens where inserting a comment would corrupt the literal and
  cannot suppress the diagnostic; on an interior line of a code block the
  file form is offered, A15). Inserts
  `/* @ssl-disable-next-line <code>;` matching the target line's indentation
  (or merges `, <code>` into an existing `@ssl-disable-next-line` comment
  directly above the line without duplicating an already-listed code). Excluded
  from `source.fixAll`. `script_size_ceiling` and `script_size_review` are
  about the whole file and reported on its first line, which no line comment
  can precede: for those the fix inserts `/* @ssl-disable <code>;` at the top
  of the file.
- **Suppressing a problem on an annotated `:PROCEDURE` line:** a
  `/*@private;` or `/*@protected;` annotation works only on the line
  directly above its `:PROCEDURE`, so a comment between the two would leave
  the procedure public (diag.visibility_annotation). The annotation and the
  `:PROCEDURE` line open the procedure together and count as one line: an
  `@ssl-disable-next-line` comment directly above the annotation covers
  both (A16), and for a problem on the `:PROCEDURE` line the fix writes its
  comment there, at the annotation's indentation, or merges into an
  `@ssl-disable-next-line` comment already there (A14). The rule is the
  same in a `:CLASS` file, where the annotation has no effect. An
  annotation that is not directly above the `:PROCEDURE` (a blank line or
  a comment between them), or not in the exact form, is an ordinary
  comment: the fix goes directly above the `:PROCEDURE` line and a
  suppression comment above such a comment covers that comment's line
  only. An annotation that shares its line with code has no line of its
  own to write above, and the fix is the file form.
- **`source.fixAll`:** aggregates all non-overlapping preferred safe fixes
  across the entire document into one `WorkspaceEdit` (`kind: "source.fixAll"`).
  When two safe edits overlap, the earlier edit wins and the conflicting edit is
  dropped so applying the action can never corrupt the buffer. Returns no
  `source.fixAll` action when no safe fixes apply.
- **Filtering & boundaries:** `context.only` filters returned kinds (supporting
  exact and hierarchical prefixes such as `source` matching `source.fixAll`).
  SQL data-source bodies emit no SSL code actions; the one edit of their
  text is the fix of `datasource_sql_colon_placeholder`. Neither does a
  data source that reads as SSL because comments hide the end of its header,
  recognized by a statement that opens with a query verb (`select t.a ...`). All emitted edit ranges
  use UTF-16 code units.

## Acceptance

- A1: Given server initialization, when capabilities are inspected, then `codeActionProvider` advertises `codeActionKinds` containing both `quickfix` and `source.fixAll`.
- A2: Given diagnostics for `keyword_uppercase`, `bare_logical_operator`, `endfor_invalid`, `dot_property_access`, `not_preferred_operator`, `c_style_comment_closer`, `spaced_skip_commas`, and `trailing_skip_commas`, when `textDocument/codeAction` is requested over each range, then each returns a preferred `quickfix` whose applied edits eliminate that diagnostic cleanly.
- A3: Given diagnostics for `class_instantiation_curly`, `createudobject_builtin_misuse`, same-file `direct_procedure_call`, and `doproc_in_class`, when `textDocument/codeAction` is requested, then each returns a preferred `quickfix` whose applied edits produce valid STARLIMS 12 SSL clearing the diagnostic.
- A4: Given an `equals_vs_strict_equals` diagnostic, when `textDocument/codeAction` is requested, then a non-preferred `quickfix` replacing `=` with `==` is offered and is NOT included in `source.fixAll`.
- A5: Given any coded diagnostic (other than `internal_error`), when `textDocument/codeAction` is requested, then a non-preferred `quickfix` inserting `/* @ssl-disable-next-line <code>;` (matching line indentation and merging without duplicate codes) is offered, is excluded from `source.fixAll`, and suppresses the diagnostic when applied.
- A6: Given a document with multiple safe diagnostics plus explicit-intent findings, when `source.fixAll` is requested, then a single atomic `WorkspaceEdit` applies all non-overlapping preferred safe fixes across the document while omitting non-preferred fixes and suppressions, and returns empty when no safe fixes exist.
- A7: Given `context.only` set to `["quickfix"]`, `["source.fixAll"]`, or `["source"]`, when `textDocument/codeAction` is requested, then only matching action kinds are returned, and `quickfix` actions include only diagnostics overlapping the requested range.
- A8: Given a plain SQL data source (`.ds`) or a line with astral/non-ASCII UTF-16 characters before a diagnostic, when `textDocument/codeAction` is requested, then plain SQL produces no SSL actions (also when a `/* ... */` banner and a commented-out `/*:DSN := X;` directive make the file classify as SSL) and non-ASCII edit ranges align accurately in UTF-16 code units.
- A9: Given a `direct_procedure_call` inside a `:CLASS` method, a self-call warning (`SeverityWarning`), or an unknown procedure name, or `createudobject_builtin_misuse` with a non-array second argument, or `spaced_skip_commas`/`trailing_skip_commas` containing an inline comment, or a call rewrite that would drop a comment, or a built-in constructor call followed by a member access or subscript, when `textDocument/codeAction` is requested, then NO unsafe rewrite action is offered.
- A10: Given diagnostics for `prefer_exitcase`, `unqualified_field_read`, or `unqualified_field_assignment`, when `textDocument/codeAction` is requested, then a non-preferred `quickfix` that clears the diagnostic is offered and `source.fixAll` leaves the code unchanged.
- A11: Given a class method that assigns a bare field name and reads it again, when the field quick fix is applied, then every bare use in that method is qualified with `Me:`; when one of the uses is a `:FOR` loop variable, inside a code block, or a `?name?` placeholder, then no field quick fix is offered.
- A12: Given a `script_size_ceiling` or `script_size_review` diagnostic, when its suppression quick fix is applied, then `/* @ssl-disable <code>;` is inserted at the top of the file and the diagnostic is gone.
- A13: Given sample code for every fixable diagnostic, when any single quick fix or `source.fixAll` is applied, then the result has no error-severity diagnostic the original did not have, and repeated `source.fixAll` requests reach code they offer nothing on within three passes (a fix nested inside another waits for the next pass).
- A14: Given a diagnostic on a `:PROCEDURE` line that has a `/*@private;` or `/*@protected;` annotation alone on the line directly above it, in a script or a `:CLASS` file, when its suppression fix is requested, then the one offered is titled `Suppress '<code>' on this line` and inserts `/* @ssl-disable-next-line <code>;` on a line of its own directly above the annotation, at the annotation's indentation and with the document's line ending, or merges the code into an `@ssl-disable-next-line` comment already there; with it applied the annotation still stands directly before its `:PROCEDURE`, the diagnostic is gone, the same code on another line is still reported and `visibility_annotation` reports nothing it did not report before. With an ordinary comment, a near miss of the annotation, or an annotation a blank line away above the line, the comment is inserted directly above the `:PROCEDURE` line; with an annotation that shares its line with code, the fix is `Suppress '<code>' in this file`.
- A15: Given a diagnostic on a line inside a code block that began on an earlier line, when its suppression fix is requested, then the one offered is `Suppress '<code>' in this file`, which inserts `/* @ssl-disable <code>;` at the top of the file; for a diagnostic in a block on the line the block begins on, the fix is the line form above that line. No other fix, preferred or not, and no `source.fixAll` edit is offered for a diagnostic inside a block — also for a rule that has a fix in a statement (`Empty(q,,)`), and where that fix would take a comment with it. Nor for a diagnostic on a line of an inline-code body (between `:BEGININLINECODE` and `:ENDINLINECODE`), which is text the code reads. For a diagnostic in code after `:ENDINLINECODE;` on its line, and on a line that begins inside a multi-line string, comment or region body, the suppression is the form for the whole file: a comment on the line before would stand in the body or literal, which the code reads as text, and suppress nothing.
- A16: Given `/* @ssl-disable-next-line <slug>;` whose next line holds a `/*@private;` or `/*@protected;` annotation that stands directly above a `:PROCEDURE`, when diagnostics are collected, then a matching diagnostic on the annotation line and on that `:PROCEDURE` line is dropped (also for a slug list, a reason, the wildcard `*`, a comment over several lines, CR LF line endings and a `:CLASS` file), while the same code on any later line still flags; and when the line below the comment holds an ordinary comment, a near miss of the annotation, an annotation with a blank line or a comment between it and the `:PROCEDURE`, or an annotation with no `:PROCEDURE` below, or when a blank line separates the comment from the annotation, then only the line directly below the comment is covered and the `:PROCEDURE` line still flags.
- A17: Given a `bare_keyword_statement` diagnostic, or a `bare_logical_operator` on `:AND.` or `:OR.` (spaced, or glued to the name before it), when `textDocument/codeAction` is requested, then a preferred `quickfix` is offered that writes the keyword with its colon, or the operator as `.AND.` with a space before it, `source.fixAll` applies it, and the result has no error; where the keyword would not compile there (`EXITFOR;` outside a loop), no fix but the suppression is offered; and inside a code block none is, as A15 has it.
- A18: Given a `comment_swallows_code` diagnostic, on a comment of one line or of several, when `textDocument/codeAction` is requested, then a non-preferred `quickfix` that inserts `;` directly after the `*/` is offered, applying it clears the diagnostic and leaves the rest of the text as it was, and `source.fixAll` leaves the comment alone; where the text it sets free would have an error, it is not offered.
- A19: Given a `comment_text_after_terminator` diagnostic whose stranded text is a `*/` alone, when `textDocument/codeAction` is requested, then a preferred `quickfix` is offered that removes the `*/` and the white space before it, and the next `;` only where that would be left as a statement of its own (`/* c; */;`, also with the `;` on the next line, not `nA := 1 /* c; */;`); the comment and the code around it stay as they were, and `source.fixAll` fixes every such comment of the file in one pass. An error in the code after it is a finding of its own and keeps no fix back. For any other stranded text only the suppression is offered.
- A20: Given a `datasource_sql_colon_placeholder` diagnostic, when `textDocument/codeAction` is requested, then a preferred `quickfix` is offered that writes `@` for the `:` (` @` behind a keyword the marker is glued to: `LIKE:sA` becomes `LIKE @sA`) and leaves the name as written, and no suppression; `source.fixAll` applies it together with the fixes of the header, and applying it clears the diagnostic and brings no `datasource_undeclared_placeholder`.
- A21: Given a file with hundreds of findings whose fixes are checked against the whole file (A13), when the actions of one line, or `source.fixAll` alone, are requested, then the fixes are checked together and the file is read a few times, not twice for each; a fix that would bring an error is still left out, also where another fix of the same request takes an error of its kind away, and the others are kept.

## Rationale

`starlims-lsp` already locates 155 SSL diagnostics with exact lexer and parser
precision. Exposing deterministic fixes through standard LSP
`textDocument/codeAction` gives every editor client (`Ctrl+.` lightbulb) and
agent workflow instant, zero-token mechanical repairs without duplicating any
SSL parsing in clients (SSL Studio ADR 0003). Separating preferred safe fixes
from explicit-intent fixes and suppressions guarantees `source.fixAll` is safe
to run automatically. The test for a preferred fix is therefore not whether
the new code is better style but whether the script still does the same thing
(or, for code that never compiled, what it plainly meant).
