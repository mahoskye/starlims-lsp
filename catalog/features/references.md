---
id: feature.references
title: Find references
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/code_block_names_test.go
  - internal/providers/occurrences_test.go
  - internal/providers/identifier_roles_test.go
  - internal/providers/providers_test.go
  - internal/providers/crossfile_test.go
  - internal/server/handler_test.go
  - internal/server/cross_file_test.go
  - internal/server/utf16_output_test.go
  - internal/server/server_state_test.go
history:
  - date: 2026-01-10
    ref: "f27f727 (v0.2.0)"
    note: FindReferences fixed to properly respect the includeDeclaration
      request option; coverage added for includeDeclaration=false.
  - date: 2026-02-02
    ref: "0b0acdb (v0.2.0)"
    note: Scope-aware reference finding — local variables and parameters are
      confined to their declaring procedure.
  - date: 2026-07-02
    ref: "issue #42"
    note: Declaration resolution moved from the cursor line to the parsed
      symbol — includeDeclaration=false now excludes the declaration when
      the request originates on a use site, not just on the declaration.
  - date: 2026-07-02
    ref: "issue #43"
    note: Text matches are classified against lexer tokens — matches inside
      comments and non-dispatch strings are no longer returned; DoProc/
      ExecFunction first-argument dispatch targets remain references.
  - date: 2026-07-24
    ref: "issue #125"
    note: Cross-file references for procedure subjects — the single-file-only
      rule is lifted. Dotted dispatch call sites across the workspace are
      returned via a token-based call-site index (candidate discovery) with
      per-site re-resolution through the dispatch resolver; open documents
      scan from the live parse. Dotted self-sites in the definition file,
      previously invisible to the whole-content match, are included.
  - date: 2026-08-28
    ref: "issue #184 (expression AST consumers)"
    note: >-
      Identifier occurrences are now classified by role from the
      expression tree (parser.IdentifierRoles): a variable reference, a
      member name, a call callee, a class name, a declared name, or a
      procedure header. Word matching could not separate a variable
      `sName` from the property in `oRec:sName` or from a like-named
      procedure, so this behavior acted on occurrences of a different
      symbol. Positions the tree cannot resolve stay unclassified and
      keep the prior word-match behavior.
  - date: 2026-10-13
    ref: "issues #255, #258"
    note: >-
      The server's procedure-subject choice consults the identifier role:
      a member access or a variable spelled like a procedure no longer
      pulls in that procedure's cross-file dispatch sites (A17). Dispatch
      strings count as procedure occurrences, so a variable's or member's
      references never include `DoProc("Calc")`. File-wide subjects skip
      procedures that shadow them with a local or parameter, and ranges
      are character columns after non-ASCII text (A18).
  - date: 2026-10-13
    ref: "issue #307"
    note: >-
      Locations count UTF-16 code units (A19). The word-match search
      reported byte columns, so any non-ASCII text before a match
      on the same line shifted it; each location is now converted
      against its own document's text, including closed files
      reached cross-file.
  - date: 2026-11-27
    ref: "issue #378"
    note: >-
      A word match inside a keyword, literal or operator token is no
      longer an occurrence, and a cursor on such a token names no symbol
      (A20). The search matched the bare word, so the references of a
      variable `t` listed the `T` of every `.T.`, and a request on `.T.`
      listed the variable. Found through rename, which writes what this
      search returns.
  - date: 2026-12-15
    ref: "v0.34.0 review"
    note: >-
      Occurrences come from the tokens instead of a text search. Code
      blocks are read into: member names and strings inside them are no
      longer returned, and block parameters hide an outer name (A21).
      `?name?` placeholders are uses of the variable (A22); other :REGION
      text, labels, module paths and block names are not (A23). A procedure
      that declares a local of its own name is still the procedure from its
      header (A24).
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      The byte-order mark of a closed file is not counted as a column (A25).
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      includeDeclaration applies to a code block's parameters (A26), and the
      calls inside a block are call sites (A27): references and rename from
      another file, the call graph and the semantic tokens missed them.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      In a SQL data source the references of a parameter are its
      declaration and its `@name` placeholders (A28). The file was read as
      SSL, so a comment in the header or in the SQL hid one half, and a
      column spelled like the parameter was listed as a use.
issues: ["#42", "#43", "#125"]
---

## Behavior

- References MUST return all occurrences of the symbol at the cursor within
  the current document: procedures (declaration plus call sites, including
  `DoProc`/`ExecFunction` string targets), variables, and parameters
  (declaration plus uses).
- Matching MUST be case-insensitive: `myProc`, `MYPROC`, and `MyProc` are
  the same symbol.
- Matching MUST be whole-word only: searching `count` MUST NOT match
  `countAll` or `recount`.
- The `includeDeclaration` request option MUST be honored: when false, the
  `:DECLARE` / `:PARAMETERS` / `:PROCEDURE` declaration location is excluded
  and only uses are returned. This MUST hold regardless of where the request
  originates — the declaration is resolved from the parsed symbol
  (procedures/variables), not from the cursor line, so requesting from a use
  site excludes the declaration too. The cursor-line heuristic remains only
  as a fallback when no parsed symbol info is available.
- References MUST respect scope: a procedure-local variable's references are
  confined to its declaring procedure; a same-named local in another
  procedure MUST NOT appear in the results. `:PUBLIC` variables,
  script-level variables, and procedure names are file-global — except
  inside a procedure that declares its own local or parameter of that
  name, whose occurrences belong to that local.
- Occurrences are classified by identifier role from the expression tree:
  a variable and its declarations are one symbol; a procedure, its call
  sites, and its `DoProc`/`ExecFunction` dispatch strings another; a
  member name and a class name are neither. Only occurrences of the
  subject's own role family are returned; positions the tree cannot
  classify keep word matching. The cross-file procedure extension below
  applies only when the cursor's role is a procedure header, a call
  callee, or unclassified (a dispatch string).
- Ranges are character columns: a non-ASCII character earlier on the line
  never shifts a location.
- Procedure subjects extend cross-file: when the cursor names a procedure
  (its declaration, an identifier use, or a dotted dispatch-target string
  that resolves to it), dotted `DoProc`/`ExecFunction` call sites across
  the workspace whose target resolves to that procedure MUST be returned,
  at the string-content range. Site→definition matching uses the dispatch
  resolver (`feature.cross_file_resolution` — same degradation chain,
  uniqueness gate, open-document overlay), so references agree exactly
  with go-to-definition. Ambiguously-resolving sites that include the
  target among their candidates are returned (a reference listing is
  read-only and liberal; rename is the conservative side).
- A 1-part dispatch target (`DoProc("Foo")`) in ANOTHER file is NOT a
  reference — 1-part targets are same-file calls by the resolver's scoping
  rule (`feature.cross_file_resolution` A14). This is a deliberate scoping
  decision, not a semantic fact; see Known gaps for the include-splice
  consequence.
- Dotted self-sites — a dispatch string inside the definition file whose
  target resolves to a procedure of that same file — MUST be returned
  exactly once (the same-file whole-content match cannot see them).
- Non-procedure subjects (variables, parameters) remain single-file.
  Without a workspace index the whole feature behaves exactly as the
  single-file contract above.
- Cross-file locations are capped at 500 per request.
- Matches inside comments and non-dispatch strings MUST NOT be returned;
  the only legitimate string-context references are `DoProc`/`ExecFunction`
  first arguments. Each text match is classified against the lexer tokens:
  comment-token matches are dropped; string-token matches are dropped unless
  the string is the first argument of `DoProc`/`ExecFunction`
  (case-insensitive) and the match spans the entire string content — the
  dispatch-target case, or the match is in a `?name?` placeholder. Matches in
  code are kept.
- A code block is read as code: a member name (`o:Total`) or a string inside
  `{|o| ...}` is not an occurrence of a variable `Total`, and the block's own
  parameters are symbols of the block, which hide an outer variable of the
  same name. A parameter's declaration is its place in the parameter list. A
  dotted dispatch target in a block is a call site of its procedure.
- A named SQL placeholder (`?sId?`) in a string or a `:REGION` is a use of the
  variable, because `SQLExecute` reads it by name when the statement runs.
  `?oUser:ID?` uses `oUser`, `?aIds[i]?` uses `aIds` and `i`. No other part of
  a string or a `:REGION` payload is an occurrence.
- A `:LABEL` name, a `:CLASS` name, the words of an `:INCLUDE` or `:INHERIT`
  path, and the name of a `:REGION` or `:BEGININLINECODE` block are never
  occurrences of a variable or procedure of the same spelling.
- Only a variable can be local to a procedure: with the cursor on a procedure
  header, a call or a dispatch string the subject is the procedure, even when
  the procedure around the cursor declares a local of that name.
- A match inside a keyword, literal or operator token MUST NOT be
  returned: the `T` of `.T.`, the `AND` of `.AND.` and the `TO` of `:TO`
  are part of their token, not an occurrence of a variable spelled that
  way. A request with the cursor on such a token returns nothing, since
  no symbol is there (issue #378).
- Locations count characters in UTF-16 code units, the encoding the
  server advertises. Each location is converted against its own
  document's current text (the open buffer, or the file on disk for a
  closed file), so a character outside the Basic Multilingual Plane
  earlier on the line cannot shift it (issue #307).
- In a SQL data source (`feature.diagnostics_pipeline`, the header then
  SQL), a parameter is its declaration in `:PARAMETERS` and each `@name`
  in the SQL. The header is read as the diagnostics read it, so a comment
  among its statements hides nothing; of the SQL only the `@name`
  placeholders are read, the ones `datasource_undeclared_placeholder`
  reads: outside a string and a comment, and not `@@name`. A column or a
  SQL word spelled like a parameter, the text of a string, a commented
  `@name` and a `?name?` (not substituted there) are not uses. Neither is
  the bare value of a builder directive: `:TABLENAME := nLab;` names a
  table.

## Acceptance

- A1: Given a procedure with `:DECLARE counter;` and several uses, when references are requested with `includeDeclaration: true`, then the declaration and every use are returned; the same holds for a procedure name and its call sites.
- A2: Given the cursor on the declaration, when references are requested with `includeDeclaration: false`, then only the uses are returned and the `:DECLARE` / `:PARAMETERS` location is absent.
- A3: Given `:DECLARE MyVariable;` and uses spelled `myvariable` and `MYVARIABLE`, when references are requested, then all case variants are returned.
- A4: Given `:DECLARE count;` alongside identifiers `countAll` and `recount`, when references are requested on `count`, then `countAll` and `recount` do not appear in the results.
- A5: Given two procedures each declaring a local `localVar` (or parameter `sName`), when references are requested inside the first procedure, then no location from the second procedure is returned.
- A6: Given a `:PUBLIC` variable or a procedure name used across several procedures, when references are requested, then occurrences from the whole file are returned.
- A7: Given `:PROCEDURE TargetProc;` and a call `DoProc("TargetProc")`, when references are requested on the procedure, then the string target inside the DoProc call is included as a reference.
- A8: Given the cursor on a *use* of a symbol, when references are requested with `includeDeclaration: false`, then the declaration location is still excluded from the results.
- A9: Given a comment or a non-dispatch string containing the symbol name as a whole word, when references are requested, then those comment/string matches are NOT returned.
- A10: Given `:PROCEDURE CalculateTotal;` in one file and `ExecFunction("CAT.SCRIPT.CalculateTotal")` in another, when references are requested from the declaration (or from the call-site string), then the call site is returned at its string-content range (and the declaration is returned per `includeDeclaration`).
- A11: Given a 1-part `DoProc("CalculateTotal")` in a different file, when references are requested on the procedure, then that site is NOT returned (same-file scoping rule for 1-part targets).
- A12: Given a caller file open with unsaved edits that removed its dispatch site, when references are requested, then the stale indexed site is NOT returned — open documents are scanned from the live buffer.
- A13: Given no workspace index, when references are requested, then results are byte-identical to the single-file behavior.
- A14: Given a dotted dispatch self-site inside the definition file, when references are requested on the procedure, then that site appears exactly once in the results.
- A15: Given a variable `sName` and a member access `oRec:sName`, when references are requested on the variable, then the member-access occurrence is NOT returned.
- A16: Given a variable and a procedure sharing a name, when references are requested from one of them, then only that symbol's own occurrences are returned.
- A17: Given a workspace index and the cursor on a member access (`oRec:CalcTotal`) spelled like a procedure of the file, when references are requested, then no procedure occurrence and no dispatch site in any file is returned; given the cursor inside a 1-part `DoProc("CalcTotal")` string, then the procedure's cross-file dispatch sites are still returned.
- A18: Given a file-level `:DECLARE sX;` used as `sX := "é" + sX;` and a procedure declaring its own `:PARAMETERS sX;`, when references are requested on the file-level variable, then the procedure's occurrences are NOT returned and each location's column counts characters, not bytes.
- A19: Given an emoji (one character, two UTF-16 code units) or an accented letter before an occurrence on the same line — in the current document, or in a closed caller file reached cross-file — when references are requested, then the location starts and ends at the occurrence's UTF-16 offsets (issue #307).
- A20: Given a variable `t` assigned `.T.` and tested with `.NOT. t .AND. f`, when references are requested on the variable, then only its declaration and uses are returned — no location inside `.T.`, `.AND.` or `.NOT.`; when requested with the cursor on the `T` of `.T.`, then nothing is returned (issue #378).
- A21: Given `{|o| o:Total + Total + Len("Total")}` and a variable `Total`, when references are requested on the variable, then only the middle occurrence in the block is returned; given `{|nV| nV * 2}` and an outer variable `nV`, then the block's `nV` are returned only for a cursor inside the block and the outer ones only for a cursor outside it.
- A22: Given a parameter `sId` and `SQLExecute("... where a = ?sId? and b = ?oRow:sId?")`, when references are requested on the parameter, then the first placeholder is returned and the member `sId` of the second is not; a `?sId?` in a `:REGION` is returned too.
- A23: Given a variable spelled like a word of a `:REGION` payload, a `:LABEL` name, an `:INCLUDE` path or a `:BEGININLINECODE` name, when references are requested on the variable, then none of those are returned.
- A24: Given `:PROCEDURE Calc;` that declares a local `Calc`, when references are requested from the header, then the header and every `DoProc("Calc")` are returned and the local is not; from the local, only the local's occurrences are returned.
- A25: Given a closed file that starts with a UTF-8 byte-order mark and has an occurrence on its first line, when references are requested, then its range counts from the first character after the mark.
- A26: Given `{|nV| nV * nV}`, when references to the parameter `nV` are requested with `includeDeclaration: false`, then the two uses are returned and the parameter list is not.
- A27: Given `ExecFunction("Cat.Script.Go")` or `RunDS("Cat.Rows")` inside a code block, nested or on a later line, when call sites are collected, then each is one, at the range of the string's content; call-shaped text in a string is not.
- A28: Given a SQL data source `:PARAMETERS sDay := "", nLab := 1;` over `SELECT nLab FROM T /* the day */ WHERE N = '@nLab' AND L = @nLab`, with or without a `/* ... */` comment among its header statements, when references are requested on `nLab` from its declaration or from `@nLab`, then exactly the declaration and the placeholder are returned; on the column `nLab` none are.

## Rationale

Case-insensitive, whole-word, scope-aware matching follows SSL's identifier
semantics — anything looser produces noise, anything stricter misses real
uses. `DoProc`/`ExecFunction` string arguments are counted as references
because they are the only legal call syntax for user procedures, so omitting
them would hide every real call site. `includeDeclaration` handling was
pinned in v0.2.0 (f27f727) after the option was silently ignored, and made
cursor-independent for issue #42 by resolving the declaration from the
parsed symbol. Comment/string leakage was a long-standing defect
(vs-code-ssl-formatter#36 was the extension-side report of the same class of
noise); issue #43 fixed it by classifying every text match against the lexer
tokens, keeping `DoProc`/`ExecFunction` dispatch targets (A7) as the only
string-context references.

Cross-file references (issue #125) reuse the dispatch resolver per site
rather than trusting the index's positions as answers: the index only
discovers candidate files (last-segment match), and each candidate re-runs
the same resolution chain go-to-definition uses, so the two features can
never disagree about what a dispatch string means. Ambiguous sites are
included because a references listing is read-only — the cost of a false
positive is a click, while rename (the write side) skips them.

## Known gaps

- **Class-method channel.** `obj:Method()` on a `CreateUdObject`-
  instantiated class and `Base:Method()` after `:INHERIT` reference
  procedures in other scripts via bare identifiers. The LSP does not model
  this channel (definition/hover share the blind spot), so references
  under-report for class files. The call graph draws the part it can
  settle as `Method` edges (feature.call_graph, issue #369).
- **Include-spliced 1-part calls.** `:INCLUDE` splices the included file's
  text, so a 1-part `DoProc("Foo")` in an includer of the definition file
  is a genuine runtime call — excluded by the 1-part scoping rule (A11).
  Closable later via a reverse-include walk.
- **Concatenated dispatch strings.** `DoProc("CAT." + sName)` is never
  extracted as a call site; only the leading string literal is seen and its
  partial content does not resolve.
- **Candidate cap.** Resolution candidate sets cap at 10; in a degenerate
  workspace with more than 10 same-named candidates, a target capped out of
  the set is omitted from references (and safely skipped by rename).
