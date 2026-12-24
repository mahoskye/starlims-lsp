# Open findings

What checking has found and nobody has mended, worst first
([how it is ranked](README.md#how-harm-is-ranked)). An entry goes when its
mend is in, with a test and, for something a developer relies on, a break in
`dev/breaks/breaks.go`.

**Seen by** says how sure it is: *server* was done against the built server
or the command line, *report* comes from a checker's run and has only been
compared with the code since.

## Round of 2026-12-24, issues #399 to #406

An independent checker ran the built server on the
fixes and found four defects, all mended with a test and a break: a rename
edited a method call that an ambiguous `:INCLUDE` may take, and one on a
variable a code block assigns; definition and references followed
`DoProc` into a class file, where rename edits none; a call in a closed SQL
data source was left without a word. The mends were not given to a second
checker.

## Round of 2026-12-22, holistic QA, latency/scalability, and dead-weight audit

Ran one bounded holistic verification loop (2 passes, independent read-only
`qa-evaluator` returned **PASS**) across all three axes: everyday completeness
under D24, live LSP/CLI latency on 2k/10k/20k-line files and 204-file
workspaces, and dead-weight/static analysis cleanup (`1,633` total breaks;
`#1631..#1633` added and 21/21 touched+new breaks 100% noticed; `go vet ./...`
and `staticcheck ./...` exit `0` with 0 findings).

- **Mended — correctness (`P2`, breaks `#1631..#1633`):**
  - `P2` `unknown_procedure` (`internal/server/reached_procedures.go`): added
    the unanchored flat-layout fallback in `scriptLacksProcedure`
    (`!found && len(parts) == 3`, matching `inNamedCategory` / `A33`), so
    3-part `ExecFunction("FlatCat.Helpers.Missing", {1})` calls in flat
    workspaces now report `unknown_procedure` while existing procedures and
    other folders stay silent;
  - `P2` `code_actions` (`internal/providers/code_actions.go`): replaced the
    stale duplicate `inlineBodyAt(tokens)` (which lacked header-recovery on
    unterminated `:BEGININLINECODE Broken` lines and dropped all subsequent
    quick fixes and `source.fixAll`) with `InlineBodyAt(tokens)` and deleted
    the duplicate;
  - `P2` `rename` (`internal/server/workspace_index.go`,
    `internal/server/rename_includes.go`): recorded `IsSQLDataSource` on
    `FileSymbols` and added `(s *SSLServer) isSQLDataSource(uri)` (checking
    live open buffers first, then index), skipping SQL-mode data sources in
    `passedOut` so renaming a local variable used in `SQLExecute(sSql)` succeeds
    when calling `RunDS` on a SQL-mode `.ds` with a same-named `:PARAMETERS`
    entry (while still conservatively refusing SSL-mode data sources).
- **Mended — latency & scalability (20.7k-line realistic SSL file, all now ~2.0× linear):**
  - **Formatting / range formatting / CLI `--format`:** computed
    `StringNamesOf(tokens)` lazily once in `sqlStringsByUse` (instead of per
    candidate variable) and deduplicated `endsOf`/`startsOf`/`cuts`, plus
    memoized `allInlineBlocks` and `inlineFetches` — LSP `formatting` dropped
    from `>35 s` to **848 ms** (`>41×`), `rangeFormatting` (25L) from `>25 s`
    to **187 ms** (`>133×`), CLI `--format` from `>45 s` to **894 ms** (`>50×`);
  - **Local SQL `prepareRename` / `rename`:** eliminated $O(P^3)$ / $O(P^2)$
    reachability walks in `callGraph()`, `splitsABinding()`, and
    `capturesAFreeRead()`, switched read-only `lexText` callers to `lexShared`,
    and shared `providers.LexShared` with `DocumentCache` — 20.7kL
    `prepareRename_local` / `rename_local` dropped from `>25 s` timeouts to
    **1.40 s / 2.93 s** (strictly linear `2.09×` from 10.6kL to 20.7kL);
  - **Document symbols & semantic tokens:** added an 8-entry pointer-keyed memo
    to `InlineBodyAt`, indexed `spanByProc` in `buildDocumentSymbols`,
    pre-indexed `localProcs` in `resolvedDispatchSites`, and replaced linear
    `findProcSpan` with `sort.Search` — `documentSymbol` dropped from `882 ms`
    to **37.4 ms** (`23.6×`), `semanticTokens/full` from `990 ms` to
    **110.7 ms** (`8.9×`), and `ssl/callGraph` from `62.8 ms` to **16.9 ms**;
  - **Cursor-move `codeAction` & `inlayHint`:** cached uncapped diagnostics in
    `s.cachedDiags` keyed on content, `inputsEpoch`, post-sync
    `workspaceIndex.Version()`, and diagnostic/endpoint settings, and added
    early `break` past `endLine` in `findFunctionCallsFiltered` — `codeAction`
    on unchanged 20.7kL files dropped from `422 ms` to **5.4 ms** (`78×`).
- **Mended — dead weight & static analysis (`staticcheck ./...` exit `0`, 0 unused funcs):**
  - Deleted unused `codeBlockHints` (`U1000`), unused exported
    `VisibleVariables`, stale duplicate `inlineBodyAt`, redundant second
    `procedureRenameRefused` block in `handler.go`, duplicate branch in
    `hasGluedLogicalOrBareDotAfter`, and double declaration scan in
    `isBareLogicalWord`/`logicalWordBefore`; fixed dead `SA4004` loop in
    `cmd/starlims-lsp/export.go`, `S1003` in `code_actions.go`, and `S1011` in
    `crossfile.go`.

## Round of 2026-12-21, feature-assurance review across all 22 active features

Established the repo-native feature-assurance skill
(`.agents/skills/starlims-lsp-qa/`, pointed to from `AGENTS.md`), audited all
22 active LSP/CLI features plus previously unchecked areas (multi-root
workspaces, `--export-signatures`, pairwise non-default formatting and
diagnostic settings, all 10 Go fuzzers, hostile inputs, and live JSON-RPC
stdio sessions), and ran independent fresh-context `qa-evaluator` verification
passes over the built `./bin/starlims-lsp` binary (`527 of 527` new mutation
breaks `#1104..#1630` noticed, `1,630` total breaks; independent read-only D24
sign-off returned **PASS**).

- **Mended, each with a test that fails without the mend and a break (`#1104..#1630`):**
  - `P1` formatting a keyword-named member on the next line with a glued sign
    (`:Return+1;`, `:If`, `:While`, `:Case`, `:To`, `:Step`) or spaced postfix
    `++`/`--` (`:Return ++;`) split the statement and changed runtime meaning
    (resolved 2026-12-18 open `P1`);
  - `P1` code-block formatting glued `a + ++b` into `a +++ b` and `! =` into
    `!=`, and lowercase `.and.`/`.or.`/`.not.` stayed lowercase with
    `operatorSpacing: false`;
  - `P1` `:LABEL` formatting mutated dot operators, `Me:` receivers, and
    built-in function casing inside label names;
  - `P1` formatting dropped a second leading BOM separated by spaces or a
    newline across `FormatDocument`, `FormatDocumentRange`, LSP formatting,
    and CLI `--format`, and retained `\r\n` inside a CRLF multi-BOM prefix;
    closed multi-BOM (`\ufeff\ufeff`) files also shifted line-0 cross-file
    rename edits left;
  - `P1` bare-CR documents ending in an unterminated string were rewritten to
    LF on format, and multi-line code actions on bare-CR documents emitted LF;
  - `P1` a `@ssl-disable-nextline foo, *;` mistyped prefix silenced the entire
    file, and prose comments mentioning `@ssl-disable-next-line` were edited
    as active suppression directives;
  - `P1` same-line procedures shared one local/parameter scope across rename,
    definition, references, completion, semantic tokens, and `unused_variable`;
    same-line `:BEGININLINECODE` holding `:PROCEDURE` desynced `buildProcSpans`
    and leaked rename edits across top-level and sibling procedure scopes;
  - `P1` renaming a procedure mutated `:PROCEDURE` headers inside
    `:BEGININLINECODE` bodies, renaming a top-level variable leaked into
    unfetched `:BEGININLINECODE` bodies, and `prepareRename`/`rename` inside
    `:BEGININLINECODE` were accepted;
  - `P1` renaming a dotted `:PROCEDURE A.B;` (or `DoProc("A.B")`) partially
    corrupted the header (`PrepareRename`/`Rename` now refuse cleanly);
  - `P1` `takesTheBuilder` panicked on byte-slice out-of-bounds with invalid
    UTF-8, and `forKeywordDue` in the lexer stalled quadratically on malformed
    `:FOR` input (making `go test -race ./internal/parser` time out; now ~2.7s);
  - `P1` non-ASCII text before repeated `:PARAMETERS` in a SQL data source
    corrupted UTF-8, and single-line `:PARAMETERS x; SELECT` offered SQL
    completion inside its SSL header;
  - `P2` resolved all three 2026-12-18 open `P2` items: one-line and
    multi-line `:BEGININLINECODE` bodies are now isolated by position
    (`InlineBodyAt` / `NonInlineProcedures` / `NonInlineVariables`) across
    diagnostics, includes, workspace index, class members/fields, outline,
    folding, call graph, semantic tokens, hover, completion, definition,
    references, documentHighlight, inlay hints, signature help, receiver
    inference (`InferReceivers`), and `ownInlineFetches`; lone CR inside
    `:BEGININLINECODE` is preserved byte-for-byte; and nested bracket defaults
    holding `;` (`[a [y]; b]`) in SSL data sources now fire
    `datasource_default_required`;
  - `P2` unbalanced `:ENDPROC;` or unclosed `:PROCEDURE` inside
    `:BEGININLINECODE` inside a `:PROCEDURE` popped the enclosing procedure and
    emitted false block errors; `procedureEnd` also stopped at inline
    `:ENDPROC;` and `ProcedureNameRange`/`procedureLocation` matched inline
    same-named `:PROCEDURE` headers;
  - `P2` same-file dotted `:PROCEDURE A.B;` + `DoProc("A.B")` now resolve
    consistently in `definition` (including on header), `hover`, `references`,
    `documentHighlight`, `ssl/callGraph`, and `semanticTokens/full` (full
    dotted header + dispatch target);
  - `P2` SQL-mode data sources emitted SSL inlay hints inside SQL bodies and
    ignored SSL `:PARAMETERS` header defaults; `ssl/syntaxTree`,
    `ssl/lexicalTokens`, and `ssl/callGraph` accepted malformed `null`/negative
    params; `o:DoProc(...)` and `o:CreateUdObject(...)` member calls were
    extracted as script/class call sites; `:PUBLIC` in a class was treated as
    a class field; renaming a code-block parameter matching a class field or
    including a 0-byte file falsely refused; cyclic `Base:` resolved back to
    the calling class; nested dot-folder multi-root workspaces were skipped as
    hidden; data-source helper procedures polluted workspace-unique script
    resolution; cross-file dispatch hover ignored unsaved open buffers;
    endpoint ambient hover broke inside code blocks; and dotted variable names
    (`a.b[0]`) inside code blocks missed `zero_based_array_index`;
  - `P2` CLI `--export-signatures` accepted unknown arguments (now exits 2),
    `--format --ds` misclassified bare-CR SSL data sources with `--` comments
    as SQL, and multi-file `--format` emitted spurious blank lines after empty
    files or fused trailing `\r` + `\n` on bare-CR SQL data sources;
  - `P3` resolved the 2026-12-18 open `P3` `:DEFAULT a, o\n:Default;` item
    (`readsExpression` now includes `:DEFAULT`); fixed SQL expanded `CASE`
    indentation & `maxLineLength: 0` inline `CASE`; multi-line region marker
    duplicate folds & name spans; `selectionRange` adjacent-statement boundary
    and unquoted string content; non-colon value literals in `ssl/lexicalTokens`;
    `:INHERIT` snippet missing category prefix; multi-line viewport inlay hints;
    signature help after multi-line strings and on `o:Email{`; single-quoted
    `?sVar?` SQL placeholder hover; `includeDeclaration: false` top-level
    shadowing; cursor-inside-`:BEGININLINECODE` guards; unterminated
    `:BEGININLINECODE` head recovery; and test harness races/deadlocks in
    `TestUnknownCalls_FollowADocumentOpenedWithUnsavedText` (Break #370) and
    `TestDiagnostics_FollowTheWorkspace` (Break #1);
  - **Catalog & follow-up corrections:** aligned `catalog/features/lexical_tokens.md`
    A12 (permitting `SemanticFunction` dispatch targets inside `codeBlock`,
    matching `semantic_tokens.md`) and A14 (ended `:REGION` body ends at
    `:ENDREGION`, matching `lexical_tree_agree_test.go` and STARLIMS
    `GetRegion()`); clarified `catalog/features/diagnostics_pipeline.md` A48
    on bare-CR `Format Selection` LF output; aligned dotted `DoProc("A.B")`
    cross-file precedence across `references`, `documentHighlight`,
    `prepareRename`, and `rename`; accepted single-line
    `/* Endpoint: ...;` markers (`diagnostics_pipeline/A8`); trimmed trailing
    spaces on BOM-only lines before a second BOM under
    `trimTrailingWhitespace`; broke multi-column `SELECT TOP` queries before
    the first column under `sql.style: "expanded"`; and synced live open
    buffers in `workspaceInputsFor` so turning an unsaved open file into
    `:CLASS` immediately updates `execfunction_class_target` on open callers
    (`diagnostics_pipeline/A49`, resolving the 2026-12-18 open item).
  - **Waiting-decision & D24 simplification pass (`#1231..#1630`):**
    - Extended `execfunction_missing_quotes` (and `dot_property_access` /
      `undeclared_variable` exemptions) to adjacent unbound unquoted namespace
      paths in `RunDS` and `CreateUdObject` (`RunDS(Orders.GetPending)`,
      `CreateUdObject(Rules.DueRule)`, including digit/underscore segments like
      `Orders.V2`, `Orders.V2e3`, and `Orders.Sub_1.GetPending`), keeping
      built-in receivers (`Me`/`Base`/`Request`/`Response`), declared/assigned
      variables (including assigned-only and digit/underscore dotted variables
      like `a.b := "Orders.Run"; ExecFunction(a.b);`, `a.v2`, `a.sub_1`,
      `a.v2.c`, `RunDS(a.b)`, `DoProc(a.b)`, `CreateUdObject(a.b)`, scoping
      code-block parameters per block across both `checkCodeBlockBodies` and
      `checkZeroBasedArrayIndex` so `{|a.b| a.b[0]}` / `{|a.v2| a.v2[0]}` still
      flag `zero_based_array_index` without splitting dotted parameters in
      `readCodeBlock`/`occurrences.go`/`code_block_context_rules.go` (including
      `?a.b?`/`?a.v2_3?`/`?a.AND + 1?` SQL placeholders including variable-held
      SQL, `:REGION` bodies (`readsAsExpression`), and `useInText`
      `declaredDotted`, top-level `a.v2_3` and 3-segment
      `a.b.AND`/`a.b.OR`/`a.b.NOT` occurrences, `{|a.AND| a.AND + 1}` and
      commented headers `{|a.AND /* note; | ...}` under `--strict` and rename,
      rejecting `TokenUnknown` (`.AND`/`.OR`/`.NOT`/`.T`/`.foo`/`.IF`),
      dot-glued tails (`o.b.AND + 1`, `o.t.AND c`, `o.p.AND.T.`, `o.b.NIL`,
      `o.t.NIL`, `o.t.a.b`, `o.t.a.v2_3`, `?o.b.AND + AND?`), and unknown colon
      keywords (`:FOO`, `:Len`, `:ENDFOR`, `:LABEL1`, `:MyProc`, `:NIL`) in
      `wordInKeywordOrOperatorToken`/`GetHover`/`dottedIdentifierIn`/`occurrences.go`,
      fixing endpoint ambient `Request`/`Response` hover on offset 0 (`R`),
      inside parameterized code-block calls/instantiations (`{|y| Request()}`,
      `{|y| Request{}}`, `{|y| Response()}`, `{|y| Response{}}` via
      `CodeBlockPosition.Role`), on locally shadowed or undeclared-reassigned
      `Request`/`Response` bare hover, member hover, and member completion
      (including workspace `SettledClass` precedence, D23 `:BEGININLINECODE`
      isolation and `atStatementStart` LHS guarding in `variableClasses`,
      `atStatementStart` colon-keyword + dot-glued guards in `buildShapes` so
      `oOuter:Request := CreateUdObject(...)` and `o.t.oTarget := ...` never
      poison variables or file-wide `Request`, standalone receiver guards
      `IsStandaloneReceiver`/`IsStandaloneCompletionReceiver` across
      `MemberAccessAt`/`contextAwareCompletions`/`SettledClass`/`memberSiteAt`
      for chained and dot-glued receivers like `oOuter:Request:`/`oOuter:oMail:`/
      `oOuter:oObj:`/`oOuter:Me:`/`oOuter:Base:`/`o.2Request:`/`o.AND.Request:`
      (preserving multi-line incomplete `Me:\n\toRule:` completion),
      `endsReceiverAt`/`typingMemberName` dotted/code-block/glued/dot-number receiver
      completion suppression (`a.b:`, `a.v2:`, `o.2.Request:`, `{|a| a}:`,
      `{|a| a}:Su`, `o.2:`, `o.b.:`, `o.t.:`, `o.AND.:`, `o.b.2:`, `o.b.2.:`,
      `o.b.2.5:`, `o.t.2:`, `o.AND.2:`, `o.v2.3:`, `GetObj().2:`, `a[1].2:`,
      `{|a| a}.2:`, `Email{}.2:`, `NIL.2:`, `o.b.2e+3:`, `o.2e-1:`,
      `GetObj().2e+3:`, `o.b.2.e+3:`, `o.b.2e+:`, `o.2e-:`, and `:Su` forms), `IsDotGluedName`
      call-site guards across `ExtractCallSites`, `ExtractLooseTargets`,
      `createdClassAt`, `isDispatchTargetMatch`, `dispatchCallee`,
      `signaturehelp.go` (`Email{` & `calleeBefore`), `inlayhints.go`,
      `textArgument`, `sqlTextArgument`, `cutCall`, `markChainLiterals` (exact
      `c.at` literal tracking across all 6 `sqlChain` loops so nested SQL `?...?`
      strings inside `+` expression operands are never skipped), `inlineFetches`
      (joined `sqlChain` + `:REGION` `?...?` spans with exact `chainBytePos`
      entry mapping),
      `ownInlineFetches` (falling through on member `o:GetInlineCode` calls/reads
      to clear `registered`), `builtinBuildsText`, `namesInDepth`,
      `markerInnerBlockParams`, `sqlBlockParamDecls`, `BlockParameter`, &
      `conflictsWith` (`blockHolders` + `hasDeferredUnkept` for same-procedure
      and script-level deferred/stored-block capture including cross-procedure
      `Sender -> Runner`, sibling `Entry`, and top-level orchestrator joins,
      common-caller joins in `capturesAFreeRead`,
      `TokenCodeBlock` position origin, `callGraph` & `scriptCalls` coalesced
      top-level token runs, non-literal `LimsType`/`LCase` with member/dot-glued
      guards, single-string `ExecUdf`, nested `ExecUdf`/`LimsType`/`LCase`/SQL/
      `:REGION`/bottom-defined fetched `:BEGININLINECODE` calls and D23
      `InlineBodyAt` isolation in `scriptCalls`, `scanInlineBody` for plain-SSL
      fetched inline bodies,
      SQL/joined-SQL `?...?` dynamic `DoProc` spans, fetched `:BEGININLINECODE`
      / `:REGION` SQL calls, top-level and procedure-returned SQL/`:REGION`/inline
      bodies propagated into joined passed-SQL procedures,
      and `topLevelCaller` joins, fetched `:BEGININLINECODE` plain
      SSL & SQL (including comment-masked) code-block parameter declarations,
      nested SQL-in-`ExecUdf`-in-SQL, unspelled concatenated `ExecUdf`, and D23
      inline isolation), `runsPassedCodeDepth` (joined
      `sqlChain`, `:REGION`, and non-single-literal `ExecUdf`/`LimsType`/`LCase`
      including concatenated and parenthesized strings), `markerBuildsName`
      (variable-held SQL `c.call == ""` dynamic `spanBuildsText`, fetched
      `:BEGININLINECODE` SQL `?GetByName(sKey)?` spans, and closed
      `m.built` placeholders with dot-glued call-arg exclusion, plus `:REGION`),
      `UnboundNames` (fetched `:BEGININLINECODE` SQL `?...?` placeholder reads
      when `RunsPassedCode` is true and `UnboundPassed` for returned SQL inline
      templates), `markerMayBuild`, `seenDoes`
      (`does(filtered) || RunsPassedCode(filtered)`
      for file-level `:REGION` bodies, top-level SQL strings, caller-passed
      regions, and top-level code blocks), `runsWhereRun` (`TokenRegionBody`
      lines for procedure-local `:REGION` unnamed runs), `BuiltTextWords`,
      `InlineBlocksNaming`, `InlineBlockNames` / `FileSymbols.InlineBlocks`,
      `InlineBlocksWithUnnamedRuns` (including non-literal
      `?ExecUdf(sCode)?` inline spans), `InlineBlocksWithBlockParam`,
      `InlineBlocksBuildingText`, `fetchedInlineMayName`
      (`BuildsText || RunsPassedCode`
      with `FetchesInlineAsText`), `readByAFileRun`, `unnamedRunReader`,
      `passedOut` (including `owner == uri` fetched by peers),
      `textRunWhereSeen`/`textReaching` (including caller-handed keys when `uri`
      fetches an external dynamic-lookup inline block), &
      `variableNameTakenByInclude`
      (sibling-procedure `filesRunByProcedure(uri, cache, nil)` data flow for
      returned `UnboundPassed` SQL/code-block templates, `GetByName` keys, and
      passed-SQL `UnnamedRuns`,
      `:INCLUDE`d script `UnnamedRuns` & `hasGroupInlineUnnamed` in
      `unnamedRunReader`/`hasUnnamed`,
      2- and 3-file
      cross-file `buildsText && stringsMayName` dynamic lookup chains for both
      old and new names, plus cross-file `:INCLUDE`/called/3-file/workspace-owner
      (respecting `ownInlineFetches` vs same-named external overrides)
      `:BEGININLINECODE` fetches propagating naming, unnamed runs, dynamic
      lookups, code-block parameter capture, and new-name captures including
      via `UnnamedRuns`; recursing into `TokenCodeBlock`,
      `TokenString`, `TokenComment` raw SQL `/* hint */ ?...?` markers, and
      concatenated names inside fetched `:BEGININLINECODE` bodies while skipping
      unfetched D23 bodies in `sides()`, `capturesAFreeRead()`, `VariableLines`,
      `definitionFileSymbols`, `BlockParameter`, `UnboundNames`, `StringNamesOf`,
      `runsUnspelledCode`, `UnnamedRuns`, `piecesRun`, and `callsForeign`),
      `spanBuildsTextDepth`, `StringNamesOf`/`StringNames.read` (fetched
      `:BEGININLINECODE` SSL code words and SQL spans, recursing into nested strings
      even when outer strings contain `?`, plus SQL `/* ... */` comment-masked
      marker scanning in `:REGION` bodies, joined SQL literal chains, and at any
      depth), and multi-line closed strings via `closedStringContent` across
      `ExtractLooseTargets` (recursive `TokenCodeBlock` joined SQL),
      `codeStringTargets`, `UnnamedRuns` (broadened to `(:`, `:REGION`,
      fetched `:BEGININLINECODE` SQL `?oObj:DoWork()?` / `?ExecInternal(...)?`,
      `IsDotGluedName` guard, joined SQL inside code blocks & `ExecUdf`, and
      passing `fileTokens` into `piecesRun`), `piecesRun` (`GetInlineCode`
      bodies, `GetRegion`/`GetInlineCode` RHS propagation, `-=`, and D23
      `InlineBodyAt` guard), `callsForeign` (deadlock-free `joinedLiteralChain`,
      `:REGION`, fetched `:BEGININLINECODE` SQL/code including inside
      `TokenCodeBlock` and nested SQL `?...?` spans via `inlineCodeCallsForeign`,
      and `IsDotGluedName` guard),
      `scriptCallsDepth` / `scriptCallsBlockRefs` / `ownInlineFetches`
      (preserving D23 `InlineBodyAt` and member/dot-glued guards, multi-token
      `DoProc`/`ExecFunction`/`ExecUdf` targets before `:DECLARE`,
      `TokenCodeBlock` `fileTokens` lookup for `:REGION` and `:BEGININLINECODE`,
      top-level `codeBuiltins` passed SQL/code execution, `ownInlineFetches`
      own-argument clobber guard via `hasClobberBefore` + `literalSQLWithoutCalls`
      `?oObj:Prop?` property clobbers, and **D24** conservative refusal for any
      nested `GetInlineCode` inside `ExecUdf`/code-block/SQL/`:REGION`/inline
      bodies before `:DECLARE`, deleting 336 lines of ad-hoc nested clobber
      tracking), `StringNames.read` (`-` with trailing-space trim, `+=`, `-=`),
      `ExtractLooseTargets` & `UnnamedRuns` (`looseTargetsWith` merging inner
      `heldTargets` without outer shadowing, `foldWith` (`splitConcatOps`) &
      `heldTargets` supporting SSL `-`, `-=`, and parenthesized `(sTarget) - "Run"`
      self-concatenation via `selfConcatRHS`, `heldTargets`/`collectGivenInFile`
      recursing via `eachNestedCodeTokens` into `ExecUdf`/`LimsType`/`LCase`/
      code-block/SQL/parenthesized-or-`+`/`-`-concatenated-`ExecUdf`/fetched-
      `:BEGININLINECODE`/`runsUnspelledCode` `:REGION` & string-assigned bodies
      while skipping D23 unfetched `:BEGININLINECODE` bodies and guarding
      member/dot-glued `oDict:SetByName`/`oList:AAdd`, `UnnamedRuns` honoring
      literal and non-literal `AAdd` (including `ArrayNew(0)` + file-given vars
      via fixpoint `givenInFile`), literal and dynamic `SetByName(sVar, ...)`,
      unfoldable file-constructed string built-ins (`hasUnfoldedFileBuilt` /
      `isFileBuiltStringExpr` across `StrTran`, `Left(sFull, 15)`, mixed
      `IIf`/array literals, and empty/whitespace-trimmed `-` prefixes), and
      alias chains via `mutatedAliasVars` even when `held(arg)` is non-empty,
      plus `flatPrefixMatches` multi-segment & basename-degraded prefix matching
      in `ResolveTargetPrefix`), `syncLiveProcedures`/`SyncLiveProcedures`
      syncing live unsaved `:INCLUDE` targets and real `NameRange`s from open
      buffers with synchronous `RevertLive` on unsaved `handleDidClose`,
      synchronous `IndexFile` on brand-new `handleDidSave` and saved or
      `diskDirtyOpen` `handleDidClose`, `isProcedureRenameCursor` preventing
      same-named `:PROCEDURE` (or inline `:PROCEDURE`) from bypassing variable
      safety checks while preventing caller-side variable checks from blocking
      dotted dispatch procedure renames, symmetric open-unsaved
      `UnboundRead|UnboundPublic` guards for both old and new names, D23
      `NonInlineProcedures` filtering in open-file `overlayResolutions`,
      `renderResolutionHover`, `fileProceduresOf`, and `procedureNames`, sibling
      `passedRunWhereSeen` widening across `readByAFileRun`,
      `nameTakenBySiblingFiles`, `hasUnnamed`,
      `unnamedProc`, and same-file sibling
      `textRunWhereSeen`/`fetchesInlineBuildingTextWhereSeen`, `:INCLUDE`r
      caller traversal via `runThroughIncluders` in `variableSharedByInclude`,
      `textReaching`, `blocksCross`, and `passerReaching`, `callersReaching` /
      `runFromElsewhere` / `runThroughIncluders` unsettled `:CLASS` method &
      `ExecInternal` caller resolution, `stringsMayName` external fetched
      `:BEGININLINECODE` key resolution (`fetchedInlineMayName`), and 3-file
      common-caller factory traversal in `passerReaching` and
      `passedTextReaching` (inspecting all matched builders, external unfetched
      `:BEGININLINECODE` templates in `passers`, owner strings in
      `fetchedGroupInlineBuilds`, and falling through from `textReaching` to
      `passedTextReaching` when `Worker` also has an unrelated `BuildsText`
      procedure), and `textRunWhereSeen`/`fetchesInlineBuildingTextWhereSeen`
      across `:INCLUDE`d and called scripts,
      `runsUnspelledCode` (`LimsType`, SQL/`:REGION` spans, and member/dot-glued/D23
      guards), `BuiltTextWords`, `textCodeInnerTokens`, and `StringNames.read`
      (recursing into `TokenCodeBlock` bodies, SQL `?...?` spans, `:REGION`
      bodies, nested strings/code blocks inside built-text strings, and
      `textCode` literal strings `ExecUdf`/`LCase`/`LimsType` so
      `AEval(aCols, {|sCol| GetByName(sCol)})`, `Eval({|| IsDefined(sKey)})`,
      `Eval({|| "n" + "Total"})`, `Eval({|| SQLExecute("SELECT ?" + sCol + "?")})`,
      `Eval({|| GetInlineCode(...)})`, single- and multi-line
      `ExecUdf("GetByName(sKey)")`, `ExecUdf("Eval(fnBlk)")`,
      `ExecUdf("Eval(" + "fnBlk)")`, `ExecUdf(("Eval(fnBlk)"))`,
      `ExecUdf("GetInlineCode(...)")`, `ExecUdf("sUrl := 'a?b'; GetByName('n' + 'Total')")`,
      `sCode := "GetByName('nTotal')"` / `"Eval({|| nTotal})"`,
      `sCode := "Eval(fnBlk)"; ExecUdf(sCode)`,
      `SQLExecute("SELECT ?Eval({|nOther| nTotal + nOther}, 1)?")`,
      `SQLExecute("SELECT ?Eval(" + "fnBlk)?")`,
      `SQLExecute("SELECT ?GetInlineCode(" + "'Tpl', {'nTotal'})?")`,
      `sSQL := "SELECT ?" + sCol + "?"`, `sSQL := "SELECT ?GetByName(sKey)?"`,
      and fetched `:BEGININLINECODE` bodies with `Eval({|| nTotal})` /
      `GetByName("nTotal")` / `GetByName("n" + "Total")` / SQL comments preserve
      rename safety while skipping member `:` calls, dot-glued calls, and
      unfetched D23 `:BEGININLINECODE` bodies/URLs),
      `checkCreateUdObjectBuiltinClassMisuse`, `checkRunSQLNonDML`,
      `checkNamedSQLParamsWithWrongFunction`, `forEachUnquotedTargetPath`,
      `checkBranchTargetLabels`, `checkSQLConcatenationInjection`,
      `checkDoProcArgsNotArrayLiteral`, `checkBuiltinExcessArguments`, and
      `semantic_tokens.go` (`o.AND.DoProc`, `o.b.DoProc`, `o.AND.CreateUdObject`,
      `o.AND.Email{`, `o.AND.Left(`, `o.AND.IsDefined`, `o.AND.RunSQL`,
      `o.AND.LSelect`, `o.AND.Branch`, `o.AND.ExecFunction`, `o.AND.SQLExecute`),
      `collectArgIdentifiers`
      skipped-comma (`{sA,, oSrc}`) and compound-expression plus standalone
      `DoProc` receiver (`propagateShapesAcrossProcedures`) shape-propagation
      accuracy, and column-accurate `InferReceivers` / `scopedKey` across
      same-line procedures), and guarding dot-glued/out-of-scope/parity-shifted
      dotted receivers, malformed trailing/double-dot chains (`o.b.;`,
      `o.b.t.;`, `o.b..c;`, `o.v2.;`, `Request.b.;`, `o.b..AND.c`,
      `Request.b..AND.Response`, `o...AND.c`, `o.AND..NOT.c`, `o.t..AND.*`,
      `o.f..OR.*`, `o.b.2.5.AND.*`, `o.t.2.5.AND.*`, `o.AND.2.5.AND.*`,
      `o.2.5.AND.*`, `o.v2.5.AND.*`, `o.b.2e+3.5.AND.*`, `o.b.c.t.d`,
      `o.b.c.2`, `o.b.c.AND.c`, `o.b.c.AND d`, `o.b.c.OR d`, `o.b.c.NOT d`,
      `o.AND d`),
      line/column-adjacent `gluedLogicalOperator` / `dotAfterKeyword`
      (preserving valid `{|x|.NOT.x}`, `{|x|.NOT.b}`, `{|x|.NOT.Empty(x)}`,
      `{|x|.NOT.Request}`), `hasGluedLogicalOrBareDotAfter` /
      `hasUnclosedLogicalOpAfter` (`o.AND.b`, `Request.;`, `o.b.c.AND.c`,
      `Request.b.c.AND d`), and glued invalid token hovers
      (`IsDottedOrDotGluedAt`, `hasAdjacentDotNumber`,
      `isGluedDotBooleanToken`/`isGluedInvalidToken`/`tokenAtGluedInvalid` in
      `tokenHover`/`GetHover`, `o.t.a`, `GetObj().t.a`, `o.v2.t.a`,
      `Email{}.t.`, `"abc".t.`, `o.b..t.`, `o .t.NIL`, `NIL.t.`, `NIL.b`,
      `{|a| a}.t.`, `o .t..b`, `:RETURN.T.`, `:IF.NOT.b`, `o.AND..t.`,
      `.T..f.`, `Request.t.a`, `Request.f.a`, `Request.2_3`), recognizing digit-continued dot-property,
      number-glued (`GetObj().t.2_3`, `o.2_3`, `7e2`, `2_3`), and logical
      segments (`.AND2_3`, `.OR2_3`, `.NOT2_3`, `o.AND2`,
      `ExecFunction(Cat.AND2)`, `GetObj().v2_3`, `aRows[1].AND2_3`,
      `o .AND2_3`) via `hasAdjacentIntSuffix`, `dotGluedIdent`, and token
      adjacency in `dottedNameFromOpt` (`{|a|.b}`),
      passing `cache.Tokens` into `CodeBlockPosition.SymbolsIn` for
      `{|a| a.AND + a}` hover scoping, using `tokenCovering` in
      `GetDocumentHighlights` for multi-line strings inside code blocks, and
      resolving hover /
      definition / references (with multi-line and same-line procedure
      scoping, shadowing, `includeDeclaration: false`, and nil on undeclared
      `o.prop` typos) / highlights (with `Write` classification on `a.b := 1;`
      and `a.b++;`) on any segment of dotted `a.b` to `a.b` while refusing
      `prepareRename`/`rename` cleanly so outer `a`/`b`/`_3`/`AND`/`OR`/`NOT`
      keep `.NET` `SeverityInfo`, rename/hover/definition, and `--strict`
      `undeclared_variable`), preserving `:Member` lexing and both
      statement and code-block formatting on digit-bearing dotted receivers and
      colon boundaries (`a.v2:ToUpper()`, `a.sub_1:Prop`, `a.v2 : Prop;`,
      `a.v2\n:Prop;`, `{|a.v2| a.v2:Prop}`, `{|a.v2| a.v2[1]}`,
      `{|a.v2.c| a.v2.c == 1}`, `a.v2++` / `a.b++` semicolon enforcement,
      postfix attachment, and binary `+/-` spacing (`a.v2++ + 1`) via
      `planUnparsed` / `attachesUnary` / `isPostfixIncDecAt`, spaced-colon
      preservation before `LABEL*`, `:FOR` `:To`/`:Step`, newline keywords
      including case-insensitive `: LabelX`, orphan colons `{|x| 123: Prop}`,
      and `{|a.v2| a.v2 : = 1}`, plus `:FOR i := a.v2:Step :TO 5;`),
      and excluding member assignments like `o:x := 1;` / `o:Orders := 1;`,
      `.ds` `:PARAMETERS` default expressions including nested commas like
      `:PARAMETERS a := IIf(.T., 1, OR), b := 1;` in both `namesBoundIn` and
      `parser.CollectDeclarations`, and `:BEGININLINECODE` declarations per
      D23) on `dot_property_access` across all four calls, leaving malformed trailing/double dots (`Orders.`, `Orders.GetPending.`,
      `o.prop.`, `o.A.B.`, `Orders.Sub.GetPending.`, `Orders.Sub1.GetPending.`,
      `Orders..GetPending`, `Orders.Sub.Mid..GetPending`, `A..B.C`) on
      `unknown_token` alone, hardening `dot_property_access`,
      `bare_logical_operator`, `notOperandStart`, `namesBoundIn`,
      `logicalWordBefore` (including colon-accessed members named `OR`/`AND`/`NOT`
      such as `o:OR.c`, `o:AND.c`, `o:NOT.c`, `Me:OR.c`, `o.p:NOT.c`, D23
      `:BEGININLINECODE` isolation, parenthesizing glued `NOT.<expr> <cmp> <rhs>`
      comparisons like `NOT.n == 1`, `NOT.o.p == 1`, `NOT.a[1] == 1`,
      `NOT.Today() == 1`, and `NOT.r.s.t.u == 1`, and spacing multi-operator
      glued binary chains like `b OR.o.p.q.AND.r.AND.c` and
      `o.p.AND.r.AND.s.AND.c`), `negatedComparisonEnd` (treating `:OR`/`:AND`
      members and host-declared `OR`/`AND` variables as operands on both LHS and
      RHS in `NOT o:OR == 1`, `NOT o:x == o:OR`, `NOT OR == 1`, `NOT x == OR`,
      while stopping at unclosed `.OR`/`.AND` boundaries without wrapping
      trailing branches inside `.NOT. (...)`), and
      `dottedNameFrom`/`dottedNameAround` so receiver walk-back never crosses
      glued logical words (`o.p.OR.x1.q`, `o.p.OR.x .y`) or parity-shifted
      `.t.`/`.f.` (`b OR.r.s.t.u.v`, `b OR.t.u.v`, `NOT.t.u.v == 1`,
      `NOT.f.u.v == 1`), postfix/grouped/chained expressions ending in infix
      `NOT` (`o.p.NOT.c`, `o.p.q.NOT.c`, `NOT.o.p.NOT.c`, `b OR.r.s.t.NOT.c`,
      `b OR.r.s.NOT.c`, `b OR.o.p.q.AND.r.NOT.c`, `b OR.o.p.q.AND.r.OR.s.NOT.c`,
      `o.p:q.NOT.c`, `(o.p).NOT.c`, `(o.p + 1).NOT.c`, `f(o.p, 1).NOT.c`,
      `o.p + 1 .NOT. c`, `o.p[1].NOT.c`, `o.p().NOT.c`, `o.p.q NOT.c`,
      `o.p NOT c`) and missing-closing-dot logical operators (`o.p.AND c`,
      `o.p.NOT c`, `o.p.q.AND c`, `o.p.q.r.AND c`, `o.p.AND.r.s.t.OR c`,
      `b OR.t.OR c`, `b OR.Request.AND.c`) never emit `..`, `:AND`/`:OR`, or
      binary `.NOT.`, enforcing `feature.code_actions/A13` directly on
      `dot_property_access`, `bare_logical_operator`, `source.fixAll` (up to
      512 KB and with `.ds` options wired), and workspace `:CLASS` targets in
      `ExecFunction(Rules.MyCls)` (withholding the quoting quick fix so
      `execfunction_class_target` is never introduced while `CreateUdObject`
      still quotes cleanly), and declared/bound dotted chains (including
      `.NOT.r.s.OR c`, op-named `o.p.AND + 1`, `:DECLARE o.AND /* note; ;`,
      `b OR.o.p.AND + 1`, `b OR.o.p.q.AND.c`, and parity-shifted `.t.`/`.f.`
      chains like `b OR.t.u.v`, `b OR.r.s.t.u`, `b OR.r.s.t.u.v`,
      `b OR.r.s.t.u.v.AND.c`, and `o.p.AND.r.s.t.OR c`) converge cleanly without
      Pass-1 or single-quickfix `A13` error increases, plus adding a preferred
      quoting quick fix covered by `TestCodeActions_EveryFixLeavesNoNewError`
      (`feature.code_actions/A13`);
    - Tightened `scientific_notation` matching to strictly `e<digits>` /
      `e±<digits>` (rejecting glued preceding tokens like `o.v2e3`, `o.v2e+3`,
      `foo.5e1`, `(1).5e1`, `{|a| a}.5e1`, `x++.5e1`, `Orders.V2e3`, glued
      trailing tokens like `9E+1AND`, `7e2.5`, `1e5.AND.b`, `1e5.T.`, `7e2(1)`,
      `7e2"a"`, `7e2{|a| a}`, `7e2{1}`, `7e2!1`, `7e2:=1`, `7e2++`, and broken
      double-exponents like `9E+1e2`) shared with `unexpected_token` deferral
      and `undeclared_variable` (so `x := 2e;`, `x := 1e0AND;`, `.5evil`, and
      `9E+nVar` report `unexpected_token` instead of validating clean or
      suggesting `1.0e0AND`), added a preferred quick fix guarded against
      introducing any new `SeverityError` both solo (`7e2 := 1`, `7e2 ! 1`,
      `7e2 .NOT. .T.`, `:IF 7e2;`, `7e2 .OR. b`, `:IF 7e2 OR b;`, `b OR.5e1`)
      and combined in `source.fixAll` (`o.a[1e-1]`, `GetArr(o.x)[1e-1]`)
      covered by `A13`, and removed the stale `#291` Known gap in
      `catalog/diagnostics/scientific_notation.md`;
    - Unified `GetSSLDataset` into SQL diagnostics (`constants.NamedAtSQLFunctions`
      + `IsSQLFunction` + `@name` guidance in `named_sql_param_unsupported`,
      SQL advisories, and `sql_injection`);
    - Implemented dynamic `workspace/didChangeWorkspaceFolders` support
      (advertising `workspace.workspaceFolders`, thread-safe `AddRoot` /
      `RemoveRoot`, lazy index/watcher init, and nested-root preservation;
      `feature.cross_file_resolution/A34`);
    - Included file-to-file edges (`:INCLUDE`, `:INHERIT`) between returned
      file nodes in document-scoped `ssl/callGraph` while preserving
      procedure-scoped container metadata (`feature.call_graph/A25`);
    - Narrowed flat-layout `"Orders.Util."` dispatch completion by parent
      folder (matching `A33`) and read open buffers live in dispatch
      completion & script-entry hover (`feature.completion/A9`), eliminating
      stale disk/buffer double-counting;
    - Codified all remaining policy calls in `catalog/`: `DECISIONS.md` **D23**
      (`:BEGININLINECODE` body contract across all features) and **D24**
      (conservative simplicity boundary for dynamic-scoping rename safety,
      paired with a hard 3-pass cap and D24 decidability circuit breaker in
      `.agents/skills/starlims-lsp-qa/SKILL.md`), `:ENDINLINECODE;`
      semicolon requirement (`unclosed_block.md`, `missing_semicolon.md`),
      single-file `feature.formatting/A21` scope, read-only basename
      degradation vs write-safe `A42` (`cross_file_resolution.md`), closing
      `#255` (`nil_in_operations` stays `warning` per authoritative style
      guide and D16) and `#48` (`no_default_statements_in_datasource`), and
      reaffirming D17 (STARLIMS 11/12 & Designer intersection) and D10/D22
      (`unknown_procedure` silence on includer-defined procedures).

- **Not checked in this round:**
  - Full 1,630-break run over untouched older breaks in `follow`/`rename`
    (ran all 527 new breaks `#1104..#1630`, all shifted/touched breaks, plus full task
    runs for `open`, `stay-current`, `cli`, `structure`, `settings`, `class`,
    `format`, `fix`, `problems`, `data-source`);
  - Speed of rename beside `Eval` nested 300 deep (remains open below);
  - Windows build/execution (`GOOS=windows`) and drive-letter URI handling;
  - Real VS Code / SSL Studio UI client rendering (verified via live JSON-RPC
    stdio sessions instead);
  - Private work corpus and live STARLIMS 11/12 runtime verification (synthetic
    SSL and public fixtures only).

## Round of 2026-12-18, the second before the release after v0.35.0

Four checkers on one snapshot, none told what the others looked for: one
on problems, fixes, formatting, data sources and the command line, one on
navigation, rename, classes and files that change, one on speed and one on
the size of the code. The asked-for weight of this round was speed, and
keeping the code light without losing a feature. Every language question
was put to the SSL runner built from the compiler's source, with SSL
written for the question. Each pass's mends went to the next pass's four
checkers on a new snapshot, as the round asked: the second and third
passes are marked on what they found. A fourth to a twenty-ninth pass, of two
checkers each, went over the mends before them with the
areas around them.

- **Mended, each with a test that fails without the mend and a break:**
  - `P1` `nA.AND.nB` and `:IF nA>0.AND.nB>0;` validated clean, and
    formatting spaced them into code that runs; the runner reads the dot
    as part of the name or number and refuses both. A new error,
    `glued_logical_operator`, reports them, and formatting keeps them as
    written. Issue #83's example was such a line (second pass);
  - `P1` a comment with a `;` inside a data source's `:PARAMETERS`
    (`nLab := 1, /* the lab;`) breaks the data source when it runs and got
    no finding (`datasource_default_required`, second pass);
  - `P2` a script-level `:DEFAULT` was an error when the data source's
    `:PARAMETERS` stand in a helper above it, where the inline form does
    not compile either (`no_default_statements_in_datasource`, second
    pass);
  - `P1` scripts joined by `:INCLUDE` were not one to rename: a shared
    variable was renamed in one file (the runner: "Variable [gCap] is
    undefined!"), and a procedure could take the name of one in an
    included script ("Duplicate procedure"); both are refused with the
    reason now (second pass);
  - `P3` hover gave nothing on `=`, `!=`, `:=` and the dotted tokens, and
    hover and definition on `.T.` answered a variable `t` (second pass);
  - `P3` a rename from an ambiguous dispatch target answered nothing, with
    no reason (second pass);
  - `P1` rename edited `"Reports.Helpers.Total"` when `Core.Helpers`'s
    `Total` was renamed and there is no `Reports/Helpers`; the runner
    answers "Script not found" for that call (rename A42);
  - `P1` with operator spacing off, a code block lost the spaces around
    its operators (formatting A22);
  - `P2` a data source's first `:PARAMETERS` is the data source's: a
    `:DEFAULT` in a helper procedure was reported, and an inline default
    on a later `:PARAMETERS`, which does not compile, was not (the open
    `P2` of the last round);
  - `P2` `{"a", "b"}[n]` was read as a bracket string (lexical tokens A6);
  - `P2` a code block with a line break between its pipes was not
    reported (`code_block_structure`);
  - `P2` a class typed into a file still empty on disk was no class to
    the call graph, definition, hover or completion (call graph A18);
  - `P2` dispatch completion offered data sources as scripts, hid a script
    behind a data source of its name, and labelled each procedure with
    the first script of the name (completion A8, A9);
  - `P3` a bare `NOT` after a bare `AND`, and a bare `AND` after `o.N`,
    were reported only once the mistake before them was mended, so Fix All
    left code the runner refuses (`bare_logical_operator`);
  - `P3` `RunSQL` with a query was not reported when a quoted value or a
    comment held `into` or `update`: the rule read raw text where the
    other SQL rules read SQL words (`runsql_non_dml`);
  - `P3` `sql.style "expanded"` laid out a SELECT's columns on one line,
    where the configuration document shows one a line (sql_in_strings);
  - `P3` a format setting outside its documented range was taken without a
    word (`indentSize: 0` flattened every block), and `--indent-size 9`
    was accepted (pipeline A36, CLI A18); a negative diagnostic limit or
    `maxConsecutiveBlankLines` the same (second pass);
  - `P1` formatting fused the code on either side of a comment it moved
    to the end of the line: `a - /*c;-b` became `a--b`, and `a -
    /*c;--b` became `a---b`, 4 became 3 in the runner. Of 1,122 places a
    comment was put in 34 statements, 31 changed what the runner did; 1
    does now, through the `//` comment below (formatting A3, third pass);
  - `P2` a second `:PARAMETERS` in an SSL data source, defaulted by
    `:DEFAULT` as the server asked, was an error: no form of the file
    passed (`no_default_statements_in_datasource`, third pass);
  - `P2` a misplaced `:DEFAULT` in a data source's helper procedure, or
    one naming no parameter, got no finding; the runner refuses both
    (`default_after_parameters`, `default_on_declare_line`, third pass);
  - `P2` `DoProc(sName,)` in a class got no finding; it raises when it
    runs (`doproc_args_not_array_literal`, third pass);
  - `P2` `{1,2}[0]` and `"abc"[0]` got no finding; they fail when they run
    (`zero_based_array_index`, third pass);
  - `P2` a file opened with text that is not on disk, as an editor
    restores an unsaved buffer, left the other open files' problems as
    the disk had them (pipeline A49, third pass);
  - `P3` hover on a variable named like a procedure showed the procedure
    (third pass);
  - `P3` with the caret right after a comment's `;`, at the start of a
    name, hover and rename answered nothing (third pass);
  - `P1` a rename in the seconds after the server started edited only the
    files read so far, 1 of 4,001 at first, and let a variable shared by
    `:INCLUDE` go (the runner: "Variable [gLimit] is undefined!"); it is
    refused with the reason until the workspace is read (fourth pass);
  - `P1` formatting split `1e-6` into `1e - 6`, which the runner cannot
    read, and the error on it went (fourth pass);
  - `P1` formatting closed up `:LABEL  SKIP;`, and the `Branch()` to it
    stopped compiling: the label text is matched exactly (fourth pass);
  - `P2` `:DEFAULT nA, 1, nB, 2;` was an error; the runner runs it
    (fourth pass);
  - `P2` a code block with a line break or a comment between `{` and its
    bars got two `invalid_operator_sequence` errors (fourth pass);
  - `P2` `DoProc(("Helper"), a)` got no finding (fourth pass);
  - `P1` rename took a name an included script declares for a variable,
    renamed a script-level variable an included script reads in the
    includer alone, and gave a method its parent's method's name and
    calls; each changed what the runner did (rename A43, fifth pass);
  - `P3` a rename from a dotted call to a name the script has answered
    nothing (fifth pass);
  - `P1` `1.2.3`, `10.0.1`, `2.5e1e1` got no finding; the runner fails
    them (unknown_token, fifth pass);
  - `P3` the bare AND fix made `0AND` into `0.AND.`, a new error; a
    parameter named twice was said to be ignored; suppression comments in
    a SQL header were not read (fifth pass);
  - `P1` rename let a procedure take the name of one two includes up
    (rename A43, sixth pass);
  - `P3` a variable was refused an included procedure's parameter name
    with an untrue reason; highlight left out dotted dispatch calls
    (sixth pass);
  - `P1` the Suppress fix inside a data source's multi-line
    `:PARAMETERS` broke the data source (code_actions A13, sixth pass);
  - `P1` `.5.AND.` passed and formatting made it run (sixth pass);
  - `P2` `nA :=;` and `nA :=, nB := 2;` in a data source, and
    `{| /* c; | 1}`, passed; the runner fails each (sixth pass);
  - `P1` rename let a procedure take a name a bare `:INCLUDE Base;` had,
    and renamed in one file a `:PUBLIC` declared in a procedure or a
    variable never declared, that a joined script read (rename A43,
    seventh pass);
  - `P2` `:INCLUDE Base.Lib;` and `:INCLUDE Me;` were errors (seventh
    pass);
  - `P3` a rename was refused because a joined script had the name as a
    procedure's parameter, local or name (seventh pass);
  - `P1` line wrapping broke before a glued `.AND.`/`.OR.` and made
    failing code run (seventh pass);
  - `P2` formatting dropped the comma of `{|a,| a}`, which then ran; the
    Suppress fix wrote an SSL comment into a SQL query that opens with a
    placeholder (seventh pass);
  - `P1` rename let a procedure of a script a class includes take a
    method the class inherits (rename A43, eighth pass);
  - `P3` rename and prepare-rename took up to 4.7 s, holding every
    request, where one script is included by 1,000; now 31 ms at most
    (eighth pass);
  - `P1` a `;` inside an open bracket (`Max(a; 2)`) passed
    (unclosed_delimiter, eighth pass);
  - `P2` formatting put a `;` after a prefix `--` at a line end; the
    trailing skip-comma fix emptied `Empty(,)` (eighth pass);
  - `P2` an `:INCLUDE`, `:INHERIT` or `:PROCEDURE` with its path or name
    on the next line was invisible to rename, navigation and the class
    rules (ninth pass);
  - `P1` formatting indented `:ENDREGION`, which changed what GetRegion
    returns (ninth pass);
  - `P2` a statement after a comment that starts with a keyword name
    (`Step++;`) was comment_text_after_terminator; formatting changed a
    label split over lines, or with a space before its `;` (ninth pass);
  - `P3` a bare AND before a bracket string had no bare_logical_operator
    or fix (ninth pass);
  - `P1` renaming a variable also renamed a word of the same spelling on
    the line after `:INCLUDE`, `:INHERIT` or `:REGION`; `P2` a comment
    holding a procedure's name in its header hid its callers from rename;
    `P3` definition on a comment word in an `:INCLUDE` line opened the
    script (tenth pass);
  - `P3` `c AND NOT(c)` got a direct_procedure_call; a `:REGION` after
    `:EXITCASE` or before `:CLASS` was called misplaced code; IIf with a
    fourth or trailing empty argument was said to drop or pad it; a
    suppression directive inside prose or an inline-code body silenced the
    file (tenth pass);
  - `P1` a joined script that read a variable through `?name?` or a code
    block did not stop its rename, and a `:REGION` placeholder outside the
    variable's procedure was renamed or left as if it read that one; `P3`
    a data source's parameter, or a variable of a script whose file name
    another category's included script shares, was refused (eleventh
    pass; the second was left open in the ninth);
  - `P1` an empty item in a data source's `:PARAMETERS` passed (eleventh
    pass; leading and trailing commas were left open in the seventh);
    `P2` a bare `NOT [b]` had no finding, and the DoProc rewrite dropped a
    comment before `(`; `P3` a `:REGION` made a `:DEFAULT`, `:PARAMETERS`
    or `:INHERIT` misplaced, and the dot fix glued `.AND.` (eleventh
    pass);
  - `P1` a local or parameter a called procedure reads without declaring
    it was renamed in its own procedure alone, in one file and across
    `:INCLUDE`; `P3` a comment inside the `:CLASS` statement gave a false
    `inherit_position`; `P1` the info-tier `trailing_skip_commas` fix
    broke an `Eval` call; `P2` formatting moved a comment out of a
    `:LABEL` statement and the label no longer compiled; and a procedure
    defined twice in one file, which does not compile, validated clean
    and is now `duplicate_procedure` (twelfth pass);
  - `P1` the twelfth pass's refusal covered a rename started at the
    caller's local only, so one started at the callee's read still broke
    the code; `P3` that refusal also fired where no call joined the two;
    `P2` formatting gave a `:BEGINCASE` whose `;` stood below a second
    `;`, and the script no longer compiled; `P2` the new
    `duplicate_procedure` read `:BEGININLINECODE` bodies; `P3`
    `a[-4 / -2]` was reported; `P3` the dot fix took one dot of a chain
    (thirteenth pass);
  - `P1` rename split a variable from its free reads where the call graph
    does not show them: a placeholder or code block outside procedures, a
    target built with `+`, a call in a code block, a `:DECLARE` after a
    call or read, a caller in another script; `P3` the check took 40 s on
    900 procedures; `P1` a bracket string after a bare `AND` was read as a
    subscript and Fix All changed it; `P2` a `:LABEL`'s text was read as an
    expression and its fix broke the label; `P3` a comment in a data
    source's last default, and an inline-code block before `:INHERIT`,
    gave false errors (fourteenth pass);
  - `P1` rename broke the code through calls it did not follow: a
    two-part `ExecFunction`, DoProc of another script, RunDS, a script's
    own code, a parent's method, a block passed down, a `:DECLARE` in a
    branch, a free read renamed alone or run by another script; `P3` an
    open script calling itself 2,400 times took 6 s a keystroke; `P1` a
    comment cut in a data source's default that RunDS fails was missed,
    and a `:PARAMETERS` in a region before its own; `P2` formatting moved
    a comment into a region's text; `P2` another procedure's .NET value
    hid a 0 index; `P3` `a[-1.5]`, the bare `NOT` fix, and completion on
    a header's own name (fifteenth pass);
  - `P1` rename took a `:DECLARE` that had not run (in a block, or after
    the read in another script) for the reader's variable, did not follow
    a method called on an object passed in, nor a block returned and run
    by the caller; `P1` a class file whose `:CLASS` follows a `:REGION`
    was no class to the index, so a method could take its parent's name;
    `P3` a rename reaching many scripts parsed each again (690 ms on 3,061
    files, now 35 ms); `P1` formatting cut `:RETURN ⏎ .F.;` to
    `:RETURN;`, since `.T.`, `.F.` and `NIL` were read as keywords, which
    also hid a misspelled `:DEFAULT` target after one and doubled an
    initializer's error; `P1` a statement starting with a number, a
    string, `{` or a value was never parsed, so the rest of a comment a
    `;` ended (`/* Limit; 100 rows per page;`) was silent (sixteenth
    pass);
  - `P1` rename did not follow a call that came back into the file from
    another script, a code block or `?name?` string passed from where
    the name is free to a procedure that has it, a joined script's region
    or block outside its procedures, nor another script's top-level
    `:DECLARE` that had not run; `P2` `execfunction_class_target` flagged
    a target that reached a class only by a method's name; `P3` a rename
    parsed each indexed file's URI again (workspace p99 39 ms, now 17);
    `P1` a bare `NOT` before a sign had no finding; `P2` formatting
    uppercased `nil` in a label's text and broke its `Branch()`; `P3` the
    syntax tree split a keyword from its operand on the next line and gave
    `NIL` as a keyword; a procedure an `:INCLUDE`d script also defines was
    not reported (seventeenth pass); `P1` rename did not follow
    `:INCLUDE` in the scripts it runs, nor a run back through one, renamed
    a procedure's own variable while the workspace was read, and missed a
    reader open and never saved; `P1` a dispatch target reaching a
    procedure through `:INCLUDE` was no target, and renaming it left the
    call; `P2` an include or `ExecFunction` naming a category the
    workspace lacks was matched in another category and gave an error, and
    an included inline-code body's `:PROCEDURE` was a duplicate; `P3` a
    block given to `Eval` refused a rename; `P1` an SSL data source's
    `:INCLUDE` gave no `duplicate_procedure`; `P2` an `:INCLUDE` in a
    procedure, a block or an inline-code body counted as joining a script
    (eighteenth pass); `P1` rename did not follow a parent's `Me:` call
    to a child's override, nor a block or `?name?` string kept in a
    variable and run in another procedure; `P3` hover and definition on a
    label or block name answered a variable; `P1` `{ || 1}` with a blank
    before the first pipe, and a statement starting with a comma, had no
    finding; `P2` an empty statement made the next procedure's
    `:PARAMETERS` a `parameters_first` error, and the fix for `NOT.b` wrote
    `NOT:b` (nineteenth pass); `P1` rename did not follow a method call
    in a code block, `ExecInternal`, `Me:` or `Base:` in a script a class
    includes, or an override a child includes; `P3` a name spelled like a
    keyword without its colon hovered as the keyword and was not renamed;
    `P1` a comma in a comment cutting the last data-source default, a
    nested `:PROCEDURE` and a clause after `:OTHERWISE` had no finding,
    and formatting closed up a mashed label's spaces; `P3` the syntax tree
    split `:INHERIT` from a dotted path on the next line (twentieth pass);
    `P1` rename left a variable named in a string a built-in reads it by
    (`IsDefined("nK")`, `ExecUdf("nK * 2")`), and did not follow a method
    on what is not a whole name or a target made of several strings;
    `P3` hover at the end of a keyword-spelled name; `P1` a middle clause
    inside a closed inner block had no finding; `P2` a comma in a comment
    of a data source's `:PARAMETERS` had none, or flagged a name after it;
    `P3` an empty `:TRY` was reported twice, and an empty statement moved
    the `:INHERIT` and `:INCLUDE` placement rules (twenty-first pass);
    `P1` rename left `LCase`'s code strings and text built for `ExecUdf`
    or `GetByName`, and a procedure rename left targets of more than one
    string without a word; `P3` signature help went past an open call's
    statement, and a refusal named a different script each time; `P2` a
    compact label's text was read as code and its fix broke the label, and
    a script's .NET assignment hid a procedure's own `aRows[0]`; `P3` a
    bare AND after `.T.`, `NIL` or `n++` had no fix (twenty-second pass);
    `P1` a dot glued to a keyword (`:IF.NOT.b`, `:RETURN.T.`) was spaced
    by formatting into code that runs, and `:RETURN.T.` had no finding;
    `P2` a declared name with a dot in it (`:DECLARE x.y;`) was reported
    as property access, and Fix All broke it; `P1` rename left a name
    built from a string piece (`"nK" + LTrim(Str(n))`), one handed in a
    string to a script that looks it up, and a `:PUBLIC` in a procedure
    or an undeclared name a script it runs reads; `P3` a target one string
    a call works on had no calls-left word; `P3` rename and every request
    slowed with hundreds of documents open (twenty-third pass); `P3`
    references without the declaration kept a header whose name stands on
    the next line, and dispatch completion left out the procedures a
    script brings in with `:INCLUDE`; `P1` a comment closed with `*/` in
    an SSL data source's `:PARAMETERS` had no finding where RunDS fails;
    `P2` a quote or bracket in a comment the list ends in had none, a
    `:PARAMETERS` in quotes in a :REGION body was flagged where the
    builder skips it, and a quote a :REGION body opens hid the data
    source's own; the rule now reads the text as the builder does
    (twenty-fourth pass); `P1` rename let a script's variable take the
    name a procedure declares while that procedure calls one that reads
    the variable (runner 105 before, 10 after); `P3` hover answered
    nothing on a `?name?` placeholder in a :REGION body, and dispatch
    completion labelled an included procedure with the including script
    and counted private procedures; `P1` the CreateUdObject and curly
    fixes wrote `SSLExpando{}`, `SSLRegex{}` and other constructors that
    do not compile, and the message gave that as the cure; `P1` a comment
    closed with `*/` in an SSL data source's last default, and `P2` one
    whose `;` stands in a bracket the builder skips, had no finding where
    RunDS fails; `P3` Fix All capitalised a data source helper's
    `:parameters`, which the builder then took (twenty-fifth pass); `P3`
    references on a word of an `:INCLUDE` path listed a variable or
    procedure of its spelling, or the word itself; `P3` (fifth pass,
    wider than recorded) a procedure's own variable or parameter renamed
    to a name a procedure it calls reads free was accepted (runner 6
    before, 2 after), in one file and through a script it runs; `P1`
    formatting an SSL data source capitalised a helper's `:parameters`,
    which the builder then took; `P1` a comment's quote paired with a
    string's, and `P2` a comment in a name that runs past it, had no
    finding; `P1` a bracket string holding a quote made the header read
    as SQL, with a false finding or none (twenty-sixth pass).
- **Speed.** Formatting lexes each text once (it lexed the same text up to
  sixteen times) and makes one pass over a text that is already formatted;
  the procedures' name ranges, the class reading and the SQL-by-use
  reading are no longer quadratic in the file. On a 12,600-line script
  written for the round: whole-file format 1.0 s to 0.34 s (0.15 s when
  it is already formatted), Format Selection 0.20 s to 0.05 s, the outline
  0.23 s to 0.015 s. From the second pass's speed checker: code blocks in
  many procedures made a check quadratic (2,000 procedures, 0.55 s to
  0.18 s); procedure reading and the outline are linear; the requests at
  the caret lex once (highlight 57 to 24 ms, rename 88 to 36 ms at 12,600
  lines); a formatted document gets no edit; the refresh after a
  keystroke skips the document just checked; the call graph is kept
  until something changes; the formatter's operator test builds no map.
  From the third pass's: a class file's check was quadratic in its size
  (20,000 lines, 1.14 s to 0.46 s); the requests at the caret classified
  the whole file up to seven times (rename 166 to 63 ms at 20,000
  lines); the lexer allocated five times what it kept (37 to 20 ms); a
  keystroke had every other open document worked out again (63 ms with
  three large files open); a save checked unchanged text again (391 ms).
- **Windows.** The suite ran on the Windows test machine from programs
  built on Linux, all eight packages passing, and `--validate` and
  `--format` gave there what they give on Linux.
- **Size.** The server's own code, tests aside, was 2,777 lines shorter after the
  first three passes (4,158 out, 1,381 in with the mends). The later
  passes' rename mends have added more than was taken out: at the end of
  the round it is 64,402 lines, against 56,987 at the round's start
  (ee902eb) and 50,405 at v0.35.0. Gone: code with no caller in the
  server or the command line, most of it a generated table that repeated
  the signatures; two diagnostic options no client could reach; a type
  inference that ran on every check and whose result nothing read (about
  270 lines and one pass over the tokens); a second generated keyword
  list, constants and documentation fields nothing read; and helpers and
  wrappers written twice. The second pass's size checker found no
  unreachable code; what it found that is still there is below. The third
  pass's took out: a `Source` written into each of 193 findings, set once
  now where they leave the rules; three generated name lists that
  repeated the maps beside them (371 names, the same in the same order);
  19 copies of one quick fix; rename's second reserved-name check; four
  more "is this a class file" tests, four class-name lookups, a
  procedure-name range and several identifier tests written again; a map
  of 330 function names built on every format of a code block; and
  fields, a parameter and a list nothing read.

### Open at the end of the round

Found by the last pass's checker on problems and formatting (C20) and not mended when the round stopped; each was checked against the SSL runner. (The five correctness findings from this section — glued-sign `:Return+1;` formatting, one-line `:BEGININLINECODE`, lone CR in `:BEGININLINECODE`, nested bracket data-source default `[a [y]; b]`, and `:DEFAULT a, o\n:Default;` — were mended in the 2026-12-21 round above.)

- `P3` speed: rename beside Eval nested 300 deep takes about half a
  second to prepare; the reading is still about quadratic in the depth.

### Left as they are, with the reason

- **Code blocks are read twice by the check:** the rules that need the
  whole file to judge a block's body run on a copy of the file with the
  bodies lifted out, parsed again (60 ms a keystroke on a 20,000-line
  script with 391 blocks). Reading the bodies in place needs those rules
  to take a body's own scope, a change of its own. `semanticTokens/range`
  still classifies the whole file (60 ms at 20,000 lines).
- **A keystroke still checks the whole file before the next request is
  answered:** 141 ms on the 12,600-line script. Changes are handled one
  at a time, so a burst of ten keys on a 20,000-line script is answered
  4.3 s after the first, each version checked in turn; skipping a
  version a later change replaced needs the check off the request path.
- **Formatting repeats work on unchanged text:** the statements of the
  whole file are read again by four passes (18% of a format), the whole
  file is lexed again for four post passes (11%), and a range format
  reads the whole document. The class-field rule runs twice, once on the
  code-block copy. `ssl/callGraph` for one document with no depth gives
  the whole workspace through a hub (20 MB, 455 ms; 41 ms with depth 1);
  a client should send a depth. The largest script of the
  production corpus has 3,377 lines (about 38 ms), and putting the check
  off to a quiet moment would make every test of a change wait for it.
- **A code action works out the file's problems again** instead of reusing
  the ones published (about 35 ms at 3,400 lines), and the requests at
  the caret lex the text again. Both measured, both below what a person
  notices on the corpus's files.
- **The command line uses one core.** The corpus, 6,228 files, is checked
  in 5.4 s and formatted in 17.9 s of processor time, where the snapshot
  took 6.2 s and 25.6 s and v0.35.0 5.2 s and 24.9 s. No corpus file gives
  a different answer to `--validate` or `--format` than at the snapshot.
- **Code that repeats other code, found by the size checker and left for
  a change of its own,** because each part needs its own tests moved and
  its own measure on the corpus: the two tests for "is this text SQL"
  (`IsSQLString` and the newer statement-shape test, about 210 lines);
  the three readers of "the open buffer, else the index" and the four
  walks over `:INCLUDE` and `:INHERIT` in the server, whose policies
  differ on purpose (about 100 lines); four readers of the word at the
  caret (about 75); the semicolon check of a data source header, which
  scans SQL by hand where a lexer exists (about 55); the server's search
  for a procedure's name with a regular expression, where its callers
  hold text and not tokens; and `unqualified_field_assignment`, which
  collects again what the parser has. From the third pass: a diagnostic
  is still a seven-line literal (a constructor would take about 800
  lines out of 193 sites); the snippets in completion are written out
  item by item (about 100); 46 ranges are built by hand and five copies
  compare positions (about 115); the lexer's and the server's "token at
  the caret" walks are one algorithm (30); `FormatDocument` returns an
  edit the server unwraps (40); the document version is a parameter
  every caller passes from one map (30); the format and the caret
  requests keep two lex memos (20), and `runsql_non_dml` lexes again
  what the SQL advisories lexed (20). (`GetSSLDataset` was unified with SQL
  diagnostics in the 2026-12-21 decision pass above.)
- **Navigation read-only basename fallback decided (2026-12-21):**
  Read-only navigation keeps A6/A11/A24 basename degradation (with hover
  naming the resolved category/script), while rename writes (A42) and
  `unknown_procedure` stay strict (`catalog/features/cross_file_resolution.md`).

### P3

- **An open document that is not on disk is no target for navigation:**
  the call graph lists `Lab/Kit.srvscr` while it is unsaved, and
  definition and hover on `ExecFunction("Lab.Kit.Run")` answer nothing
  until it is saved. *Seen by:* server (checker).
- **Rename leaves member calls without the warning:** renaming a method
  leaves `Me:Normalize()` and `oKid:Check(2)`, which references lists, and
  no message says so; `unknown_procedure` then appears on them. When the
  renamed method overrides a parent's, nothing appears: the calls reach
  the parent's method, and the runner gives 10 where it gave 11. *Seen
  by:* server, runner (checker, sixth pass).
- **A bracket-string default holding `;` or `"` in a SQL data source's
  header** (`:PARAMETERS sA := [x;y], nB := 1;`) splits the header in the
  wrong place: false `unknown_token` errors on the SQL's `@sA`. The runner
  runs it. *Seen by:* server, runner (checker).
- **A parameter named twice in a data source's `:PARAMETERS`** gets the
  hint `redeclare_is_noop`, "silently ignored at runtime"; the builder
  stops with "An item with the same key has already been added". *Seen
  by:* server, runner (checker).
- **A comment inside a statement is moved to the end of its line** by
  formatting. *Seen by:* report.
- **After an open file is moved to another category,** a call to its new
  path goes to a like-named script elsewhere until the file is saved or
  closed: the move's Created event is dropped while the file is open.
  Same root as the open document that is no navigation target above.
  *Seen by:* server (checker, third pass).
- **The warning of a rename that left calls says each "may also mean a
  procedure of that name in another script"** when they reach no script
  at all; the runner answers "Script not found!" for each. *Seen by:*
  server, runner (checker, third pass).
- **One cause, two errors:** `x := nA.NOT.nB;` gets `unexpected_token` and
  `glued_logical_operator` at one place, and `x := NIL.AND.bB;` gets
  `glued_logical_operator` and `non_logical_condition`. `bA AND -nB > 0`
  is `unexpected_token`, not `bare_logical_operator`, so Fix All leaves
  it. *Seen by:* server (checker, third pass).
- **A SQL data source's header with a statement the split does not know**
  (`:DEFAULT nA, 1;`, `:FOO := 1;`) reports every `@name` of its SQL as
  `unknown_token`, on top of the real finding. And a comment with no `;`
  after a parameter (`nA := 1, /* the a */`) also gets
  `datasource_default_required` on the `nA` of the next line. *Seen by:*
  server (checker, third pass).
- **Range formatting at `maxLineLength: 30` in a flush-left file is not
  stable:** a second pass indents a wrapped line once more. `ESCAPE` in
  SQL is cased as an identifier. `--format nope.ssl good.ssl` writes a
  blank line before the only output. *Seen by:* server (checker, third
  pass).
- **A variable, parameter or procedure named like a built-in function**
  (`:DECLARE Upper, Year;`, `:PARAMETERS Left;`, `:PROCEDURE Upper;`) is
  taken for the built-in: hover says "Built-in SSL function", rename
  answers nothing, and definition on the call `Upper(` goes to the
  variable. The runner runs such code. References, highlight and semantic
  tokens tell them apart. *Seen by:* server, runner (checker, fourth
  pass).
- **The rules that read the expression tree skip a data source's inline
  defaults:** `nFirst := aIds[0]` there gets no `zero_based_array_index`,
  nor `aIds[1.5]`, `DoProc("H", 1)` or `Upper("a", 1, 2, 3)` their
  rules, and a SQL header default such as `nA 2` no syntax error; RunDS
  fails each. The token rules do reach them. *Seen by:* server, runner
  (checker, eighth pass; `{1}[0]` and `Max({1}[0], 1)` in the eleventh).
  `P2`.
- **The rules that read the expression tree stay silent on what follows a
  bare `AND`/`OR`/`NOT` until it is mended:** `.T. AND aA[0] == 1` gets
  `zero_based_array_index` only after Fix All. *Seen by:* server, runner
  (checker, eleventh pass). `P3`.
- **Semantic tokens give no token to names inside a code block.** *Seen
  by:* server (checker, ninth pass).
- **A bracket-string default holding `--` in an SSL data source**
  (`nA := [a--b]`) gets a false `unterminated_string`; `RunDS` returns
  `a--b`. *Seen by:* server, runner (checker, seventh pass).
- **A rename less than 10 ms after a watched-file event** for a new
  includer is accepted before the file is read (5 of 6 tries at 0 ms).
  *Seen by:* server (checker, seventh pass).
- **`glued_logical_operator` after an exponent number** (`a<1e5.AND.b`)
  is a second error beside `scientific_notation`; the runner runs it.
  *Seen by:* server, runner (checker, sixth pass).
- **`--validate` passes a Latin-1 string** that `--format` refuses as not
  UTF-8. *Seen by:* command line (checker, sixth pass).
- **SQL style `expanded`** keeps a subquery in the select list on the
  line of the item before it. *Seen by:* server (checker, fifth pass).
- **Formatting `x := 1.5` followed by a line `e1;`** adds a `;`, as with
  a line that continues with a bare AND; the input was already broken.
  *Seen by:* server, runner (checker, fifth pass).
- **While the workspace is still being read, navigation from a call into
  a category not read yet** answers with same-named scripts of other
  categories (10 locations, then 1 once reading ends). Rename and the
  problems wait in that window; navigation guesses. *Seen by:* server
  (checker, fifth pass).
- **A continuation line that starts with `==`, `<`, `[`, `&&` or `||`
  loses its indent,** where one starting with `+` keeps it (indent_style
  asks for one level past the statement). The result runs the same.
  *Seen by:* server (checker, fourth pass).
- **Formatting a line that continues with a bare `AND`** adds a `;` before
  it, and Fix All can then no longer mend it (the runner: "Expected ;,
  found nB"). Before the format, Fix All gives `.AND.`. *Seen by:*
  server, runner (checker, fourth pass).
- **Formatting moves a second statement out from under a
  `@ssl-disable-next-line` comment,** so the finding it hid comes back.
  *Seen by:* server (checker, fourth pass).
- **Rules that read a literal take a computed or bracketed one for it:**
  `doproc_in_class` reports `DoProc("Hel" + "per", ...)`;
  `invalid_limstypeex_comparison` misses `(LimsTypeEx(1)) == "numeric"`
  (its `== "NUM" + "ERIC"` mended, thirty-eighth pass); `branch_literal_target` reports
  `Branch(("LABEL SKIP"))`, which jumps. *Seen by:* server, runner
  (checker, fourth pass).

### Requests

- **`{|q; r| q}`, `#region` lines, `IIf` with two arguments and `:DSN`
  in an SSL data source:** the first and the last two fail in the runner
  with no finding (trailing_skip_commas says missing arguments are padded
  with NIL, which `IIf` does not do); `#region` lines run there and are
  two errors here. A `;` in a bracket of a SQL data source header is two
  findings for one cause, and a next-line suppression before the header
  does not reach the SQL line (checker, ninth pass).
- **A SQL data source banner closed with `;` that names `:PARAMETERS`**
  passes, where the runner's SQL builder takes the banner's for the
  header and RunDS fails (P3, thirteenth pass; it rests on the runner's
  model of the builder alone). In the same pass, smaller: a suppression
  directive with a line break straight after `/*`, or closed with `*/`,
  is ignored; `maxConsecutiveBlankLines: 1e20` is refused as not whole;
  formatting spaces a `:LABEL A-B;`, which never compiles.
- **Rename refuses more than it must** where code runs cannot be
  known: a `?name?` placeholder or code block outside every procedure,
  one passed to a call, and a script reached across files, which is
  followed whole, and a method called on an object of no settled class,
  which is followed to every class with a method of the name. On 600
  corpus scripts as a workspace, 511 of 2,998 renames are refused, 364
  before the fourteenth pass (P3, the cost of those passes' mends; each
  says why; 35 are for such a method). A target held in a variable is
  not followed, nor a code block run in another script.
- **Requests, sixteenth pass:** `ExecFunction("Calc")` of one part, which
  the runner cannot find, counts as the file's own `Calc` for references
  and rename; a target with a space in it (`" Core.Util.Fmt"`) resolves;
  references on a built-in member list it; an SSL data source default
  holding a nested subscript (`aV[aI[1]]`), which the builder refuses,
  and a default with no name (`:PARAMETERS nA := 1, := 2;`) are not
  reported (P3).
- **Mended, twenty-seventh pass:** `P1` a code block or `?name?` string
  passed to a procedure of another script, written where its name is
  declared, read the callee's own variable; renames on either side, or
  to the other's name, were accepted (54 before, 30 after); `P1` one
  returned to the script's code in the same file was split from the
  script's variable ("Variable [nC] is undefined!"); `P1` a script's own
  variable could take a name a script it runs reads free (3105 before,
  3131 after); `P1` a new name a lookup by a built name finds
  (`GetByName("g" + "E")`) was accepted (537 before, 505 after); `P2` a
  closed file whose lines end in CR alone was read on one line, and
  rename edited the wrong place; `P1` the bare-NOT fix dropped a comment
  between NOT and its comparison; `P2` unknown_method flagged
  `Me:GetMethods()` and three other methods every object has; `P3` Fix
  All on `o.p.AND.b` gave `o:p. .AND. b`, which fails; `P3` a :TRY left
  open made the next procedure's :RETURN a return_in_finally; `P3` `:IF
  1e5 > 3;` was called a number literal; `P3` a :PARAMETERS after a SQL
  body made the file SSL, with untrue findings; `P3` the syntax tree's
  criterion did not say where a kept byte-order mark lies.
- **Mended, twenty-eighth pass:** `P1` a read before its :DECLARE, or in
  a branch the :DECLARE is not in, in a script another runs was renamed
  (5 before, "Variable [zz] is undefined!" after); `P1` so was one in a
  procedure reached through another procedure of its file (41 before);
  `P1` a procedure's own variable could take the name of a `?name?`
  string or code block a procedure of its file passes down to it (29
  before, 2000 after), or, found here, returns up to it (30 before, 2001
  after); `P1` in a data source, suppressing a finding on a later line of
  `:PARAMETERS` whose first default is `.T.`, NIL or an expression put
  the comment inside the list (RunDS: "No default value"); `P2`
  formatting `:REGION R;:ENDREGION;` split it and changed what GetRegion
  returns ("[]" to "[\t]"); `P2` a line-leading `:ENDREGION` without its
  `;` closed the region, where the runner reads it as body text (this
  also mends the eighteenth pass's `:ENDREGION /* c;`); `P3` a clause in
  a procedure after one with a `:TRY` or `:BEGINCASE` left open was
  judged as that block's; `P3` `:PROCEDURE A.B;` clashed with
  `:PROCEDURE A;`.
- **Mended, twenty-ninth pass:** `P1` a procedure's own variable was
  renamed, or took a name, when code running in it but written elsewhere
  (a code block, a region or inline-code body or string ExecUdf runs)
  called a script that reads the name (6 before, "Variable [nK] is
  undefined!" after); `P3` a variable named like a keyword hovered as
  the keyword in a code block; `P3` a parent's method could take the
  name of a method a child class has ("walk!" where it gave "moo!").
  Also `P2` a SQL data source's `:NULLASBLANK`, `:DSN` or `:TABLENAME`
  whose value is not one word stays in the SQL, which fails (`near
  ":NULLASBLANK": syntax error`), where the server said the value was
  ignored, said nothing, or gave dot_property_access; a word value was
  said to be ignored where the builder reads it as off (new
  builder_directive_left_in_sql); `P3` a statement starting `1e2` after
  a comment's `;` got comment_text_after_terminator; `P3` a code block
  with no second `|` validated clean.
- **Mended, thirtieth pass:** `P1` rename left `"Reports.Top.Limit"`
  where `Reports/Top` includes the procedure's script from another
  category, saying it might mean another procedure ("Procedure 'Limit'
  was not found" after); `P3` a procedure's parameter or local was
  refused the name of a variable of a script joined by :INCLUDE, said to
  become one with it (15 before and after); `P3` a code block's own
  parameter was refused the name of a variable of a script the block is
  passed to ("8x!" before and after); `P3` hover took a keyword-spelled
  block parameter in its `|…|` list for the keyword; `P3` a new name of
  `Me` or `Base` got another check's untrue reason before its refusal.
  Also `P1` an SSL data source's `:PARAMETERS` item that is not a name
  and one expression (`nA := 1` then `nB := 2;`, a comma missing)
  validated clean ("Expected ;, found nB"); `P2` a second builder
  directive of a name, and one with no `:=` or no value, stayed in the
  SQL with no finding (`near ":DSN": syntax error`); `P3` a directive
  after the SQL read the file as SSL, with false findings on the SQL;
  `P3` `:ENDREGION` and a no-break space before its `;` was called
  unclosed; `P3` a one-word directive value with a letter outside ASCII
  was flagged; `P3` a header's missing `;` before the SQL was called the
  file's last statement.
- **Mended, thirty-fourth pass:** `P1` a code block or `?name?` string
  returned up to the script that ran this one (200 before, "Variable
  [nZ] is undefined!" after), `P1` one crossing :INCLUDE (6 before, 200
  after), and `P1` one passed down into a script's own code (6 before,
  200 after) did not stop a rename on either side; `P1` a one-part
  ExecFunction target of more than one string (`("Helper")`, `"Help" +
  "er"`) was not followed to its script (10 before, undefined after);
  `P2` rename from the `nK` of `+nK` also renamed `o:nK`, as the parser
  read no unary plus (7 before, "Object reference not set…" after);
  `P3` such a target counted as a call left of the procedure `Total`.
  Unary plus is a sign, as the compiler's parser reads it, reversing
  issue #244, so `x := +5;` (the runner: 5) has no finding.
- **Mended, thirty-fourth pass, data sources and formatting:** `P1`
  formatting laid out the string passed to an object's method named
  like a SQL function (`oLog:SQLExecute("…")`: Len 83 before, 107
  after); `P2` A21 laid out a variable a name built from pieces reads
  (`GetByName("s" + "SQL")`); `P2` a member chain continued after a
  whole-line comment got unexpected_token (the runner: "x"); `P2` a
  :PROCEDURE, :INHERIT or :CLASS in an inline-code body, and a dotted
  `:PROCEDURE B.X`, misled unknown_method, base_requires_inherit and
  one_class_per_file ("Invalid method in call Base:b()" unreported; a
  class the runner builds reported); `P3` the outline selected `:PR` for
  `:PROCEDURE A.B` and the syntax tree named it `A`; `P3` `Me:B.X()` got
  dot_property_access (the runner: 2).
- **Requests, thirty-fourth pass:** formatting moves a member chain's
  `:body` after a comment line to column 0. With `identifierCase` upper
  or lower, a backticked SQL identifier is recased. A one-line
  inline-code body (`:BEGININLINECODE I; … :ENDINLINECODE;` on one line)
  is still read as code by the class rules.
- **Mended, thirty-fifth pass:** `P1` five renames to a name that a
  passed-in code block reads: in an included file, in the script's own
  variables, two scripts away, in an inherited method, and as a block
  parameter (7 before, 2 after in the SSL runner); `P1` the keyword fix
  and Fix All edited an inline-code body, so a data source's builder took
  its `:parameters` for the data source's own ("Expected ;, found :=");
  `P2` after a dotted member a bare AND was missed and the bracket string
  after it read as code (.T. before Fix All, .F. after); `P2` a number
  with a unary plus was no number to non_logical_condition,
  step_zero_literal and mixed_type_operator; `P3` the data source
  message for a `:PARAMETERS` in a :REGION said it fails when the runner
  runs it; `P3` a dotted chain continued on the next line needed two Fix
  Alls; `P3` `b .AND b` was called property access and its fix wrote a
  new error; `P3` prepare-rename offered a rename that rename refused
  because a placeholder or code block reads the name where it runs (0
  of 2,245 positions differ after); `P2` a statement between
  `:BEGINCASE;` and the first `:CASE` had no finding ("Expected :, found
  x" in the runner). A lowercase `:parameters` with no defaults was
  raised too; the runner runs it, and keyword_uppercase is right.
- **Mended, thirty-sixth pass, navigation:** `P1` a variable could take
  a name that text from another file spells, where ExecUdf, GetByName or
  LCase runs it (107 before, 13 after in the SSL runner); `P1` a string
  handed to a procedure an :INCLUDE brings in, which runs it by name,
  was left behind when its variable was renamed ("Variable [w] is
  undefined!"); `P2` the refusal for a block that may go up to a script
  running this one said that script had the variable, when it had none.
- **Mended, thirty-eighth pass, problems:** `P2` a declared name with a
  dot in it read as two tokens: `ExecFunction(s.Target)` was told to
  quote its path (the runner: 6), a comment before `o.a := 5;` was
  called cut short (5), `V.W:Foo` an unknown keyword (1), and `a.b[0]`,
  `:STEP 0` and `:FOR i.x := "a"` went unreported ("Index was out of
  range", a loop that never ends, "Current value must be a number");
  `P2` the Suppress fix's comment for dot_property_access drew
  comment_text_after_terminator; `P3` `"N" + LimsTypeEx(x) ==
  "NNUMERIC"` was an error (True), and with it the earlier `== "NUM" +
  "ERIC"`; `P3` a misspelt directive before :PARAMETERS made a SQL data
  source SSL and its `@nA` an error (RunDS: [[1]]).
- **Mended, forty-second pass, navigation:** `P1` a `?name?` marker
  split across joined strings (`"select ?nA" + "? as x"`, in parentheses
  or over lines) was not read, and rename left it (runner: [[5]], then
  "Variable [nA] is undefined!"); the name is now edited in the string
  that holds it, and a name itself split, or built from text that is not
  a literal, refuses the rename. `P1` `?nA ?` and `? nA ?` read `nA`
  (the runner trims the span); only a span with a space inside its
  trimmed text names nothing. `P2` quotes text that is not a literal may
  pair otherwise (`s + "?nA?' as x"`) now refuse the rename, `Chr(39)`
  joined in is a quote, and SQL that StrTran or another built-in changes
  first is no longer SQL passed as it stands. `P1` a GetInlineCode list
  was renamed without the body it fills in, when the body stood outside
  the variable's scope or in another file ("x 7 y", then "x nA y"), and
  the other way round; `P1` the runner fills a listed name in wherever it
  stands as a word, in strings and comments too, and not after a digit.
  A list and every word it fills in are now renamed together, or the
  rename is refused; a list whose body is in no file read here refuses
  it. A first version took every `?` before text that is not a literal
  for a marker and refused 164 more corpus renames; read only in SQL a
  built-in runs, the corpus renames are as in the forty-first pass (2,323
  accepted, 663 refused).
- **Left, forty-second pass, navigation:** a name split across two
  statements (`s := "select ?n"; s += "A? as x"`) and a marker closed in
  a call's text (`"select ?" + Left("nA?", 3)`) are not followed; `P3`
  renaming `nA` where `GetByName("n" + "A")` may build it says the new
  name is "already used", and with every piece a literal the joined name
  could be read; `P3` prepare-rename offers the last segment of an
  `ExecFunction` target that rename then refuses whatever the name;
  GetRegion's replacement arrays building a marker are not followed.
- **Mended, forty-second pass, problems:** `P2` Format Selection on the
  first line of a `:LABEL` whose text goes on to the next line wrote
  `:LABEL A;` ("Bad label content in ILGenerator" in the runner, where
  the script returned 3); `P3` a block keyword in an inline-code body hid
  an :INCLUDE after it, and with it duplicate_procedure.
- **Left, forty-second pass, problems:** `P3` `SELECT 1 AS [a:=b]` makes
  a SQL data source SSL (missing_semicolon); completion offers every word
  after `:DECLARE`, `:PARAMETERS`, `:PUBLIC` and closing keywords;
  `o:q.r`, which the runner reads as one property name, is
  dot_property_access.
- **Mended, forty-fourth pass, navigation (D12):** P1: a script that
  registers its own inline body, then runs another before fetching it,
  was taken to fetch its own; the other may register the name again
  (the SSL runner: "x nA y", then "x nB y" after the accepted rename): a
  call or :INCLUDE between the two now ends the exception. P1: in SQL
  kept in a variable or returned, a spaced span with a space inside
  (`? aR[nI, 1] ?`) was left by the rename and SQLExecute failed ([[9]],
  then "Variable [nI] is undefined!"); it now refuses. P3 speed: each
  script a run reaches copied the set of open documents to ask whether
  it was open: with 300 open, prepare-rename took 400 to 550 ms and
  takes 27 to 142, rename 400 and 30 to 42.
- **Mended, fifty-first pass, problems (C18):** P1: `x := (o :Default);`
  and `o :LabelText` on the next line were formatted into a cut statement
  or a label, and the runner then failed; after a value, the lexer reads
  `:Label...` not in capitals as a member on the next line too, and on
  the value's line any keyword in a statement that reads an expression
  (`:FOR i := o :Error :TO 6` keeps `:TO`). `o:LABELID` in capitals,
  which the runner fails ("Expected ;, found LABELID"), is reported. P2:
  a region or inline-code head the compiler makes no block of
  (`:REGION Sql.Main;`, `R-1`, `Ré`, an empty quoted inline-code name, a
  word after a quoted one) validated clean, and the region's text then
  ran as code or the inline body not at all; each is reported. P2: an
  `:ENDINLINECODE` inside an inline-code body was read as the block's
  end by the rules, and Fix All edited it. P2: an assignment to what is
  no variable, member or element (`:IF a == 1 .AND. b := 2;`) drew
  nothing; none compiles. P3: `NIL:Name` was a warning, though it never
  compiles; `a[0.0]`, `a[00]`, `a[-0]` and `a[(0)]` were not index 0;
  a Branch() target matched a label with other spacing, which the runner
  fails ("Bad label content"). P3, found while mending: a comment after a
  quoted inline-code name (`:BEGININLINECODE "R" /* c */;`) was reported
  at the next line's first token, not at the comment that takes the `;`.
- **Mended, fifty-first pass, navigation (D19):** P3 speed: nested IIfs
  read each branch twice per level, so a rename beside 22 of them took
  23 s; DoProc, ExecFunction and a procedure's own calls read each
  argument more than once; each argument is read once now (40 deep:
  under a millisecond for IIf, DoProc and ExecFunction; Eval 33 ms). P1:
  a variable that another script may set was taken as known, and the
  rename was accepted then failed in the runner ("Variable [nA] is
  undefined!"): ExecFunction of another script's procedure, RunDS, a
  method of an object CreateUdObject makes, CreateLocal and CreatePublic
  (which give a variable text by name), and a variable the file never
  declares or assigns where it has no :INCLUDE. P1: an array given back
  by IIf, Eval, DoProc or GetByName was not followed. P1: StrTran,
  Replace, Left and SubStr given a literal may make a whole `?name?` of
  it, and a subscript (`"?nA"[1]`) or a built-in may leave a `?` another
  piece closes; each refuses now. P2: a group inside a group was opaque.
  P1: `sP := "App.Lib.Get"; ExecFunction(sP)` named no script, so its
  reads of the renamed variable went unchecked; a held target is the
  text the file gives it. P2 speed, found while mending: each bracket was
  read to its end at every level, so 3,000 nested IIfs took 10 s to
  prepare a rename (now 44 ms to read), and an operand read the brackets
  inside its brackets again, 2^n times (`1 * (1 * (…))`: 14 deep 6 ms,
  25 deep minutes; now 12 ms at 3,000). A target prefix was matched
  against every script by joining strings, once per file walked: held
  targets made that the corpus's p99 (20 to 35 ms); kept for the request
  and matched in place, rename is median 5, p99 18, max 45 ms.
- **Mended, fifty-second pass, problems (C19):** P1: on the line after
  a value, a keyword-named member (`x := o` then `:Default;`, `:Return;`,
  `:Default (21);`) was cut into a statement by the formatter, and the
  runner then failed; the lexer reads the word by what follows it: a
  member where only a member goes on (`;` after a word that is no block
  keyword, a `:`, an operator, a `(` after a keyword that takes no
  operand), the keyword where a name follows, a block keyword stands
  alone, or an operand begins after a space following `:RETURN`, `:IF`,
  `:WHILE`, `:CASE`, `:TO` or `:STEP`. The formatter's own rereading
  (readChainMembers) is gone. P2: `:TO nMax:STEP 2` was reported as a
  parse error, though the runner runs it; in a `:FOR` head `:TO`, then
  `:STEP`, is the keyword wherever due (`:FOR i := o :Step :TO 6` still
  reads o:Step), and step_spacing reports it. P2: an assignment in a
  subscript (`a[y := 1]`) was a parse error. P2: a member of a bracketed
  literal or operation (`(NIL):Name`, `("a"):Name`, `(1 + 2):Name`)
  validated clean; none compiles. P3: a comment between a
  `:BEGININLINECODE` name and its `;` made no inline code, unreported; a
  `:LABEL` in an inline-code body was taken as a Branch() target (the
  runner: "Bad label content in ILGenerator"); `Branch([LABEL Top])`,
  which the runner does not resolve, passed. Request, not mended: `1++`
  and `++Len("a")` fail only when they run.
- **Mended, fifty-second pass, navigation (D20):** P1: code of another
  script that sees the caller's variables was not counted: a dotted or
  built DoProc, a constructor (CreateUdObject), a method on any object
  (a parameter's, Base:'s, an inherited Me:'s), ExecInternal, a code
  string that calls, a block passed in, and any of these inside a code
  block; the rename was accepted and the runner's result changed. Each
  refuses now. P1: a held dispatch target was followed only when one
  literal was assigned; one the file adds to (`sT += "Get"`), keeps in
  an element (`aT[1]`), changes the case of or trims (`Upper`,
  `AllTrim`) or passes through another variable is followed. P1: a
  marker whose `?` came from another piece (`s + "nA? as x"`, `Chr(63)`,
  a parameter, `{"?"}[1]`), or from text a held literal is joined to
  (`x := "select ?nA"`), was not seen; IIf branches that both open a
  marker cancelled out. Each refuses. P2: an array handed back through
  code text (`ExecUdf("a")`, LCase's branches) or a list's element
  (`{a}[1]`, `{a, 1}[1]`) was not aliased. P3 speed: rename beside
  nested IIf, DoProc and StrTran took 3.0, 1.0 and 0.97 s at 320 deep;
  arguments, lists and the walk back to a call were read again for
  every call that held them. Each is read once now (320 deep: 3 to 18 ms
  over the protocol; 3,000 deep: 22 to 41 ms in process); 3,000
  Eval-block statements take 204 ms (was 391). P3: prepare-rename gave a
  caller-or-global reason where rename gave the :INCLUDE one; prepare
  runs the other scripts' checks first, as rename does. Found while
  mending, by the corpus record: the first reading of held targets gave
  `sP := ""; sP += …` the empty prefix, which runs every script, made
  `"App"` and `"."` exact targets of `sC + "." + sN`, and took a call's
  argument for its result; a marker in text whose use is not seen made
  every word of the file's strings a name it may build, and a `?` that
  closed such a marker no longer opened `? (y/n)?`. With them, 139 of
  the sample's 2,317 accepted renames were refused. Held values are now
  folded piece by piece through the file's variables, and such a marker
  refuses only a name that begins or ends with what it shows; of those
  renames, one is still refused, rightly: a call's `?` may open a span
  that holds the name.
- **Mended, fifty-third pass, navigation (D21):** P1: a constructor
  reached by a class named in more than one string (`("App.Obj")`,
  `"App." + sT`, IIf), held, in a code block or in code text was not
  followed; it is followed as a script is, its Constructor among it. P1:
  a dispatch target the file gives text in a way rename does not fold
  (AAdd, an alias's element, SetByName, `-=`, a field `Me:sT`) was not
  followed; such a call may run any script, which sees the caller's
  variables, so a variable it sees is not renamed from or to a name any
  workspace script reads without declaring it. Code ExecUdf, LCase or
  LimsType runs that calls a method, or is built of pieces that run a
  script (a :REGION body GetRegion gives too), counts the same way, and
  so does a `?...?` span that calls a method. P1: the quote flow missed
  calls inside `?...?` spans and arrays in brackets (`b := (a)`). P1: a
  procedure rename left calls by a held or built name without a word;
  they are counted in the warning now. P3: the reason alternated between
  procedures from one request to the next; it names the first. P3 speed
  and memory: 100 values by 100 additions took 765 ms to prepare and 865
  ms to rename (now 8 and 1 ms); `t2 := t1 + t1` thirty times took 2 GB
  (now 10 MB): a fold stops at 256 characters and 64 targets. Found
  while mending, by the corpus record: the first form of the new rule
  refused 293 of the sample's 2,317 accepted renames, mostly through
  constructors and code text that runs nothing by name. Narrowed to the
  calls above, it refuses none of them (2,316 accepted; the one left is
  pass 52's). Found while mending, by the breaks: the quote flow's own
  reading of `Me:` calls, of blocks kept in variables and of DoProc
  targets built or held could no longer change an answer, since
  callsForeign already makes every variable unknown there; that code is
  gone, and so is the lexer's `:Label` special case, which changed no
  output over 6,228 corpus files. The break against the new AAdd rule
  went unnoticed: the rule read the comma after the array, not the
  value, so it never applied; it reads the value now, with a test on a
  parameter's array.
- **Mended, fiftieth pass, problems (C17):** P2 (P1 for unusual input):
  formatting cut a statement at a member named Region or Procedure after
  a space (`x := (o :Region);` to `x := (o;` and `:REGION);`, the runner
  21 then "Expected ), found ;"), with false unclosed_block and
  unexpected_token; the lexer now reads `:Region`, `:Procedure` and
  `:Class` after a value on its line as a member in any case, as the
  runner does, and the forty-ninth pass's `:Label` checks in the rules are
  gone with it. P3: a region or inline-code name spelled NIL hovered as
  the literal. P3: a comment before an inline-code name drew no finding
  and formatting gave the body `;`; the runner makes no inline code for a
  comment anywhere in the head, so scenario inline_code_named_forms,
  which called one before the name clean, was wrong and is corrected.
- **Mended, fiftieth pass, navigation (D18):** P1: a marker split
  inside brackets (`"select " + ("?nA" + "?")`) was renamed past ([[5]],
  then "Variable [nA] is undefined!"); P1: so was a `?` a built-in gives
  from its literal (`StrTran("select ?nZ", "Z", "A") + "? as x"`); P2: a
  name Left, SubStr or StrTran makes for GetByName, ExecUdf or a span,
  old and new. P1: the quote flow missed a procedure an :INCLUDE brings
  in setting the variable, `:TO` and `:STEP`, DoProc and ExecFunction by
  a built or held name, arrays aliased through block and procedure
  parameters and AAdd, LCase and LimsType code, and part of a literal
  (`"'x"[1]`); P2: decoders (`UrlDecode("%27")`). P3: an IIf whose
  branches pair their quotes and Upper of a literal refused for nothing,
  and a built marker gave the ExecUdf reason. P3: in a flat layout a call
  to a script no file is named for was renamed. P3 speed: a statement
  reading N variables a quote reaches one by one was read N times (3,000:
  4.5 s, now 89 ms; a `+` chain 1.6 s, now 42 ms).
- **Mended, forty-ninth pass, problems (C16):** P1: formatting split a
  dotted name in a one-line code block (`{|n.val| n .val * 2}`), and
  the runner then failed (42 before). P1: `:INVARIANTDATECOLUMNS :=
  DUEDATE` before `:DSN := DATABASE;` validated clean, though DSN takes
  the `;` first and RunDS fails. P2: keyword_uppercase's fix, Fix All and
  formatting turned the member `o :Label` (21) into a label. P3:
  `:DECLARE a .b;` got a colon fix that gave another error; `:LABEL NIL`
  and `:LABEL Len` hovered as the literal and the built-in; Fix All
  needed two passes for `b AND.o.p`. Found while checking a break: a
  comment taking an inline-code head's `;` got no finding, and the text
  after it was indented and given `;` as code (GetInlineCode gives ""
  either way).
- **Mended, forty-ninth pass, navigation (D17):** P1: rename accepted,
  and changed the runner's result from [["?nA?"]] to [["?nQ?"]], where
  the quote came through `:RETURN DoProc("Use", {"'"})` (or `:IF`,
  `:WHILE`, `:CASE`), `ExecFunction("App.Main.Use", …)` or `Me:Use(…)`,
  a block kept in a variable and run by Eval or AEval, an array changed
  through another variable that holds it (`b := a; b[1] := "'"`),
  `SetByName("q", Chr(39))` or `ExecUdf("q := Chr(39)")`, or a variable
  an included script sets. P2: strings inside strings of a span were not
  read (`?ExecUdf('ExecUdf([nA * 2])')?`, then "ReplaceValues
  exception"), and a span that builds a name did not refuse; `-=` was
  not read as a join, and `"?n   " - "A?"` was not seen as a marker. P3:
  text from the database (LSearch) was taken to hold no quote; a call
  naming a script no category has was renamed; a quote travelling back
  up 4,000 chained statements took 3.2 s for each request (72 ms now),
  for a :DECLARE list was re-read for each name a change reached.
- **Mended, forty-eighth pass, problems (C15):** P1: a range format
  under a :REGION or :BEGININLINECODE head indented past its level gave
  the closer's line the head's indentation (GetRegion "[abc]", then
  "[abc\n\t]"). P1: an inline body on its head's or closer's line took
  fixes and Fix All ([[1]], then a SQL syntax error). P2: formatting
  trimmed the space before a label's line break ("Bad label content").
  P2: `:REGION R1 /* c */ ;` was given a second `;` and its text run as
  code; the thirty-ninth pass's false finding on its body is now on the
  comment. P3: a NIL procedure's header hovered as the literal and was
  not renamed. P3: a left directive's `;` on the next line, or its
  `?name?` with no header, was a second finding; `: DSN` got none. P3:
  `.AND ++n` and `.AND /* k; */ c` got a colon fix that still failed.
  P3: `:CLASS A .B;`, `:REGION R .S;`, `:INHERIT Lab.Par .X;` and the
  twelfth pass's `:INCLUDE T .Lib;` passed.
- **Mended, forty-eighth pass, navigation (D16):** P1: rename edited a
  marker whose quote came from an element or member assignment, a
  :DEFAULT, a data source default, AAdd, a code block, or a procedure the
  text was passed to ([["?nA?"]] became [["?nQ?"]]). P1: a name in a
  string of a SQLExecute span call (`?IsDefined('nA')?`, `?ExecUdf('nA *
  2')?`) was left ([[1]] became [[0]]). P2: SQL joined with `-` was not
  read as joined. P3: one procedure's quote refused renames in another's
  same-named local. Speed: the flow's fixed point re-read the whole file
  per step of a chain; it is a worklist now (4,000 statements: rename
  14-17 s, now under 0.5 s). Requests done: NaN and Infinity are refused
  only where the marker becomes exactly a number; `Chr(39.0)` is a quote;
  the refusal names a quote from elsewhere, not only an unseen use.
- **Mended, forty-seventh pass, problems (C14):** P2: formatting wrote a
  line break into an empty inline-code body whose name stood on the line
  after :BEGININLINECODE (GetInlineCode gave "" before, "\n" after). P2:
  an :INVARIANTDATECOLUMNS after the SQL, which the builder lifts, was not
  read for quoted names ("Expected ,, found T"). P2: `b .AND-1 < 0` got
  the colon fix, whose result passed clean and failed ("Invalid property:
  AND"). P3: `o:q.r` got no colon fix, so Fix All needed two passes. P3:
  a procedure named NIL was read as the value (the runner runs it). P3: a
  `?name?` on a directive's line after the SQL was reported as a marker,
  falsely where the builder lifts it, twice where it is left.
- **Mended, forty-seventh pass, navigation (D15):** P1: a marker whose
  quotes came from anything but a literal of its own variable's
  statements was renamed ([["?nA?"]], then [["?nQ?"]]): text joined
  through another variable, `Chr(39)`, a quote held in a variable, a
  procedure's or ExecFunction's return, array elements, GetRegion bodies,
  StrTran. Where quotes come from is now followed through the file once,
  to a fixed point (`sql_flow.go`), in place of the rules for each shape.
  P2: `?-nA?` renamed to Infinity gave [[-Infinity]]. P2: SQLExecute
  runs a span that is a call through ExecUdf; a script it names read a
  free variable ("ReplaceValues exception" after the rename), and it ran
  between a file's inline body and its fetch ("p nA q"). P2: a property
  read or set, which may run handlers, between the body and the fetch.
  P3: a :LABEL refused the own-body exception in a file with no Branch().
  P3 speed: highlight from a marker scanned the file twice (74 ms to
  8.5 ms at 8,000 markers). The corpus sample: 8 renames accepted before
  are refused (4 markers after a call's text, 2 after other text whose
  quotes are not known, 2 in text held by a variable a quote may stand
  before); whether any was needless is not judged; rename p99 23 ms.
- **Mended, forty-sixth pass, problems (C13):** P2: a SQL data source's
  last directive whose value is empty or goes on (`:TABLENAME :=`, `T,`,
  `T +`, `?T?`, a comment alone) with no `;` took the SQL below as its
  value, where the header's filter drops every finding, and nothing was
  reported; RunDS fails ("near ":TABLENAME": syntax error"). It is
  flagged on the keyword now. P3: a member named NIL (`o:NIL := 1`, set
  and read in the runner) was lexed as the value and got two
  unexpected_token errors. Full run 52 then missed a break: the file-end rule's
  clause for a directive ending in a dotted name no longer mattered, as
  the new report covers it, and was removed.
- **Mended, forty-sixth pass, navigation (D14):** P1: the quotes of SQL
  kept in a variable were read along one path of the earlier statements,
  so a quote a later statement closes (`s := "select '?nA?"; s += "' as
  x"`), one joined in front (`s := "select '" + s`) or around (`"'k" + s +
  "' as y"`), or one a loop repeats was missed, and the marker was
  renamed ([["?nA?"]], then [["?nQ?"]]); kept text whose quotes do not
  pair, and text kept in a variable a statement joins beside an unpaired
  quote, refuse now. P1: a :LABEL between a file's inline body and its
  fetch was passed over, and a Branch() back to it fetched another
  script's body ("x 7 y x nA y"). P3 speed: that reading scanned back
  over every earlier statement for each `+=` piece; at 4,000 `+=` lines
  rename took 1,131 ms and highlight 1,270, and take 92 and 73, read once
  per file. P3: any built-in between the body and its fetch ended the
  own-body exception (`SQLExecute(GetInlineCode(...))` was refused); only
  a call that may run code does. P3: NaN as a new name was refused for a
  name in an index (`?aR[nI]?`), which the runner reads as a variable.
  The corpus sample's renames are unchanged.
- **Mended, forty-fifth pass, problems (C12):** P1: a SQL data
  source's directive whose value ends in a dotted name, with no `;`
  (`:TABLENAME := dbo.T` before the SQL), got no missing_semicolon; RunDS
  sent it to the database ("near ":TABLENAME": syntax error"). P2: a
  comment the forty-fourth pass keeps in a builder list lost its space on
  one pass and got it back from comma spacing on the next, so Format
  Document left the whole data source unformatted and `--format --check`
  passed it; it is set off by one space now. P2: unknown_procedure and
  unknown_method called `Me:_CallBuiltinSetProperty` and the other
  methods a property handler calls, and `Invoke` and
  `GetDynamicFieldNames`, no method of the class; the runner compiles it
  (["AB","AB",true]). P2: a code block's parameter named like a script
  variable last set from a member call was judged as that variable, and
  `{|aB| aB[0]}` got the info where the runner fails ("Index was out of
  range"). P3: `.NOT. -1 < 2` was a warning; the runner raises (".NOT. is
  not implemented on type: SSLDouble"), and it is an error.
- **Left, forty-fifth pass (C12):** where the line wrapper breaks a
  builder list line inside a call, the continuation has one indent level
  (a tab by default), as the same call in a script does, while the list's
  items are aligned with spaces. Requests: `:FINALLY;;` is finally_empty,
  which the catalog prescribes; `.NOT.` on a bare literal, NIL or an
  array before `==` raises and has no error-severity rule; `Me:ToString()`,
  `Me:Clone()` and `Me:Constructor()` in a class with no Constructor fail
  to compile and are exempt by the catalog; `--format` writes an empty
  separator line first when the first file is unreadable.
- **Mended, forty-fifth pass, navigation (D13):** P1: a piece added
  with `+=` was read as if nothing stood before it, so a quote an earlier
  statement opened swallowed the marker the rename edited
  (`s := "select 'a"; s += "?nA?' as x"`: [["a?nA?"]], then
  [["a?nQ?"]]); the variable's earlier statements are read now, for
  `s := s + …` too. P1: a GetInlineCode list was renamed with this
  file's body though a script run between registered the body fetched
  ("x 7 y", then "x nA y"); such a list refuses the rename. P1: the
  words of a message kept in a variable or returned that parse
  (`"Overwrite? (y/n)?"`, `"Delete the rows? nCount?"`) were renamed;
  where the use is not seen, a span that is no plain name, element or
  member refuses. P2: a span SqlParamsSsl takes for a constant
  (`?'a' + Str(nA) + 'b'?`) was read as a marker, and `NaN` and
  `Infinity` were given to a marker's name ([[5]], then [[Infinity]]).
  P2: a marker after a quote no literal closes stood before joined text
  that closes it (`"select '?nA?" + s`). P3: the refusal for a list whose
  body may be another script's said the body held the name; it says what
  is not read now.
  None of these changes any of the 2,998 renames of the corpus sample
  (rename p99 23 ms).
- **Left, forty-fifth pass (D13):** a list whose body may be another
  script's is refused even where no script of the workspace registers
  that name (Other with no body `B`): the bodies other scripts register
  are not read. A keystroke on a 4,000-line SQL-heavy script costs 80 to
  160 ms before the next answer.
- **Mended, forty-fourth pass, problems (C11):** P1: Format Document
  and Format Selection on an SSL data source moved a comment in the
  `:PARAMETERS` list out of its bracket to the end of the line, after the
  list's comma (`Min(10, /* rows per page; 25),` with a parameter on the
  next line); its `;` cut the list, and RunDS, which gave `[10, "A"]`,
  failed with "No default value for one or more parameters". A comment in
  the builder's list with code after it on its line now stays where it
  stands; the corpus formats as it did. Found once in 300 cases
  of a :PARAMETERS formatting fuzzer; about 1,700 other format cases
  under 35 setting sets kept the runner's result.
- **Mended, forty-fourth pass, corpus record:** the careful reading of
  SQL whose use is not seen (forty-third pass) took any span that began
  and ended as an expression may for a marker, so SQL words between two
  positional `?` and the words of a message in a `:REGION` body were
  read as names, and 3 of 2,998 renames the forty-first-pass record
  accepted were refused. A span there is now a marker only where it
  parses as an SSL expression, whole. Against that record the corpus
  sample now has no rename refused that was accepted. 6 refused there are
  accepted now: each name is a word of a span that is no marker, in an
  XML declaration (`<?xml version="1.0"?>`), regex-like text or a
  message in a `:REGION` body. Every marker shape the runner takes in
  SQLExecute parses (`aR [1]`, `oR:a():b`, `Now ( )`); one that does not
  (`aR[1 2]`, `oR:a b`, `aR[1,]`) fails there ("Variable [1 2] is
  undefined!").
- **Left, forty-fourth pass (D12):** for under 10 ms after an included
  script is closed following a change on disk, a rename in the includer
  reads its old text (the known watched-file window; no state stays
  wrong over 1,200 fuzzed steps).
- **Mended, forty-third pass, problems (C10):** P1:
  datasource_default_required missed a comment in the last default whose
  `;` has text after it that does not go on with the value
  (`:= /* a;b */ 3`, `1 + /* x;y */ 2`, `/* x;y z */ 2`; RunDS fails
  each, and the fuzzer found 22 of 500): the :DEFAULT line the builder
  writes is now parsed whole, which replaces three token checks
  (continuesValue, closingTail, statementComment). A comment begun in a
  name that SSL ends past its `:=` is flagged too (found by the same
  fuzzer on the mended build). C10's fuzzers on the mended build: 0 of
  1,998 and 1 of 600, where the written line `:DEFAULT nA, y (3);`
  reads and fails only because `y` is no function ("Invalid built-in
  function: y"), which is not this rule's to report.
- **Breaks no test noticed (run 48):** 557 named a test the GetInlineCode
  case had left; 837's case check is shared with another check, so it
  now breaks the case of the body match, noticed by a new rename to the
  body word's name in another case (the runner: `x 1 nA` both ways); 858
  and 859 are noticed by a new test of strings joined into a built-in's
  argument.
- **Mended, forty-third pass, navigation (D11):** P1: a spaced
  SQLExecute marker with a space inside (`? aR[nI, 1] ?`, `? nA + 1 ?`)
  was no marker, and a rename left it, so the SQL failed (the SSL runner:
  [[5]], then "Variable [nI] is undefined!"); SQLExecute's spans are read
  as the compiler reads them. P1/P2: positional `?` of RunSQL SQL
  (`a=?,STATUS=?`) were read as a marker and the column renamed; only
  SQLExecute reads markers, and text whose use is not seen counts only
  spans that read as an expression. P3: a script that registers and
  fetches its own inline body refused renames in an unrelated script's
  body of that name. P3: a marker before joined text with an odd quote
  count was refused. P3 speed: prepare-rename in a script a large one
  includes took 107 ms: each file's occurrences are kept for the
  request and a `+` chain is read once (28 ms). A rename in the includer
  read and parsed every included script on each request (D11: up to
  1.2 s with 400 includes; 480 ms here): the index now records the
  variables each script names outside its procedures (3 to 14 ms, same
  answers).
- **Left, forty-third pass (D11):** `ExecUdf(GetInlineCode("B"))`
  refuses a rename of a variable its body reads (the catalog prescribes
  it); a body word after a digit, or in the body's string or comment,
  refuses a list rename (the catalog allows it); a spaced expression
  marker in a SQL data source is not flagged by
  datasource_sql_question_placeholder, which flags `?name?` tokens only.
- **Speed, forty-second pass:** reading markers across joined strings
  first converted each name's offset by rebuilding the text before it,
  which made renames in one corpus script that includes SQL-heavy ones
  take 63 ms where they took 29; it now counts as it goes, and a
  marker's text is lexed once and kept (15 ms). Corpus renames: median
  6, p99 24, max 52 ms.
- **Mended, forty-first pass, navigation:** `P1` a `?` in a quoted SQL
  value, or a quote inside a marker (`?IIf(nA > 1, 'a', 'b')?`), hid a
  real `?nA?` from references and rename (runner: a value, then
  "Variable [nA] is undefined!"); `P1` a marker that joined SQL puts in
  a quoted value (`"select '" + "x' || '?nA?'"`) was renamed; `P1` a
  :BEGININLINECODE body fetched by a script run in the same request
  (ExecFunction, an object, RunDS, or the caller after the run) was not
  followed; `P1` a rename to a word of a body GetInlineCode returns with
  the old name listed ("x 1 nA", then "x 1 1"); `P2` the list was read
  with case ignored, where the runner's replacement keeps case; `P2` a
  procedure's parameter in SQL built from two strings was refused with a
  reason that did not hold. Markers are now read over the statement's
  whole `+` chain as the compiler's SqlParamsSsl pattern reads them,
  `('[^']*')|(\?[^\?]+\?)` from the left, a span with a space at either
  end passed over and naming nothing: 0 of 3,000 random strings and 0 of
  the 2,509 corpus literals with a `?` differ. Corpus renames against
  the fortieth pass: 18 refusals became acceptances, 4 the other way
  (2,323 accepted, 663 refused), with the references of all 22 the same
  in both builds. `P3` a string in parentheses, and the message for a
  stored string, went with it.
- **Mended, forty-first pass, problems:** `P1` formatting a one-line
  inline-code body (`:BEGININLINECODE Q;SELECT a FROM t:ENDINLINECODE;`)
  changed what GetInlineCode returns ("SELECT a FROM t", then "\n\tSELECT
  a FROM t"), with an unclosed_block error; `P1` a `/* ... */` line in a
  body without a `;` before `:ENDINLINECODE`, or a body line `:REGION X;`,
  read past the closer, so formatting indented the body and the code
  after it; `P2` formatting gave `;` to a body line `:ENDINLINECODE`,
  which then stopped compiling ("Unsupported directive
  :ENDINLINECODE"); `P2` zero_based_array_index was an error in a code
  block on a .NET-derived variable, where the same access outside one is
  info. The lexer now ends a body where the compiler does, at the first
  `:ENDINLINECODE` with its `;`, and lexes it on its own; a block's body
  is judged where it stands.
- **Left, forty-first pass, problems:** settings boundary values sent
  through initialize and didChangeConfiguration, completion in statement
  heads and LimsTypeEx operand shapes were not reached.
- **Mended, fortieth pass, problems:** `P2` Suppress on this line, for
  code after `:ENDINLINECODE;`, wrote into the inline-code body; `P2`
  formatting rewrote :BEGININLINECODE bodies (`s` became `s;`, and ExecUdf
  of the body gave "" where it gave "abc"), the third pass's request;
  `P3` named_sql_param_unsupported on `?x?` in a quoted SQL value, which
  is text to the compiler's marker pattern (rename edited `'?nA?'` too).
  A first mend paired the quotes of every string and so hid a real
  marker in a piece of joined SQL, which the corpus renames caught (one
  refusal became an acceptance); the mend now reads a quoted value as
  text only in a string that is a built-in's whole argument, and rename
  refuses a name whose marker stands quoted in a joined piece. Corpus
  renames: 677 refused against 675, both new refusals that rule's;
  `P3` dot_property_access on `:CLASS T.Kid;`; a finding on a line that
  begins inside a multi-line string or comment had no suppression.
- **Left, fortieth pass, problems:** `:FOR i := 1 :TO o:STEP;` fails in
  the runner and no rule reports it; invalid_limstypeex_comparison reads
  only a bare operand (`!LimsTypeEx(1) == "NUM"` fails anyway);
  `hungarianPrefixes ["", "x"]` and `endpointPatterns [""]` pass without a
  word, an indentSize of 2**63 says "expected a whole number", and
  `--indent-size -0` is refused where `--max-line-length -0` is accepted.
- **Mended, fortieth pass, navigation:** `P1` rename edited a word of a
  :BEGININLINECODE body that GetInlineCode returns as text, without the
  name in its list ("x nA y", then "x nB y"); it is refused now, for a
  fetch here or in a script that brings this one in.
- **Left, fortieth pass, navigation:** `P3` execfunction_class_target
  is an error for `ExecFunction("Leaf.Describe")` where `Leaf` is a
  class and no category of that name is in the workspace, though a
  checkout may lack the category (the runner runs the script when it is
  there, and the class method when not, the known request on methods
  that do not use `Me`).
- **Mended, thirty-ninth pass, problems:** `P2` a SQL data source's
  directive value above :PARAMETERS drew SSL rules (`:TABLENAME :=
  dbo.T;` dot_property_access, `a and b`, `T.AND.U`, `1.2.3`), though the
  builder drops it (RunDS: [[1]]); `P3` the `:NEXT` fix for `:ENDFOR`, in
  Fix All too, gave a new error under a :WHILE or with no block open;
  `P2` formatting cut `o` then `:Default(21)` (or `:Include`, `:Declare`,
  `:Procedure`, `:For`, and `:Next[1]`) into two statements (the SSL
  runner: 42, then an error; now 42 after).
- **Left, thirty-ninth pass, problems:** `x := AND.b;` takes a fix that
  gives `.AND. b`, a new error; `:LABEL /* c; A B;` is reported clean
  where the runner fails, and `:REGION R1 /* c */;` the other way round;
  `:DSN := DATABASE` without its `;` above :PARAMETERS is a lost `;`
  though the builder drops it; `hungarianPrefixes: [null]` is taken
  silently; `--export-signatures --validate` and `--version --format`
  ignore the second flag; `Max(bAND\t(…))` draws no direct_procedure_call;
  a SQL data source whose SQL is all in a `--` comment draws nothing.
- **Mended, thirty-ninth pass, navigation:** `P1` a script-level
  :PUBLIC renamed where a script run after it in the same run reads it
  (8, then "Variable [gP] is undefined!"), as do a data source run so,
  a script whose including script is run, and a name built from pieces
  (7, then undefined); `P1` a :PUBLIC renamed to a name the runner
  declares, or the runner's renamed to it (3, then 7); `P1` a block
  given to SortArray, or run by a procedure of an included script (1,
  then undefined; 51, then 1 for the new name); `P1` a block or text a
  script run earlier keeps in a :PUBLIC; `P1` text handed in and run by
  ExecUdf or GetByName, for the old name (1, then undefined); `P3` a
  literal (`NIL`, `("a")`, `{1}`, `"a" + ""`) given to a block-running
  built-in counted as code from elsewhere (2 before and after); `P3`
  rename with 300 classes in chains of 100 took 2.6 s, now 57 ms, and
  with 600 in chains of 10 1.2 s, now 53 ms. Found while mending: the
  new text and :PUBLIC checks first doubled the corpus sweep's p99 (23
  to 49 ms); each file's strings are now read once into the index, the
  :PUBLIC names are an index lookup, and a script nothing runs is asked
  for no text, so the sweep's p99 is 21 ms and its slowest 52 ms, where
  they were 23 and 113.
- **Left, thirty-ninth pass, navigation:** a :PUBLIC is refused where
  another script names the name only as a procedure's own, or declares
  it and is not run after it (3 before and after by hand): a script
  that declares it may also run this one, which would share it. A
  refusal for a block reaching a class method may name a script whose
  object is of a parent class: another script does reach it. Renaming a
  procedure every one of 3,000 scripts names takes 210 ms, for 3,001
  edits. A read before a script's own top-level :PUBLIC of the name no
  longer needs to count as free: every script it could take the name
  from is now refused by the :PUBLIC check, so the break that took that
  away went unnoticed and was dropped. The data source rule that kept
  `Me` and `Base` in a directive's value from class findings was dropped
  too, the header's value filter covering it. The corpus sweep refuses
  675 renames where it refused 666: 9
  it accepted are refused by the text rule the new name kept already,
  now asked of the old (7 for a string in a script run from there or
  joined to it, 2 for text a runner may hand in).
- **Mended, thirty-eighth pass, navigation:** `P1` a script-level
  :PUBLIC renamed in its own script, where a script running it, directly
  or not, names the variable (7, then "Variable [gP] is undefined!"; 7,
  then 3 where the runner declares it); `P1` a block run by ArrayCalc's
  SORT did not stop a rename (3, then "Variable [nK] is undefined!");
  `P3` a rename with 3,000 scripts passing blocks and 300 classes took
  760 ms, now 120 ms; `P3` a block handed back unrun through :INCLUDE was
  refused (1 before and after).
- **Mended, thirty-seventh pass, navigation:** `P1` a read before a
  late or branched :DECLARE in an included procedure, renamed from
  either script; `P1` a block reaching a script through one joined to
  its runner; `P1` a :PUBLIC in a procedure, or after the read, counted
  as binding the script's read (each broke the code in the SSL runner,
  and each case now gives the same result after the rename); `P2` a
  block refused a rename where no joined script had the name; `P3` the
  reasons given for a :PUBLIC of another script's procedure. The new
  refusal for a block reaching the old name asks first whether code
  that sees the variable runs a block or SQL text it is handed, which
  the new-name side now asks too; and a rename shares what it learns of
  the classes, so the slowest renames fell from about 40 to 18 ms. Found
  while mending: a block a script running this one hands in was refused
  even where nothing here runs it (handed back: 2 before and after); it
  now asks the same question.
- **Left, thirty-seventh pass, navigation:** the corpus sweep refuses 666
  renames where it refused 647: 33 more are a block or `?name?` string a
  script reaching the variable may pass in, where code that sees it runs
  one, the rule the new name kept already; 14 it refused for a block
  from the script that runs it, or from one joined to it (thirty-eighth
  pass), are accepted, as nothing there runs one. Median 5 ms, p99 21.
  Rename across 3,000 files of 280 lines takes 0.5 s for a procedure
  every script runs (`P3`). A variable declared outside a script's
  procedures is refused when a script that runs one of its procedures
  by ExecFunction passes in a block the procedure runs, though a
  procedure run that way never sees the script's variables (the SSL
  runner: 2 before and after, by hand; "Variable [n] is undefined!" for
  the procedure reading it) (`P3`, a needless refusal).
- **Mended, thirty-seventh pass, data sources:** `P1` an SSL data
  source with a `--` note in :PARAMETERS was read as SQL and its errors
  went unreported; `P2` a `/* note;` there above a later `*/` was read as
  one comment over the code (false findings, and a real one hidden);
  `P3` a quote inside a quoted :INVARIANTDATECOLUMNS name was only a
  warning (RunDS: "Unterminated string").
- **Left, thirty-seventh pass, data sources:** formatting turns a
  flagged statement whose `;` a `/* note;` took (`n++ /* bump;`, and in a
  data source `nA := 1, /* note; nB := 2;`) into one that runs, adding
  the `;` as ssl.format.semicolonEnforcement does without a comment.
- **Mended, thirty-sixth pass, data sources:** `P2` a builder directive's
  value `Base` or `Me` was an error (RunDS returns [[1]]); `P2` a number
  with several signs missed non_logical_condition; `P2` a second :ELSE in
  one :IF passed validation ("Unsupported directive :ELSE"); `P3`
  arithmetic_type_mismatch missed a unary plus; `P3` a single-quoted
  :INVARIANTDATECOLUMNS name was only a warning, where RunDS fails
  ("Expected ,, found a"); `P3` the operator fix after `.OR..NOT.` wrote
  a second dot.
- **Left, thirty-sixth pass, data sources:** Fix All on `o.p.q.AND.b`
  gives `o:p:q.AND.b`, still a glued_logical_operator error, which by
  its catalog takes no fix (the code fails before and after). Requests:
  `:IF ++2;` and `-b1 := 1;` get no error; `@SSL-DISABLE-NEXT-LINE` in
  capitals is not honoured; a NUL byte is unknown_token to --validate
  where --format refuses the file. The checker ran `pkill -f "ssl_runner
  batch"` once, which may have stopped another checker's runner batches.
  The runner reads `-NIL` as 0 and `-.T.` as -1 through a general number
  conversion that cites no compiler source (its `-"abc"` error is not
  SSL's wording), so it settles nothing about a unary minus;
  nil_in_operations keeps flagging `-NIL`.
- **Left, thirty-sixth pass, navigation:** text a caller only passes on
  from further up, and text a script run from here gets back from
  another script it runs, are not followed (catching the second cost 52
  more refusals in 2,986 corpus renames and five times the p99); the
  block that may go up is still refused when nothing above has a
  variable of the name, as working that out needs every script above.
  Renaming a procedure 3,000 files call takes 133 ms, and ssl/callGraph
  on it returns 3.6 MB.
- **Requests, thirty-fifth pass:** hover on the letters of `INCLUDE`
  gives nothing. `o.p OR -b` shows only the dot finding until it is
  fixed, where `b OR -b` gets unexpected_token at once.
- **Requests, thirty-fourth pass, navigation:** a code block or `?name?` string in a
  script run from here refuses a rename of this script's variable even
  when it never comes back (kept in a variable and run there): 32 of
  2,986 corpus renames; telling them apart needs each variable followed
  to its :RETURN. The call graph draws a one-part `ExecFunction("Total")`
  as an unresolved node where rename follows it to the script `Total`.
  `:PARAMETERS Me;` and `:PARAMETERS Base;` in a script run in the
  runner and get me_outside_class and base_standalone errors.
- **Mended, thirty-third pass:** `P1` a rename did not follow a one-part
  `ExecFunction("Helper")` to the script `Helper` it runs, from either
  side ("Variable [nRate] is undefined!" after); `P1` a free reader
  called from a code block before the script's :DECLARE, and `P2` one
  called after a Branch over it, no longer stopped the rename the
  thirty-second pass allowed (18 and 8 before, undefined after); `P2`
  completion in `ExecFunction("")` offered the file's procedures, which
  it never reaches, as completion A7 prescribed. Also `P1` formatting a
  SQL string before `+` whose last line is a `--` comment put the
  closing quote on a new line, which ended the comment and ran the SQL
  joined after it (4 before, 0 after); `P3` a `.T.`, `.F.` or NIL
  default ended the :PARAMETERS list for default_on_declare_line and
  redeclare_is_noop; `P3` unknown_method judged a `Me:` call in an
  inline-code body.
- **Requests, thirty-third pass:** `:REGION R1 /* c;` with its `;` on the
  next line fails in the runner and gets no finding (beside the
  twenty-ninth pass's `:REGION /* c;`); a `:REGION` inside an
  expression, which the runner strips first, gets unexpected_token, and
  formatting an SSL data source written so adds a `;`; `:INCLUDE
  "T.Lib";` gets duplicate_procedure beside include_quoted_target,
  though the quoted include joins nothing.
- **Mended, thirty-second pass:** `P1` a one-part `ExecFunction("Total")`
  was taken for the procedure `Total` by definition, hover, references,
  highlighting, the call graph, inlay hints and rename, which renamed it
  and broke a working call: the runner runs the script `Total` (99
  beside DoProc's 3; "There is no script with name: Sum" after). The
  catalog prescribed it (definition A7, references, rename) and is
  corrected. `P3` a declared script variable that a procedure of the
  script reads was refused when another script runs the script; `P3`
  `o:Total()` on a class that includes the procedure's script was left
  with no word; `P3` the reason counted a script candidate as a
  procedure. Also `P3` `:PROCEDURE A.B;` got dot_property_access, and
  the parser named it `A`, so an included `Shared.X` beside
  `:PROCEDURE shared;` was called a duplicate and one beside `shared.x`
  was not; `P3` an SSL data source default `1e2` got a second finding
  that said a ',' may be missing; `P3` a helper procedure's lower-case
  `:parameters` was taken for the data source's, and its :DEFAULT
  flagged.
- **Mended, thirty-first pass:** `P1` renaming a procedure of an included
  script left `DoProc("Total")` in the scripts including it, with no
  word ("Invalid method: Total"); `P3` prepare rename took the script
  part of `ExecFunction("Core.Lib")` and rename answered null; a new name
  that is not one is refused with the reason, where the answer was null.
  Also `P1` a builder directive after the SQL with no `;`, or not in
  capitals, validated clean (`near ":DSN": syntax error`); `P1` `:DSN :
  = DATABASE;` got no finding; `P2` with no header, a directive's `;`
  after the SQL was called misplaced; `P2` a directive in a SQL comment
  or string was called left in the SQL.
- **Requests, thirty-first pass:** references, definition, hover, the
  call graph and completion do not follow a 1-part `DoProc("Total")`
  into a script joined by :INCLUDE; directive text in a SQL string, which
  the builder lifts (`':DSN := x;'`), gets no word; a `:REGION` name that
  is not an identifier (`Row-Template`) makes the runner compile the
  body as code, and gets no finding.
- **Requests, thirtieth pass:** a `/*+ … */` comment in a SQL header,
  which the builder does not strip, breaks the data source with no
  finding; Fix All turns `o.pAND.NOT a` into `o:pAND:.NOT. a`, a new
  unexpected_token; in a SQL header `:PARAMETERS/* c */nA := 1;` is not
  read by the builder, and `:PARAMETERS n/* c */A := 1;` gets a false
  datasource_default_required; `{|x| x}[0]`, `NIL[0]` and `.T.[0]` lex
  the `[0]` as a bracket string.
- **Requests, twenty-ninth pass:** `:REGION /* c;` with the name on the
  next line fails in the runner and gets no finding; one Fix All on
  `NOT NOT a == 1` drops the inner fix, which overlaps the outer, and
  leaves code that still fails (a second Fix All mends it); the runner
  compiles `7e2`, `.5e1` and `9E+1` (700, 5, 90), which
  scientific_notation says do not compile, and neither cites the
  compiler's number rule, so the rule stands until one does.
- **Requests, twenty-seventh pass:** a :PARAMETERS written after a SQL
  data source's body gets only the misplaced-semicolon finding, where a
  finding of its own would say the builder sends it with the SQL; the
  type reference's `object` lacks GetMethods, GetProperties, ToJson and
  OverridePropertyHandlers (a request to the published reference).
- **Requests, twenty-sixth pass:** in a SQL data source, an apostrophe in
  a double-quoted default (`"O'Brien"`) pairs, in the builder's comment
  stripping, with a quote of the SQL body, so that a comment in the
  header stays and fails (P2, on the runner's model of the SQL builder);
  an SSL data source that opens with a `/* banner;` comment and holds a
  `/* c */` in its `:PARAMETERS` is read as SQL; in a SQL header,
  `/* c; nB := /* x */ 2;` gets no finding where the builder strips
  `/*` to `*/`.
- **Requests, twenty-fifth pass:** `publishDiagnostics` carries no
  `version` though the client announces `versionSupport`; the catalog
  says nothing of it. The reference lists `SSLError{oException}`, which
  the compiler refuses ("Invalid built-in class"), and no constructor for
  `CDataColumn`, `SQLConnection` and others that take one, so a curly
  form with no such class or the wrong count (`SSLExpando{}`,
  `Email{1,2,3,4,5,6,7}`, `Nope{}`) gets no finding. `IIf(.T., , 2)` does
  not compile and gets none; `a[-1]` and `a[1 - 1]` fail at run time,
  and zero_based_array_index reads only a literal 0;
  `CreateUdObject("T.Cls",)` fails and the trailing_skip_commas fix makes
  it run; `--validate ''` names the file "."; `:CATCH /* c; */` is told it
  takes no exception variable, about the `*`.
- **Requests, twenty-fourth pass:** `DoProc` with a two-part target
  (`DoProc("Core.Consts")`) fails in the runner ("Invalid procedure
  name"), while definition, hover and the call graph follow it,
  completion after `DoProc("` leads into it and no rule reports it;
  `ExecFunction` naming a method a class file does not declare (one it
  inherits, or none) fails in the runner and gets no finding; a SQL data
  source's `:PARAMETERS nA := 1, /* the lab id */;` is reported through
  `unknown_token` on its placeholders, not for the comment (P3).
- **Requests, twenty-third pass:** `/* c; x.y := 5;` gets
  `comment_text_after_terminator` beside the dot finding for one cause;
  the `:ENDFOR /* c;` fix and the fix of `o.a.` before a line break each
  add a new error on code already broken; `:PARAMETERS/* c; nX;` with the
  comment glued to the keyword is read as the data source's parameters,
  which the runner's builder skips; `endpointPatterns: [null]` is accepted
  without a word; `--export-signatures` gives `CreateUdObject` three
  parameters where `builtin_excess_arguments` allows two; opening 300
  documents at once still costs the server tens of seconds of work, now
  with requests answered in between (P3).
- **Requests, twenty-second pass:** a variable `CreateLocal` or
  `CreatePublic` makes is refused for rename as never declared, and
  prepare-rename accepts it; `:PARAMETERS nA /*c;*/ := 1;` in an SSL
  data source gets two findings for one cause; the `trailing_skip_commas`
  fix on `ExecFunction("T.Lib.LibP", )` makes failing code run; `rules`
  sent again replaces the earlier map; completion was seen empty inside
  an `:IF` on one file the checker did not reduce, and a plain `:IF`
  answers everywhere (P3).
- **Requests, twenty-first pass:** completion right after a typed
  `:CLASS`, `:PROCEDURE` or `:REGION` offers nothing; a procedure counts
  as called when its name is any word of a string in the caller
  (`UsrMes("Check done")`); a script reached is followed whole, so a
  procedure of it nothing calls refuses a rename; the runner accepts a
  stray `:ENDREGION`, which is an error here as the catalog says; no rule
  names `:INHERIT` in a script or a block, `:ERROR` in a `:CASE`, a label
  of symbols (`:LABEL A+B;`), a broken name in a SQL data source's header,
  or a code-block parameter list such as `{|a b|}` or `{|a,|}`;
  `:DECLARE NIL;` gets `unexpected_token`, and the runner accepts it (P3).
- **Requests, twentieth pass:** a keyword glued to its operand
  (`:DECLAREa, b;`) is only an `unknown_keyword` warning; `{|a, /* c; */
  b| a - b}` validates clean; `a AND -n < 0` has no bare-operator fix; a
  doubled quote in a SQL data source's header default (`'it''s'`) gets no
  finding (P3).
- **Requests, nineteenth pass:** an `:INCLUDE` after a legacy `:ERROR`
  joins nothing in the runner, yet counts for `duplicate_procedure`;
  `array_index_whole_number` flags `a[10/4*2]`, which is whole; `: IF
  .T.;` (a space after the colon) runs but gives two errors; assignment to
  a non-name (`-a := 2;`, `0 += 1;`), `aValues {1,2,3};`, and comment text
  a `;` ended early leaving `++ counts` behind get no finding; `NOT ++n >
  0` gets no bare-NOT fix (P3).
- **Requests, eighteenth pass:** two scripts brought in side by side
  that define the same procedure, or a script that brings itself in, get
  no finding (the runner: "Duplicate procedure"); formatting
  `:REGION R1 /* note;` adds the `;` the comment took, and the region's
  text runs as code (the input was already flagged); `AddColDelimiters` never compiles as a
  call, and a dozen built-ins (`DoProc()`, `Eval()`, `LSearch()`…)
  called with no argument do not compile and get no finding; a `:DECLARE` in a block before the call in its branch
  hides nothing for rename, as the catalog prescribes; the runner runs
  `ExecFunction` on a class method that does not use `Me`, which
  `execfunction_class_target` says fails (P3).
- **Requests, seventeenth pass:** a `:PARAMETERS` name that a script
  variable set from a member call shares has its `aRows[0]` at the info
  tier only, as the rule's model of the latest assignment reads it;
  `{fn now()}` keeps `NOW` with lower-case SQL keywords; `:DECLARE NIL;`,
  which the runner takes, is an error (P3).
- **Fix All on `o.A:B.C`** leaves `o:A:B.C` for a second pass; a
  suppression directive in a code block's comment does not suppress;
  `--indent-size 09` is refused where `+90` is taken (P3 and requests,
  fourteenth pass).
- **Rename from a dotted call that reaches no script** renames the
  procedure of that name in another script and leaves the call it started
  from; **highlight** answers nothing on an ambiguous dotted target where
  references list the calls (P3, fourteenth pass).
- **Across `:INCLUDE`, a procedure's read of a name and a joined
  script's own variable of it are refused a rename whenever both are
  there**, calls not being followed between files: a refusal where none
  was needed costs a detour (P3, thirteenth pass).
- **A script-level `:PARAMETERS` read by a procedure of another file that
  `ExecFunction` runs, and a string `ExecUdf` runs,** are not followed by
  rename, which cannot know every caller; `:REGION /* c; R1;` is read as
  region R1 where the runner sees none; `:INCLUDE` of a category holding
  only a data source of that name gets no finding; in an SSL data
  source, a `/* ... */` before the `;` of `:PARAMETERS`, and `:PARAMETERS`
  inside `:IF`, `:WHILE` or `:TRY`, pass; `:INCLUDE T .Lib;` passes;
  `{|a; b| a}` passes; the catalog calls the SQL data source rules
  unsuppressible while a header comment suppresses them (checker,
  twelfth pass). `workspace/symbol` answered null where A5 says an empty result;
  mended.
- **Too few arguments to `IIf`, `_AND` or `Branch`, and surplus ones to
  `Branch`, `ExecUdf` or `_AND`,** which the compiler refuses, get no
  error; `:DSN`, `:TABLENAME` and `:NULLASBLANK` in an SSL data source
  pass; `scientific_notation` has no fix (checker, eleventh pass).
- **A second `:ELSE` in one `:IF`, code before the first `:CASE`,
  `:LABEL 1A;` or `:LABEL;`, and `.NOT. 5`** get no error, and the runner
  cannot compile or run them; `unknown_method` exempts
  `Me:Constructor()`, which the runner refuses. `--format --help
  --bogus` exits 0 where `--bogus --help` exits 2 (checker, eighth pass).
- **A SQL data source with an SSL comment after its header,** and a SQL
  header default in double quotes holding `--` or `/*`, pass the server
  and fail the builder; `Me:Get2` without `()` on a method fails at run
  time and no rule reports it (checker, seventh pass).
- **The body of `:BEGININLINECODE` is checked as SSL:** decided and
  codified in `catalog/DECISIONS.md` **D23** (2026-12-21): formatting
  preserves bytes verbatim, code actions never edit or insert suppression
  inside the body, host-script symbols/methods/navigation/index/call-graph
  isolate the body, and diagnostics keep standalone inline-code scope checks
  (`parameters_first`, `stray_block_keyword`, `unclosed_block`).
- **`Branch(s)` with a computed `s` jumps in the runner,** where
  `branch_literal_target` says it never does; `a[00]`, `a[-0]` and
  `Upper(s)[0]` fail and get no `zero_based_array_index`, which reads a
  literal `0` only (checker, sixth pass).
- **An include cycle** (`CycA` includes `CycB`, which includes `CycA`)
  is "Duplicate procedure froma" in the runner, and no rule reports it.
  Completion offers no script after `:INCLUDE` or `:INHERIT`, and no
  variable an included script declares; definition and hover on such a
  variable answer nothing (checker, sixth pass).
- **The runner accepts what these rules report as errors** (`keyword_uppercase`,
  `scientific_notation`, `parameters_first`, `inherit_position`,
  `doproc_in_class`, `base_standalone`, `:BEGINCASE` with only `:OTHERWISE`,
  `:RESUME` without `:ERROR`, unnamed `:BEGININLINECODE`, `:DEFAULT` in a
  data source's own `:PARAMETERS` scope): decided per **D17** (2026-12-21) —
  these authoritative rules stand on the STARLIMS 11/12 & Designer strict
  intersection so checked SSL works on both Designer and runtime.
- **SSL has a `//` comment to the end of the line,** which the server
  does not know: `x := 5; // a note` and a line starting with `//` run in
  the runner (the compiler's lexer), and the server reports
  `unexpected_token` on them. 31 of the 6,228 corpus files hold `//`
  outside quotes, some of them perhaps inside `/* ... ;` comments. It
  needs the lexer, and the formatter's `;` at a line end must not land in
  such a comment, so it is left for its own change and check. *Seen by:*
  runner, server (third pass).
- **An included script calling a procedure of its includer:** decided per
  **D10**/**D22** (2026-12-21) — `unknown_procedure` intentionally stays
  silent on procedures defined in an including script to avoid false
  positives on real `:INCLUDE` libraries.
- **The runner and the catalog differ on `Branch`, `:TRY` and the second
  `:PARAMETERS`:** the runner does not jump for `Branch([LABEL SKIP])`,
  refuses a label text with other spacing (`branch_target_label` folds
  it), and accepts a lone `;` in `:TRY` and `:FINALLY` and a second
  script-level `:PARAMETERS`. `blankLinesBetweenProcs: 3` gives 2 under
  the default blank-line cap; `--indent-size +4` is accepted; `a[(0)]`
  and `a[0.0]` are no zero index to `zero_based_array_index`. *Seen by:*
  runner, server (checker, fourth pass).
- **A field declared again in a child class is two symbols to
  references;** the runner shows one slot. References from an ambiguous
  dispatch target follow its first candidate, where definition gives
  both. With two workspace folders, the rename warning does not say which
  folder a file is in. The `class`, `inherit` and `doproc` snippets are
  offered where they cannot come out valid. *Seen by:* server, runner
  (checker, fourth pass).
- **A class inheritance cycle is reported by no rule;** the runner
  answers "Class inheritance cycle involving 'C.A'". `RunDS("` offers no
  completion. *Seen by:* runner, server (checker, third pass).
- **A malformed code-block parameter list validates clean** (`{|a b| a}`,
  `{|a,| a}`, `{|1| 1}`); the runner refuses each. The runner accepts
  unary plus (`x := +5;`), which `unexpected_token` reports. Formatting
  respaces a `:BEGININLINECODE` body, which `GetInlineCode` returns as
  text. *Seen by:* runner (checker, third pass).
- **A statement at class level is reported by no rule** (`n := 1;` or
  `:PUBLIC n;` after `:CLASS`); the runner refuses it. *Seen by:* runner
  (checker).

## Round of 2026-12-17, before the release after v0.35.0

All thirteen tasks, on a copy of SSL Studio's `examples/due-dates` and on
SSL written for the round. Three checkers, none told what the others or the
round had found. Every entry below was done again against the built server
before it was written down. Two `P1` were mended in the round: a class field
renamed from its `:DECLARE` changed the declaration only (rename A34), and
formatting rewrote an English message that starts with a SQL verb as SQL
(formatting A17: a string is read for SQL only where a SQL function takes
it, unless `ssl.format.sql.detectSQLStrings` is turned on). A third was mended
after the round, below.

The nine `P2` of the round were mended after it, each with a test and a
break: mixed line endings after formatting (formatting A10), Format
Selection reaching the line after whole lines (formatting A18), completion
forgetting the colon while a member name is typed (completion A21), the
Suppress fix disconnecting `/*@private;` (code actions A14), signature
help counting the comma of a subscript (signature help A12), two false
reports after a declaration list with no `;` (unexpected_token), a SQL
data source with a comment or a directive above `:PARAMETERS` showing "No
parameters" (cross-file A29), a byte-order mark on the command line (CLI
contract A20), and the call graph keeping a procedure the unsaved text no
longer has (call graph A21). Each was done again against the built server
after its mend.

A fourth checker, not told what the mends were for, then tried the nine
changed behaviours. Four gaps next to the mends were mended with them: a
`--` or `/* */` comment in a SQL string laid out again kept its CR
(formatting A10); a member name typed a space or a line from its receiver,
or after a string or a constructor, got the general list (completion A21);
in a class file the Suppress fix took the whole-file form although the
annotation has no effect there (code actions A14); and hover on a `RunDS`
or `ExecFunction` target named the saved file's parameters while
definition followed the open buffer (cross-file A29). What it found that
was there before the mends is below, marked *checker 4*.

The `P1` and the two `P2` that were open after that are mended too, each
with a test and a break. What the language does with each shape was asked
of the SSL runner built from the compiler's source, with SSL written for
the question; the earlier Designer runs hold nothing on any of the three.

- **The rules look inside a code block** (diagnostics pipeline A39, code
  actions A15). The finding named three rules; 35 of 37 mistakes tried
  were reported in a statement and not in a block. The runner refuses
  `and`, `.Name` and a direct call in a block as it does in a statement.
  The rules that can judge an expression by itself now judge a block's
  body, and a body that is not one expression is an `unexpected_token`.
  Chosen with it: no fix edits the text of a block, and a finding on an
  inner line of a block over several lines is offered the whole-file
  Suppress.
- **`:PUBLIC a := 1;` is a `declare_initializer`.** The runner refuses it
  with the error it gives `:DECLARE a := 1;`.
- **A `/* ... */` comment among a SQL data source's header statements is
  transparent** (diagnostics pipeline A38, cross-file A29). The runner's
  data source builder takes comments out before it reads the directives,
  and gives the same parameters and SQL with the comment as without.

A fifth checker, not told what the mends were for, tried the three. What
it found was mended with them: the fix for `trailing_skip_commas` edited
the text of a block and took a comment with it; after a comment holding a
character longer than one byte, every position on a data source's header
line was late, and the keyword fix wrote over the wrong text (there before
the mend for a comment at the top of the file); a comment before
`:PARAMETERS` on its line, two comments on a line, a comment in the list
of a second statement on a line and a `--` comment in the list still hid
the parameters; the rules for SQL strings, literal types, `Me` and `Base`,
delimiters and unreadable tokens were not among those run on a block; and
every block cost a pass over the whole file. Its pairs led to one more: a
code block that never closes read the rest of the file as its body and
got no problem at all, the known gap of `unclosed_delimiter`, now
reported on the block's `{`. What is still open from it is below, marked
*checker 5*.

A sixth checker then tried the reworked header reading and the block
rules. Mended with them: a comment over lines that opens after another on
its line still hid `:PARAMETERS`; a never-closed block came with the
`:PROCEDURE` and the `(` around it reported as unclosed too, and with
`code_block_structure` while `{|` was being typed; and a brace in a
comment inside a block counted for the block's end, where the runner
evaluates `{|q| /* a } brace; q + 1}` and `{|q| /* a { brace; q + 1}`
alike. It also found one that was there before the round: in a SQL data
source with a `/* ... */` comment in its header, rename changed a
parameter's `@name` in the SQL and left its declaration, or the other way
round. Rename, references, hover and definition read the file as SSL,
where a comment runs to the next `;`. Reading the cause showed two more of
its kind: a comment in the SQL hid the placeholders after it, and a column
spelled like the parameter was renamed with it. The four now read the
header as the diagnostics do and, of the SQL, the `@name` placeholders
alone (rename A35, references A28).

A seventh checker tried that reading on 77 data source shapes at every
position. Mended with it: the bare value of a builder directive spelled
like a parameter (`:TABLENAME := nLab;`) was renamed with the parameter; a
new name that was already an `@name` of the SQL was taken from the
declaration and refused from the placeholder (rename A36); and document
highlight marked less than references listed (document highlight A9). The
runner settled two of its questions: of two `:PARAMETERS` statements it
reads the first and sends the second to the database as SQL, and a default
may name an earlier parameter (`nNext := nLab + 1` becomes
`:DEFAULT nNext, nLab + 1;`). What is open from it is below, marked
*checker 7*.

It also found one that was there before the round, for every kind of
file: a byte-order mark kept in an open document. A client that sends
U+FEFF as the first character of the text counts it, and the server gave
it no place, so every answer on the first line was one place to the left
and rename wrote over the character before the name
(`:PARAMETERS sDay,zNewb;`). The server now holds white space where the
client holds the mark, so every feature names the client's positions, and
no edit starts before the mark (pipeline A40, rename A37). Checked over a
real connection: 7,191 requests on eight documents, each asked with and
without the mark, at every position.

A fourth independent check (*checker 8*), of marked documents alone and
not told what was changed, found no P1: about 4,400 positions on 85
files against the same text without the mark, 1,327 random ranges, and
480 change steps in which the server's text never left the client's. It
found one P2, mended: the outline, a jump to a script, the call graph and
a problem that covers the file still named the place before the mark,
where typing pushes the mark into the file, and with the caret there
nothing answered. The server now names the place after the mark and
answers at the place before it as at the place after. A range of lines
from the first also lost that line's indentation with the mark in front;
mended with it. What is open from it is below.

Everything that was open after that, one `P2`, 31 `P3` and 16 requests,
was then gone through in one pass. Each mend has a test that failed
before it, a criterion or a rule entry in the catalog, a break in
`dev/breaks/breaks.go` and a line in the changelog, and was done again
against the built server. What the language does with a shape was asked
of the SSL runner, with SSL written for the question.

- **Mended:** the `P2` (the rules that read the file around a code block
  now report inside it, pipeline A41), 30 of the `P3` and 14 of the
  requests. The changelog lists them one by one.
- **New rules, from the requests.** `missing_semicolon` and
  `datasource_repeated_parameters` (errors), `comment_runs_into_code`
  (warning), `unknown_method` (error) and `unknown_procedure` (warning).
  The last two answer "no rule reports a call to something that is not
  there". The runner refuses a class that calls `Me:Nope()`, and a script
  with `DoProc("Nope")` and no such procedure; a missing procedure of
  another script and a missing method of another object fail when the
  line runs. Only a class that inherits and includes nothing gets the
  error: with the production corpus as the workspace, three classes with
  a parent call a method no file declares, and whether those compile in
  STARLIMS is not known. Everything read from other files is a warning.
- **Classes in navigation** (definition A27-A31, hover A33-A35,
  references A32-A34, highlight A12, completion A28). Definition, hover
  and references follow `Me:Name()`, `Base:Name()`, a method called on an
  object whose class the code settles, a class name after `:INHERIT` and
  in `CreateUdObject`, and a field to its `:DECLARE`; completion after
  such an object offers the class's members. A step is taken only to
  exactly one class file. Rename is as it was: asked at every position of
  a four-file class workspace before and after, the answers are the same.
- **Checked again by two independent checkers,** who were not told what
  had changed: one on problems, fixes, formatting, data sources and the
  command line, one on navigation, completion, rename, files that change
  and classes. What they found in this pass's own work is mended, each
  with a test that fails without the mend:
  - a member call with white space or a line break at its colon
    (`Me: Nope()`, `oRule` then `:Chek()` on the next line) was no call to
    the rules for missing methods, navigation, the call graph or
    completion (call graph A24, completion A21); the runner runs it as
    the call written together;
  - a variable that another procedure assigns without declaring it, or a
    `:PUBLIC` one, was taken to hold the class its own procedure made,
    and `unknown_procedure` reported a method that the runner finds
    (call graph A20);
  - the problems of an open file did not follow an unsaved edit of
    another (pipeline A49);
  - `--validate` put a finding on the first line of a data source with a
    byte-order mark one column too far (CLI A20);
  - a rule given a misspelled severity went back to its default
    (pipeline A36);
  - `missing_semicolon` passed over an `:INCLUDE` or `:INHERIT` path at
    the end of the file, and a data source header statement with no `;`
    above another header statement (pipeline A43).
- **Not reproduced:** the whole-file Suppress fix writing before a
  byte-order mark. The mark's mend (pipeline A40) took it away.
- **Left as it is, with the reason:**
  - A file that came with CR LF keeps it inside a string over several
    lines. The break is part of the string's value (formatting A10).
  - Renaming a data source's parameter does not edit its callers. There
    is nothing to edit: the runner binds the values of `RunDS` by
    position, and a `{"name", value}` pair is one array value (rename
    A41).
  - A field that is not there, and a class or a script that is not in the
    workspace, get no report. A property can be added while the code runs,
    by an assignment or `AddProperty`, and a project often holds one part
    of a system.

### P1

None open.

### P2

None open: the data source with two `:PARAMETERS` that both give defaults
is mended in the round of 2026-12-18.

### P3

Found while the others were mended, and not mended.

- **Completion inside a code block answers nothing** (`x := {|y| };` with
  the caret in the body). The lexer's test for "inside a string" counts a
  block. *Seen by:* report (the mender of the completion entries).
- **In a SQL data source whose header follows a `/* ... */` comment,
  completion offers nothing on the first header line.** Without the
  comment it offers the header's keywords. *Seen by:* report.
- **A SQL data source with a banner closed the SSL way and a `/* */`
  comment in its SQL is reported for the wrong cause:** `/* Orders;` then
  `:DSN := LIMS;`, `:PARAMETERS nLab := 1;` and
  `SELECT A /* all */ FROM T` gets `comment_termination` on the comment in
  the SQL. The file is broken, and in another way: the runner's data
  source builder takes everything from the banner's `/*` to the first `*/`
  for one comment, so the header and the `SELECT` are gone and the SQL
  sent is `FROM T`. Without the comment in the SQL the file is valid and
  built whole. The `sqlds` snippet writes such a banner. *Should:* one
  report on the banner that says so. *Seen by:* `--validate`, runner.
- **Completion with the caret before a kept byte-order mark answers with
  an edit range that does not hold the caret** (0:1 to 0:1 for a caret at
  0:0), which the protocol asks for. What an editor does with it was not
  seen. *Seen by:* report.
- **Hover answers on the `?` marks of `?sId?`,** where references,
  definition and highlight answer on the letters of the name only. *Seen
  by:* report.
- **`ssl/syntaxTree` gives an `error` node for the SQL of a data source,**
  where `ssl/lexicalTokens` gives none. *Seen by:* report.
- **`Me:` completion, and so completion after an object of a class, does
  not offer the procedures of a script an ancestor includes, of an include
  of an include, or a private included one,** which definition follows.
  *Seen by:* report (the mender of class navigation).
- **A member call inside a code block is not followed** (`{|x|
  Me:Check(x)}`), and neither is `Me:` in a script that only a class
  includes. *Seen by:* report.
- **A bare use of a field's name inside a method is listed with the
  field's `:DECLARE`** by references and highlight, as before. The runner
  says a bare name there is not the field ("Variable is undefined"), and
  `unqualified_field_read` reports it. *Seen by:* report.
- **The words of an `:INCLUDE` or `:INHERIT` path are read as a
  variable, field or procedure of the same spelling** by definition,
  hover, references and highlight (`:INHERIT Gone.Parent;` beside
  `:DECLARE Parent;`); the references entry says such words never are
  (its behaviour text). Rename
  refuses there, so no edit results. As in the last release. *Seen by:*
  editor (checker).
- **Prepare rename accepts a script segment of a target
  (`ExecFunction("Orders.Other")`) and a method of a class named in a
  dotted target, and rename then answers nothing,** with no reason given
  (rename A12, A15). As in the last release. *Seen by:* editor (checker).
- **A `CreateUdObject` inside a code block is not followed** by
  navigation or the call graph, as the member calls there are not.
  *Seen by:* editor (checker).
- **Highlight lists less than references** on a method called on an
  object, when the same file names the method in a dotted target string.
  *Seen by:* editor (checker).
- **Format Selection in a CR LF document returns an edit whose end counts
  the CR of the last line, and LF line ends in its text.** VS Code
  normalises line ends and would not show it; reasoned, not seen in an
  editor. As in the last release. *Seen by:* editor (checker).
- **A reflow of SQL breaks the line at the `FROM` inside
  `EXTRACT(YEAR FROM d)`,** and a one-line `exec dbo.Proc ...` is not laid
  out. Both as in v0.35.0. *Seen by:* report.

### Requests

The catalog describes each of these, so none is a defect.

- **A call chain continued on the next line with a member named like a
  keyword is reported as three errors:** `nPick := oCount` then
  `:Next(10);`. The runner runs it. Formatting no longer cuts the chain in
  two (formatting A19), and the lexer still takes the keyword, so that a
  statement which lost its `;` before a keyword is reported
  (`diag.unknown_keyword` names the shape as the one it cannot tell
  apart). No corpus file has it. Giving the lexer the formatter's reading
  would mend it for every feature. *Seen by:* `--validate`, runner.
- **`keyword_uppercase` is an error, and the runner accepts `:if`,
  `:EndIf` and `:Return`.** Decided per **D17** (2026-12-21): kept as an
  authoritative rule so checked SSL works in STARLIMS Designer as well as
  the runtime.
- **A comment with no `;` that takes a call with it is not reported**
  (`/* send the feed` then `DoProc("Send");`): `comment_runs_into_code`
  reports a swallowed keyword or assignment only, since comments that end
  by naming a call are common. On the corpus the rule as it stands gives 8
  findings in 8 files.
- **Rename cannot start from a `?name?` placeholder** (a known gap in
  `feature.rename`).
- **An alias without `AS` after a bare column is not taken for SQL** by
  `detectSQLStrings` (`select o.amount total from orders o`).
- **`unknown_method` leaves `Me:ToString()` and `Me:clone()` alone,**
  which the runner refuses in a class: the type reference lists both as
  members of every object.
- **In a data source written in SSL, `unexpected_token` is off,** so a
  header statement that lost its `;` before the next statement passes,
  and so does `:PARAMETERS/* c */ nA;`, whose comment runs to the `;`
  ("Expected IDENT, found :" in the runner; forty-sixth pass, C13);
  the catalog's reason ("their bodies are SQL") holds for SQL data
  sources only.
- **`missing_semicolon` offers no fix that writes the `;`,** only
  Suppress.
- **Needless rename refusals in SQL built over statements (forty-seventh
  pass, D15):** a marker before a quote its text leaves unpaired
  (`s := "select ?nA? as a where 'k' = '"; s += sV; s += "'";`), and a
  value quoted over two statements (`s := "… = '" + sV; s += "' and 5 =
  ?nA?";`), refuse though the runner renames them by hand; the rule reads
  where quotes come from, not the order of statements.
- **Left, fifty-third pass:** a dispatch target from outside the file (a
  parameter, a call's result, another variable's text) is still not
  followed, so a script it runs may read a renamed variable; following
  it refused 293 corpus renames. Code built of pieces that runs a script
  is seen only where a string of it says so.
- **Left, fifty-second pass:** a dispatch target from a parameter, a
  procedure's return, GetByName, ExecUdf or LCase text, or a block's
  parameter is not followed (rename.md says so); following it would
  refuse every procedure rename in a workspace with one such call (128
  of the corpus's 4,620 files have one). A message whose text begins
  with a word and a `?` (`"Save? …"`) is read as a possible marker, so a
  variable named like that word refuses its rename. A held target that
  StrTran or Replace makes is not followed. A marker in another script's
  text whose use is not seen is not read for a rename that reaches it.
- **Request, fifty-second pass:** a later assignment of quote text
  refuses a rename at an earlier SQLExecute in straight-line code: the
  flow ignores statement order. One call of another script's code
  anywhere in a file makes every variable of the file any text, also in
  procedures that never reach that call.
- **Left, fifty-first pass:** on the line after a value, a keyword
  other than `:Label...` (`o⏎:Default := 1;`) stays a statement keyword:
  the runner reads it as a member, but a lost `;` before a statement is
  the likelier slip, and reading it as a member would hide that. An
  index the compiler folds to zero (`a[1-1]`) is not reported. A
  subscript nested in a subscript 3,000 deep takes 0.9 s to read for a
  rename, since a member call anywhere in it is still looked for at
  each level.
- **Left, fiftieth pass:** a flat-layout call naming a category no
  folder has but a script a file is named for (`Nope.Main.Total`) is
  still renamed: without the canonical layout a folder need not be the
  category (A6). StrTran or Replace with a search or replacement that is
  not a literal is read as a cut of its text, not as any name.
- **Request, forty-ninth pass:** an inline-code body is checked as SSL,
  as the lexer reads it, so a body of SQL or text (`SELECT 1`) gets
  unexpected_token where the runner runs the script; a `:ENDINLINECODE`
  whose `;` a comment takes is reported as a lost `;` before it.
- **Requests, forty-ninth pass (D17):** the escaping idiom
  `s := StrTran(s, "'", "''")`, which always leaves the quotes paired,
  refuses a marker rename beside it, as do `Len("'")` and `At("'", …)`,
  which return numbers; prepare-rename and rename answer nothing on a
  SQL marker, where references, highlight and definition answer.
- **Requests, forty-eighth pass (C15):** `:WHILE n < 3; /* c */⏎n++;`,
  where the comment swallows the step and the loop never ends, gets no
  warning (comment_swallows_code covers assignments, keywords and calls);
  `a[-0]`, `a[0.0]` and `a[0e0]` get no zero_based_array_index; two
  `:ERROR;` in a script, or one inside an `:IF`, fail in the runner with
  no rule.
- **Order within a procedure** is not followed: once `sSQL` may hold an
  unpaired quote, every later `sSQL += "… ?nId? …"` is refused, even after
  `sSQL += "'"` pairs it. This is the common way SQL is built; following
  order means a data-flow pass over the procedure's control structure.
  Needless refusals, no wrong edit (forty-eighth pass, D16).
- **Text passed to another script** (`ExecFunction("App.Lib", {s})`) is
  taken to be joined to no quote there; a script that quotes it makes the
  rename wrong (forty-eighth pass, D16).
- **An array a procedure fills** with a quote is not followed; AAdd, AIns
  and AFill are (forty-eighth pass, D16).
- **`b .ANDb`** (no closing dot, a name glued on) still gets the colon
  fix, `b :ANDb`, a member read; the name may be the member meant
  (forty-seventh pass, C14).
- **A `:PUBLIC` another script sets is taken to hold a value with no
  quote,** like a parameter: one holding `'` joined beside a marker is
  renamed (forty-seventh pass, D15).
- **Requests from the forty-sixth pass (C13), not rules any entry
  claims:** a sign or increment on a value (`x := --1;`, `Len("a")++`:
  "Left side of assignment is not assignable"); IIf's condition, which
  non_logical_condition does not read (`IIf(1, 2, 3)`: "Argument must be
  of type Bool"); and `;` as the only statement of `:TRY`, which the
  runner counts and try_structure, as its entry says, does not.
- **A misspelled rule name in `ssl.diagnostics.rules` is ignored without
  a word on stderr,** where a misspelled value is named.
- **Explicit completion while a keyword is typed** (`:DECL`) gives items
  with `insertText ":DECLARE"` and no range; whether an editor then writes
  `::DECLARE` depends on its word rule. Not seen in an editor.

### The tests

`go run ./dev/breaks` breaks each thing in its list, one at a time, and
each is noticed by the test named for it. Three were noticed by no test when the
round began and have one now: a request the server advertises and does not
register (`TestEveryAdvertisedRequestIsAnswered`), a file opened under
another spelling of its address (`TestOtherSpelling_IsTheSameFile`), and a
three-part call in another letter case (the old test passed through the
unique-procedure fallback;
`TestResolveDispatch_CaseInsensitive_PathNotOnlyProcedure`).

One weakness of the test client is known and not mended: `testClient.send`
in `internal/server/server_state_test.go` reads every notification as a
`publishDiagnostics`, and would fail on a `window/showMessage`.

### Not checked

- A real editor. Every answer was read off the wire; what VS Code does with
  it was reasoned, not seen.
- Hostile input: huge files beyond 7,000 lines, broken bytes, the fuzzers.
- More than one workspace folder, and `--export-signatures`.
- The tasks on Windows. The suite ran there from programs built on Linux
  and passed, all eight packages, with everything above mended (one test
  of the pass built a folder name Windows refuses, and was mended); of the
  tasks only `--validate` and `--format` were done, on a path with a space
  and an accent, and on files with CR LF, CR alone, one and two byte-order
  marks, a class that calls a method it does not have, and a last
  statement with no `;`.
- The mends with format settings other than the defaults, and whether a
  client that does not allow for it writes `::RETURN` when the `:RETURN`
  item is accepted after `:RETU` (the item has no text edit).
- `golangci-lint`, whose installed build is older than the Go this
  repository needs.
- The production corpus, but for counts
  (`docs/reviews/corpus-baseline.md`): which files format differently and
  whether formatting moves any between valid and invalid, which get a
  different list of problems from `--validate`, and what the two rules
  for missing calls report with the corpus as the server's workspace. No
  task was done on it.
- Time and memory on a large workspace, beyond this: the server answered
  the opening of each of the 6,228 corpus files, with the corpus as its
  workspace, in 27 seconds together. The index now also keeps what class
  navigation needs; its size was not measured.
- The new rules and class navigation in SSL Studio or any other editor.
  A consumer that lists the diagnostic codes gains five.
- SSL Studio sends `detectSQLStrings: true` itself (its copy of the
  server's defaults), so the new default does not reach it until that copy
  is changed.

## Known before the first round

These are described by the catalog, so they are requests and not defects.
They are here so that a round does not report them again.

- **A rename does not reach every call.** Calls that come in with
  `:INCLUDE` and methods called through `Me` or on a variable keep the old
  name ([feature.rename](../../catalog/features/rename.md)). References
  lists the method calls since the round of 2026-12-17; rename does not
  act on that list yet.
- **A one-part `DoProc` does not look in included scripts.**
  `DoProc("MaxWalkDays")` in a script that has `:INCLUDE
  DueDates.DueDateConstants` resolves in the same file only, so definition
  is null and the call graph shows it unresolved
  ([feature.cross_file_resolution](../../catalog/features/cross_file_resolution.md)).
- **One set of settings for every workspace folder.** A document is checked
  by the settings last sent, whichever folder holds it.
