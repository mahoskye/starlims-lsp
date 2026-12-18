package main

import (
	"fmt"
	"strings"
)

// Tasks are the everyday tasks of docs/qa/README.md. Each has at least one
// break below.
var Tasks = []string{
	"open", "write", "problems", "fix", "format", "follow", "rename",
	"stay-current", "class", "data-source", "cli", "settings", "structure",
}

// Break breaks one thing a developer relies on, and names the test that
// has to fail for it.
//
// The break is one of two kinds. Func names a function by the start of its
// signature line, and the function is made to return Return at once: it
// answers nothing. Find and Replace swap one piece of code for another.
// Either way the text has to stand in File exactly once; when the code is
// rewritten, breaks_test.go fails and the entry is looked at again.
type Break struct {
	Task string
	// What goes wrong for the developer, in their words.
	What string
	// Spec is the catalog entry and ID the criterion this holds.
	Spec, ID string
	File     string

	Func, Return  string
	Find, Replace string

	// Pkg is the package of the test, Test its name: a top-level test, or
	// Test/subtest.
	Pkg, Test string
}

// apply returns src with the break made.
func (b Break) apply(src string) (string, error) {
	if b.Func == "" {
		if n := strings.Count(src, b.Find); n != 1 {
			return "", fmt.Errorf("%s: the text to break stands %d times in the file, not once:\n%s", b.File, n, b.Find)
		}
		return strings.Replace(src, b.Find, b.Replace, 1), nil
	}
	lines := strings.Split(src, "\n")
	at := -1
	for i, line := range lines {
		if strings.HasPrefix(line, b.Func) {
			if at >= 0 {
				return "", fmt.Errorf("%s: more than one function starts with %q", b.File, b.Func)
			}
			at = i
		}
	}
	if at < 0 {
		return "", fmt.Errorf("%s: no function starts with %q", b.File, b.Func)
	}
	// The signature ends on the first line that opens the body.
	for !strings.HasSuffix(lines[at], "{") {
		at++
		if at == len(lines) {
			return "", fmt.Errorf("%s: %q has no body", b.File, b.Func)
		}
	}
	lines[at] += "\n\treturn " + b.Return
	return strings.Join(lines, "\n"), nil
}

const (
	server    = "./internal/server"
	providers = "./internal/providers"
	cli       = "./cmd/starlims-lsp"
)

var breaks = []Break{
	// --- open ---
	{Task: "open", What: "No problems are shown when a script is opened or changed", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/server.go", Func: "func (s *SSLServer) validateDocument(", Return: "",
		Pkg: server, Test: "TestDiagnostics_FollowTheWorkspace"},
	{Task: "open", What: "The outline is empty", Spec: "feature.document_symbols",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleDocumentSymbol(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleDocumentSymbol"},
	{Task: "open", What: "Nothing can be folded", Spec: "feature.folding",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleFoldingRange(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleFoldingRange"},
	{Task: "open", What: "Procedures and parameters are not coloured", Spec: "feature.semantic_tokens",
		File: "internal/server/semantic_tokens.go", Func: "func (s *SSLServer) semanticTokens(", Return: "nil",
		Pkg: server, Test: "TestSemanticTokensFullRequest"},
	{Task: "open", What: "Workspace symbol search finds nothing in files that are not open", Spec: "feature.workspace_symbols",
		File: "internal/server/workspace_index.go", Func: "func (wi *WorkspaceIndex) SearchSymbols(", Return: "nil",
		Pkg: server, Test: "TestWorkspaceIndex_SearchSymbols"},
	{Task: "open", What: "Workspace symbol search finds nothing at all", Spec: "feature.workspace_symbols",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleWorkspaceSymbol(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleWorkspaceSymbol_ProceduresOnly"},
	{Task: "open", What: "The server does not answer hover requests at all", Spec: "feature.hover",
		File: "internal/server/server.go", Find: "\t\tTextDocumentHover:               s.handleHover,\n", Replace: "",
		Pkg: server, Test: "TestEveryAdvertisedRequestIsAnswered"},
	{Task: "open", What: "The server does not answer formatting requests at all", Spec: "feature.formatting",
		File: "internal/server/server.go", Find: "\t\tTextDocumentFormatting:          s.handleFormatting,\n", Replace: "",
		Pkg: server, Test: "TestEveryAdvertisedRequestIsAnswered"},
	{Task: "open", What: "The server does not answer rename requests at all", Spec: "feature.rename",
		File: "internal/server/server.go", Find: "\t\tTextDocumentRename:              s.handleRename,\n", Replace: "",
		Pkg: server, Test: "TestEveryAdvertisedRequestIsAnswered"},

	// --- write ---
	{Task: "write", What: "Hover shows nothing", Spec: "feature.hover",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleHover(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleHover_Keyword"},
	{Task: "write", What: "Hover does not say what a built-in function does", Spec: "feature.hover",
		File: "internal/providers/hover.go", Func: "func getFunctionHover(", Return: "nil",
		Pkg: providers, Test: "TestGetHover_BuiltinFunction_SignatureAndParameters"},
	{Task: "write", What: "Hover does not show a procedure's own documentation", Spec: "feature.hover",
		File: "internal/providers/hover.go", Func: "func getProcedureHover(", Return: "nil",
		Pkg: providers, Test: "TestGetHover_Procedure"},
	{Task: "write", What: "Completion offers nothing", Spec: "feature.completion",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleCompletion(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleCompletion_MeColonListsOwnClassMembers"},
	{Task: "write", What: "Completion offers no keywords after a colon", Spec: "feature.completion",
		File: "internal/providers/completion.go", Func: "func GetKeywordCompletions(", Return: "nil",
		Pkg: providers, Test: "TestGetAllCompletions"},
	{Task: "write", What: "Completion offers no built-in functions", Spec: "feature.completion",
		File: "internal/providers/completion.go", Func: "func GetFunctionCompletions(", Return: "nil",
		Pkg: providers, Test: "TestGetFunctionCompletions"},
	{Task: "write", What: "Completion offers none of the script's own variables", Spec: "feature.completion",
		File: "internal/providers/completion.go", Func: "func GetVariableCompletions(", Return: "nil",
		Pkg: providers, Test: "TestGetAllCompletions"},
	{Task: "write", What: "Completion offers no snippets", Spec: "feature.snippets",
		File: "internal/providers/completion.go", Func: "func GetSnippetCompletions(", Return: "nil",
		Pkg: providers, Test: "TestGetSnippetCompletions"},
	{Task: "write", What: "Completion offers no members after a built-in object's colon", Spec: "feature.completion",
		File: "internal/providers/completion.go", Func: "func GetClassMemberCompletions(", Return: "nil",
		Pkg: providers, Test: "TestClassMemberCompletions"},
	{Task: "write", What: "Signature help never opens", Spec: "feature.signature_help",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleSignatureHelp(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleSignatureHelp"},
	{Task: "write", What: "Signature help always marks the first argument", Spec: "feature.signature_help",
		File: "internal/providers/signaturehelp.go", Func: "func functionSignatureHelp(", Return: "functionSignatureHelpBroken(sig)\n}\n\nfunc functionSignatureHelpBroken(sig constants.FunctionSignature) *SignatureHelp {\n\tactiveParam := 0",
		Pkg: providers, Test: "TestGetSignatureHelp_ActiveParameter"},
	{Task: "write", What: "Inlay hints are gone", Spec: "feature.inlay_hints",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleInlayHint(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleInlayHint_EmptyResultIsNil"},
	{Task: "write", What: "Inlay hints do not name the parameters of the script's own procedures", Spec: "feature.inlay_hints",
		File: "internal/providers/inlayhints.go", Func: "func generateDoProcHints(", Return: "nil",
		Pkg: providers, Test: "TestGetInlayHints_CaseInsensitiveDoProc"},
	{Task: "write", What: "The name under the cursor is not highlighted", Spec: "feature.document_highlight",
		File: "internal/server/document_highlight.go", Func: "func (s *SSLServer) handleDocumentHighlight(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleDocumentHighlight_UTF16AstralAndUnopenedURI"},
	{Task: "write", What: "Expand selection does nothing", Spec: "feature.selection_range",
		File: "internal/server/selection_range.go", Func: "func (s *SSLServer) handleSelectionRange(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleSelectionRange_UTF16AstralAndUnopenedURI"},

	// --- problems ---
	{Task: "problems", What: "AND for .AND. is not reported", Spec: "diag.bare_logical_operator",
		File: "internal/providers/diagnostics.go", Find: "\t\tif !operatorPosition {\n\t\t\tcontinue\n\t\t}\n", Replace: "\t\tif !operatorPosition || true {\n\t\t\tcontinue\n\t\t}\n",
		Pkg: providers, Test: "TestGetDiagnostics_BareLogicalOperators"},
	{Task: "problems", What: "A block left open at the end of the file is not reported", Spec: "diag.unclosed_block",
		File: "internal/providers/diagnostics.go", Find: "\t// Report any remaining unclosed blocks\n\tfor _, item := range stack {", Replace: "\t// Report any remaining unclosed blocks\n\tfor _, item := range stack[:0] {",
		Pkg: cli, Test: "TestScenarios/edge-cases/unclosed_blocks_eof"},
	{Task: "problems", What: "A string left open is not reported", Spec: "diag.unterminated_string",
		File: "internal/providers/unterminated_string.go", Find: "\t\t\tCode:    CodeUnterminatedString,\n\t\t})\n\t}\n\treturn diagnostics", Replace: "\t\t\tCode:    CodeUnterminatedString,\n\t\t})\n\t}\n\treturn nil",
		Pkg: providers, Test: "TestUnterminatedString_FlagsOnOpener"},
	{Task: "problems", What: "A problem is reported one line below where it is", Spec: "feature.diagnostics_pipeline",
		File: "internal/providers/diagnostics.go", Find: "\t\t\tRange:    tokenToRange(token),\n\t\t\tMessage:  fmt.Sprintf(\"Use '%s' instead of '%s' for logical operations in SSL\", correct, token.Text),", Replace: "\t\t\tRange:    Range{Start: Position{Line: token.Line, Character: 0}, End: Position{Line: token.Line, Character: 1}},\n\t\t\tMessage:  fmt.Sprintf(\"Use '%s' instead of '%s' for logical operations in SSL\", correct, token.Text),",
		Pkg: cli, Test: "TestScenarios/diagnostics/semantics/operators/bare_logical_and_or_not"},
	{Task: "problems", What: "A suppression comment hides nothing", Spec: "feature.diagnostics_pipeline",
		File: "internal/providers/diagnostics.go", Func: "func applySuppressionComments(", Return: "diagnostics",
		Pkg: providers, Test: "TestSuppressionComments_FileScopeAndNextLine"},
	{Task: "problems", What: "A rule set to off is still reported", Spec: "feature.diagnostics_pipeline",
		File: "internal/providers/diagnostics.go", Find: "\t\tcase \"off\":\n\t\t\tcontinue\n", Replace: "\t\tcase \"off\":\n",
		Pkg: providers, Test: "TestRuleOverrides_DropAndRemap"},
	{Task: "problems", What: "Problems are not shown again after the text changes", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/server.go", Find: "\ts.documents.SetDocument(uri, content, version)\n\ts.documentVersion[uri] = version\n\n\t// Validate\n\ts.validateDocument(context, uri)\n\n\treturn nil\n}\n\n// handleDidClose", Replace: "\ts.documents.SetDocument(uri, content, version)\n\ts.documentVersion[uri] = version\n\n\treturn nil\n}\n\n// handleDidClose",
		Pkg: server, Test: "TestDidChange_SameVersionIsParsedAgain"},
	{Task: "problems", What: "A typed change lands at the wrong place in the server's copy of the text", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/server.go", Find: "\t\t\tcontent = applyChange(content, changeEvent)\n", Replace: "\t\t\t_ = changeEvent\n",
		Pkg: server, Test: "TestDocumentLifecycleHandlers"},

	// --- fix ---
	{Task: "fix", What: "No quick fix is offered", Spec: "feature.code_actions",
		File: "internal/server/code_actions.go", Func: "func (s *SSLServer) handleCodeAction(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleCodeAction_QuickFixAndSourceFixAllEndToEnd"},
	{Task: "fix", What: "Fix All also applies fixes that change what the script does", Spec: "feature.code_actions",
		File: "internal/providers/code_actions.go", Find: "\t\tif ok && fix.IsPreferred && len(fix.Edits) > 0 {", Replace: "\t\tif ok && len(fix.Edits) > 0 {",
		Pkg: providers, Test: "TestCodeActions_BehaviorChangingFixesStayOffFixAll/prefer_exitcase_case_branch"},
	{Task: "fix", What: "The suppression quick fix is not offered", Spec: "feature.code_actions",
		File: "internal/providers/code_actions.go", Func: "func buildSuppressionAction(", Return: "CodeAction{}, false",
		Pkg: providers, Test: "TestCodeActions_SuppressionInsertMergeAndNoDuplicate"},

	// --- format ---
	{Task: "format", What: "Format Document changes nothing", Spec: "feature.formatting",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleFormatting(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleFormatting"},
	{Task: "format", What: "Format Selection changes nothing", Spec: "feature.formatting",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleRangeFormatting(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleRangeFormatting"},
	{Task: "format", What: "By default a message that starts with a SQL verb is rewritten as SQL", Spec: "feature.formatting/A17",
		File: "internal/providers/sql_formatter.go", Find: "\t\tDetectSQLStrings: false,\n", Replace: "\t\tDetectSQLStrings: true,\n",
		Pkg: providers, Test: "TestFormatDocument_MessageIsNotSQLByDefault"},
	{Task: "format", What: "With detectSQLStrings on, a query in a variable is still left unformatted", Spec: "fmt.sql_in_strings",
		File: "internal/providers/formatting.go", Find: "\tif !s.opts.SQL.DetectSQLStrings && !s.inSQLFunction {\n\t\treturn false\n\t}\n\n\t// Only argument 0 of a SQL function", Replace: "\tif !s.inSQLFunction {\n\t\treturn false\n\t}\n\n\t// Only argument 0 of a SQL function",
		Pkg: providers, Test: "TestSQLFormatting_NamesKeepCasing"},
	{Task: "settings", What: "The server ignores ssl.format.sql.detectSQLStrings", Spec: "feature.formatting/A17",
		File: "internal/server/server.go", Find: "\t\t\tapplyOptional(&s.settings.Formatting.SQL.DetectSQLStrings, sql.DetectSQLStrings)\n", Replace: "",
		Pkg: server, Test: "TestApplySettings_DetectSQLStringsIsAskedFor"},
	{Task: "cli", What: "--format --detect-sql-strings does nothing", Spec: "feature.cli_contract",
		File: "cmd/starlims-lsp/format.go", Find: "\t\t\topts.fmt.SQL.DetectSQLStrings = true\n", Replace: "",
		Pkg: cli, Test: "TestScenarios/sql/formatting/detection/standalone_sql_detected"},
	{Task: "format", What: "Format Selection formats the whole document", Spec: "feature.formatting",
		File: "internal/providers/formatting.go", Func: "func FormatDocumentRange(", Return: "FormatDocument(text, opts)",
		Pkg: providers, Test: "TestFormatDocumentRange_AlignmentIsNotIndentation"},
	{Task: "format", What: "A SQL data source is formatted as SSL", Spec: "feature.formatting", ID: "A9",
		File: "internal/server/handler.go", Find: "\tif isDataSourceURI(uri) && providers.IsSQLModeDataSource(content) {\n\t\treturn nil, nil\n\t}\n\n\t// Get formatting edits\n", Replace: "\t// Get formatting edits\n",
		Pkg: server, Test: "TestHandleFormatting_SQLModeDataSourceReturnsNoEdits"},

	// --- follow ---
	{Task: "follow", What: "Go to Definition goes nowhere", Spec: "feature.definition",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleDefinition(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleDefinition_Procedure"},
	{Task: "follow", What: "A DoProc of the same file does not go to its procedure", Spec: "feature.definition",
		File: "internal/providers/definition.go", Func: "func findDoProcDefinition(", Return: "nil",
		Pkg: providers, Test: "TestFindDefinition_DoProc"},
	{Task: "follow", What: "A call by Category.Script.Procedure goes nowhere", Spec: "feature.cross_file_resolution",
		File: "internal/server/workspace_index.go", Func: "func (wi *WorkspaceIndex) ResolveDispatchTarget(", Return: "nil",
		Pkg: server, Test: "TestHandleDefinition_CrossFileDispatch"},
	{Task: "follow", What: "Folder.Script does not find a script outside the canonical layout", Spec: "feature.cross_file_resolution", ID: "A26",
		File: "internal/server/workspace_index.go", Func: "func (wi *WorkspaceIndex) folderScriptLocked(", Return: "nil",
		Pkg: server, Test: "TestParentFolderTarget_DefinitionAndCallGraph"},
	{Task: "follow", What: "Two scripts of one name in like-named folders are guessed between", Spec: "feature.cross_file_resolution", ID: "A27",
		File: "internal/server/workspace_index.go", Find: "\t\tif found != nil {\n\t\t\treturn nil\n\t\t}\n\t\tfound = fs", Replace: "\t\tfound = fs",
		Pkg: server, Test: "TestResolveDispatch_ParentFolder_SeveralMatchesYieldNothing"},
	{Task: "follow", What: "An :INCLUDE path goes nowhere", Spec: "feature.cross_file_resolution", ID: "A11",
		File: "internal/server/workspace_index.go", Func: "func (wi *WorkspaceIndex) ResolveIncludeTarget(", Return: "nil",
		Pkg: server, Test: "TestResolveInclude_BareAndDotted"},
	{Task: "follow", What: "A RunDS name goes nowhere", Spec: "feature.cross_file_resolution", ID: "A15",
		File: "internal/server/workspace_index.go", Func: "func (wi *WorkspaceIndex) ResolveDataSourceTarget(", Return: "nil",
		Pkg: server, Test: "TestHandleDefinition_RunDSTarget"},
	{Task: "follow", What: "Find All References finds nothing", Spec: "feature.references",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleReferences(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleReferences_Variable"},
	{Task: "follow", What: "References leave out the callers in other files", Spec: "feature.references", ID: "A10",
		File: "internal/server/references_crossfile.go", Func: "func (s *SSLServer) dispatchSiteReferences(", Return: "nil",
		Pkg: server, Test: "TestHandleReferences_CrossFileFromDeclaration"},
	{Task: "follow", What: "The call graph is empty", Spec: "feature.call_graph",
		File: "internal/server/call_graph.go", Func: "func (g *callGraph) addCalls(", Return: "",
		Pkg: server, Test: "TestCallGraphEdges"},
	{Task: "follow", What: "A call to a missing script lands in an unrelated script", Spec: "feature.cross_file_resolution", ID: "A7",
		File: "internal/server/workspace_index.go", Find: "\t// found the named script.\n\tif !scriptMatched {", Replace: "\t// found the named script.\n\tif true {",
		Pkg: server, Test: "TestResolveDispatch_FoundScriptLackingProc_NoFallback"},

	// --- rename ---
	{Task: "rename", What: "Rename does nothing", Spec: "feature.rename",
		File: "internal/server/handler.go", Func: "func (s *SSLServer) handleRename(", Return: "nil, nil",
		Pkg: server, Test: "TestHandleRename_NilIndexSingleFile"},
	{Task: "rename", What: "Renaming a procedure leaves its callers in other files", Spec: "feature.rename",
		File: "internal/server/rename_crossfile.go", Func: "func (s *SSLServer) crossFileRename(", Return: "nil",
		Pkg: server, Test: "TestHandleRename_CrossFileWorkspaceEdit"},
	{Task: "rename", What: "Renaming a local also renames the same name in other procedures", Spec: "feature.rename",
		File: "internal/providers/definition.go", Find: "\t\tif set.scope != nil && (at < set.scope.StartLine || at > set.scope.EndLine) {\n\t\t\tcontinue\n\t\t}\n", Replace: "",
		Pkg: providers, Test: "TestRename_ScopedVariable"},
	{Task: "rename", What: "Renaming a variable also rewrites a member or procedure of the same name", Spec: "feature.rename",
		File: "internal/providers/definition.go", Find: "\t\tif o.lower != word || o.binding != 0 || !rolesReferToSameSymbol(cursorRole, o.role) {", Replace: "\t\tif o.lower != word || o.binding != 0 {",
		Pkg: providers, Test: "TestRenameIgnoresOtherSymbolsOfTheSameName"},
	{Task: "rename", What: "Rename to a name already in use merges the two", Spec: "feature.rename",
		File: "internal/providers/rename.go", Find: "\tif len(refs.matches) == 0 || refs.conflictsWith(newName) {", Replace: "\tif len(refs.matches) == 0 {",
		Pkg: providers, Test: "TestRename_NameInUse/another_local"},
	{Task: "rename", What: "Rename accepts a keyword or a built-in function", Spec: "feature.rename",
		File: "internal/providers/rename.go", Func: "func isRenameableSymbol(", Return: "true",
		Pkg: providers, Test: "TestIsRenameableSymbol_BuiltinFunctions"},
	{Task: "rename", What: "Rename accepts a new name that is not a name", Spec: "feature.rename",
		File: "internal/providers/rename.go", Func: "func isValidIdentifier(", Return: "true",
		Pkg: providers, Test: "TestIsValidIdentifier_Invalid"},
	{Task: "rename", What: "A call that could mean two procedures is rewritten all the same", Spec: "feature.rename",
		File: "internal/server/cross_file.go", Func: "func (r liveResolver) siteUnambiguousForWrite(", Return: "true",
		Pkg: server, Test: "TestHandleRename_AmbiguousSiteSkipped"},

	// --- stay-current ---
	{Task: "stay-current", What: "A jump into a file with unsaved changes lands on the old line", Spec: "feature.cross_file_resolution", ID: "A12",
		File: "internal/server/cross_file.go", Func: "func (r liveResolver) overlayResolutions(", Return: "resolutions",
		Pkg: server, Test: "TestLiveResolver_OpenDocumentOverlay"},
	{Task: "stay-current", What: "A procedure added without saving is not found from other files", Spec: "feature.cross_file_resolution", ID: "A25",
		File: "internal/server/workspace_index.go", Func: "func (wi *WorkspaceIndex) SyncLiveProcedures(", Return: "",
		Pkg: server, Test: "TestRename_AgainBeforeAndAfterSave"},
	{Task: "stay-current", What: "A saved file keeps its old procedures in the index", Spec: "feature.cross_file_resolution",
		File: "internal/server/server.go", Func: "func (s *SSLServer) handleDidSave(", Return: "nil",
		Pkg: server, Test: "TestDidSave_ReindexesOpenDocument"},
	{Task: "stay-current", What: "A file deleted outside the editor is still found", Spec: "feature.cross_file_resolution", ID: "A22",
		File: "internal/server/workspace_index.go", Func: "func (wi *WorkspaceIndex) RemoveFile(", Return: "",
		Pkg: server, Test: "TestHandleDidChangeWatchedFiles_CreateChangeDelete"},
	{Task: "stay-current", What: "Files added or changed outside the editor are not seen", Spec: "feature.cross_file_resolution", ID: "A22",
		File: "internal/server/server.go", Func: "func (s *SSLServer) handleDidChangeWatchedFiles(", Return: "nil",
		Pkg: server, Test: "TestHandleDidChangeWatchedFiles_CreateChangeDelete"},
	{Task: "stay-current", What: "Problems of other open files do not follow a change", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/workspace_refresh.go", Func: "func (s *SSLServer) scheduleRefresh(", Return: "",
		Pkg: server, Test: "TestDiagnostics_FollowTheWorkspace"},

	// --- class ---
	{Task: "class", What: "A class name in CreateUdObject or :INHERIT goes nowhere", Spec: "feature.cross_file_resolution", ID: "A24",
		File: "internal/server/workspace_index.go", Func: "func (wi *WorkspaceIndex) ResolveClassTarget(", Return: "nil",
		Pkg: server, Test: "TestResolveClassTarget_ClassFilesOnly"},
	{Task: "class", What: "The call graph shows no method calls", Spec: "feature.call_graph", ID: "A15",
		File: "internal/server/call_graph.go", Func: "func (g *callGraph) methods(", Return: "nil",
		Pkg: server, Test: "TestCallGraphMethodEdges"},
	{Task: "class", What: "ExecFunction on a class file is not reported", Spec: "diag.execfunction_class_target",
		File: "internal/server/workspace_index.go", Func: "func (wi *WorkspaceIndex) DispatchResolvesToClassOnly(", Return: "false",
		Pkg: server, Test: "TestValidateDocument_ExecFunctionClassTargetPublished"},

	// --- data-source ---
	{Task: "data-source", What: "A SQL data source is checked as if it were SSL", Spec: "feature.diagnostics_pipeline",
		File: "internal/providers/sql_mode.go", Func: "func IsSQLModeDataSource(", Return: "false",
		Pkg: cli, Test: "TestScenarios/datasources/classification/bare_expression_reads_as_sql"},

	// --- cli ---
	{Task: "cli", What: "--validate exits 0 for a file with errors", Spec: "feature.cli_contract",
		File: "cmd/starlims-lsp/validate.go", Find: "\t\tresult := validateFilePath(filePath, parsed.flags)\n\t\tresults = append(results, result)\n\t\tif !result.Valid {\n\t\t\thasErrors = true", Replace: "\t\tresult := validateFilePath(filePath, parsed.flags)\n\t\tresults = append(results, result)\n\t\tif !result.Valid {\n\t\t\thasErrors = false",
		Pkg: cli, Test: "TestCLIContract_ExitCodes"},
	{Task: "cli", What: "--strict adds no checks", Spec: "feature.cli_contract",
		File: "cmd/starlims-lsp/validate.go", Find: "\topts.CheckUndeclaredVars = flags.strict\n\topts.CheckUnusedVars = flags.strict\n\topts.CheckSQLParams = flags.strict", Replace: "\t_ = flags.strict",
		Pkg: cli, Test: "TestCLIContract_FlagPositionAndComposition"},
	{Task: "cli", What: "--format --check passes a file that is not formatted", Spec: "feature.cli_contract",
		File: "cmd/starlims-lsp/format.go", Find: "\t\t\t\tneedsFormat = append(needsFormat, filePath)", Replace: "\t\t\t\t_ = filePath",
		Pkg: cli, Test: "TestCLIContract_Format"},
	{Task: "cli", What: "--format --write leaves the file as it was", Spec: "feature.cli_contract",
		File: "cmd/starlims-lsp/format.go", Find: "\t\t\t\tif err := replaceFile(filePath, []byte(formatted)); err != nil {", Replace: "\t\t\t\tif err := error(nil); err != nil {",
		Pkg: cli, Test: "TestFormatWriteKeepsModeAndLink"},

	// --- settings ---
	{Task: "settings", What: "A setting changed while the editor is open has no effect", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/server.go", Func: "func (s *SSLServer) handleDidChangeConfiguration(", Return: "nil",
		Pkg: server, Test: "TestHandleDidChangeConfiguration_RevalidatesDocuments"},
	{Task: "settings", What: "Settings are ignored altogether", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/server.go", Func: "func (s *SSLServer) applySettings(", Return: "",
		Pkg: server, Test: "TestApplySettings_FullSettings"},

	{Task: "rename", What: "Renaming a class field changes its declaration and none of its uses", Spec: "feature.rename", ID: "A34",
		File: "internal/providers/rename.go", Func: "func classFieldAt(", Return: "false",
		Pkg: providers, Test: "TestRename_ClassFieldIsRefused"},

	// --- the same tasks, broken less plainly ---
	{Task: "follow", What: "A call written in another letter case goes nowhere", Spec: "feature.cross_file_resolution", ID: "A8",
		File: "internal/server/workspace_index.go", Find: "\t\tcategory := strings.ToLower(strings.Join(parts[:len(parts)-2], \".\"))\n\t\tscript := strings.ToLower(parts[len(parts)-2])\n\t\tprocName := parts[len(parts)-1]", Replace: "\t\tcategory := strings.Join(parts[:len(parts)-2], \".\")\n\t\tscript := parts[len(parts)-2]\n\t\tprocName := parts[len(parts)-1]",
		Pkg: server, Test: "TestResolveDispatch_CaseInsensitive_PathNotOnlyProcedure"},
	{Task: "follow", What: "A jump to a script's entry lands one line below its :PARAMETERS", Spec: "feature.cross_file_resolution", ID: "A4",
		File: "internal/server/workspace_index.go", Find: "\t\tline = fs.EntryParamsLine - 1\n", Replace: "\t\tline = fs.EntryParamsLine\n",
		Pkg: server, Test: "TestHandleDefinition_RunDSTarget"},
	{Task: "follow", What: "A jump to a procedure in another file lands one line below it", Spec: "feature.cross_file_resolution", ID: "A5",
		File: "internal/server/workspace_index.go", Find: "\t\t\t\tLine:     proc.StartLine - 1,\n", Replace: "\t\t\t\tLine:     proc.StartLine,\n",
		Pkg: server, Test: "TestHandleDefinition_CrossFileDispatch"},
	{Task: "follow", What: "Of two candidates the one outside the canonical layout comes first", Spec: "feature.cross_file_resolution", ID: "A9",
		File: "internal/server/workspace_index.go", Find: "\t\tif res[i].Anchored != res[j].Anchored {\n\t\t\treturn res[i].Anchored", Replace: "\t\tif res[i].Anchored != res[j].Anchored {\n\t\t\treturn !res[i].Anchored",
		Pkg: server, Test: "TestResolveDispatch_Ambiguous_AnchoredFirst"},
	{Task: "follow", What: "A procedure name found in two scripts is guessed between", Spec: "feature.cross_file_resolution", ID: "A10",
		File: "internal/server/workspace_index.go", Find: "uris := wi.byProcName[strings.ToLower(procName)]; len(uris) == 1 {", Replace: "uris := wi.byProcName[strings.ToLower(procName)]; len(uris) >= 1 {",
		Pkg: server, Test: "TestResolveDispatch_UniqueProcFallback"},
	{Task: "follow", What: "References without the declaration still list it", Spec: "feature.references",
		File: "internal/providers/definition.go", Find: "\tif includeDeclaration {\n\t\treturn locations\n\t}\n\tif len(matches) > 0 && matches[0].binding != 0 {", Replace: "\tif true {\n\t\treturn locations\n\t}\n\tif len(matches) > 0 && matches[0].binding != 0 {",
		Pkg: providers, Test: "TestFindReferences_ExcludeDeclaration_Declare"},
	{Task: "follow", What: "A call with two candidates is not marked ambiguous in the call graph", Spec: "feature.call_graph", ID: "A11",
		File: "internal/server/call_graph.go", Find: "\t\ttargets := g.resolve(f, site)\n\t\tif len(targets) == 0 {\n\t\t\tedge.To = g.unresolved(f, site)\n\t\t\tg.edges = append(g.edges, edge)\n\t\t\tcontinue\n\t\t}\n\t\tfor _, to := range targets {\n\t\t\te := edge\n\t\t\te.To, e.Resolved, e.Ambiguous = to, true, len(targets) > 1", Replace: "\t\ttargets := g.resolve(f, site)\n\t\tif len(targets) == 0 {\n\t\t\tedge.To = g.unresolved(f, site)\n\t\t\tg.edges = append(g.edges, edge)\n\t\t\tcontinue\n\t\t}\n\t\tfor _, to := range targets {\n\t\t\te := edge\n\t\t\te.To, e.Resolved, e.Ambiguous = to, true, false",
		Pkg: server, Test: "TestCallGraphAmbiguousTarget"},
	{Task: "write", What: "Completion in a call string offers another script's private procedures", Spec: "feature.completion",
		File: "internal/server/cross_file.go", Find: "\t\t\tif proc.IsPrivate {\n\t\t\t\tcontinue\n\t\t\t}\n\t\t\tctx.TargetProcs", Replace: "\t\t\tctx.TargetProcs",
		Pkg: server, Test: "TestDispatchCompletion_LevelTwo_ProceduresExcludePrivate"},
	{Task: "write", What: "Completion pops up inside a comment or a string", Spec: "feature.completion",
		File: "internal/server/handler.go", Find: "\tif lexer.IsInsideStringOrComment(cache.Tokens, line, column) {\n\t\t// Exception: inside a DoProc", Replace: "\tif false && lexer.IsInsideStringOrComment(cache.Tokens, line, column) {\n\t\t// Exception: inside a DoProc",
		Pkg: server, Test: "TestHandleCompletion_InComment_NoProcedureNames"},
	{Task: "write", What: "Inlay hints ignore the least number of parameters set", Spec: "feature.inlay_hints",
		File: "internal/providers/inlayhints.go", Find: "\tif len(names) < opts.MinParameterCount {", Replace: "\tif false {",
		Pkg: providers, Test: "TestGetInlayHints_NestedCalls"},
	{Task: "problems", What: "A suppression comment hides the line it is on and not the next", Spec: "feature.diagnostics_pipeline",
		File: "internal/providers/diagnostics.go", Find: "\t\t\t\taddLineRule(t.Line+extraLines, s)\n\t\t\t}\n\t\t\tcontinue\n\t\t}\n\t\tif idx := strings.Index(body, \"@ssl-disable\"); idx >= 0 {", Replace: "\t\t\t\taddLineRule(t.Line+extraLines-1, s)\n\t\t\t}\n\t\t\tcontinue\n\t\t}\n\t\tif idx := strings.Index(body, \"@ssl-disable\"); idx >= 0 {",
		Pkg: providers, Test: "TestCodeActions_SuppressionInsertMergeAndNoDuplicate"},
	{Task: "problems", What: "Advisory findings are shown though nobody asked for them", Spec: "feature.diagnostics_pipeline",
		File: "internal/providers/diagnostics.go", Func: "func applyInfoGate(", Return: "diagnostics",
		Pkg: providers, Test: "TestGetDiagnostics_InfoTierOptIn"},
	{Task: "problems", What: "With more problems than the limit, errors are dropped before warnings", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/server.go", Find: "\tif limit > 0 && len(diags) > limit {\n\t\tdiags = diags[:limit]", Replace: "\tif limit > 0 && len(diags) > limit {\n\t\tdiags = diags[len(diags)-limit:]",
		Pkg: server, Test: "TestCapDiagnostics"},
	{Task: "problems", What: "A closed file keeps its problems in the list", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/server.go", Find: "\tcontext.Notify(protocol.ServerTextDocumentPublishDiagnostics, protocol.PublishDiagnosticsParams{\n\t\tURI:         uri,\n\t\tDiagnostics: []protocol.Diagnostic{},\n\t})\n", Replace: "",
		Pkg: server, Test: "TestDidClose_ClearsDiagnostics"},
	{Task: "problems", What: "A name in an unread :INCLUDE is reported as undeclared", Spec: "feature.cross_file_resolution", ID: "A23",
		File: "internal/server/cross_file.go", Find: "\t\t\tif len(resolved) == 0 {\n\t\t\t\tcomplete = false\n\t\t\t}", Replace: "\t\t\tif len(resolved) == 0 {\n\t\t\t\tcomplete = true\n\t\t\t}",
		Pkg: server, Test: "TestIncludeClosure_CompletenessGatesUndeclared"},
	{Task: "problems", What: "After an emoji on the line, a problem is marked one character early", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/positions.go", Find: "\t\tif r >= 0x10000 {\n\t\t\tunits += 2\n\t\t} else {\n\t\t\tunits++\n\t\t}\n\t\trunes++\n\t}\n\treturn units + column - runes", Replace: "\t\tif r > 0x10FFFF {\n\t\t\tunits += 2\n\t\t} else {\n\t\t\tunits++\n\t\t}\n\t\trunes++\n\t}\n\treturn units + column - runes",
		Pkg: server, Test: "TestPublishDiagnostics_RangeAfterAstralCharacter"},
	{Task: "problems", What: "Typing after an emoji on the line lands one character late in the server's copy", Spec: "feature.diagnostics_pipeline",
		File: "internal/server/server.go", Find: "\t\tif r == '\\n' || units >= character || strings.HasPrefix(content[offset+i:], \"\\r\\n\") {\n\t\t\treturn offset + i\n\t\t}\n\t\tif r >= 0x10000 {\n\t\t\tunits += 2\n\t\t} else {\n\t\t\tunits++\n\t\t}", Replace: "\t\tif r == '\\n' || units >= character || strings.HasPrefix(content[offset+i:], \"\\r\\n\") {\n\t\t\treturn offset + i\n\t\t}\n\t\tunits++",
		Pkg: server, Test: "TestApplyChange/after_astral_character"},
	{Task: "format", What: "Formatting a file that ends in an open string adds to it on every pass", Spec: "feature.formatting",
		File: "internal/providers/formatting.go", Find: "\tif hasUnterminatedString(tokens) {\n\t\treturn nil\n\t}\n\n\tformatted, ok := formatToFixedPoint(tokens, opts)\n\tif !ok {\n\t\treturn nil\n\t}\n\n\t// Return a single edit", Replace: "\tformatted, ok := formatToFixedPoint(tokens, opts)\n\tif !ok {\n\t\treturn nil\n\t}\n\n\t// Return a single edit",
		Pkg: cli, Test: "TestScenarios/diagnostics/structure/tokens/unterminated_bracket_sql"},
	{Task: "open", What: "A procedure of an open file is listed twice in workspace symbols", Spec: "feature.workspace_symbols",
		File: "internal/server/workspace_index.go", Find: "\t\tif _, open := openURIs[uri]; open {\n\t\t\tcontinue\n\t\t}\n\n\t\tfor _, proc := range fs.Procedures {", Replace: "\t\tfor _, proc := range fs.Procedures {",
		Pkg: server, Test: "TestEscapedURI_WorkspaceSymbolsListOpenFileOnce"},
	{Task: "stay-current", What: "A file opened under another spelling of its address is two files to the server", Spec: "feature.cross_file_resolution", ID: "A21",
		File: "internal/server/uri.go", Func: "func canonicalURI(", Return: "uri",
		Pkg: server, Test: "TestOtherSpelling_IsTheSameFile"},
	{Task: "rename", What: "Renaming a method also rewrites calls in other files that it cannot all see", Spec: "feature.rename",
		File: "internal/server/rename_crossfile.go", Find: "\tif s.isClassFile(defURI) {\n\t\treturn nil\n\t}\n\n\tcontent, procs, vars, ok := s.definitionFileSymbols(defURI)", Replace: "\tcontent, procs, vars, ok := s.definitionFileSymbols(defURI)",
		Pkg: server, Test: "TestHandleRename_ClassFileGate"},
	{Task: "settings", What: "A rule set to hint is shown as an error", Spec: "feature.diagnostics_pipeline",
		File: "internal/providers/diagnostics.go", Find: "\t\tcase \"hint\":\n\t\t\td.Severity = SeverityHint", Replace: "\t\tcase \"hint\":\n\t\t\td.Severity = SeverityError",
		Pkg: providers, Test: "TestRuleOverrides_CaseInsensitiveKeysAndHint"},

	// --- the P2 of the round of 2026-12-17 ---
	{Task: "format", What: "A comment keeps its CR LF line breaks, so a formatted file has both kinds", Spec: "feature.formatting", ID: "A10",
		File: "internal/providers/formatting.go", Find: "\ttext = lfLineEndings(text)\n\tlex := lexer.NewLexer(text)\n", Replace: "\tlex := lexer.NewLexer(text)\n",
		Pkg: providers, Test: "TestFormatDocument_CRLFInsideCommentAndString"},
	{Task: "format", What: "Formatting changes the line breaks inside a string, which are part of its value", Spec: "feature.formatting", ID: "A10",
		File: "internal/providers/formatting.go", Find: "\t\tcase lexer.TokenString, lexer.TokenRegionBody:\n\t\t\tfor i := t.Offset;", Replace: "\t\tcase lexer.TokenRegionBody:\n\t\t\tfor i := t.Offset;",
		Pkg: providers, Test: "TestFormatDocument_CRLFInsideCommentAndString"},
	{Task: "format", What: "Format Selection on whole lines also formats the line after them", Spec: "feature.formatting", ID: "A18",
		File: "internal/server/handler.go", Find: "\tif r.End.Character == 0 && r.End.Line > r.Start.Line {\n\t\treturn int(r.End.Line) - 1\n\t}\n", Replace: "",
		Pkg: server, Test: "TestHandleRangeFormatting_WholeLinesStopBeforeTheCursorLine"},
	{Task: "class", What: "Completion after Me:Coun forgets the colon: no member is offered", Spec: "feature.completion", ID: "A21",
		File: "internal/server/handler.go", Find: "\tif colon := memberNameColon(cache.Tokens, idx, line, column, false); colon >= 0 {\n\t\tidx = colon\n\t}\n", Replace: "",
		Pkg: server, Test: "TestHandleCompletion_TypedMemberNameKeepsTheMemberList"},
	{Task: "write", What: "A member name typed after an unknown receiver is offered functions and Me:Method()", Spec: "feature.completion", ID: "A21",
		File: "internal/server/handler.go", Find: "\tif typingMemberName(cache.Tokens, line, column) {\n\t\treturn []protocol.CompletionItem{}, nil\n\t}\n", Replace: "",
		Pkg: server, Test: "TestHandleCompletion_TypedMemberNameKeepsTheMemberList"},
	{Task: "fix", What: "The Suppress fix puts its comment between /*@private; and the procedure, which makes it public", Spec: "feature.code_actions", ID: "A14",
		File: "internal/providers/code_actions.go", Find: "attach == parser.AnnotationAttached {\n\t\t\treturn fileForm()", Replace: "attach == parser.AnnotationNoProcedure {\n\t\t\treturn fileForm()",
		Pkg: providers, Test: "TestCodeActions_SuppressKeepsVisibilityAnnotationAttached"},
	{Task: "write", What: "Signature help counts the comma inside a subscript as an argument", Spec: "feature.signature_help", ID: "A12",
		File: "internal/providers/signaturehelp.go", Find: "\t\t\t\tif parenDepth == 0 && braceDepth == 0 && bracketDepth == 0 {\n\t\t\t\t\tcommaCount++", Replace: "\t\t\t\tif parenDepth == 0 && braceDepth == 0 {\n\t\t\t\t\tcommaCount++",
		Pkg: providers, Test: "TestGetSignatureHelp_SubscriptCommaIsNotAnArgument"},
	{Task: "problems", What: "A missing ; after :DECLARE reports the next statement as a second declaration", Spec: "diag.unexpected_token",
		File: "internal/providers/unexpected_token.go", Find: "\t\tif ends(sep) || tokens[sep].Text != \",\" {\n\t\t\treturn sep\n\t\t}\n", Replace: "\t\tif ends(sep) {\n\t\t\treturn sep\n\t\t}\n",
		Pkg: providers, Test: "TestDeclarationListMissingSemicolon_OneFinding"},
	{Task: "data-source", What: "A SQL data source with a comment or a directive above :PARAMETERS shows \"No parameters\"", Spec: "feature.cross_file_resolution", ID: "A29",
		File: "internal/server/workspace_index.go", Find: "\tif isDataSourceURI(uri) {\n\t\tif names, line, sqlMode := providers.DataSourceEntryParameters(content); sqlMode {\n\t\t\treturn names, line\n\t\t}\n\t}\n", Replace: "",
		Pkg: server, Test: "TestDataSourceParameters_BelowHeaderAndDirectives"},
	{Task: "cli", What: "A byte-order mark makes --validate call a correct data source invalid", Spec: "feature.cli_contract", ID: "A20",
		File: "internal/providers/diagnostics.go", Find: "\ttext = strings.TrimPrefix(text, byteOrderMark)\n", Replace: "",
		Pkg: cli, Test: "TestByteOrderMarkChangesNoAnswer"},
	{Task: "cli", What: "--format puts two blank lines after a byte-order mark, so --check fails a formatted file", Spec: "feature.cli_contract", ID: "A20",
		File: "internal/providers/formatting.go", Find: "\tif rest, marked := strings.CutPrefix(text, byteOrderMark); marked {\n", Replace: "\tif rest, marked := strings.CutPrefix(text, byteOrderMark); marked && len(opts.IndentStyle) > 99 {\n",
		Pkg: cli, Test: "TestByteOrderMarkChangesNoAnswer"},
	{Task: "stay-current", What: "The call graph draws a call to a procedure the unsaved text no longer has", Spec: "feature.call_graph", ID: "A21",
		File: "internal/server/call_graph.go", Find: "\tresolutions = (liveResolver{g.s}).overlayResolutions(resolutions)\n", Replace: "",
		Pkg: server, Test: "TestCallGraphFollowsUnsavedProcedureNames"},
	{Task: "stay-current", What: "The call graph draws a call to a procedure typed and not saved as going nowhere", Spec: "feature.call_graph", ID: "A21",
		File: "internal/server/call_graph.go", Find: "\ts.syncLiveProcedures()\n\tg := &callGraph{", Replace: "\tg := &callGraph{",
		Pkg: server, Test: "TestCallGraphFollowsUnsavedProcedureNames"},
	{Task: "format", What: "A SQL string laid out again keeps CR LF at its comments", Spec: "feature.formatting", ID: "A10",
		File: "internal/providers/sql_formatter.go", Find: "\t\t\tnonWSTokens[i].Text = strings.TrimSuffix(strings.ReplaceAll(t.Text, \"\\r\\n\", \"\\n\"), \"\\r\")\n", Replace: "\t\t\tnonWSTokens[i].Text = t.Text\n",
		Pkg: providers, Test: "TestFormatDocument_CRLFInsideCommentAndString"},
	{Task: "fix", What: "In a class file, where /*@private; has no effect, Suppress is offered for the whole file only", Spec: "feature.code_actions", ID: "A14",
		File: "internal/providers/code_actions.go", Find: "t.Line != line || hasClassDeclaration(tokens) {\n", Replace: "t.Line != line {\n",
		Pkg: providers, Test: "TestCodeActions_SuppressKeepsVisibilityAnnotationAttached"},
	{Task: "class", What: "A member name typed a space or a line away from its receiver gets the general list", Spec: "feature.completion", ID: "A21",
		File: "internal/server/handler.go", Find: "\tif !attached {\n\t\tat = indexOfPriorSignificantToken(tokens, idx-1)\n\t}\n", Replace: "",
		Pkg: server, Test: "TestHandleCompletion_TypedMemberNameKeepsTheMemberList"},
	{Task: "write", What: "A member name typed after a string or a constructor is offered functions and Me:Method()", Spec: "feature.completion", ID: "A21",
		File: "internal/server/handler.go", Find: "\t\treturn receiver.Type == lexer.TokenString ||\n", Replace: "\t\treturn receiver.Type == lexer.TokenEOF ||\n",
		Pkg: server, Test: "TestHandleCompletion_TypedMemberNameKeepsTheMemberList"},
	{Task: "data-source", What: "Hover on a RunDS target names the saved file's parameters, not the open buffer's", Spec: "feature.cross_file_resolution", ID: "A29",
		File: "internal/server/cross_file.go", Find: "\tif _, open := r.s.documents.OpenURIs()[fs.URI]; !open {\n\t\treturn fs.EntryParameters\n\t}\n", Replace: "\tif _, open := r.s.documents.OpenURIs()[fs.URI]; !open || len(fs.URI) > 0 {\n\t\treturn fs.EntryParameters\n\t}\n",
		Pkg: server, Test: "TestDataSourceParameters_BelowHeaderAndDirectives"},

	// --- structure ---
	{Task: "structure", What: "ssl/syntaxTree answers nothing", Spec: "feature.syntax_tree",
		File: "internal/server/syntax_tree.go", Func: "func (s *SSLServer) handleSyntaxTree(", Return: "nil, nil",
		Pkg: server, Test: "TestSyntaxTreeRequest"},
	{Task: "structure", What: "ssl/lexicalTokens answers nothing", Spec: "feature.lexical_tokens",
		File: "internal/server/lexical_tokens.go", Func: "func (s *SSLServer) handleLexicalTokens(", Return: "nil, nil",
		Pkg: server, Test: "TestLexicalTokensRequest"},
}
