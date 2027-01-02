// Package providers implements LSP feature providers for SSL.
package providers

import (
	"fmt"
	"math"
	"os"
	"regexp"
	"runtime/debug"
	"slices"
	"sort"
	"strconv"
	"strings"
	"unicode"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// DiagnosticSeverity represents the severity of a diagnostic.
type DiagnosticSeverity int

const (
	SeverityError   DiagnosticSeverity = 1
	SeverityWarning DiagnosticSeverity = 2
	SeverityInfo    DiagnosticSeverity = 3
	SeverityHint    DiagnosticSeverity = 4
)

// Range represents a range in a text document.
type Range struct {
	Start Position
	End   Position
}

// Position represents a position in a text document.
type Position struct {
	Line      int
	Character int
}

// Diagnostic represents a diagnostic message.
//
// Code is a stable, machine-readable identifier for the rule that produced
// this diagnostic. Clients use it to wire quick-fix code actions, suppression
// comments, and per-rule severity overrides. Where the schema in
// ssl-style-guide.schema.yaml defines a `lints` rule slug, Code uses that
// slug verbatim (snake_case). Otherwise, Code is derived from the producing
// check function. See diagnostic_codes.go for the canonical list.
type Diagnostic struct {
	Range    Range
	Severity DiagnosticSeverity
	Message  string
	Source   string
	Code     string
}

// DiagnosticOptions configures diagnostic checking.
type DiagnosticOptions struct {
	CheckUndeclaredVars bool
	// CheckUndeclaredAssignments gates diag.undeclared_assignment. It is
	// apart from CheckUndeclaredVars, and in --assignments, not --strict:
	// code that declares nothing gets one finding for every variable.
	CheckUndeclaredAssignments bool
	CheckUnusedVars            bool
	// CheckVariablesNeverSet gates diag.variable_never_set; it is in
	// --assignments, not --strict.
	CheckVariablesNeverSet bool
	CheckSQLParams         bool
	CheckHungarianNotation bool
	// CheckHungarianTypes gates diag.hungarian_type_mismatch, separately
	// from CheckHungarianNotation (issue #184 follow-up). The two rules
	// are independent findings that happened to share one switch: the
	// notation check enforces a house convention, and reports every name
	// a codebase that opted out of it ever declared; the type cross-check
	// reports a contradiction — a prefix promising one type over an
	// expression producing another — and only ever looks at names that
	// carry a prefix in the first place. A consumer wanting the
	// correctness signal without the convention audit enables this alone.
	CheckHungarianTypes bool
	HungarianPrefixes   []string
	GlobalVariables     []string
	MaxBlockDepth       int
	// MaxProcedureCodeLines, MaxScriptCodeLines, and MaxScriptProcedures
	// are the size review triggers (diag.procedure_length_review,
	// diag.script_size_review, issue #344). Code lines exclude blank and
	// comment-only lines; 0 disables each threshold.
	MaxProcedureCodeLines int
	MaxScriptCodeLines    int
	MaxScriptProcedures   int
	// MaxScriptBytes is the size ceiling (diag.script_size_ceiling, issue
	// #358): a file over this many bytes, line endings included, is past
	// the limit. 0 disables it.
	MaxScriptBytes   int
	IsDataSourceFile bool
	// IsUnitTestFile marks the file as a script of unit tests
	// (IsUnitTestScript). MaxScriptProcedures does not apply to it
	// (diag.script_size_review, issue #425).
	IsUnitTestFile bool
	// IsEndpointFile marks the file as an SSL endpoint script. When true,
	// `Request` and `Response` are treated as pre-injected runtime
	// ambients (not declared, not flagged as undeclared, not assignable).
	IsEndpointFile bool

	// IncludeInfoDiagnostics enables the info severity tier (issue #208
	// discussion): info diagnostics are advisory detail — style
	// observations and idiom notes aimed at assistant/LLM consumers and
	// teams that want the full picture — and are dropped by default so
	// the everyday surface stays errors/warnings/hints. A rule explicitly
	// configured in RuleOverrides always shows regardless of this gate.
	IncludeInfoDiagnostics bool

	// IncludeDeclaredVariables carries variable names declared by the
	// file's resolved :INCLUDE targets (full-splice semantics, supplied by
	// the server's workspace closure — spec
	// feature.cross_file_resolution/A18-A19). They count as declared for
	// undeclared_variable and invalid_sql_param.
	IncludeDeclaredVariables []string

	// IncludesResolved reports that the caller read every :INCLUDE target
	// in the file's include closure (the server sets it from its workspace
	// index). When a file has an :INCLUDE and this is false — always so in
	// workspace-less consumers like --validate — the declarations the
	// include splices in are unknown, so undeclared_variable stays silent
	// for that file (DECISIONS.md D10, issue #304).
	IncludesResolved bool

	// ClassFileDispatchTargets lists this document's dispatch target
	// strings that resolve through the workspace index to class files only
	// (diag.execfunction_class_target, issue #143). Matched
	// case-insensitively against ExecFunction targets. Empty/nil — as in
	// workspace-less consumers like --validate — disables the check.
	ClassFileDispatchTargets []string

	// IncludedProcedures holds the procedures of the scripts this one
	// brings in with :INCLUDE, by lower-case name, each with the script
	// that has it (diag.duplicate_procedure). Nil, as in workspace-less
	// consumers like --validate, checks the file alone.
	IncludedProcedures map[string]string

	// ReachedProcedures is what this document reaches through its
	// `:INCLUDE` and `:INHERIT` statements, read from the workspace
	// (diag.unknown_method, diag.unknown_procedure). nil, as in
	// workspace-less consumers like --validate, leaves unknown_method to
	// the classes that have neither.
	ReachedProcedures *ReachedProcedures

	// WorkspaceCalls is what the workspace says of this document's calls
	// (diag.unknown_procedure). Left empty, as by --validate, the rule
	// is silent: one file by itself does not show whether a call it
	// makes can be answered.
	WorkspaceCalls WorkspaceCalls

	// CheckUnknownScripts gates diag.unknown_script (issue #404), for a
	// workspace that holds the whole system. What it reports comes with
	// WorkspaceCalls, so without a workspace it is silent.
	CheckUnknownScripts bool

	// RuleOverrides maps a diagnostic Code (rule slug) to a severity override.
	// Recognized values: "off" (drop the diagnostic), "hint", "info",
	// "warn", "warning", "error". Keys and values are matched
	// case-insensitively; an entry with any other value is ignored as if
	// absent. Diagnostics whose Code is not in the map pass through
	// unchanged.
	RuleOverrides map[string]string

	// documentBytes is the size of the whole document when the pipeline
	// reads only part of it (a data source's SSL header); 0 means the
	// tokens hold the whole document.
	documentBytes int
	// sqlHeader marks a SQL data source's header, which is checked alone:
	// a second :PARAMETERS there is datasource_repeated_parameters'.
	sqlHeader bool
	// writtenHeader is that header as written: the tokens are read from
	// the header with its comments put in SSL form, positions kept.
	writtenHeader string
	// sqlFollows: SQL text follows that header.
	sqlFollows bool
}

// DefaultDiagnosticOptions returns default diagnostic options.
func DefaultDiagnosticOptions() DiagnosticOptions {
	return DiagnosticOptions{
		CheckUndeclaredVars:    false,
		CheckUnusedVars:        false,
		CheckSQLParams:         false,
		CheckHungarianNotation: false,
		CheckHungarianTypes:    false,
		HungarianPrefixes:      []string{"a", "b", "d", "fn", "n", "o", "s", "v"},
		MaxBlockDepth:          4,
		MaxProcedureCodeLines:  defaultMaxProcedureCodeLines,
		MaxScriptCodeLines:     defaultMaxScriptCodeLines,
		MaxScriptProcedures:    defaultMaxScriptProcedures,
		MaxScriptBytes:         defaultMaxScriptBytes,
	}
}

// concatDiagnostics joins diagnostic slices without the append-spread
// idiom, which mutates its first argument's backing array.
func concatDiagnostics(groups ...[]Diagnostic) []Diagnostic {
	var out []Diagnostic
	for _, g := range groups {
		out = append(out, g...)
	}
	return out
}

// stampSource names the server as every finding's source, once, where the
// findings leave the providers.
func stampSource(result *[]Diagnostic) {
	for i := range *result {
		(*result)[i].Source = "ssl-lsp"
	}
}

// GetDiagnostics returns all diagnostics for a document.
func GetDiagnostics(text string, opts DiagnosticOptions) (result []Diagnostic) {
	defer stampSource(&result)
	opts.RuleOverrides = normalizeRuleOverrides(opts.RuleOverrides)
	// collectDiagnostics contains its own panics; this covers the rest of
	// the text path — data-source SQL-mode classification and its SQL-body
	// checks, lexing, and parsing (issue #258).
	defer func() {
		if r := recover(); r != nil {
			result = applyRuleOverrides([]Diagnostic{internalErrorDiagnostic("GetDiagnostics", r)}, opts.RuleOverrides)
		}
	}()

	// A byte-order mark is an encoding marker and takes no column: the
	// lexer reads past it, and the data-source reading below works on
	// lines, where a mark before `:PARAMETERS` hid the header and had the
	// SQL under it checked as SSL (feature.diagnostics_pipeline A14). The
	// first is taken off, so a finding on its line keeps the column it has
	// in the file without it (feature.cli_contract A20); one that follows
	// it is blanked (blankLeadingMarks, A46). The server holds a no-break
	// space where its client keeps a mark, and never sends one here.
	text = strings.TrimPrefix(text, ByteOrderMark)

	// A data-source document whose content is plain SQL gets no SSL
	// diagnostics at all — every SSL check would false-flag SQL syntax
	// such as dot-qualified column names (feature.diagnostics_pipeline
	// A10-A12, issue #77). The server routes data-source documents through
	// this text path in validateDocument.
	// SQL-mode bodies carry no SSL tokens, so suppression comments cannot
	// apply there; rule overrides still must (the config surface may not
	// diverge between SSL and SQL-mode diagnostics), hence the explicit
	// applyRuleOverrides on both SQL-mode paths below.
	var sqlBodyDiagnostics []Diagnostic
	if opts.IsDataSourceFile {
		// The strict trio models SSL scoping, which a data source does
		// not follow: its `:PARAMETERS` carry inline `:=` defaults, its
		// builder directives take bare identifiers as *values*
		// (`:DSN := starlims;` — `starlims` is a DSN name, not a variable
		// read), and its SQL body names columns and keywords that are not
		// SSL identifiers at all. Left on, every data source reported its
		// own directive values and SQL keywords as undeclared. The
		// data-source dialect gets its own placeholder check
		// (checkDataSourceUndeclaredPlaceholders) instead (issue #249).
		opts.CheckUndeclaredVars = false
		opts.CheckUndeclaredAssignments = false
		opts.CheckUnusedVars = false
		opts.CheckVariablesNeverSet = false
		opts.CheckSQLParams = false

		// A data-source file is SQL by default and only stays in SSL mode
		// when its body carries a strong SSL marker (issue #153): a
		// non-directive colon keyword or a `:=` assignment, or the document
		// leads with an unterminated SSL comment. The directive /
		// :PARAMETERS header is split off first so its keywords and inline
		// `:=` defaults never read as SSL. Plain SQL (A10), a comment-only
		// stub (A16), and the hybrid header-then-SQL shapes all lack those
		// markers and route here; a real SSL data source (A11) has one and
		// falls through to the full SSL pipeline below.
		header, body := SplitDataSourceHeader(text)
		if IsSQLModeDataSourceSplit(text, header, body) {
			if strings.TrimSpace(header) != "" {
				// Hybrid shape: the directive / :PARAMETERS header keeps its
				// SSL and data-source checks; the SQL body gets only the
				// SQL-body checks — the statement-separator warning (issue
				// #154) and the undeclared @name placeholder check against
				// the header's :PARAMETERS names — offset past the header.
				// The header is a position-preserving prefix, so ranges line
				// up unchanged (issues #104, #148).
				offset := strings.Count(header, "\n")
				directives, ends := bodyDirectives(text, len(header))
				semicolons := slices.DeleteFunc(checkDataSourceSQLSemicolons(body, offset), func(d Diagnostic) bool { return ends[d.Range.Start] })
				sqlBodyDiagnostics = applyInfoGate(applyRuleOverrides(concatDiagnostics(
					semicolons,
					directives,
					checkDataSourceBodySQLContent(body, offset),
					checkDataSourceUndeclaredPlaceholders(body, dataSourceParameterNames(header), offset),
					checkDataSourceQuestionPlaceholders(body, offset),
					checkDataSourceColonPlaceholders(body, dataSourceParameterNames(header), offset),
					checkDataSourceRepeatedParameters(header),
					// The header region, unmasked. The split blanks its
					// comments and swallows a banner's trailing `;`, so
					// the SSL pipeline below never sees either.
					checkDataSourceHeaderSemicolons(text[:len(header)]),
					checkDataSourceHeaderStatementEnds(header),
				), opts.RuleOverrides), opts)
				// The size ceiling measures the whole file, not the header.
				opts.documentBytes = len(text)
				opts.sqlHeader = true
				opts.writtenHeader = text[:len(header)]
				opts.sqlFollows = strings.TrimSpace(body) != ""
				text = header
			} else {
				// Whole-document SQL body (or a comment-only stub): no SSL
				// diagnostics, only the SQL-body checks. With no header, no
				// @name placeholders are declared. The SQL under a banner
				// closed with `;` is read as if the banner were closed:
				// what is wrong there stays wrong once it is.
				sql := withoutUnclosedBanner(text)
				directives, ends := bodyDirectives(sql, 0)
				return applyInfoGate(applyRuleOverrides(concatDiagnostics(
					slices.DeleteFunc(checkDataSourceSQLSemicolons(sql, 0), func(d Diagnostic) bool { return ends[d.Range.Start] }),
					directives,
					checkDataSourceUnclosedComment(text),
					checkDataSourceBodySQLContent(sql, 0),
					checkDataSourceUndeclaredPlaceholders(sql, nil, 0),
					checkDataSourceQuestionPlaceholders(sql, 0),
					checkScriptSizeCeiling(len(text), firstTextLineWidth(text), opts.MaxScriptBytes),
				), opts.RuleOverrides), opts)
			}
		}
	}

	lex := lexer.NewLexer(text)
	tokens := lex.Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	diagnostics := append(collectDiagnostics(tokens, ast, p, opts), sqlBodyDiagnostics...)
	if opts.sqlHeader {
		// A value left in the SQL is SQL text, not an SSL expression: the
		// error says what fails, and no SSL rule speaks of its words.
		var left []Diagnostic
		for _, d := range diagnostics {
			if d.Code == CodeBuilderDirectiveLeftInSQL {
				left = append(left, d)
			}
		}
		diagnostics = slices.DeleteFunc(diagnostics, func(d Diagnostic) bool {
			return d.Code != CodeBuilderDirectiveLeftInSQL && slices.ContainsFunc(left, func(l Diagnostic) bool { return rangesOverlap(l.Range, d.Range) })
		})
		// So is a builder directive's value in the header, which the
		// builder takes out (the SSL runner: [[1]] for `:TABLENAME :=
		// dbo.T;`): only the data source's own rules, and what breaks the
		// statement, speak of it.
		values := directiveValues(tokens)
		diagnostics = slices.DeleteFunc(diagnostics, func(d Diagnostic) bool {
			return !keptOnDirectiveValue[d.Code] && slices.ContainsFunc(values, func(v Range) bool {
				return comparePositions(v.Start, d.Range.Start) <= 0 && comparePositions(d.Range.End, v.End) <= 0
			})
		})
		// The header's last statement is not the file's when SQL follows.
		for i, d := range diagnostics {
			if d.Code == CodeMissingSemicolon && opts.sqlFollows && d.Message == missingLastSemicolon {
				diagnostics[i].Message = "Missing ';' - the header's last statement is not ended before the SQL, and the data source builder does not read it"
			}
		}
		// A directive whose value is empty or goes on (`:TABLENAME :=`,
		// `T,`) and has no `;` takes the SQL below it as its value, where
		// no rule above looks; the builder sends it to the database (the
		// SSL runner: "near ":TABLENAME": syntax error").
		if !slices.ContainsFunc(diagnostics, func(d Diagnostic) bool { return d.Code == CodeMissingSemicolon }) {
			if at := openLastDirective(tokens); at >= 0 {
				diagnostics = append(diagnostics, applyInfoGate(applyRuleOverrides([]Diagnostic{{
					Severity: SeverityError,
					Range:    tokenToRange(tokens[at]),
					Message:  "Missing ';' - the header's last directive is not ended, and the data source builder does not read it as one",
					Code:     CodeMissingSemicolon,
				}}, opts.RuleOverrides), opts)...)
			}
		}
		// The split blanked the header's comments, so its suppression
		// comments are read from the header as written.
		diagnostics = applySuppressionComments(lexer.NewLexer(opts.writtenHeader).Tokenize(), diagnostics)
	}
	return diagnostics
}

// GetDiagnosticsFromTokens returns diagnostics using cached tokens/AST.
// Note: A parser instance is created even when AST is provided because
// ExtractVariables requires parser helper methods to traverse the AST.
// Parser creation is O(1) as it just stores a reference to the tokens.
func GetDiagnosticsFromTokens(tokens []lexer.Token, ast *parser.Node, opts DiagnosticOptions) (result []Diagnostic) {
	if len(tokens) == 0 {
		return nil
	}
	defer stampSource(&result)
	opts.RuleOverrides = normalizeRuleOverrides(opts.RuleOverrides)
	defer func() {
		if r := recover(); r != nil {
			result = applyRuleOverrides([]Diagnostic{internalErrorDiagnostic("GetDiagnosticsFromTokens", r)}, opts.RuleOverrides)
		}
	}()

	p := parser.NewParser(tokens)
	if ast == nil {
		ast = p.Parse()
	}

	return collectDiagnostics(tokens, ast, p, opts)
}

func collectDiagnostics(tokens []lexer.Token, ast *parser.Node, p *parser.Parser, opts DiagnosticOptions) (result []Diagnostic) {
	var diagnostics []Diagnostic

	// Defense in depth: if a check function panics, surface it as an
	// internal_error diagnostic instead of letting the panic propagate and
	// kill the LSP server (which manifests on the client as
	// "all goroutines are asleep - deadlock"). Everything the checks before
	// the panicking one collected is kept, post-processed as usual (issue
	// #258: the recovery used to discard it). The stack goes to stderr so
	// it shows up in the editor's LSP output channel.
	defer func() {
		if r := recover(); r != nil {
			result = finishAfterPanic(tokens, diagnostics, internalErrorDiagnostic("collectDiagnostics", r), opts)
		}
	}()

	// A closer left after a comment's `;` is one finding, and every rule
	// reads the code as it is without it.
	tokens, closers := blankStrandedClosers(tokens)
	if closers != nil {
		p = parser.NewParser(tokens)
		ast = p.Parse()
	}

	// A name with a dot in it that the file declares is one name to every
	// rule (`:DECLARE a.b; a.b[0]`, `V.W:Foo`, `ExecFunction(s.Target)`
	// run in the SSL runner), where the lexer gives the name and a member.
	if joined := joinDeclaredDottedNames(tokens); joined != nil {
		tokens = joined
		p = parser.NewParser(tokens)
		ast = p.Parse()
	}

	// Check for lexer-level issues
	// Expression-AST consumers (issue #184): the statement trees and the
	// call-site index derived from them are built once here and shared by
	// every tree-driven rule.
	stmtExprs := parser.ExtractStatementExpressions(tokens)
	calls := parser.CollectCallsIn(stmtExprs)

	diagnostics = append(diagnostics, checkTokenErrors(tokens)...)
	diagnostics = append(diagnostics, checkStrandedClosers(closers)...)
	commentDiags, stranded := checkCommentTermination(tokens, stmtExprs, closers)
	diagnostics = append(diagnostics, commentDiags...)
	diagnostics = append(diagnostics, checkCStyleCommentClosers(tokens)...)
	diagnostics = append(diagnostics, checkCommentRunsIntoCode(tokens)...)
	diagnostics = append(diagnostics, checkUnterminatedStrings(tokens)...)

	diagnostics = append(diagnostics, checkUnmatchedDelimiters(tokens)...)
	diagnostics = append(diagnostics, checkUnclosedBlocks(tokens)...)

	// Check block depth
	if opts.MaxBlockDepth > 0 {
		diagnostics = append(diagnostics, checkBlockDepth(ast, opts.MaxBlockDepth)...)
	}

	// Size ceiling (issue #358), for every file, data sources included.
	size := opts.documentBytes
	if size == 0 {
		size = tokensByteLen(tokens)
	}
	diagnostics = append(diagnostics, checkScriptSizeCeiling(size, firstLineWidth(tokens), opts.MaxScriptBytes)...)

	// Size review triggers (issue #344). Data sources are out of scope.
	if !opts.IsDataSourceFile {
		maxProcs := opts.MaxScriptProcedures
		if opts.IsUnitTestFile {
			maxProcs = 0
		}
		diagnostics = append(diagnostics, checkSizeReview(tokens, opts.MaxProcedureCodeLines, opts.MaxScriptCodeLines, maxProcs)...)
	}

	variables := p.ExtractVariables()

	// Check for Hungarian notation (opt-in)
	if opts.CheckHungarianNotation {
		diagnostics = append(diagnostics, checkHungarianNotation(variables, opts.HungarianPrefixes)...)
	}
	if opts.CheckHungarianTypes {
		diagnostics = append(diagnostics, checkHungarianTypeMismatch(tokens, stmtExprs)...)
	}
	diagnostics = append(diagnostics, checkInvalidNativeMember(tokens, stmtExprs)...)

	// SSL language rule enforcement (always enabled)
	if opts.IsDataSourceFile {
		diagnostics = append(diagnostics, checkKeywordFormsDataSource(tokens)...)
		diagnostics = append(diagnostics, checkDataSourceDefaultUsage(tokens)...)
		diagnostics = append(diagnostics, checkDataSourceParameterDefaults(tokens, !opts.sqlHeader, opts.writtenHeader)...)
		if !opts.sqlHeader {
			diagnostics = append(diagnostics, plainDefaultsInDataSource(tokens, diagnostics)...)
			// In capitals the builder would take it and refuse its list.
			text := tokensText(tokens)
			for i, d := range diagnostics {
				if d.Code == CodeKeywordUppercase && takesTheBuilder(text, tokens, d.Range.Start) {
					diagnostics[i].Message = "SSL keywords are case-sensitive: written ':PARAMETERS', this would be the one the data source builder takes, which reads the first in capitals, and the data source would fail when it runs; keep this procedure out of the data source, or give the list inline defaults"
				}
			}
		}
	} else {
		diagnostics = append(diagnostics, checkKeywordForms(tokens)...)
		diagnostics = append(diagnostics, checkInlineDefaultOutsideDataSource(tokens)...)
		diagnostics = append(diagnostics, checkDefaultOnDeclareLine(tokens)...)
		diagnostics = append(diagnostics, checkParameterPlacement(tokens)...)
		diagnostics = append(diagnostics, checkDefaultPlacement(tokens)...)
		// Statement grammar (diag.unexpected_token, issue #240). Gated off
		// for data-source files: their SSL is directive syntax outside the
		// expression grammar and their bodies are SQL.
		diagnostics = append(diagnostics, checkUnexpectedTokens(tokens, stmtExprs)...)
	}
	diagnostics = append(diagnostics, checkDeclareInitializer(tokens)...)
	diagnostics = append(diagnostics, checkMissingExitCase(tokens)...)
	diagnostics = append(diagnostics, checkExitCaseLastInBranch(tokens)...)
	diagnostics = append(diagnostics, checkMissingOtherwise(tokens)...)
	diagnostics = append(diagnostics, checkBareLogicalOperators(tokens)...)
	diagnostics = append(diagnostics, checkBareKeywordStatements(tokens)...)
	diagnostics = append(diagnostics, checkInvalidOperatorSequences(tokens)...)
	diagnostics = append(diagnostics, checkIncludePlacement(tokens)...)
	diagnostics = append(diagnostics, checkIncludeQuotedTarget(tokens)...)
	diagnostics = append(diagnostics, checkInlineCodeNaming(tokens)...)
	diagnostics = append(diagnostics, checkInheritQualifiedName(tokens)...)
	diagnostics = append(diagnostics, checkBeginCaseHasCase(tokens)...)
	diagnostics = append(diagnostics, checkTryStructure(tokens)...)
	diagnostics = append(diagnostics, checkErrorHandlerStructure(tokens)...)
	diagnostics = append(diagnostics, checkCatchClauseForm(tokens)...)
	diagnostics = append(diagnostics, checkRaiseErrorInCatch(tokens, calls)...)
	diagnostics = append(diagnostics, checkMixedErrorHandlingFamilies(tokens)...)
	diagnostics = append(diagnostics, checkExitCaseAfterReturn(tokens)...)
	diagnostics = append(diagnostics, checkExecFunctionClassTargets(tokens, opts.ClassFileDispatchTargets)...)
	classSites := ExtractClassSites(tokens)
	diagnostics = append(diagnostics, checkUnknownMethods(tokens, classSites)...)
	diagnostics = append(diagnostics, checkUnknownProcedures(tokens, classSites, opts.ReachedProcedures, opts.WorkspaceCalls)...)
	if opts.CheckUnknownScripts {
		diagnostics = append(diagnostics, checkUnknownScripts(tokens, opts.WorkspaceCalls)...)
	}
	diagnostics = append(diagnostics, checkForNumericValues(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkLoopAndFinallyControl(tokens)...)
	diagnostics = append(diagnostics, checkDeprecatedKeywords(tokens)...)
	diagnostics = append(diagnostics, checkNotPreferredOperators(tokens)...)
	diagnostics = append(diagnostics, checkGluedLogicalOperators(tokens)...)
	diagnostics = append(diagnostics, checkDuplicateProcedures(tokens, opts.IncludedProcedures)...)
	diagnostics = append(diagnostics, checkLiteralTypeSafety(tokens)...)
	diagnostics = append(diagnostics, checkNilInOperations(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkMixedTypePlus(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkOperatorOperandTypes(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkEqualsEmptyString(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkEmptyOptionalParamArrays(tokens)...)
	trailingRuns := trailingSkipCommaRuns(tokens, calls)
	diagnostics = append(diagnostics, checkTrailingSkipCommas(tokens, trailingRuns)...)
	diagnostics = append(diagnostics, checkSpacedSkipCommas(tokens, trailingRuns)...)
	diagnostics = append(diagnostics, checkFormatArgNotArray(tokens, calls)...)
	diagnostics = append(diagnostics, checkDoProcArgsNotArrayLiteral(tokens, calls)...)
	diagnostics = append(diagnostics, checkSQLValuesMisplaced(tokens, calls)...)
	diagnostics = append(diagnostics, checkIIfGuardIneffective(tokens, calls)...)
	diagnostics = append(diagnostics, checkBuiltinExcessArguments(tokens, calls)...)
	diagnostics = append(diagnostics, checkPublicVariables(tokens)...)
	procedures := p.ExtractProcedures(ast)
	diagnostics = append(diagnostics, checkProcedureParameterCounts(tokens, procedures)...)
	diagnostics = append(diagnostics, checkNameLengths(variables, procedures, opts.HungarianPrefixes)...)
	diagnostics = append(diagnostics, checkRedeclaredVariables(tokens)...)
	diagnostics = append(diagnostics, checkNestedIIF(tokens)...)
	diagnostics = append(diagnostics, checkNegativeLogic(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkVisibilityAnnotations(tokens, calls)...)
	diagnostics = append(diagnostics, checkNilMethodCalls(tokens)...)
	diagnostics = append(diagnostics, checkParameterListAndDirectives(tokens, opts.IsDataSourceFile)...)
	if opts.sqlHeader {
		diagnostics = append(diagnostics, checkDirectivesLeftInSQL(tokens)...)
	}

	// Check for assignment to global variables.
	// Always runs to catch writes to built-in predefined globals (e.g. MYUSERNAME).
	// Also enforces user-configured globals when provided.
	diagnostics = append(diagnostics, checkGlobalAssignment(tokens, variables, opts.GlobalVariables)...)

	// Check for undeclared variable usage (opt-in)
	// An :INCLUDE the caller could not read splices in declarations this
	// check cannot see, so it stays silent rather than guess (issue #304).
	if opts.CheckUndeclaredVars && (opts.IncludesResolved || len(ExtractIncludeTargets(tokens)) == 0) {
		diagnostics = append(diagnostics, checkUndeclaredVariables(tokens, p, opts.GlobalVariables, opts.IncludeDeclaredVariables, opts.IsEndpointFile)...)
	}

	// Check for variables that only an assignment makes (opt-in)
	if opts.CheckUndeclaredAssignments && (opts.IncludesResolved || len(ExtractIncludeTargets(tokens)) == 0) {
		diagnostics = append(diagnostics, checkUndeclaredAssignments(tokens, p, opts.GlobalVariables, opts.IncludeDeclaredVariables, opts.IsEndpointFile)...)
	}

	// Check for unused variable declarations (opt-in)
	if opts.CheckUnusedVars {
		diagnostics = append(diagnostics, checkUnusedVariables(tokens, ast, p)...)
	}

	// Check for variables that are read and never given a value (opt-in)
	if opts.CheckVariablesNeverSet {
		diagnostics = append(diagnostics, checkVariablesNeverSet(tokens, ast, p)...)
	}

	// Check for SQL parameter validation (opt-in)
	if opts.CheckSQLParams {
		diagnostics = append(diagnostics, checkSQLParameterValidation(tokens, ast, p, opts.GlobalVariables, opts.IncludeDeclaredVariables)...)
	}

	// SSL gotcha detection (always enabled)
	diagnostics = append(diagnostics, checkAssignmentInCondition(tokens, stmtExprs)...)
	// A dotted procedure name is a method a member call may name whole
	// (the SSL runner: `Me:B.X()` runs `:PROCEDURE B.X`).
	dotted := declaredNamesOf(tokens)
	for _, proc := range procedures {
		if strings.Contains(proc.Name, ".") {
			dotted[strings.ToLower(proc.Name)] = true
		}
	}
	diagnostics = append(diagnostics, checkDotPropertyAccess(tokens, dotted)...)
	diagnostics = append(diagnostics, checkClassInstantiationSyntax(tokens)...)
	diagnostics = append(diagnostics, checkCreateUdObjectBuiltinClassMisuse(tokens)...)
	diagnostics = append(diagnostics, checkZeroBasedArrayIndex(tokens, stmtExprs, nil, dotted)...)
	diagnostics = append(diagnostics, checkNamedSQLParamsWithWrongFunction(tokens)...)
	diagnostics = append(diagnostics, checkComplexSQLPlaceholders(tokens)...)
	diagnostics = append(diagnostics, checkUDObjectArrayInClause(tokens)...)
	diagnostics = append(diagnostics, checkRunSQLNonDML(tokens, calls)...)
	sqlPieces := sqlCallFirstArgPieces(tokens)
	diagnostics = append(diagnostics, checkSQLAdvisories(tokens, sqlPieces, opts)...)
	diagnostics = append(diagnostics, checkUnicodeLiteralPrefix(tokens, sqlPieces)...)
	diagnostics = append(diagnostics, checkCollateJustification(tokens, sqlPieces)...)
	diagnostics = append(diagnostics, checkProcedureDeclarationSyntax(tokens)...)
	procIndex := indexProcsByName(procedures)
	diagnostics = append(diagnostics, checkDirectProcedureCalls(tokens, procIndex)...)
	diagnostics = append(diagnostics, checkMissingQuotesInExecFunction(tokens)...)
	diagnostics = append(diagnostics, checkBranchTargetLabels(tokens)...)
	diagnostics = append(diagnostics, checkBranchLiteralTarget(tokens, calls)...)
	diagnostics = append(diagnostics, checkNonLogicalCondition(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkNegatedComparison(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkArrayIndexWholeNumber(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkIncrementAsStatement(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkMixedLogical(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkEmbeddedAssignment(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkStringMinus(tokens, stmtExprs, opts.CheckHungarianTypes)...)
	diagnostics = append(diagnostics, checkClassContextRules(tokens, procedures)...)
	diagnostics = append(diagnostics, checkClassNameCollision(tokens)...)
	diagnostics = append(diagnostics, checkClassReferenceForms(tokens)...)
	diagnostics = append(diagnostics, checkScientificNotation(tokens)...)
	diagnostics = append(diagnostics, checkStepSpacing(tokens)...)
	diagnostics = append(diagnostics, checkStepZeroLiteral(tokens, stmtExprs)...)
	diagnostics = append(diagnostics, checkInvalidLimsTypeExComparison(tokens)...)
	diagnostics = append(diagnostics, checkRegionEndMismatch(tokens)...)
	diagnostics = append(diagnostics, checkCodeBlockStructure(tokens)...)
	inBlocks := checkCodeBlockBodies(tokens, procedures, opts)
	diagnostics = append(diagnostics, inBlocks...)
	// A finding both readings of a body make is made once.
	for _, d := range checkCodeBlockBodiesInContext(tokens, opts) {
		if !slices.ContainsFunc(inBlocks, func(o Diagnostic) bool { return o.Code == d.Code && o.Range == d.Range }) {
			diagnostics = append(diagnostics, d)
		}
	}
	diagnostics = firstUndeclaredAssignments(diagnostics)
	diagnostics = append(diagnostics, checkUnclosedCodeBlocks(tokens)...)
	diagnostics = append(diagnostics, checkSQLConcatenationInjection(tokens, calls)...)

	diagnostics = append(diagnostics, checkMissingSemicolon(tokens, diagnostics)...)

	diagnostics = dropStrandedTextFindings(tokens, stranded, unparsedLineSpans(tokens, stmtExprs), diagnostics)
	diagnostics = dropStatementNameFindings(tokens, diagnostics)
	diagnostics = dropInsideColonOperators(diagnostics)

	diagnostics = applySuppressionComments(tokens, diagnostics)
	diagnostics = applyRuleOverrides(diagnostics, opts.RuleOverrides)
	diagnostics = applyInfoGate(diagnostics, opts)

	result = diagnostics
	return
}

// strandedTextDeferrals are the rules that would report comment text
// stranded as code word by word; comment_text_after_terminator reports the
// cause once, at the comment's `;` (issue #343).
var strandedTextDeferrals = map[string]bool{
	CodeUnexpectedToken:      true,
	CodeUnknownToken:         true,
	CodeUndeclaredVariable:   true,
	CodeUndeclaredAssignment: true,
	CodeBareKeywordStatement: true,
}

// unparsedLineSpans returns the statements that fail to parse on their
// first line — prose such as `check the totals;` — whose words are not
// variables worth reporting as undeclared (issue #343).
func unparsedLineSpans(tokens []lexer.Token, stmts []parser.StatementExprs) []strandedSpan {
	var out []strandedSpan
	for _, se := range stmts {
		if se.Unexpected >= 0 && se.Unexpected < len(tokens) && se.Start < len(tokens) &&
			tokens[se.Unexpected].Line == tokens[se.Start].Line {
			out = append(out, strandedSpan{start: se.Start, end: se.End})
		}
	}
	return out
}

// dropStrandedTextFindings removes the deferred rules' findings inside a
// stranded statement, and undeclared_variable and undeclared_assignment
// inside a statement that does not parse on its first line.
func dropStrandedTextFindings(tokens []lexer.Token, stranded, unparsed []strandedSpan, diagnostics []Diagnostic) []Diagnostic {
	if len(stranded) == 0 && len(unparsed) == 0 {
		return diagnostics
	}
	out := diagnostics[:0]
	for _, d := range diagnostics {
		if strandedTextDeferrals[d.Code] && inStrandedSpan(tokens, stranded, d.Range) {
			continue
		}
		if (d.Code == CodeUndeclaredVariable || d.Code == CodeUndeclaredAssignment) && inStrandedSpan(tokens, unparsed, d.Range) {
			continue
		}
		out = append(out, d)
	}
	return out
}

// internalErrorDiagnostic logs a recovered panic with its stack to stderr
// and returns the internal_error diagnostic reporting it. Call it from the
// deferred function that recovered, so the stack still shows the panic.
func internalErrorDiagnostic(where string, r any) Diagnostic {
	fmt.Fprintf(os.Stderr, "ssl-lsp: panic in %s: %v\n%s\n", where, r, debug.Stack())
	return Diagnostic{
		Severity: SeverityError,
		Range: Range{
			Start: Position{Line: 0, Character: 0},
			End:   Position{Line: 0, Character: 1},
		},
		Message: fmt.Sprintf("ssl-lsp internal error: %v. Other diagnostics for this file may be missing. Please file an issue with the file contents — full stack trace is in the LSP output channel.", r),
		Code:    CodeInternalError,
	}
}

// finishAfterPanic completes collection after a check panicked: the
// diagnostics collected so far plus the internal_error go through
// suppression, rule overrides, and the info gate like any other result.
// Should post-processing itself panic, the unprocessed list is returned.
func finishAfterPanic(tokens []lexer.Token, collected []Diagnostic, internal Diagnostic, opts DiagnosticOptions) (out []Diagnostic) {
	raw := append(append([]Diagnostic(nil), collected...), internal)
	out = raw
	defer func() {
		if r := recover(); r != nil {
			fmt.Fprintf(os.Stderr, "ssl-lsp: panic post-processing recovered diagnostics: %v\n", r)
			out = raw
		}
	}()
	processed := append([]Diagnostic(nil), raw...)
	processed = applySuppressionComments(tokens, processed)
	processed = applyRuleOverrides(processed, opts.RuleOverrides)
	return applyInfoGate(processed, opts)
}

// normalizeRuleOverrides returns overrides keyed by the lower-cased,
// trimmed rule slug with lower-cased, trimmed values, keeping only entries
// whose value applyRuleOverrides recognizes (issue #258). Codes are
// lower-case snake_case, so `"Hungarian_Notation"` now configures the rule
// as suppression slugs already did; and an unrecognized value such as a
// typo is dropped here, so it neither changes the severity nor exempts the
// rule from the info gate — an entry that does nothing must not do half a
// thing.
func normalizeRuleOverrides(overrides map[string]string) map[string]string {
	if len(overrides) == 0 {
		return overrides
	}
	out := make(map[string]string, len(overrides))
	for k, v := range overrides {
		v = strings.ToLower(strings.TrimSpace(v))
		switch v {
		case "off", "hint", "info", "warn", "warning", "error":
			out[strings.ToLower(strings.TrimSpace(k))] = v
		}
	}
	return out
}

// applyInfoGate drops info-severity diagnostics unless the info tier is
// enabled (ssl.diagnostics.infoDiagnostics). Rules the user explicitly
// configured in RuleOverrides are exempt — an explicit per-rule severity
// choice always wins over the blanket gate, in both directions (a rule
// remapped *to* info stays visible; a rule remapped away from info was
// never info to begin with).
func applyInfoGate(diagnostics []Diagnostic, opts DiagnosticOptions) []Diagnostic {
	if opts.IncludeInfoDiagnostics {
		return diagnostics
	}
	filtered := diagnostics[:0]
	for _, d := range diagnostics {
		if d.Severity == SeverityInfo {
			if _, configured := opts.RuleOverrides[d.Code]; !configured {
				continue
			}
		}
		filtered = append(filtered, d)
	}
	return filtered
}

// applyRuleOverrides drops or remaps severities for diagnostics whose Code
// matches an entry in `overrides`. Diagnostics with no Code or no matching
// entry pass through unchanged. Recognized override values:
//
//	"off"                  — drop the diagnostic entirely
//	"hint"                 — remap to SeverityHint
//	"info"                 — remap to SeverityInformation
//	"warn" / "warning"     — remap to SeverityWarning
//	"error"                — remap to SeverityError
//
// Any other value is treated as no-op rather than silently dropping. The
// pipeline entry points normalize the map first (normalizeRuleOverrides),
// which drops such entries and makes keys case-insensitive.
func applyRuleOverrides(diagnostics []Diagnostic, overrides map[string]string) []Diagnostic {
	if len(overrides) == 0 {
		return diagnostics
	}
	out := make([]Diagnostic, 0, len(diagnostics))
	for _, d := range diagnostics {
		if d.Code == "" {
			out = append(out, d)
			continue
		}
		raw, ok := overrides[d.Code]
		if !ok {
			out = append(out, d)
			continue
		}
		switch strings.ToLower(strings.TrimSpace(raw)) {
		case "off":
			continue
		case "hint":
			d.Severity = SeverityHint
		case "info":
			d.Severity = SeverityInfo
		case "warn", "warning":
			d.Severity = SeverityWarning
		case "error":
			d.Severity = SeverityError
		}
		out = append(out, d)
	}
	return out
}

// applySuppressionComments drops diagnostics silenced by user-authored
// suppression comments embedded in the source. Two forms are recognized:
//
//	/* @ssl-disable <rule_slug>[, <rule_slug>...] [-- reason];
//	    File-scope suppression. Any diagnostic with a matching Code is dropped.
//	/* @ssl-disable-next-line <rule_slug>[, <rule_slug>...] [-- reason];
//	    Line-scope: applies to diagnostics on the line immediately following
//	    the comment. When that line is a visibility annotation directly
//	    above a `:PROCEDURE`, the two lines open the procedure together
//	    and the comment covers both (annotatedProcedureLine).
//
// The comment ends at its `;` like any SSL comment. An optional reason
// follows the rule list after `--`, `—` or `:` (issue: suppressions should
// say why); it is ignored by matching.
//
// Slug `*` matches any code and silences every coded diagnostic in scope.
// Diagnostics without a Code (defensive — every emit should set one) bypass
// suppression so the user sees them.
func applySuppressionComments(tokens []lexer.Token, diagnostics []Diagnostic) []Diagnostic {
	fileScope := map[string]bool{}
	lineScope := map[int]map[string]bool{} // 0-based diagnostic line -> slug set

	addLineRule := func(line int, slug string) {
		if lineScope[line] == nil {
			lineScope[line] = map[string]bool{}
		}
		lineScope[line][slug] = true
	}

	inInlineCode := false
	for i, t := range tokens {
		if t.Type == lexer.TokenKeyword {
			switch strings.ToUpper(t.Text) {
			case ":BEGININLINECODE":
				inInlineCode = true
			case ":ENDINLINECODE":
				inInlineCode = false
			}
		}
		// A directive opens its comment (D3): `/* note: x@ssl-disable *;`
		// is prose. An inline-code body is text the script reads, no
		// comment of this file.
		if t.Type != lexer.TokenComment || inInlineCode {
			continue
		}
		body := strings.TrimLeft(strings.TrimPrefix(t.Text, "/*"), " \t")
		if tail, ok := hasDirectivePrefix(body, "@ssl-disable-next-line"); ok {
			// Comments may span lines, so suppress on the line immediately
			// after the comment ends (not after it starts). Token.Line is
			// 1-based; Diagnostic.Range.Start.Line is 0-based; the line
			// directly below a 1-based line N is the 0-based line N. So
			// adding (start_line + extra_lines_in_text) yields the right
			// 0-based key for the line below the comment's last line.
			extraLines := strings.Count(body, "\n")
			procedureLine := annotatedProcedureLine(tokens, i, t.Line+extraLines)
			for _, s := range parseRuleList(tail) {
				addLineRule(t.Line+extraLines, s)
				if procedureLine >= 0 {
					addLineRule(procedureLine, s)
				}
			}
			continue
		}
		if tail, ok := hasDirectivePrefix(body, "@ssl-disable"); ok {
			for _, s := range parseRuleList(tail) {
				fileScope[s] = true
			}
		}
	}

	if len(fileScope) == 0 && len(lineScope) == 0 {
		return diagnostics
	}

	out := make([]Diagnostic, 0, len(diagnostics))
	for _, d := range diagnostics {
		if d.Code == "" {
			out = append(out, d)
			continue
		}
		if fileScope[d.Code] || fileScope["*"] {
			continue
		}
		if line, ok := lineScope[d.Range.Start.Line]; ok {
			if line[d.Code] || line["*"] {
				continue
			}
		}
		out = append(out, d)
	}
	return out
}

// annotatedProcedureLine answers for the comment at tokens[idx], whose next
// line is the 0-based line below: when that line holds a visibility
// annotation (`/*@private;`, `/*@protected;`) that stands directly above a
// `:PROCEDURE`, the 0-based line of that `:PROCEDURE`; otherwise -1.
//
// The annotation takes effect only on the line immediately before its
// procedure, so a suppression comment for a problem on the `:PROCEDURE`
// line cannot stand between the two: it would make the procedure public
// (diag.visibility_annotation). It stands above the annotation, and the
// annotation and the procedure line count as the one line below it.
func annotatedProcedureLine(tokens []lexer.Token, idx, below int) int {
	for j := idx + 1; j < len(tokens); j++ {
		t := tokens[j]
		if t.Type == lexer.TokenWhitespace {
			continue
		}
		if t.Type != lexer.TokenComment || t.Line-1 != below {
			return -1
		}
		if _, ok := parser.ParseVisibilityAnnotation(t.Text); !ok {
			return -1
		}
		attach, proc := parser.VisibilityAnnotationAttachment(tokens, j)
		if attach != parser.AnnotationAttached {
			return -1
		}
		return tokens[proc].Line - 1
	}
	return -1
}

// parseRuleList extracts comma-separated rule slugs from text following an
// `@ssl-disable[-next-line]` directive. Stops at the comment-terminating
// `;`. Whitespace is trimmed, empty entries dropped, and slugs lowercased
// since the canonical form in diagnostic_codes.go is snake_case lowercase.
func parseRuleList(s string) []string {
	if i := strings.Index(s, ";"); i >= 0 {
		s = s[:i]
	}
	// An optional reason follows the rule list after `--`, `—` or `:`.
	for _, sep := range []string{"--", "—", ":"} {
		if i := strings.Index(s, sep); i >= 0 {
			s = s[:i]
		}
	}
	var out []string
	for _, part := range strings.Split(s, ",") {
		slug := strings.ToLower(strings.TrimSpace(part))
		if slug != "" {
			out = append(out, slug)
		}
	}
	return out
}

// knownInvalidKeyword reports colon forms that are not SSL keywords but are
// known, so they are definite compile errors rather than possible gaps in
// the keyword list (issue #269): :ENDCLASS (a class runs to the end of its
// file and has no closer), and a data-source builder directive outside a
// data source file.
func knownInvalidKeyword(token lexer.Token, normalized string, isDataSource bool) (Diagnostic, bool) {
	switch {
	case normalized == "ENDCLASS":
		return Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(token),
			Message:  "':ENDCLASS' is not valid — a class extends to the end of its file and has no closing keyword",
			Code:     CodeEndClassInvalid,
		}, true
	case !isDataSource && constants.IsBuilderDirective(normalized):
		return Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(token),
			Message:  fmt.Sprintf("'%s' is a data source builder directive and is valid only in a data source file", token.Text),
			Code:     CodeBuilderDirectiveOutsideDatasource,
		}, true
	}
	return Diagnostic{}, false
}

// checkKeywordForms enforces colon-prefixed uppercase keywords and flags unknown colon forms.
func checkKeywordForms(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for _, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}

		text := token.Text
		normalized := strings.ToUpper(strings.TrimPrefix(text, ":"))

		if strings.HasPrefix(text, ":") {
			if isLegacyLabelKeywordForm(text) {
				if !strings.HasPrefix(text, ":LABEL") {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(token),
						Message:  "SSL label keyword forms are case-sensitive: use ':LABEL Name;' or ':LABELName;'",
						Code:     CodeLabelKeywordForm,
					})
				}
				continue
			}

			if !constants.IsKeyword(normalized) {
				// Special case: :ENDFOR is a recognized token but NOT usable — use :NEXT
				if normalized == "ENDFOR" {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(token),
						Message:  "':ENDFOR' is not SSL — a ':FOR' loop ends with ':NEXT'",
						Code:     CodeEndForInvalid,
					})
				} else if d, ok := knownInvalidKeyword(token, normalized, false); ok {
					diagnostics = append(diagnostics, d)
				} else {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityWarning,
						Range:    tokenToRange(token),
						Message:  fmt.Sprintf("Unknown SSL keyword: '%s'", text),
						Code:     CodeUnknownKeyword,
					})
				}
				continue
			}

			canonical := ":" + normalized
			if text != canonical {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  fmt.Sprintf("SSL keywords are case-sensitive and must be uppercase: use '%s'", canonical),
					Code:     CodeKeywordUppercase,
				})
			}
		}
	}

	return diagnostics
}

func isLegacyLabelKeywordForm(text string) bool {
	if !strings.HasPrefix(text, ":") {
		return false
	}

	trimmed := strings.TrimPrefix(text, ":")
	return strings.HasPrefix(strings.ToUpper(trimmed), "LABEL") && len(trimmed) > len("LABEL")
}

// wellFormedNumber is a number SSL reads whole: digits with at most one
// decimal point, and an exponent after it.
var wellFormedNumber = regexp.MustCompile(`^(\d+(\.\d*)?|\.\d+)([eE][+-]?\d+)?$`)

// hasDirectivePrefix checks whether comment body starts with directive
// followed by a delimiter (whitespace, `;`, or end of string) so mistyped
// prefixes such as `@ssl-disable-nextline` or `@ssl-disable-next-line-extra`
// never activate suppression (catalog/DECISIONS.md D3).
func hasDirectivePrefix(body, directive string) (string, bool) {
	if !strings.HasPrefix(body, directive) {
		return "", false
	}
	tail := body[len(directive):]
	if tail == "" {
		return "", true
	}
	switch tail[0] {
	case ' ', '\t', '\r', '\n', ';':
		return tail, true
	default:
		return "", false
	}
}

// checkTokenErrors checks for token-level errors.
// Skips TokenUnknown that look like dot property access (handled by checkDotPropertyAccess).
func checkTokenErrors(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	inline := InlineBodyAt(tokens)

	for i, token := range tokens {
		// `1.2.3`, `10.0.1`, `2.5e1e1`: the lexer keeps the digits and
		// dots together, and SSL reads one number and stops at the rest
		// (the SSL runner: "Expected ;, found .3").
		if token.Type == lexer.TokenNumber && !wellFormedNumber.MatchString(token.Text) {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  fmt.Sprintf("'%s' is not a number: SSL reads a number up to its second '.' or 'e' and cannot go on; a version or a code goes in quotes", token.Text),
				Code:     CodeUnknownToken,
			})
			continue
		}
		if token.Type == lexer.TokenUnknown {
			// A body-interior `:ENDINLINECODE` without `;` is stored text
			// inside :BEGININLINECODE, not an SSL compile error.
			if strings.EqualFold(token.Text, ":ENDINLINECODE") && inline(tokenToRange(token).Start) {
				continue
			}
			// Skip dot property access patterns - they have their own diagnostic.
			// Malformed trailing-dot tokens (`o.prop.;`, `RunDS(Orders.GetPending.);`)
			// stay unknown_token alone via isDotPropertyToken.
			if isDotPropertyToken(tokens, i) && dotAccessReceiverBefore(tokens, i) {
				continue // Skip - will be reported by checkDotPropertyAccess
			}

			// A character no SSL token class accepts cannot compile, so this
			// is an error; unexpected_token defers to this rule, so it must
			// be the one that fails validation (issue #291).
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  "Unknown token: " + unknownTokenName(token.Text),
				Code:     CodeUnknownToken,
			})
		}
	}

	return diagnostics
}

// checkCommentTermination reports comments that do not end in `;`
// (diag.comment_termination) and terminated comments whose `;` strands the
// rest of the comment as code (diag.comment_text_after_terminator, issue
// #343). It returns the stranded statements' token spans as well, so the
// parse-level rules that would report the same cause can defer to it.
//
// SSL has no construct in which two bare words follow each other, so text
// stranded after a comment's `;` almost never parses. The rule reports, at
// the comment's `;`:
//
//   - a statement right after the comment that does not parse, where the
//     failure is on the statement's first line or the statement starts on
//     the comment's own last line;
//   - a statement that does parse but reads as a stranded doc line: a
//     keyword or doc-field name followed by `:` and a space
//     (`Parameters: none`), which is member access only by accident;
//   - after a multi-line comment, a line that starts with a keyword-named
//     identifier that is not assigned (a doc header cut in half).
//
// Code after a comment's `;` that parses is valid SSL and not reported.
//
// The tokens are read without the stranded closers (blankStrandedClosers),
// which checkStrandedClosers reports.
func checkCommentTermination(tokens []lexer.Token, stmts []parser.StatementExprs, closers []strandedCloser) ([]Diagnostic, []strandedSpan) {
	var diagnostics []Diagnostic
	closed := make(map[Range]bool, len(closers))
	for _, c := range closers {
		closed[c.semicolon] = true
	}
	var stranded []strandedSpan

	// Statements by their first token, for the stranded-text checks.
	stmtAt := make(map[int]*parser.StatementExprs, len(stmts))
	for i := range stmts {
		stmtAt[stmts[i].Start] = &stmts[i]
	}

	for i, token := range tokens {
		if token.Type != lexer.TokenComment {
			continue
		}

		if !strings.HasSuffix(token.Text, ";") {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  "SSL comments must end with a semicolon ';'",
				Code:     CodeCommentTermination,
			})
			continue
		}

		if !strings.HasPrefix(token.Text, "/*") {
			continue
		}
		// A comment with its closer behind it ended where it was meant to,
		// and the code after it is no text of its.
		if closed[commentSemicolonRange(token)] {
			continue
		}
		// Skip region marker comments — the semicolon after the region name
		// is intentional and does not indicate premature termination.
		trimmed := strings.TrimSpace(strings.TrimPrefix(token.Text, "/*"))
		lower := strings.ToLower(trimmed)
		if strings.HasPrefix(lower, "region") || strings.HasPrefix(lower, "endregion") {
			continue
		}
		// A suppression comment ends at its `;` by design, and the line
		// below it is the code it speaks of: the server's own Suppress
		// fix writes one above a line it cannot parse.
		if strings.HasPrefix(lower, "@ssl-disable") {
			continue
		}

		nextIdx := nextSignificantTokenIndex(tokens, i+1)
		if nextIdx < 0 {
			continue
		}
		// Issue #6: a paragraph break (blank line or another standalone
		// comment) between the comment and the next code means the comment
		// ended deliberately.
		if commentChainBreaksBeforeNext(tokens, i, nextIdx) {
			continue
		}
		nextToken := tokens[nextIdx]
		if nextToken.Type == lexer.TokenKeyword && !isValueKeyword(nextToken) {
			// A colon keyword starts real code, never stranded prose.
			continue
		}
		semi := commentSemicolonRange(token)
		lastLine := semi.Start.Line + 1

		se := stmtAt[nextIdx]
		if se != nil && strandedProse(tokens, se) &&
			(tokens[se.Unexpected].Line == nextToken.Line || nextToken.Line == lastLine) {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    semi,
				Message:  "The comment ends at this ';', and the text after it is not SSL. The first ';' ends a comment, so the rest is parsed as code; remove the ';' from the comment text",
				Code:     CodeCommentTextAfterTerminator,
			})
			stranded = append(stranded, strandedSpan{start: se.Start, end: se.End})
			continue
		}

		if nextToken.Type != lexer.TokenIdentifier {
			continue
		}
		docLine := strandedDocLine(tokens, nextIdx)
		keywordLine := strings.Contains(token.Text, "\n") &&
			constants.IsKeyword(strings.ToUpper(nextToken.Text)) && !startsAssignment(tokens, nextIdx) &&
			!parsesAsCode(tokens, se)
		if docLine || keywordLine {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    semi,
				Message:  fmt.Sprintf("The comment ends at this ';', so the next line, starting '%s', is parsed as code. It reads as a stranded comment line; remove the ';' from the comment text", nextToken.Text),
				Code:     CodeCommentTextAfterTerminator,
			})
			if se != nil {
				stranded = append(stranded, strandedSpan{start: se.Start, end: se.End})
			}
		}
	}

	return diagnostics, stranded
}

// strandedProse reports whether a statement fails the grammar at its first
// or second token — the shape of words that are not code (`then reset it`,
// a `*****` banner line). Real code that is merely malformed (an unclosed
// call, a stray token mid-expression) fails further along and is
// unexpected_token's to report, not the comment's.
// gluedExponent reports whether the token at i is an exponent glued to
// the number before it (the `e2` of `1e2`), which scientific_notation
// reports.
func gluedExponent(tokens []lexer.Token, i int) bool {
	if i <= 0 || i >= len(tokens) {
		return false
	}
	u, n := tokens[i], tokens[i-1]
	return n.Type == lexer.TokenNumber && u.Type == lexer.TokenIdentifier && u.Offset == n.Offset+n.RuneLen() &&
		(u.Text[0] == 'e' || u.Text[0] == 'E')
}

func strandedProse(tokens []lexer.Token, se *parser.StatementExprs) bool {
	if se.Unexpected < 0 || se.Unexpected >= len(tokens) {
		return false
	}
	// A number glued to its exponent (`1e2`) is scientific_notation's:
	// one cause, one finding (the SSL runner compiles `/* c;` then
	// `1e2;`).
	if gluedExponent(tokens, se.Unexpected) {
		return false
	}
	if se.Unexpected == se.Start {
		return true
	}
	return se.Unexpected == nextSignificantTokenIndex(tokens, se.Start+1)
}

// parsesAsCode reports whether a statement parses whole and holds more
// than one name: `Step++;`, `Case:AddProperty(...)` or `Label[1] := 5;`
// after a comment are code that runs, where a lone `Loop;` is a word.
func parsesAsCode(tokens []lexer.Token, se *parser.StatementExprs) bool {
	if se == nil || se.Unexpected >= 0 {
		return false
	}
	n := 0
	for j := se.Start; j <= se.End && j < len(tokens); j++ {
		if t := tokens[j]; t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment && t.Text != ";" {
			n++
		}
	}
	return n > 1
}

// strandedSpan is the inclusive token span of a statement made of comment
// text that a `;` stranded as code (diag.comment_text_after_terminator).
type strandedSpan struct{ start, end int }

// commentSemicolonRange is the range of the `;` that ends a comment token.
func commentSemicolonRange(comment lexer.Token) Range {
	end := tokenToRange(comment).End
	return Range{Start: Position{Line: end.Line, Character: end.Character - 1}, End: end}
}

// docFieldNames are the field labels of a documentation header. A line that
// starts with one followed by `:` and a space is a doc line, not member
// access, which is written with no space after the colon.
var docFieldNames = map[string]bool{
	"PURPOSE": true, "DESCRIPTION": true, "PARAMETER": true, "PARAMETERS": true,
	"PARAMS": true, "RETURNS": true, "RETURN": true, "AUTHOR": true, "DATE": true,
	"CREATED": true, "MODIFIED": true, "VERSION": true, "NOTE": true, "NOTES": true,
	"USAGE": true, "EXAMPLE": true, "EXAMPLES": true, "INPUT": true, "INPUTS": true,
	"OUTPUT": true, "OUTPUTS": true, "SCRIPT": true, "PROCEDURE": true, "SUMMARY": true,
	"HISTORY": true, "CHANGES": true, "TODO": true,
}

// strandedDocLine reports whether the identifier at idx starts a doc-header
// line: a keyword or doc-field name, then `:` on the same line, then a
// space (`Parameters: none`).
func strandedDocLine(tokens []lexer.Token, idx int) bool {
	name := strings.ToUpper(tokens[idx].Text)
	if !docFieldNames[name] && !constants.IsKeyword(name) {
		return false
	}
	colon := nextSignificantTokenIndex(tokens, idx+1)
	if colon < 0 || tokens[colon].Line != tokens[idx].Line ||
		tokens[colon].Type != lexer.TokenPunctuation || tokens[colon].Text != ":" {
		return false
	}
	return colon+1 < len(tokens) && tokens[colon+1].Type == lexer.TokenWhitespace
}

// inStrandedSpan reports whether a diagnostic starts inside one of the
// stranded statements' spans.
func inStrandedSpan(tokens []lexer.Token, spans []strandedSpan, r Range) bool {
	for _, sp := range spans {
		if sp.start < 0 || sp.end >= len(tokens) {
			continue
		}
		from, to := tokenToRange(tokens[sp.start]).Start, tokenToRange(tokens[sp.end]).End
		if !positionBefore(r.Start, from) && positionBefore(r.Start, to) {
			return true
		}
	}
	return false
}

// positionBefore reports whether a sorts strictly before b.
func positionBefore(a, b Position) bool {
	return a.Line < b.Line || (a.Line == b.Line && a.Character < b.Character)
}

// startsAssignment reports whether the identifier at idx is the target of
// an assignment — the next significant token on its line is `:=` or a
// compound assignment operator. A keyword-named variable assigned on the
// line after a comment (`parameters := ...`) is code, not a doc header cut
// in half (issue #304).
func startsAssignment(tokens []lexer.Token, idx int) bool {
	next := nextSignificantTokenIndex(tokens, idx+1)
	if next < 0 || tokens[next].Line != tokens[idx].Line || tokens[next].Type != lexer.TokenOperator {
		return false
	}
	switch tokens[next].Text {
	case ":=", "+=", "-=", "*=", "/=", "^=", "%=":
		return true
	}
	return false
}

// commentChainBreaksBeforeNext reports whether the run of tokens between
// commentIdx (a comment that terminates with ;) and nextIdx (the next
// significant code token) contains a paragraph break — either a blank line
// (whitespace token spanning more than one newline) or another standalone
// comment on its own line. Such breaks indicate the original comment ended
// deliberately and what follows is unrelated; the multi-line "broken-out
// keyword" heuristic should not fire across them. See issue #6.
func commentChainBreaksBeforeNext(tokens []lexer.Token, commentIdx, nextIdx int) bool {
	for j := commentIdx + 1; j < nextIdx && j < len(tokens); j++ {
		t := tokens[j]
		if t.Type == lexer.TokenWhitespace && strings.Count(t.Text, "\n") >= 2 {
			return true
		}
		if t.Type == lexer.TokenComment {
			return true
		}
	}
	return false
}

// checkAssignmentInCondition detects := assignment operator used in IF/WHILE/CASE conditions.
// This is usually a mistake - the developer likely meant = or == for comparison.
// Gotcha #9 in gotchas.md.
func checkAssignmentInCondition(tokens []lexer.Token, stmts []parser.StatementExprs) []Diagnostic {
	var diagnostics []Diagnostic

	// The condition ends at its `;`, or at the first token the statement
	// grammar cannot accept. That token is where a condition missing its
	// `;` runs into the next statement (`:IF nX > 1` and then `nY := 2;`):
	// unexpected_token reports it, and the `:=` that follows belongs to
	// that statement, not to the condition. A token another rule owns (a
	// bare `AND`, a `.` for `:`) is a mistake inside the condition and
	// does not end it: `:IF bA AND nB := 1;` still has its `:=` reported.
	notAccepted := map[int]bool{}
	for i := range stmts {
		if idx := stmts[i].Unexpected; idx >= 0 && idx < len(tokens) && !deferredToOtherRule(tokens, &stmts[i], idx) {
			notAccepted[idx] = true
		}
	}

	// Track when we're inside a condition (between IF/WHILE/CASE and semicolon)
	inCondition := false
	var conditionKeyword *lexer.Token
	// Bracket depth inside the condition. Only a top-level `:=` reads as a
	// mistyped comparison: a parenthesized assignment (`(x := f()) != NIL`)
	// is the deliberate assign-and-test idiom, and an assignment inside a
	// call argument or array literal is an argument, not the condition
	// (issue #255).
	depth := 0

	for i := range tokens {
		token := &tokens[i]

		// Skip whitespace and comments
		if token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment {
			continue
		}

		if inCondition && notAccepted[i] {
			inCondition = false
			conditionKeyword = nil
		}

		// Detect condition-starting keywords
		if token.Type == lexer.TokenKeyword {
			normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
			if normalized == "IF" || normalized == "WHILE" || normalized == "CASE" {
				inCondition = true
				conditionKeyword = token
				depth = 0
				continue
			}
		}

		if inCondition && token.Type == lexer.TokenPunctuation {
			switch token.Text {
			case "(", "[", "{":
				depth++
			case ")", "]", "}":
				if depth > 0 {
					depth--
				}
			}
		}

		// End of condition
		if token.Type == lexer.TokenPunctuation && token.Text == ";" {
			inCondition = false
			conditionKeyword = nil
			continue
		}

		// Detect := in condition
		if inCondition && depth == 0 && token.Type == lexer.TokenOperator && token.Text == ":=" {
			keywordName := "condition"
			if conditionKeyword != nil {
				keywordName = strings.ToUpper(strings.TrimPrefix(conditionKeyword.Text, ":"))
			}
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range:    tokenToRange(*token),
				Message:  fmt.Sprintf("Assignment ':=' used in %s condition - did you mean '=' or '=='?", keywordName),
				Code:     CodeAssignmentInCondition,
			})
		}
	}

	return diagnostics
}

// isDotPropertyToken reports whether tokens[i] is a valid dot-access fragment
// (`.Name`, or `.Name.` when immediately followed by the next identifier as in
// `o.Name.Length` / `o.p.AND.b`). Bare `.`, `..`, and trailing-dot or double-dot
// chains like `o.prop.;`, `o.A.B.;`, `RunDS(Orders.Sub.GetPending.);`, or
// `A..B.C` return false and stay with unknown_token alone.
func isDotPropertyToken(tokens []lexer.Token, i int) bool {
	t := tokens[i]
	if t.Type != lexer.TokenUnknown || len(t.Text) < 2 || t.Text[0] != '.' {
		return false
	}
	rest := t.Text[1:]
	if strings.HasSuffix(rest, ".") {
		body := rest[:len(rest)-1]
		if len(body) == 0 || extractIdentifier(body) != body {
			return false
		}
		if i+1 >= len(tokens) || tokens[i+1].Type != lexer.TokenIdentifier ||
			t.Offset+len(t.Text) != tokens[i+1].Offset {
			return false
		}
	} else if len(extractIdentifier(rest)) == 0 {
		return false
	}
	return !hasMalformedAdjacentDotChain(tokens, i)
}

func isDotChainToken(t lexer.Token) bool {
	if t.Type == lexer.TokenIdentifier {
		return true
	}
	if t.Type == lexer.TokenUnknown && strings.HasPrefix(t.Text, ".") {
		return true
	}
	return t.Type == lexer.TokenNumber && !strings.ContainsAny(t.Text, ".eE")
}

// isParityShiftedDotKeyword reports whether tokens[k] is a `.t.`/`.f.`
// TokenKeyword glued immediately after an adjacent identifier (`s.t.` inside
// `OR.r.s.t.OR c`), where a preceding glued dot shifted lexer parity by 1.
func isParityShiftedDotKeyword(tokens []lexer.Token, k int) bool {
	if k <= 0 || k >= len(tokens) || tokens[k].Type != lexer.TokenKeyword {
		return false
	}
	if !strings.EqualFold(tokens[k].Text, ".t.") && !strings.EqualFold(tokens[k].Text, ".f.") {
		return false
	}
	prev := tokens[k-1]
	return prev.Type == lexer.TokenIdentifier && prev.Offset+prev.RuneLen() == tokens[k].Offset
}

// isGluedLogicalWord reports whether tokens[k] is an unspaced AND/OR/NOT word
// sandwiched between dots (`o.p.AND.b`, `o.p.AND..T.`, `o.p.AND. b`), which
// separates two expressions rather than extending a dotted property chain.
func isGluedLogicalWord(tokens []lexer.Token, k int) bool {
	if k <= 0 || k+1 >= len(tokens) || tokens[k].Type != lexer.TokenIdentifier {
		return false
	}
	op := strings.ToUpper(tokens[k].Text)
	if op != "AND" && op != "OR" && op != "NOT" {
		return false
	}
	prev, next := tokens[k-1], tokens[k+1]
	prevDotEnded := (prev.Type == lexer.TokenUnknown && strings.HasSuffix(prev.Text, ".")) ||
		isParityShiftedDotKeyword(tokens, k-1)
	return prevDotEnded &&
		prev.Offset+prev.RuneLen() == tokens[k].Offset &&
		next.Type == lexer.TokenUnknown && strings.HasPrefix(next.Text, ".") &&
		tokens[k].Offset+tokens[k].RuneLen() == next.Offset
}

// logicalOpOpensOperand reports whether an unclosed logical word at tokens[opIdx]
// (`.AND` or `AND` after a dot-ended token) is followed by a token that opens an
// operand (same rule as `.AND` in checkDotPropertyAccessWithBound).
func logicalOpOpensOperand(tokens []lexer.Token, opIdx int) bool {
	next := nextSignificantTokenIndex(tokens, opIdx+1)
	opens := next >= 0 && operandStart(tokens[next])
	if !opens && next >= 0 {
		switch tokens[next].Text {
		case "-", "+", "[", "++", "--":
			opens = true
		}
	}
	if after := opIdx + 1; after < len(tokens) && tokens[after].Type == lexer.TokenWhitespace {
		opens = opens || after+1 < len(tokens) && tokens[after+1].Type == lexer.TokenComment
	} else if after < len(tokens) {
		opens = opens || tokens[after].Type == lexer.TokenComment
	}
	return opens
}

// hasAdjacentIntSuffix reports whether tokens[k] is immediately followed
// (zero whitespace) by an integer TokenNumber, as when readDotOperatorOrBoolean
// splits a digit-bearing dotted segment like `.AND2_3` into `.AND` + `2` + `_3`.
func hasAdjacentIntSuffix(tokens []lexer.Token, k int) bool {
	if k < 0 || k+1 >= len(tokens) {
		return false
	}
	next := tokens[k+1]
	return next.Type == lexer.TokenNumber && !strings.ContainsAny(next.Text, ".eE") &&
		tokens[k].Offset+tokens[k].RuneLen() == next.Offset
}

// isUnclosedLogicalOpAt reports whether tokens[k] is a missing-closing-dot
// logical operator: either `.AND`/`.OR`/`.NOT` (`TokenUnknown`), or `AND`/`OR`/`NOT`
// (`TokenIdentifier`) immediately after an adjacent dot-ended `TokenUnknown`
// (`.p.` in `o.p.AND c`, `o.p.q.r.AND c`), not already closed by a trailing dot
// (`isGluedLogicalWord`), and followed by a token that opens an operand.
func isUnclosedLogicalOpAt(tokens []lexer.Token, k int) bool {
	if k < 0 || k >= len(tokens) {
		return false
	}
	t := tokens[k]
	switch t.Type {
	case lexer.TokenUnknown:
		if !strings.HasPrefix(t.Text, ".") || hasAdjacentIntSuffix(tokens, k) {
			return false
		}
		switch strings.ToUpper(t.Text[1:]) {
		case "AND", "OR", "NOT":
			return logicalOpOpensOperand(tokens, k)
		}
	case lexer.TokenIdentifier:
		if k == 0 || isGluedLogicalWord(tokens, k) {
			return false
		}
		prev := tokens[k-1]
		prevDotEnded := (prev.Type == lexer.TokenUnknown && strings.HasSuffix(prev.Text, ".")) ||
			isParityShiftedDotKeyword(tokens, k-1)
		if !prevDotEnded || prev.Offset+prev.RuneLen() != t.Offset {
			return false
		}
		switch strings.ToUpper(t.Text) {
		case "AND", "OR", "NOT":
			return logicalOpOpensOperand(tokens, k)
		}
	}
	return false
}

// hasMalformedAdjacentDotChain reports whether the contiguous (unspaced) dotted
// chain containing tokens[i] includes a malformed dot fragment (bare `.`, `..`,
// adjacent dot-ended + dot-started tokens like `Sub..GetPending`, or a trailing
// dot at the end of a multi-segment chain like `Orders.Sub.GetPending.` or
// `A.B.C.D.`). Stops at glued logical operator boundaries (`o.p.AND..T.`).
func hasMalformedAdjacentDotChain(tokens []lexer.Token, i int) bool {
	left := i
	for left > 0 && isDotChainToken(tokens[left-1]) &&
		tokens[left-1].Offset+tokens[left-1].RuneLen() == tokens[left].Offset {
		if isGluedLogicalWord(tokens, left-1) {
			break
		}
		left--
	}
	right := i
	for right+1 < len(tokens) && isDotChainToken(tokens[right+1]) &&
		tokens[right].Offset+tokens[right].RuneLen() == tokens[right+1].Offset {
		if isGluedLogicalWord(tokens, right+1) {
			break
		}
		right++
	}
	if right != i && tokens[right].Type == lexer.TokenUnknown && strings.HasSuffix(tokens[right].Text, ".") &&
		!(right+1 < len(tokens) && isGluedLogicalWord(tokens, right+1)) {
		return true
	}
	for k := left; k <= right; k++ {
		if tokens[k].Type != lexer.TokenUnknown {
			continue
		}
		if !validDotSegment(tokens[k].Text) {
			return true
		}
		if k > left && tokens[k-1].Type == lexer.TokenUnknown && strings.HasSuffix(tokens[k-1].Text, ".") {
			return true
		}
		if k < right && strings.HasSuffix(tokens[k].Text, ".") && tokens[k+1].Type != lexer.TokenIdentifier {
			return true
		}
	}
	return false
}

// dotAccessReceiverBefore reports whether the significant token before a
// `.name` fragment can end a receiver: an identifier, the `)` / `]` closing a
// call or subscript, a dot-member (`.p`), or an integer digit suffix continuing
// a dot-member (`.Sub1` lexed as `.Sub` + `1`).
func dotAccessReceiverBefore(tokens []lexer.Token, i int) bool {
	prev := previousSignificantTokenIndex(tokens, i-1)
	if prev < 0 {
		return false
	}
	t := tokens[prev]
	if t.Type == lexer.TokenNumber && !strings.ContainsAny(t.Text, ".eE") &&
		prev > 0 && tokens[prev-1].Offset+tokens[prev-1].RuneLen() == t.Offset && dotMemberAt(tokens, prev-1) {
		return true
	}
	// A member written with a dot is a receiver too: `o.p⏎.q`.
	return t.Type == lexer.TokenIdentifier ||
		(t.Type == lexer.TokenPunctuation && (t.Text == ")" || t.Text == "]")) ||
		t.Type == lexer.TokenUnknown && dotMemberAt(tokens, prev)
}

// checkDotPropertyAccess detects identifier.identifier patterns that look like
// property access using dot notation (common in other languages).
// SSL uses colon notation: object:property instead of object.property.
// Gotcha #8 in gotchas.md.
//
// A name with a dot in it that the file declares or takes as a code
// block's parameter is a name: SSL keeps the dot in it (`:DECLARE x.y;
// x.y := 5;` runs in the SSL runner, and `x:y` fails), so its uses are not
// reported. names is the declared half of namesBoundIn the whole file.
func checkDotPropertyAccess(tokens []lexer.Token, names map[string]bool) []Diagnostic {
	return checkDotPropertyAccessWithBound(tokens, names, nil)
}

func checkDotPropertyAccessWithBound(tokens []lexer.Token, names map[string]bool, extraBound map[string]bool) []Diagnostic {
	var diagnostics []Diagnostic
	unquotedPaths := unquotedPathTokensWithBound(tokens, extraBound)

	// Issue #56: skip dots inside :INCLUDE module paths. These can be deep
	// (e.g. :INCLUDE A.B.C.D;) and the lexer breaks them into Unknown
	// chunks like ".B.", so a single-token lookback is insufficient. Track
	// :INCLUDE statement scope explicitly. :INHERIT qualified base names
	// (:INHERIT Category.ScriptName;) get the same exemption (issue #149),
	// and so does a dotted :CLASS name, which the class is run under (the
	// SSL runner: `:CLASS T.Kid;` runs, and its method gives 42). A dotted
	// :PROCEDURE name is among names, as a call of it is.
	inInclude := false

	for i, token := range tokens {
		if token.Type == lexer.TokenKeyword {
			normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
			if normalized == "INCLUDE" || normalized == "INHERIT" || normalized == "CLASS" {
				inInclude = true
				continue
			}
		}
		if inInclude {
			if token.Type == lexer.TokenPunctuation && token.Text == ";" {
				inInclude = false
				continue
			}
			// Also handle the case where the trailing ';' is glued to the
			// last Unknown token (lexer emits ".D;" as one token).
			if token.Type == lexer.TokenUnknown && strings.HasSuffix(token.Text, ";") {
				inInclude = false
			}
			continue
		}

		// A parity-shifted `.t.`/`.f.` keyword glued before an unclosed logical
		// operator (`o.p.AND.r.s.t.OR c`, `o.p.AND.r.s.t.NOT c`) carries the
		// operator's leading dot; report unexpected_token here so fixing `AND.`
		// does not introduce unexpected_token on the next pass (A13).
		if isParityShiftedDotKeyword(tokens, i) && i+1 < len(tokens) && isUnclosedLogicalOpAt(tokens, i+1) {
			word := tokens[i+1]
			end := tokenEnd(token)
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range: Range{
					Start: Position{Line: end.Line, Character: end.Character - 1},
					End:   tokenEnd(word),
				},
				Message: fmt.Sprintf("Unexpected '.%s' - the operator is written '.%s.', with a closing dot", word.Text, strings.ToUpper(word.Text)),
				Code:    CodeUnexpectedToken,
			})
			continue
		}

		// Look for valid dot-access TokenUnknown fragments (excluding malformed
		// trailing-dot tokens like `o.prop.;` which stay with unknown_token).
		if !isDotPropertyToken(tokens, i) {
			continue
		}

		rest := token.Text[1:]
		propName := extractIdentifier(rest)

		// A name of a declaration list split at its dot (`:DECLARE a .b;`)
		// is no member: no colon makes it SSL (the SSL runner: "Expected ;,
		// found :" for `:DECLARE a :b;`). Checked before `.AND`/`.OR`/`.NOT`
		// so `:DECLARE o.AND /* note; ;` is never mistaken for an operator.
		if head, ok := declaredNameBefore(tokens, i); ok {
			if previousSignificantTokenIndex(tokens, i-1) != i-1 {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  fmt.Sprintf("Unexpected '%s' - a dotted name in '%s' is written with no space before its dot", token.Text, strings.ToUpper(head)),
					Code:     CodeUnexpectedToken,
				})
			}
			continue
		}
		// Preceded by a receiver: a name, or a call or subscript result
		// (`GetObj().Name`, `aRows[1].Name`, issue #255). An unquoted
		// ExecFunction/DoProc path is execfunction_missing_quotes' finding,
		// with the fix-it message, so it is not reported twice.
		// `.AND` with no closing dot is the operator misspelt, no member
		// (the SSL runner: "Unexpected character '.'"): `object:AND` would
		// be wrong advice, and its fix another error.
		switch strings.ToUpper(rest) {
		case "AND", "OR", "NOT":
			// A sign or a `[` may open an operand too (`b .AND-1 < 0`,
			// `b .AND [x] == "x"`): the colon would give a member AND
			// nobody has ("Invalid property: AND").
			// So may `++` or `--` (`b .AND ++n`); and a comment straight
			// after the word (`b .AND /* k; */ c`) leaves no member a
			// colon could mend.
			if hasAdjacentIntSuffix(tokens, i) {
				break
			}
			next := nextSignificantTokenIndex(tokens, i+1)
			opens := next >= 0 && (operandStart(tokens[next]) || slices.Contains([]string{"-", "+", "[", "++", "--"}, tokens[next].Text))
			if after := i + 1; after < len(tokens) && tokens[after].Type == lexer.TokenWhitespace {
				opens = opens || after+1 < len(tokens) && tokens[after+1].Type == lexer.TokenComment
			} else if after < len(tokens) {
				opens = opens || tokens[after].Type == lexer.TokenComment
			}
			if !opens {
				break // `o.and;`: a member written with a dot
			}
			if dotAccessReceiverBefore(tokens, i) {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  fmt.Sprintf("Unexpected '%s' - the operator is written '%s.', with a closing dot", token.Text, strings.ToUpper(token.Text)),
					Code:     CodeUnexpectedToken,
				})
			}
			continue
		}
		if dotAccessReceiverBefore(tokens, i) && !unquotedPaths[i] && !names[dottedNameAround(tokens, i)] {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  fmt.Sprintf("SSL uses colon ':' for property access, not dot '.'. Use 'object:%s' instead of 'object.%s'", propName, propName),
				Code:     CodeDotPropertyAccess,
			})
		}
		if strings.HasSuffix(token.Text, ".") && i+1 < len(tokens) && isUnclosedLogicalOpAt(tokens, i+1) && dotAccessReceiverBefore(tokens, i) {
			word := tokens[i+1]
			end := tokenEnd(token)
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range: Range{
					Start: Position{Line: end.Line, Character: end.Character - 1},
					End:   tokenEnd(word),
				},
				Message: fmt.Sprintf("Unexpected '.%s' - the operator is written '.%s.', with a closing dot", word.Text, strings.ToUpper(word.Text)),
				Code:    CodeUnexpectedToken,
			})
		}
	}

	return diagnostics
}

// declaredNameBefore reports whether tokens[i] follows a name a
// declaration list declares (`:DECLARE a, b`, `:PUBLIC`, `:PARAMETERS`,
// :DEFAULT's first, :FOR's variable), and the list's keyword.
func declaredNameBefore(tokens []lexer.Token, i int) (string, bool) {
	name := previousSignificantTokenIndex(tokens, i-1)
	if name < 0 || tokens[name].Type != lexer.TokenIdentifier {
		return "", false
	}
	before := previousSignificantTokenIndex(tokens, name-1)
	for before >= 0 && tokens[before].Text == "," {
		// Back to the statement's keyword, past the names and defaults.
		for before--; before >= 0 && tokens[before].Text != ";" && tokens[before].Type != lexer.TokenKeyword; before-- {
		}
		if before < 0 || tokens[before].Type != lexer.TokenKeyword {
			return "", false
		}
		if word := strings.ToUpper(tokens[before].Text); word != ":DECLARE" && word != ":PUBLIC" && word != ":PARAMETERS" {
			return "", false
		}
	}
	if before < 0 || tokens[before].Type != lexer.TokenKeyword {
		return "", false
	}
	switch word := strings.ToUpper(tokens[before].Text); word {
	case ":DECLARE", ":PUBLIC", ":PARAMETERS", ":DEFAULT", ":FOR":
		return word, true
	}
	return "", false
}

// dotMemberAt reports whether tokens[i] is a `.Name` written after a
// receiver (`o.Name`), the shape dot_property_access reports.
func dotMemberAt(tokens []lexer.Token, i int) bool {
	t := tokens[i]
	return t.Type == lexer.TokenUnknown && strings.HasPrefix(t.Text, ".") &&
		extractIdentifier(t.Text[1:]) == t.Text[1:] && len(t.Text) > 1 &&
		dotAccessReceiverBefore(tokens, i)
}

// extractIdentifier extracts the identifier portion from the start of a string.
func extractIdentifier(s string) string {
	if s == "" || !isASCIILetter(s[0]) && s[0] != '_' {
		return ""
	}
	end := 1
	for end < len(s) && isIdentifierChar(s[end]) {
		end++
	}
	return s[:end]
}

// checkClassInstantiationSyntax detects ClassName() patterns for SSL built-in classes.
// SSL uses curly braces for class instantiation: Email{}, SSLRegex{}, etc.
// Gotcha #15 in gotchas.md.
func checkClassInstantiationSyntax(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier {
			continue
		}

		// Check if this identifier is a class name
		originalName, isClass := constants.CanonicalClassName(token.Text)
		if !isClass {
			continue
		}

		// Skip qualified access: oSvc:Email(...) is a member call on a user
		// object, not an instantiation of the built-in class.
		if prevIdx := previousSignificantTokenIndex(tokens, i-1); prevIdx >= 0 {
			p := tokens[prevIdx]
			if p.Type == lexer.TokenPunctuation && p.Text == ":" {
				continue
			}
		}

		// Look ahead for '(' (skip whitespace)
		for j := i + 1; j < len(tokens); j++ {
			if tokens[j].Type == lexer.TokenWhitespace || tokens[j].Type == lexer.TokenComment {
				continue
			}
			if tokens[j].Type == lexer.TokenPunctuation && tokens[j].Text == "(" {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  fmt.Sprintf("SSL built-in class '%s' uses curly braces for instantiation: '%s{}' not '%s()'", originalName, originalName, originalName),
					Code:     CodeClassInstantiationCurly,
				})
			}
			break
		}
	}

	return diagnostics
}

// checkCreateUdObjectBuiltinClassMisuse detects CreateUdObject("BuiltInClass")
// patterns. The source guide reserves CreateUdObject string dispatch for
// user-defined :CLASS objects; built-in classes must use curly braces.
func checkCreateUdObjectBuiltinClassMisuse(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type != lexer.TokenIdentifier || !strings.EqualFold(token.Text, "CreateUdObject") {
			continue
		}
		// oFactory:CreateUdObject("Email") is a method on some receiver,
		// not the builtin (D10: member access never warns; #258).
		if prevIdx := previousSignificantTokenIndex(tokens, i-1); prevIdx >= 0 &&
			tokens[prevIdx].Type == lexer.TokenPunctuation && tokens[prevIdx].Text == ":" {
			continue
		}
		if IsDotGluedName(tokens, i) {
			continue
		}

		openParenIdx := nextSignificantTokenIndex(tokens, i+1)
		if openParenIdx < 0 || tokens[openParenIdx].Type != lexer.TokenPunctuation || tokens[openParenIdx].Text != "(" {
			continue
		}

		argStarts, argEnds, closeIdx := parseTopLevelCallArguments(tokens, openParenIdx)
		if closeIdx < 0 || len(argStarts) == 0 || len(argEnds) == 0 {
			continue
		}

		argStart := argStarts[0]
		argEnd := argEnds[0]
		if argStart < 0 || argEnd != argStart || tokens[argStart].Type != lexer.TokenString {
			continue
		}

		className := strings.TrimSpace(unquoteSSLString(tokens[argStart].Text))
		if className == "" || !constants.IsSSLClass(className) {
			continue
		}

		// CreateUdObject makes an instance of a script's :CLASS; a built-in
		// class's name sends it looking for a script of that name, which
		// fails when it runs (the SSL runner: "There is no script with
		// name"). The message says what makes one instead.
		className, _ = constants.CanonicalClassName(className)
		message := fmt.Sprintf("CreateUdObject makes an instance of a script's class: with the built-in class '%s' it looks for a script of that name and fails when it runs; construct it with curly braces, '%s{…}'", className, className)
		switch {
		case strings.EqualFold(className, "SSLExpando"):
			message = "CreateUdObject() with no argument makes an SSLExpando; with the name 'SSLExpando' it looks for a script of that name and fails when it runs"
		case constants.ConstructorTakes(className, 0):
			message = fmt.Sprintf("CreateUdObject makes an instance of a script's class: with the built-in class '%s' it looks for a script of that name and fails when it runs; construct it with curly braces, '%s{}'", className, className)
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(tokens[argStart]),
			Message:  message,
			Code:     CodeCreateUdObjectBuiltinMisuse,
		})
	}

	return diagnostics
}

// netDerivedRHS reports whether an assignment's right-hand side (starting
// after the `:=`, ending at the statement's `;`) produces a value from the
// .NET interop surface: a colon member call (oInt:ToByteArray()) or a
// LimsNetConnect/LimsNetCast result. Such values may be 0-based collections
// (issue #166).
func netDerivedRHS(tokens []lexer.Token, start int) bool {
	for j := start; j < len(tokens); j++ {
		t := tokens[j]
		if t.Type == lexer.TokenPunctuation && t.Text == ";" {
			break
		}
		if t.Type == lexer.TokenPunctuation && t.Text == ":" {
			return true
		}
		if t.Type == lexer.TokenIdentifier {
			upper := strings.ToUpper(t.Text)
			if upper == "LIMSNETCONNECT" || upper == "LIMSNETCAST" {
				return true
			}
		}
	}
	return false
}

// zeroSubscript is one literal `0` subscript found in the expression tree.
type zeroSubscript struct {
	// base is the identifier at the root of the subscripted receiver
	// (`aRows` in `aRows[1][0]`), or "" when the receiver is reached
	// through member access.
	base string
	// member is true when the receiver is reached through `:` member
	// access (`dataSet:Tables[0]`).
	member bool
	// dataTables is true when the receiver chain passes through a
	// `:Tables` member: the .NET DataSet's table collection and the
	// DataTable members reached from it, all 0-based (issue #304).
	dataTables bool
}

// throughTablesMember reports whether a subscript receiver's member chain
// passes through a `:Tables` member (`ds:Tables[0]`,
// `ds:Tables[0]:Rows[0]`). No SSL built-in class has a Tables member; it
// is the .NET DataSet's 0-based table collection, so index 0 there and on
// the DataTable members reached from it is valid (issue #304).
func throughTablesMember(e *parser.Expr) bool {
	for e != nil {
		if e.Kind == parser.ExprMember && strings.EqualFold(e.Name, "Tables") {
			return true
		}
		switch e.Kind {
		case parser.ExprMember, parser.ExprIndex, parser.ExprCall:
			if len(e.Children) == 0 {
				return false
			}
			e = e.Children[0]
		default:
			return false
		}
	}
	return false
}

// collectZeroSubscripts records every subscript that is exactly the
// literal `0`, in every dimension of `a[i, j]` and `a[i][j]`, keyed by the
// literal's token index. Receivers that are calls, groups, or anything
// else without a provable SSL-array reading are skipped: unknown is never
// evidence.
func collectZeroSubscripts(tokens []lexer.Token, stmts []parser.StatementExprs) map[int]zeroSubscript {
	found := make(map[int]zeroSubscript)
	var walk func(e *parser.Expr)
	walk = func(e *parser.Expr) {
		if e == nil {
			return
		}
		if e.Kind == parser.ExprIndex && len(e.Children) > 1 {
			recv := e.Children[0]
			for recv.Kind == parser.ExprIndex && len(recv.Children) > 0 {
				recv = recv.Children[0]
			}
			var site zeroSubscript
			ok := true
			switch recv.Kind {
			case parser.ExprIdentifier:
				site.base = strings.ToUpper(recv.Name)
			case parser.ExprMember:
				site.member = true
				site.dataTables = throughTablesMember(recv)
			case parser.ExprArrayLiteral:
				// `{1, 2}[0]`: an SSL array, whatever it holds.
			case parser.ExprLiteral:
				// `"abc"[0]`, `[abc][0]`: a string position, 1-based.
				ok = recv.Start >= 0 && recv.Start < len(tokens) && tokens[recv.Start].Type == lexer.TokenString
			default:
				ok = false
			}
			if ok {
				for _, sub := range e.Children[1:] {
					if at := zeroNumber(tokens, sub); at >= 0 {
						found[at] = site
					}
				}
			}
		}
		for _, c := range e.Children {
			walk(c)
		}
	}
	for i := range stmts {
		for _, e := range stmts[i].Exprs {
			walk(e)
		}
	}
	return found
}

// zeroNumber gives the token of a number literal that is zero, in
// brackets or after a sign too (`0.0`, `00`, `-0`, `(0)`: the SSL runner
// fails each as an index), or -1.
func zeroNumber(tokens []lexer.Token, e *parser.Expr) int {
	for len(e.Children) > 0 && (e.Kind == parser.ExprGroup || e.Kind == parser.ExprUnary && (e.Op == "-" || e.Op == "+")) {
		e = e.Children[0]
	}
	if e.Kind != parser.ExprLiteral || e.Start < 0 || e.Start >= len(tokens) || tokens[e.Start].Type != lexer.TokenNumber {
		return -1
	}
	if v, err := strconv.ParseFloat(tokens[e.Start].Text, 64); err != nil || v != 0 {
		return -1
	}
	return e.Start
}

// checkZeroBasedArrayIndex detects a literal `0` subscript. SSL arrays are
// 1-based, so index 0 on a native array is invalid (gotcha #5). The
// subscripts come from the expression tree, so every dimension of a
// multi-dimensional access is checked (issue #255). A value reached through
// `:` member access, or a variable whose most recent assignment was
// .NET-derived, may be a 0-based .NET collection — `dataSet:Tables[0]` is
// the prescribed form there — so those sites get an info-tier advisory
// instead of the error (issues #152/#166/#255). A code block's body is
// checked where the block stands, so a variable it names is what it is
// there (feature.diagnostics_pipeline A39); outer answers for a name the
// tokens do not assign, nil at the top of a file.
func checkZeroBasedArrayIndex(tokens []lexer.Token, stmts []parser.StatementExprs, outer func(string) bool, dotted map[string]bool) []Diagnostic {
	var diagnostics []Diagnostic

	sites := collectZeroSubscripts(tokens, stmts)
	hasBlock := slices.ContainsFunc(tokens, func(t lexer.Token) bool { return t.Type == lexer.TokenCodeBlock && strings.Contains(t.Text, "0") })
	if len(sites) == 0 && !hasBlock {
		return diagnostics
	}

	// Most recent assignment per variable (file order): true when the RHS
	// was .NET-derived, making a later [0] on that variable plausibly valid
	// (issue #166: aBytes := oInt:ToByteArray(); aBytes[0]). A procedure's
	// assignments are its own; another procedure's variable of the name
	// is not this one (the SSL runner: "Index was out of range").
	script, netDerived := map[string]bool{}, map[string]bool{}
	inProc := false
	derived := func(name string) bool {
		if v, ok := netDerived[name]; ok {
			return v
		}
		if inProc {
			return script[name]
		}
		return outer != nil && outer(name)
	}

	for i, token := range tokens {
		if token.Type == lexer.TokenKeyword {
			switch strings.ToUpper(token.Text) {
			case ":PROCEDURE":
				if !inProc {
					script = netDerived
				}
				inProc, netDerived = true, map[string]bool{}
			case ":ENDPROC":
				inProc, netDerived = false, script
			}
		}
		// A procedure's :PARAMETERS or :DECLARE makes the name its own,
		// a new variable the script's assignment does not reach.
		if inProc && token.Type == lexer.TokenIdentifier {
			if k := previousSignificantTokenIndex(tokens, i-1); k >= 0 && (tokens[k].Text == "," || tokens[k].Type == lexer.TokenKeyword) && declaresHere(tokens, k) {
				netDerived[strings.ToUpper(token.Text)] = false
			}
		}
		// Track `ident := RHS;` assignments (property assignments
		// obj:Prop := ... track the object's member, not a variable — skip).
		if token.Type == lexer.TokenIdentifier {
			if n := nextSignificantTokenIndex(tokens, i+1); n >= 0 &&
				tokens[n].Type == lexer.TokenOperator && tokens[n].Text == ":=" {
				if k := previousSignificantTokenIndex(tokens, i-1); !(k >= 0 &&
					tokens[k].Type == lexer.TokenPunctuation && tokens[k].Text == ":") {
					netDerived[strings.ToUpper(token.Text)] = netDerivedRHS(tokens, n+1)
				}
			}
		}

		if token.Type == lexer.TokenCodeBlock && strings.Contains(token.Text, "0") {
			if bodies := codeBlockBodies(tokens[i : i+1]); len(bodies) > 0 {
				// A block's parameter is a variable of its own, whatever
				// the script assigned to its name (the SSL runner: "Index
				// was out of range" for `{|aB| aB[0]}` where aB held a
				// member call's value).
				var params []parser.VariableInfo
				var blockParams map[string]bool
				if block := readCodeBlock(token); block != nil {
					params = block.Parameters
					blockParams = codeBlockHeaderParams(block)
				}
				inBlock := func(name string) bool {
					if strings.Contains(name, ".") && blockParams[strings.ToLower(name)] {
						return false
					}
					return !slices.ContainsFunc(params, func(v parser.VariableInfo) bool { return strings.EqualFold(v.Name, name) }) && derived(name)
				}
				dotted := mergeNameMaps(dotted, blockParams)
				body := bodies[0]
				if joined := joinDottedNamesWith(body, dotted); joined != nil {
					body = joined
				}
				diagnostics = append(diagnostics, checkZeroBasedArrayIndex(body, parser.ExtractValueExpressions(body), inBlock, dotted)...)
			}
		}
		site, ok := sites[i]
		if !ok || site.dataTables {
			continue
		}
		if site.member || derived(site.base) {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityInfo,
				Range:    tokenToRange(token),
				Message:  "Index 0 on a .NET-derived value may be valid — .NET collections are 0-based. Native SSL arrays are 1-based; verify which one this is.",
				Code:     CodeZeroBasedArrayIndex,
			})
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(token),
			Message:  "SSL arrays are 1-based; index 0 is invalid. Use index 1 for the first element.",
			Code:     CodeZeroBasedArrayIndex,
		})
	}

	return diagnostics
}

// checkNamedSQLParamsWithWrongFunction detects ?varName? syntax used with
// functions that don't support named parameters.
// Per the SSL style guide, only SQLExecute supports ?varName? syntax.
// Gotcha #7 in gotchas.md.
func checkNamedSQLParamsWithWrongFunction(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// Build sets of functions that don't support ?varName? named params:
	// positional '?' functions and '@name' functions (GetSSLDataset).
	parameterizedFuncs := make(map[string]bool)
	for _, fn := range constants.ParameterizedSQLFunctions {
		parameterizedFuncs[strings.ToUpper(fn)] = true
	}
	namedAtFuncs := make(map[string]bool)
	for _, fn := range constants.NamedAtSQLFunctions {
		namedAtFuncs[strings.ToUpper(fn)] = true
	}

	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier {
			continue
		}

		// Check if this is a non-SQLExecute SQL function
		upperFn := strings.ToUpper(token.Text)
		if !parameterizedFuncs[upperFn] && !namedAtFuncs[upperFn] {
			continue
		}
		// A member call (oDb:RunSQL(...)) is the object's own method, not
		// the built-in (DECISIONS.md D10).
		if prev := previousSignificantTokenIndex(tokens, i-1); prev >= 0 &&
			tokens[prev].Type == lexer.TokenPunctuation && tokens[prev].Text == ":" {
			continue
		}
		if IsDotGluedName(tokens, i) {
			continue
		}

		funcName := token.Text

		// Look ahead for '(' then find the first string argument
		inCall := false
		parenDepth := 0
		for j := i + 1; j < len(tokens); j++ {
			t := tokens[j]

			if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
				continue
			}

			if t.Type == lexer.TokenPunctuation && t.Text == "(" {
				if !inCall {
					inCall = true
				}
				parenDepth++
				continue
			}

			if t.Type == lexer.TokenPunctuation && t.Text == ")" {
				parenDepth--
				if parenDepth <= 0 {
					break
				}
				continue
			}

			// Found a string in the function call
			if inCall && parenDepth == 1 && t.Type == lexer.TokenString {
				// Check for named parameters in this string
				content := t.Text
				if len(content) >= 2 {
					content = content[1 : len(content)-1] // Remove quotes
				}
				placeholders := ParseSQLPlaceholders(content)
				// A literal that is the whole argument is the SQL that runs,
				// and a `?name?` in a quoted value of it is text (InSQLQuote);
				// in a piece of joined text the quotes may pair otherwise.
				whole := builtinArgument(tokens, j)
				for _, ph := range placeholders {
					if ph.IsNamed && !(whole && InSQLQuote(content, ph.Start)) {
						msg := fmt.Sprintf("Named SQL parameter '?%s?' not supported by '%s'. Use positional '?' with value array, or use 'SQLExecute' for named parameters.", ph.Name, funcName)
						if namedAtFuncs[upperFn] {
							msg = fmt.Sprintf("Named SQL parameter '?%s?' not supported by '%s'. Use '@name' parameters with parallel name and value arrays, or use 'SQLExecute' for '?var?' parameters.", ph.Name, funcName)
						}
						diagnostics = append(diagnostics, Diagnostic{
							Severity: SeverityError,
							Range:    tokenToRange(t),
							Message:  msg,
							Code:     CodeNamedSqlParamUnsupported,
						})
						break // One warning per string is enough
					}
				}
				break // Only check first string argument
			}
		}
	}

	return diagnostics
}

// checkComplexSQLPlaceholders warns when SQLExecute calls contain named placeholders
// with complex expressions (property access, array indexing, function calls).
// These are evaluated on every query execution and should be pre-computed into variables.
// Gotcha #20 in gotchas.md.
func checkComplexSQLPlaceholders(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier {
			continue
		}

		if !strings.EqualFold(token.Text, "SQLExecute") || isMemberName(tokens, i) {
			continue
		}

		// Look ahead for '(' then find the first string argument
		inCall := false
		parenDepth := 0
		for j := i + 1; j < len(tokens); j++ {
			t := tokens[j]

			if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
				continue
			}

			if t.Type == lexer.TokenPunctuation && t.Text == "(" {
				if !inCall {
					inCall = true
				}
				parenDepth++
				continue
			}

			if t.Type == lexer.TokenPunctuation && t.Text == ")" {
				parenDepth--
				if parenDepth <= 0 {
					break
				}
				continue
			}

			// Found a string in the function call — check its placeholders
			if inCall && parenDepth == 1 && t.Type == lexer.TokenString {
				content := t.Text
				if len(content) >= 2 {
					content = content[1 : len(content)-1]
				}
				placeholders := ParseSQLPlaceholders(content)
				for _, ph := range placeholders {
					if ph.IsNamed && !isSimpleNamedPlaceholder(ph.Name) {
						diagnostics = append(diagnostics, Diagnostic{
							Severity: SeverityInfo,
							Range:    stringContentRange(t, ph.Start, len(ph.Name)+2),
							Message:  fmt.Sprintf("Complex expression '?%s?' in SQLExecute placeholder is evaluated on every execution. Pre-compute into a variable for better performance.", ph.Name),
							Code:     CodeComplexSqlPlaceholder,
						})
					}
				}
				break // Only check first string argument
			}
		}
	}

	return diagnostics
}

// asciiUpper upper-cases ASCII letters only, so the result has exactly the
// byte length and offsets of s — safe to slice by offsets computed on s.
func asciiUpper(s string) string {
	b := []byte(s)
	for i, c := range b {
		if c >= 'a' && c <= 'z' {
			b[i] = c - ('a' - 'A')
		}
	}
	return string(b)
}

// stringContentRange returns the source range of the `length` bytes that
// start at byte offset `start` of a string token's content (the text
// between its delimiters). The offsets are bytes, as ParseSQLPlaceholders
// reports them; the range is in rune columns like every other range, so
// non-ASCII text earlier in the string does not move it (issue #379). A
// multi-line string is handled: the line advances past every newline
// before the offset, and the character restarts from that line's first
// column (issue #255 — the range used to stay on the token's first line,
// past its end).
func stringContentRange(tok lexer.Token, start, length int) Range {
	line := tok.Line - 1
	// The content follows the one-byte opening delimiter.
	content := ""
	if len(tok.Text) > 0 {
		content = tok.Text[1:]
	}
	start = max(0, min(start, len(content)))
	end := max(start, min(start+length, len(content)))
	before := content[:start]
	// tok.Column is 1-based; as a 0-based character it lands one past the
	// token start, on the first character of the content.
	char := tok.Column + utf8.RuneCountInString(before)
	if nl := strings.LastIndexByte(before, '\n'); nl >= 0 {
		line += strings.Count(before, "\n")
		char = utf8.RuneCountInString(before[nl+1:])
	}
	return Range{
		Start: Position{Line: line, Character: char},
		End:   Position{Line: line, Character: char + utf8.RuneCountInString(content[start:end])},
	}
}

// checkUDObjectArrayInClause detects UDObject property access in SQL IN clause
// array expansion placeholders. Using ?oObj:ArrayProp? directly in an IN clause
// causes runtime error "The current array has more than 1 dimmension." —
// the array must be copied to a local variable first. Scalar properties are fine
// outside IN clauses, so this only flags property-access placeholders inside IN(...).
func checkUDObjectArrayInClause(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for _, token := range tokens {
		if token.Type != lexer.TokenString {
			continue
		}

		content := token.Text
		if len(content) < 2 {
			continue
		}
		// Strip surrounding quotes
		content = content[1 : len(content)-1]

		// ASCII-only upper-casing keeps every byte offset aligned with
		// content: strings.ToUpper can change a string's byte length (a
		// Turkish dotless ı is two bytes but upper-cases to the one-byte I),
		// and slicing the result by a content offset panicked (issue #255).
		upper := asciiUpper(content)
		placeholders := ParseSQLPlaceholders(content)

		for _, ph := range placeholders {
			if !ph.IsNamed {
				continue
			}
			// Only flag property access (contains ':')
			if !strings.Contains(ph.Name, ":") {
				continue
			}
			// Check if this placeholder sits inside an IN(...) clause
			// Look backwards from the placeholder start for "IN" keyword
			prefix := strings.TrimRight(upper[:ph.Start], " \t")
			if !strings.HasSuffix(prefix, "(") {
				continue
			}
			prefix = strings.TrimRight(prefix[:len(prefix)-1], " \t")
			if !strings.HasSuffix(prefix, "IN") {
				continue
			}
			// Verify "IN" is not part of a longer word
			inStart := len(prefix) - 2
			if inStart > 0 {
				ch := prefix[inStart-1]
				if (ch >= 'A' && ch <= 'Z') || (ch >= 'a' && ch <= 'z') || ch == '_' {
					continue
				}
			}

			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range:    stringContentRange(token, ph.Start, len(ph.Name)+2),
				Message: fmt.Sprintf(
					"UDObject array property '?%s?' in IN clause causes runtime error "+
						"'The current array has more than 1 dimmension.' — "+
						"copy the array to a local variable first.",
					ph.Name,
				),
				Code: CodeUdObjectArrayInClause,
			})
		}
	}

	return diagnostics
}

// checkProcedureDeclarationSyntax flags two malformed procedure declarations:
//   - bare "PROCEDURE Name(...)" with no leading colon
//   - ":PROCEDURE Name(...)" with parentheses after the name
//
// Both shapes are common typos from users coming from C-style languages.
// SSL declares procedures as ":PROCEDURE Name;" and accepts arguments via a
// separate ":PARAMETERS ..." statement. Running this check ahead of
// checkDirectProcedureCalls ensures the user sees the syntax error rather
// than a misleading "custom procedures cannot be called directly" message.
func checkProcedureDeclarationSyntax(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i := 0; i < len(tokens); i++ {
		tok := tokens[i]
		isKeywordProc := tok.Type == lexer.TokenKeyword &&
			strings.EqualFold(strings.TrimPrefix(tok.Text, ":"), "PROCEDURE")
		isBareProc := tok.Type == lexer.TokenIdentifier && strings.EqualFold(tok.Text, "PROCEDURE")
		if !isKeywordProc && !isBareProc {
			continue
		}

		nameIdx := nextSignificantTokenIndex(tokens, i+1)
		if nameIdx < 0 || tokens[nameIdx].Type != lexer.TokenIdentifier {
			continue
		}

		// For the bare-PROCEDURE case, only flag if the user is actually
		// trying to declare a procedure: the name must be followed by `(`.
		// For the keyword case, the parens are the diagnostic trigger.
		parenIdx := nextSignificantTokenIndex(tokens, nameIdx+1)
		if parenIdx < 0 {
			continue
		}
		paren := tokens[parenIdx]
		if !(paren.Type == lexer.TokenPunctuation && paren.Text == "(") {
			continue
		}

		if isBareProc {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(tok),
				Message:  `Procedure declarations require a leading colon. Use ":PROCEDURE Name;" (no parentheses; declare arguments via ":PARAMETERS").`,
				Code:     CodeProcedureDeclarationSyntax,
			})
		} else {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(paren),
				Message:  `Procedure declarations don't take parentheses. Use ":PROCEDURE Name;" and declare arguments via ":PARAMETERS".`,
				Code:     CodeProcedureDeclarationSyntax,
			})
		}
	}

	return diagnostics
}

// procsByName holds a file's procedures by upper-case name.
type procsByName map[string][]parser.ProcedureInfo

func indexProcsByName(procs []parser.ProcedureInfo) procsByName {
	byName := make(procsByName, len(procs))
	for _, proc := range procs {
		upper := strings.ToUpper(proc.Name)
		byName[upper] = append(byName[upper], proc)
	}
	return byName
}

// checkDirectProcedureCalls detects attempts to call procedures directly.
// SSL requires DoProc("name", {params}) or ExecFunction("Module.name", {params}).
// Gotcha #1 in gotchas.md.
// Severity is tiered (issue #167): calling a procedure declared in this file
// is a definite misuse (error); an unknown bare callable cannot be
// distinguished from a vendor built-in missing from the published inventory
// (SetLocationSQLServer, LimsCleanUp, SetAMPM in SYSTEMINIT-era stock
// scripts), so it warns instead.
func checkDirectProcedureCalls(tokens []lexer.Token, inFileProcs procsByName) []Diagnostic {
	var diagnostics []Diagnostic
	// insideOwnProcedure reports whether a call on line `line` sits in the
	// body of the procedure it names. That is the shape of a procedure
	// wrapping a same-named built-in the published inventory does not
	// list, so the error tier's proof (the target is this file's
	// procedure) does not hold there (issue #304).
	insideOwnProcedure := func(upperName string, line int) bool {
		for _, proc := range inFileProcs[upperName] {
			if line > proc.StartLine && line <= proc.EndLine {
				return true
			}
		}
		return false
	}

	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier {
			continue
		}

		if constants.IsSSLFunction(token.Text) || constants.IsSSLClass(token.Text) {
			continue
		}

		previousIdx := previousSignificantTokenIndex(tokens, i-1)
		if previousIdx >= 0 {
			prev := tokens[previousIdx]
			if prev.Type == lexer.TokenPunctuation && prev.Text == ":" {
				continue
			}
		}

		upperName := strings.ToUpper(token.Text)
		if upperName == "DOPROC" || upperName == "EXECFUNCTION" || upperName == "EXECUDF" || upperName == "EVAL" {
			continue
		}

		// `bA AND (bB)` / `NOT (bA)`: a bare logical word in operator
		// position is diag.bare_logical_operator's finding, not a call
		// (issue #255).
		if bareLogicalOperatorPosition(tokens, i) {
			continue
		}

		for j := i + 1; j < len(tokens); j++ {
			if tokens[j].Type == lexer.TokenWhitespace || tokens[j].Type == lexer.TokenComment {
				continue
			}
			if tokens[j].Type == lexer.TokenPunctuation && tokens[j].Text == "(" {
				isDeclaration := false
				for k := i - 1; k >= 0; k-- {
					if tokens[k].Type == lexer.TokenWhitespace {
						if strings.Contains(tokens[k].Text, "\n") {
							break
						}
						continue
					}
					if tokens[k].Type == lexer.TokenKeyword {
						normalized := strings.ToUpper(strings.TrimPrefix(tokens[k].Text, ":"))
						if normalized == "PROCEDURE" {
							isDeclaration = true
						}
					}
					// Defense in depth: malformed "PROCEDURE Name(" (no leading
					// colon) is reported by checkProcedureDeclarationSyntax;
					// also recognise it here so the direct-call rule doesn't
					// double-fire on the same typo.
					if tokens[k].Type == lexer.TokenIdentifier &&
						strings.EqualFold(tokens[k].Text, "PROCEDURE") {
						isDeclaration = true
					}
					break
				}

				if !isDeclaration {
					severity := SeverityError
					message := fmt.Sprintf("Custom procedures cannot be called directly. Use DoProc(\"%s\", {args}) for same-file script procedures, ExecFunction(...) for external script procedures, or Me:/Base: inside classes.", token.Text)
					switch {
					case len(inFileProcs[upperName]) == 0:
						// Unknown callable: possibly an uncataloged vendor
						// built-in rather than a custom procedure (issue #167).
						severity = SeverityWarning
						message = fmt.Sprintf("'%s' is not a known built-in function or in-file procedure. If it is a custom procedure, dispatch it via DoProc/ExecFunction; if it is a legacy vendor built-in, this call is valid as written.", token.Text)
					case insideOwnProcedure(upperName, token.Line):
						// A procedure calling its own name: recursion
						// written C-style, or a wrapper around a same-named
						// vendor built-in (issue #304).
						severity = SeverityWarning
						message = fmt.Sprintf("'%s' is called inside its own procedure. If this is recursion, dispatch it via DoProc(\"%s\", {args}); if the procedure wraps a vendor built-in of the same name, this call is valid as written.", token.Text, token.Text)
					}
					diagnostics = append(diagnostics, Diagnostic{
						Severity: severity,
						Range:    tokenToRange(token),
						Message:  message,
						Code:     CodeDirectProcedureCall,
					})
				}
			}
			break
		}
	}

	return diagnostics
}

// validDotSegment reports whether s is a lexer TokenUnknown dot-led segment of
// a namespace path (`.Name` or `.Name.` where Name is a non-empty identifier;
// rejects bare `.` and double-dot `..`).
func validDotSegment(s string) bool {
	if len(s) < 2 || s[0] != '.' {
		return false
	}
	body := s[1:]
	body = strings.TrimSuffix(body, ".")
	return len(body) > 0 && extractIdentifier(body) == body
}

// unquotedPathEnd returns the index of the last token of an unquoted
// namespace path whose first `.segment` token is tokens[k], or -1 if the
// tokens do not form valid dot-separated identifier segments (`Billing.Tax.Rate`
// lexes as Billing, `.Tax.`, Rate; rejects trailing `.` and `..`).
func unquotedPathEnd(tokens []lexer.Token, k int) int {
	if k < 0 || k >= len(tokens) || tokens[k].Type != lexer.TokenUnknown || !validDotSegment(tokens[k].Text) {
		return -1
	}
	last := k
	for j := k + 1; j < len(tokens); j++ {
		prev := tokens[last]
		t := tokens[j]
		if prev.Offset+prev.RuneLen() != t.Offset {
			break
		}
		if strings.HasSuffix(prev.Text, ".") {
			if t.Type == lexer.TokenIdentifier {
				last = j
				continue
			}
			return -1
		}
		if t.Type == lexer.TokenUnknown && strings.HasPrefix(t.Text, ".") {
			if validDotSegment(t.Text) {
				last = j
				continue
			}
			return -1
		}
		if prev.Type != lexer.TokenIdentifier &&
			(t.Type == lexer.TokenIdentifier || t.Type == lexer.TokenNumber) {
			if t.Type == lexer.TokenNumber && strings.ContainsAny(t.Text, ".eE") {
				return -1
			}
			last = j
			continue
		}
		break
	}
	if strings.HasSuffix(tokens[last].Text, ".") {
		return -1
	}
	return last
}

// isKnownReceiverName reports whether name is a built-in SSL object receiver
// (Me, Base, Request, Response) or a declared/assigned variable in bound.
func isKnownReceiverName(name string, bound map[string]bool) bool {
	lower := strings.ToLower(name)
	switch lower {
	case "me", "base", "request", "response":
		return true
	}
	return bound[lower]
}

// boundNamesMap merges declared and assigned variable names in tokens into one
// lower-cased lookup set.
func boundNamesMap(tokens []lexer.Token) map[string]bool {
	declared, assigned := namesBoundIn(tokens)
	out := make(map[string]bool, len(declared)+len(assigned))
	for k := range declared {
		out[k] = true
	}
	for k := range assigned {
		out[k] = true
	}
	return out
}

// forEachUnquotedTargetPath calls fn for every unquoted dotted namespace path
// standing as the first argument of ExecFunction, DoProc, RunDS, or
// CreateUdObject. Built-in object receivers (Me, Base, Request, Response) and
// declared/assigned variables (in tokens or extraBound) stay with
// dot_property_access so property typos like `RunDS(Me.sDs)` or
// `ExecFunction(oCfg.ProcName)` are never mistaken for unquoted category paths.
// For RunDS and CreateUdObject, the path must also stand alone as the first
// argument (followed by ',' or ')').
func forEachUnquotedTargetPath(tokens []lexer.Token, extraBound map[string]bool, fn func(funcName string, startIdx, endIdx int)) {
	var localBound map[string]bool
	boundLoaded := false
	knownReceiver := func(name string) bool {
		if isKnownReceiverName(name, extraBound) {
			return true
		}
		if !boundLoaded {
			localBound = boundNamesMap(tokens)
			boundLoaded = true
		}
		return isKnownReceiverName(name, localBound)
	}

	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier {
			continue
		}
		upper := strings.ToUpper(token.Text)
		isDispatch := upper == "EXECFUNCTION" || upper == "DOPROC"
		isTarget := upper == "RUNDS" || upper == "CREATEUDOBJECT"
		if (!isDispatch && !isTarget) || isMemberName(tokens, i) {
			continue
		}
		if IsDotGluedName(tokens, i) {
			continue
		}
		openIdx := nextSignificantTokenIndex(tokens, i+1)
		if openIdx < 0 || tokens[openIdx].Type != lexer.TokenPunctuation || tokens[openIdx].Text != "(" {
			continue
		}
		j := nextSignificantTokenIndex(tokens, openIdx+1)
		if j < 0 || tokens[j].Type != lexer.TokenIdentifier {
			continue
		}
		k := j + 1
		if k >= len(tokens) || tokens[j].Offset+len(tokens[j].Text) != tokens[k].Offset ||
			tokens[k].Type != lexer.TokenUnknown || !validDotSegment(tokens[k].Text) {
			continue
		}
		last := unquotedPathEnd(tokens, k)
		if last < 0 {
			continue
		}
		var fullPath strings.Builder
		for idx := j; idx <= last; idx++ {
			fullPath.WriteString(tokens[idx].Text)
		}
		if knownReceiver(tokens[j].Text) || knownReceiver(fullPath.String()) {
			continue
		}
		if isTarget {
			after := nextSignificantTokenIndex(tokens, last+1)
			if after < 0 || tokens[after].Type != lexer.TokenPunctuation || (tokens[after].Text != "," && tokens[after].Text != ")") {
				continue
			}
		}
		fn(token.Text, j, last)
	}
}

// unquotedPathTokens marks the tokens of every unquoted ExecFunction /
// DoProc / RunDS / CreateUdObject namespace path (execfunction_missing_quotes),
// so other rules leave its segments to that finding — `Billing` and `Rate` in
// `ExecFunction(Billing.Tax.Rate)` are not undeclared variables or dot property
// accesses (issue #328).
func unquotedPathTokens(tokens []lexer.Token) map[int]bool {
	return unquotedPathTokensWithBound(tokens, nil)
}

func unquotedPathTokensWithBound(tokens []lexer.Token, extraBound map[string]bool) map[int]bool {
	marked := map[int]bool{}
	forEachUnquotedTargetPath(tokens, extraBound, func(_ string, startIdx, endIdx int) {
		for k := startIdx; k <= endIdx; k++ {
			marked[k] = true
		}
	})
	return marked
}

// checkMissingQuotesInExecFunction detects unquoted dotted namespace paths
// in ExecFunction, DoProc, RunDS, and CreateUdObject calls.
// Related to Gotcha #8 (dot notation).
func checkMissingQuotesInExecFunction(tokens []lexer.Token) []Diagnostic {
	return checkMissingQuotesInExecFunctionWithBound(tokens, nil)
}

func checkMissingQuotesInExecFunctionWithBound(tokens []lexer.Token, extraBound map[string]bool) []Diagnostic {
	var diagnostics []Diagnostic
	forEachUnquotedTargetPath(tokens, extraBound, func(funcName string, startIdx, endIdx int) {
		t := tokens[startIdx]
		last := tokens[endIdx]
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range: Range{
				Start: Position{Line: t.Line - 1, Character: t.Column - 1},
				End:   Position{Line: last.Line - 1, Character: last.Column - 1 + last.RuneLen()},
			},
			Message: fmt.Sprintf("Namespace path must be quoted: %s(\"Module.Procedure\", ...) not %s(Module.Procedure, ...)", funcName, funcName),
			Code:    CodeExecFunctionMissingQuotes,
		})
	})
	return diagnostics
}

// checkClassContextRules validates class-specific constraints from the updated style guide.
func checkClassContextRules(tokens []lexer.Token, procedures []parser.ProcedureInfo) []Diagnostic {
	var diagnostics []Diagnostic

	var classTokens []lexer.Token
	inline := InlineBodyAt(tokens) // text, not code (the SSL runner)
	for _, token := range tokens {
		if token.Type == lexer.TokenKeyword && !inline(tokenToRange(token).Start) &&
			strings.ToUpper(strings.TrimPrefix(token.Text, ":")) == "CLASS" {
			classTokens = append(classTokens, token)
		}
	}

	if len(classTokens) == 0 {
		for _, proc := range procedures {
			if strings.EqualFold(proc.Name, "Constructor") {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityWarning,
					Range: Range{
						Start: Position{Line: proc.StartLine - 1, Character: 0},
						End:   Position{Line: proc.StartLine - 1, Character: len(proc.Name)},
					},
					Message: "'Constructor' is only meaningful inside a ':CLASS' definition",
					Code:    CodeConstructorOutsideClass,
				})
			}
		}
		return diagnostics
	}

	if len(classTokens) > 1 {
		for _, token := range classTokens[1:] {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  "Only one ':CLASS' definition is allowed per file",
				Code:     CodeOneClassPerFile,
			})
		}
	}

	classStartLine := classTokens[0].Line
	if !IsClassFile(tokens) {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(classTokens[0]),
			Message:  "A file is either a ':CLASS' definition or a script; ':CLASS' must be the first significant statement",
			Code:     CodeClassOrScript,
		})
	}

	diagnostics = append(diagnostics, checkClassMemberOrder(tokens, classTokens[0])...)

	for _, proc := range procedures {
		isClassMethod := proc.StartLine > classStartLine
		if strings.EqualFold(proc.Name, "Constructor") && !isClassMethod {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range: Range{
					Start: Position{Line: proc.StartLine - 1, Character: 0},
					End:   Position{Line: proc.StartLine - 1, Character: len(proc.Name)},
				},
				Message: "'Constructor' is only meaningful inside a ':CLASS' definition",
				Code:    CodeConstructorOutsideClass,
			})
		}
	}

	classMethodRanges := make([]parser.ProcedureInfo, 0, len(procedures))
	for _, proc := range procedures {
		if proc.StartLine > classStartLine {
			classMethodRanges = append(classMethodRanges, proc)
		}
	}

	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier || !strings.EqualFold(token.Text, "DoProc") {
			continue
		}
		// `oRunner:DoProc("Task")` calls a method of that object which
		// happens to be named DoProc, not the function.
		if isMemberName(tokens, i) {
			continue
		}

		if parser.FindProcedureAtLine(classMethodRanges, token.Line) == nil {
			continue
		}

		for j := i + 1; j < len(tokens); j++ {
			if tokens[j].Type == lexer.TokenWhitespace || tokens[j].Type == lexer.TokenComment {
				continue
			}
			if tokens[j].Type == lexer.TokenPunctuation && tokens[j].Text == "(" {
				// Only a string-literal target without a '.' qualifier is
				// provably a class-local/base call; qualified
				// "Category.Script.Procedure" references to deployed
				// procedures are valid inside class methods, and
				// non-literal targets are not provable (issue #151,
				// ssl-style-guide#49).
				if isUnqualifiedStringTarget(tokens, j+1) {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(token),
						Message:  "Unqualified DoProc targets are a compile-time error inside class methods. Use Me:MethodName() / Base:MethodName(), or a fully qualified \"Category.Script.Procedure\" reference for a deployed procedure.",
						Code:     CodeDoProcInClass,
					})
				}
			}
			break
		}
	}

	diagnostics = append(diagnostics, checkUnqualifiedFieldAssignment(tokens, classStartLine, classMethodRanges)...)

	for _, proc := range classMethodRanges {
		if !strings.EqualFold(proc.Name, "Constructor") {
			continue
		}

		for i := range tokens {
			token := tokens[i]
			if token.Line < proc.StartLine || token.Line > proc.EndLine {
				continue
			}
			if token.Type != lexer.TokenKeyword ||
				strings.ToUpper(strings.TrimPrefix(token.Text, ":")) != "RETURN" {
				continue
			}

			hasReturnValue := false
			for j := i + 1; j < len(tokens); j++ {
				next := tokens[j]
				if next.Line > proc.EndLine {
					break
				}
				if next.Type == lexer.TokenWhitespace || next.Type == lexer.TokenComment {
					continue
				}
				if next.Type == lexer.TokenPunctuation && next.Text == ";" {
					break
				}
				hasReturnValue = true
				break
			}

			if hasReturnValue {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':RETURN' inside a Constructor cannot return a value",
					Code:     CodeConstructorReturnValue,
				})
			}
		}
	}

	return diagnostics
}

// checkUnqualifiedFieldAssignment flags bare uses of a class field inside
// a class method. Inside a method a bare identifier follows ordinary
// variable lookup — local, then the callers' scopes, then publics — and
// never reaches the :DECLAREd field (ssl-style-guide field_access_via_me).
// So a bare write (`nTotal := 0`, `nTotal++`, `aItems[1] := x`) leaves the
// field unchanged (unqualified_field_assignment), and a bare read
// (`:RETURN nTotal`) raises `Variable [nTotal] is undefined!` or silently
// reads someone else's variable (unqualified_field_read, issue #260). The
// fix for both is `Me:fieldName`.
//
// Targets and reads come from the expression tree (issue #255), so every
// assignment form is seen: plain and compound assignment, chained
// assignment, `++`/`--`, element writes, and `:FOR` loop variables.
func checkUnqualifiedFieldAssignment(tokens []lexer.Token, classStartLine int, classMethodRanges []parser.ProcedureInfo) []Diagnostic {
	var diagnostics []Diagnostic
	if classStartLine <= 0 || len(classMethodRanges) == 0 {
		return diagnostics
	}

	// First method's start line bounds the class-body field region.
	firstMethodStart := classMethodRanges[0].StartLine
	for _, m := range classMethodRanges {
		if m.StartLine < firstMethodStart {
			firstMethodStart = m.StartLine
		}
	}

	// Collect class fields: identifiers appearing on :DECLARE lines
	// between the :CLASS line and the first method's start.
	fields := make(map[string]bool)
	for i, tok := range tokens {
		if tok.Type != lexer.TokenKeyword {
			continue
		}
		if tok.Line <= classStartLine || tok.Line >= firstMethodStart {
			continue
		}
		if strings.ToUpper(strings.TrimPrefix(tok.Text, ":")) != "DECLARE" {
			continue
		}
		// Collect identifiers on the same logical declaration (until ';').
		for j := i + 1; j < len(tokens); j++ {
			t := tokens[j]
			if t.Type == lexer.TokenPunctuation && t.Text == ";" {
				break
			}
			if t.Type == lexer.TokenIdentifier {
				fields[strings.ToUpper(t.Text)] = true
			}
		}
	}
	if len(fields) == 0 {
		return diagnostics
	}

	builtins := buildBuiltinSet()
	stmts := parser.ExtractStatementExpressions(tokens)

	for _, proc := range classMethodRanges {
		// The method's tokens and statements, found by line: the tokens
		// are in line order and the statements in token order, so a
		// method costs its own length and not the file's.
		lo := sort.Search(len(tokens), func(i int) bool { return tokens[i].Line >= proc.StartLine })
		hi := sort.Search(len(tokens), func(i int) bool { return tokens[i].Line > proc.EndLine })
		firstStmt := sort.Search(len(stmts), func(si int) bool { return stmts[si].Start >= lo })

		// Method-local names (:DECLARE / :PARAMETERS / :PUBLIC inside the
		// method) shadow the field: the bare name is then evidently the
		// author's own variable.
		locals := make(map[string]bool)
		for i := lo; i < hi; i++ {
			tok := tokens[i]
			if tok.Type != lexer.TokenKeyword {
				continue
			}
			norm := strings.ToUpper(strings.TrimPrefix(tok.Text, ":"))
			if norm != "DECLARE" && norm != "PARAMETERS" && norm != "PUBLIC" {
				continue
			}
			for j := i + 1; j < len(tokens); j++ {
				t := tokens[j]
				if t.Line > proc.EndLine {
					break
				}
				if t.Type == lexer.TokenPunctuation && t.Text == ";" {
					break
				}
				if t.Type == lexer.TokenIdentifier {
					locals[strings.ToUpper(t.Text)] = true
				}
			}
		}

		candidate := func(e *parser.Expr) (string, bool) {
			if e == nil || e.Kind != parser.ExprIdentifier || e.Start < 0 || e.Start >= len(tokens) {
				return "", false
			}
			upper := strings.ToUpper(e.Name)
			if !fields[upper] || locals[upper] || builtins[upper] {
				return "", false
			}
			return upper, true
		}

		// Once a bare write has happened, the name is a method-local from
		// then on, so later reads of it are the local's — not reported.
		written := make(map[string]bool)

		for si := firstStmt; si < len(stmts) && stmts[si].Start < hi; si++ {
			st := &stmts[si]

			var writes, reads []*parser.Expr
			// writeKind records how each written identifier is written,
			// for the message: "" for a plain `:=` (which creates a local),
			// or "compound", "increment", "element" — forms that act on a
			// variable the bare lookup must already find.
			writeKind := make(map[*parser.Expr]string)
			kind := ""
			var visit func(e *parser.Expr, target bool)
			// target marks the expression being assigned: a bare
			// identifier there is a write; the root of an indexed target
			// (`aItems[1] := x`) is written through, and its subscripts
			// are reads.
			visit = func(e *parser.Expr, target bool) {
				if e == nil {
					return
				}
				switch e.Kind {
				case parser.ExprIdentifier:
					if target {
						writes = append(writes, e)
						writeKind[e] = kind
					} else {
						reads = append(reads, e)
					}
					return
				case parser.ExprIndex:
					if len(e.Children) > 0 {
						outer := kind
						if target {
							kind = "element"
						}
						visit(e.Children[0], target)
						kind = outer
						for _, c := range e.Children[1:] {
							visit(c, false)
						}
					}
					return
				case parser.ExprBinary:
					if len(e.Children) == 2 && isAssignmentOp(e.Op) {
						outer := kind
						kind = ""
						if e.Op != ":=" {
							kind = "compound"
						}
						visit(e.Children[0], true)
						kind = outer
						visit(e.Children[1], false)
						return
					}
				case parser.ExprIncrement:
					if len(e.Children) == 1 {
						outer := kind
						kind = "increment"
						visit(e.Children[0], true)
						kind = outer
					}
					return
				case parser.ExprCall:
					// A bare callee is a function name, not a variable.
					if len(e.Children) > 0 {
						if e.Children[0].Kind != parser.ExprIdentifier {
							visit(e.Children[0], false)
						}
						for _, c := range e.Children[1:] {
							visit(c, false)
						}
					}
					return
				}
				for _, c := range e.Children {
					visit(c, false)
				}
			}

			switch st.Kind {
			case parser.StmtAssign, parser.StmtFor:
				for k, e := range st.Exprs {
					kind = ""
					if st.Kind == parser.StmtAssign && st.Assign != ":=" {
						kind = "compound"
					}
					visit(e, k == 0)
				}
				kind = ""
			case parser.StmtDefault:
				// Each target is a parameter name, already a local; the
				// values are read.
				for k := 1; k < len(st.Exprs); k += 2 {
					visit(st.Exprs[k], false)
				}
			default:
				for _, e := range st.Exprs {
					visit(e, false)
				}
			}

			flaggedHere := make(map[string]bool)
			for _, w := range writes {
				name, ok := candidate(w)
				if !ok || written[name] {
					continue
				}
				tok := tokens[w.Start]
				msg := fmt.Sprintf("Bare assignment to '%s' inside a class method creates a local — use 'Me:%s' to assign the class field", tok.Text, tok.Text)
				switch writeKind[w] {
				case "element":
					msg = fmt.Sprintf("Bare '%s' inside a class method does not reach the class field, so this element write misses it — use 'Me:%s'", tok.Text, tok.Text)
				case "compound":
					msg = fmt.Sprintf("Bare '%s' inside a class method does not reach the class field, so this compound assignment misses it — use 'Me:%s'", tok.Text, tok.Text)
				case "increment":
					msg = fmt.Sprintf("Bare '%s' inside a class method does not reach the class field, so this increment misses it — use 'Me:%s'", tok.Text, tok.Text)
				}
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityWarning,
					Range:    tokenToRange(tok),
					Message:  msg,
					Code:     CodeUnqualifiedFieldAssignment,
				})
				flaggedHere[name] = true
			}
			for _, r := range reads {
				name, ok := candidate(r)
				if !ok || written[name] || flaggedHere[name] {
					continue
				}
				tok := tokens[r.Start]
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityWarning,
					Range:    tokenToRange(tok),
					Message:  fmt.Sprintf("Bare '%s' inside a class method does not read the class field — it resolves to a local, a caller's variable, or a public, and raises 'Variable [%s] is undefined!' when none exists. Use 'Me:%s'", tok.Text, tok.Text, tok.Text),
					Code:     CodeUnqualifiedFieldRead,
				})
			}
			// After any bare write the name has been reported once; later
			// reads in the method are the same mistake (or, after a plain
			// `:=`, a genuine local) and are not reported again.
			for _, w := range writes {
				if name, ok := candidate(w); ok {
					written[name] = true
				}
			}
		}
	}

	return diagnostics
}

// isProcedureLibraryFile reports whether the file consists solely of
// :PROCEDURE blocks (plus comments and paste-time :INCLUDE directives) with
// no top-level statements — the shape of an include library whose procedures
// are compiled into a class via :INCLUDE (issue #171).
func isProcedureLibraryFile(tokens []lexer.Token) bool {
	depth := 0
	sawProcedure := false
	startOfStatement := true
	for _, t := range tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment || t.Type == lexer.TokenEOF {
			continue
		}
		if t.Type == lexer.TokenPunctuation && t.Text == ";" {
			startOfStatement = true
			continue
		}
		if !startOfStatement {
			continue
		}
		startOfStatement = false
		if t.Type != lexer.TokenKeyword {
			if depth == 0 {
				return false
			}
			continue
		}
		switch strings.ToUpper(strings.TrimPrefix(t.Text, ":")) {
		case "PROCEDURE":
			sawProcedure = true
			depth++
		case "ENDPROC":
			if depth > 0 {
				depth--
			}
		case "INCLUDE":
			// Paste-time directive, fine at top level of a library.
		default:
			if depth == 0 {
				return false
			}
		}
	}
	return sawProcedure
}

// classReferenceContext is what the file says about where Me and Base
// may stand: its :CLASS, whether that class inherits, and whether a file
// with no class may be an include library.
type classReferenceContext struct {
	classToken         *lexer.Token
	hasInherit         bool
	isProcedureLibrary bool
}

func classReferenceContextOf(tokens []lexer.Token) classReferenceContext {
	var ctx classReferenceContext
	// An inline-code body is text the class reads, not code it compiles.
	inline := InlineBodyAt(tokens)
	for i := range tokens {
		token := &tokens[i]
		if token.Type != lexer.TokenKeyword || inline(tokenToRange(*token).Start) {
			continue
		}

		switch strings.ToUpper(strings.TrimPrefix(token.Text, ":")) {
		case "CLASS":
			if ctx.classToken == nil {
				ctx.classToken = token
			}
		case "INHERIT":
			if ctx.classToken != nil {
				ctx.hasInherit = true
			}
		}
	}
	ctx.isProcedureLibrary = ctx.classToken == nil && isProcedureLibraryFile(tokens)
	return ctx
}

// checkClassReferenceForms validates source-of-truth rules for Me and Base.
func checkClassReferenceForms(tokens []lexer.Token) []Diagnostic {
	return checkClassReferenceFormsIn(tokens, classReferenceContextOf(tokens))
}

// checkClassReferenceFormsIn judges the Me and Base written in tokens by
// what the file says of its class. tokens may be the body of a code block
// (feature.diagnostics_pipeline A39).
func checkClassReferenceFormsIn(tokens []lexer.Token, ctx classReferenceContext) []Diagnostic {
	var diagnostics []Diagnostic
	classToken, hasInherit, isProcedureLibrary := ctx.classToken, ctx.hasInherit, ctx.isProcedureLibrary

	// Declared names anywhere in a :DECLARE / :PARAMETERS / :PUBLIC list,
	// not only the first one after the keyword (issue #255).
	roles := parser.IdentifierRoles(tokens)

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type != lexer.TokenIdentifier || isDeclarationIdentifier(tokens, i) {
			continue
		}
		// The first word of an :INCLUDE path names a category or a
		// script (`:INCLUDE Base.Lib;`), which the SSL runner runs.
		if p := previousSignificantTokenIndex(tokens, i-1); p >= 0 && tokens[p].Type == lexer.TokenKeyword && strings.EqualFold(strings.TrimPrefix(tokens[p].Text, ":"), "INCLUDE") {
			continue
		}
		// The lexer splits a dotted name at a digit or an underscore, so
		// `Rules.Level2Base` ends in an identifier token `Base`. A word
		// written against a number or a `.Part` is the rest of that name,
		// not `Me` or `Base`.
		if i > 0 && (tokens[i-1].Type == lexer.TokenNumber ||
			(tokens[i-1].Type == lexer.TokenUnknown && strings.HasPrefix(tokens[i-1].Text, "."))) {
			continue
		}

		switch {
		case strings.EqualFold(token.Text, "Me"):
			if tokenInClassRange(token, classToken) {
				continue
			}
			// Skip qualified access: oObj:Me is a member named Me, not the
			// self-reference (same guard as checkUnqualifiedFieldAssignment).
			if prevIdx := previousSignificantTokenIndex(tokens, i-1); prevIdx >= 0 {
				p := tokens[prevIdx]
				if p.Type == lexer.TokenPunctuation && p.Text == ":" {
					continue
				}
			}
			// A file of nothing but :PROCEDURE blocks may be an include
			// library compiled into a class via :INCLUDE, where Me is valid
			// at runtime — single-file analysis cannot tell, so warn instead
			// of error (issue #171).
			severity := SeverityError
			message := "'Me' can only be used inside a ':CLASS' definition"
			if classToken == nil && isProcedureLibrary {
				severity = SeverityWarning
				message = "'Me' outside a ':CLASS' definition — valid only if this file is an include library compiled into a class via ':INCLUDE'"
			}
			diagnostics = append(diagnostics, Diagnostic{
				Severity: severity,
				Range:    tokenToRange(token),
				Message:  message,
				Code:     CodeMeOutsideClass,
			})

		case strings.EqualFold(token.Text, "Base"):
			if i < len(roles) && roles[i] == parser.RoleDeclaredName {
				continue
			}
			// oUri:Base is a member named Base on some receiver, not the
			// parent reference (D10: member access never warns; #258).
			if prevIdx := previousSignificantTokenIndex(tokens, i-1); prevIdx >= 0 &&
				tokens[prevIdx].Type == lexer.TokenPunctuation && tokens[prevIdx].Text == ":" {
				continue
			}
			nextIdx := nextSignificantTokenIndex(tokens, i+1)
			if nextIdx < 0 || tokens[nextIdx].Type != lexer.TokenPunctuation || tokens[nextIdx].Text != ":" {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "'Base' must be used as 'Base:MemberName' and cannot stand alone",
					Code:     CodeBaseStandalone,
				})
				continue
			}

			if !tokenInClassRange(token, classToken) {
				// Same include-library tier as Me (issue #171): a file of
				// nothing but :PROCEDURE blocks may compile inside an
				// inheriting class via :INCLUDE, where Base:Member is valid
				// (issue #255).
				severity := SeverityError
				message := "'Base:MemberName' can only be used inside a ':CLASS' definition"
				if classToken == nil && isProcedureLibrary {
					severity = SeverityWarning
					message = "'Base:MemberName' outside a ':CLASS' definition — valid only if this file is an include library compiled into an inheriting class via ':INCLUDE'"
				}
				diagnostics = append(diagnostics, Diagnostic{
					Severity: severity,
					Range:    tokenToRange(token),
					Message:  message,
					Code:     CodeBaseOutsideClass,
				})
				continue
			}

			if !hasInherit {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "'Base:MemberName' requires ':INHERIT' in the current ':CLASS' definition",
					Code:     CodeBaseRequiresInherit,
				})
			}
		}
	}

	return diagnostics
}

func checkClassMemberOrder(tokens []lexer.Token, classToken lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	const orderMessage = "Class members must be ordered as ':DECLARE' fields, then methods"

	const (
		classOrderInherit = 1
		classOrderDeclare = 2
		classOrderMethod  = 3
	)

	seenClass := false
	startOfStatement := true
	inMethod := false
	maxOrder := 0
	// statementIndex counts class-level statements after :CLASS; the
	// :INHERIT position rule needs to know whether it is the first.
	statementIndex := 0

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]

		if token.Type == lexer.TokenWhitespace {
			continue
		}
		if token.Type == lexer.TokenComment {
			// A comment is no statement and ends none: `:CLASS /* c; Kid;`
			// is one :CLASS statement (the SSL runner builds the class).
			continue
		}

		if !seenClass {
			if token.Line == classToken.Line && token.Column == classToken.Column && token.Text == classToken.Text {
				seenClass = true
				// The class name and its `;` belong to the :CLASS
				// statement, not to the first member.
				startOfStatement = false
				continue
			}
			if token.Type == lexer.TokenPunctuation && token.Text == ";" {
				startOfStatement = true
			}
			continue
		}

		if inMethod {
			if token.Type == lexer.TokenKeyword &&
				strings.ToUpper(strings.TrimPrefix(token.Text, ":")) == "ENDPROC" {
				inMethod = false
				startOfStatement = false
			}
			if token.Type == lexer.TokenPunctuation && token.Text == ";" {
				startOfStatement = true
			}
			continue
		}

		if !startOfStatement {
			if token.Type == lexer.TokenPunctuation && token.Text == ";" {
				startOfStatement = true
			}
			continue
		}

		if isRegionKeyword(token) || (token.Type == lexer.TokenKeyword && strings.EqualFold(token.Text, ":BEGININLINECODE")) {
			i = regionEnd(tokens, i) // text, no statement
			continue
		}
		if token.Type == lexer.TokenPunctuation && token.Text == ";" {
			continue // an empty statement is none
		}
		startOfStatement = false
		statementIndex++
		if token.Type != lexer.TokenKeyword {
			continue
		}

		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		order := 0

		switch normalized {
		case "INHERIT":
			// SSL accepts :INHERIT only directly after the :CLASS
			// statement (reference: keywords/INHERIT). Anything else in
			// front of it is a compile error, reported under its own code
			// rather than as an ordering note (issue #255).
			if statementIndex > 1 {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':INHERIT' must directly follow the ':CLASS' statement",
					Code:     CodeInheritPosition,
				})
			}
			if classOrderInherit > maxOrder {
				maxOrder = classOrderInherit
			}
			continue
		case "DECLARE":
			order = classOrderDeclare
		case "PROCEDURE":
			order = classOrderMethod
			inMethod = true
		default:
			continue
		}

		if order < maxOrder {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityInfo,
				Range:    tokenToRange(token),
				Message:  orderMessage,
				Code:     CodeClassMemberOrder,
			})
		}
		if order > maxOrder {
			maxOrder = order
		}
	}

	return diagnostics
}

// checkUnmatchedDelimiters checks for unmatched parentheses and brackets.
func checkUnmatchedDelimiters(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	type stackItem struct {
		char  string
		token lexer.Token
	}
	var stack []stackItem

	pairs := map[string]string{
		"(": ")",
		"[": "]",
		"{": "}",
	}

	closers := map[string]string{
		")": "(",
		"]": "[",
		"}": "{",
	}

	unmatched := func(token lexer.Token) {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(token),
			Message:  fmt.Sprintf("Unmatched '%s'", token.Text),
			Code:     CodeUnmatchedDelimiter,
		})
	}

	// A ';' ends the statement and every bracket open in it: the SSL
	// runner refuses `Max(a; 2)` ("Expected ,, found ;"). The openers are
	// reported there, and the closers written after the ';' for them are
	// taken as theirs, so one mistake is one finding.
	var absorb []string
	for i, token := range tokens {
		if token.Type != lexer.TokenPunctuation {
			continue
		}
		if token.Text == ";" {
			absorb = nil
			for j := len(stack) - 1; j >= 0; j-- {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(stack[j].token),
					Message:  fmt.Sprintf("Unclosed '%s'", stack[j].char),
					Code:     CodeUnclosedDelimiter,
				})
				absorb = append(absorb, pairs[stack[j].char])
			}
			stack = stack[:0]
			continue
		}
		if _, isOpener := pairs[token.Text]; isOpener {
			stack = append(stack, stackItem{char: token.Text, token: token})
			continue
		}
		expected, isCloser := closers[token.Text]
		if !isCloser {
			continue
		}
		if len(stack) == 0 {
			if len(absorb) > 0 && absorb[0] == token.Text {
				absorb = absorb[1:]
				continue
			}
			unmatched(token)
			continue
		}
		top := stack[len(stack)-1]
		if top.char == expected {
			stack = stack[:len(stack)-1]
			continue
		}

		// The closer does not match the innermost opener. One mistake
		// should yield one finding (issue #255):
		//
		//   - a matching opener deeper in the stack means the openers above
		//     it were never closed (`Len(aV[1);` is missing its `]`):
		//     report those and resume at the match, as checkUnclosedBlocks
		//     does for block keywords;
		//   - with no matching opener anywhere, a closer followed by the
		//     innermost opener's own closer is a stray extra
		//     (`{a, b}});`): report it alone and leave the opener open;
		//   - otherwise it is a wrong-kind closer standing in for the
		//     innermost one (`(1 + 2];`): report the crossed pair and pop.
		match := -1
		for j := len(stack) - 2; j >= 0; j-- {
			if stack[j].char == expected {
				match = j
				break
			}
		}
		if match >= 0 {
			for j := len(stack) - 1; j > match; j-- {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(stack[j].token),
					Message:  fmt.Sprintf("Unclosed '%s'", stack[j].char),
					Code:     CodeUnclosedDelimiter,
				})
			}
			stack = stack[:match]
			continue
		}
		if next := nextSignificantTokenIndex(tokens, i+1); next >= 0 &&
			tokens[next].Type == lexer.TokenPunctuation && tokens[next].Text == pairs[top.char] {
			unmatched(token)
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(token),
			Message:  fmt.Sprintf("Expected '%s' but found '%s'", pairs[top.char], token.Text),
			Code:     CodeMismatchedDelimiter,
		})
		stack = stack[:len(stack)-1]
	}

	// A code block that never closes holds the rest of the file, and with
	// it the closers of everything open before it. Those openers are
	// symptoms; the block's `{` is the finding (checkUnclosedCodeBlocks).
	if endsInOpenCodeBlock(tokens) {
		return diagnostics
	}

	// Report unclosed delimiters
	for _, item := range stack {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(item.token),
			Message:  fmt.Sprintf("Unclosed '%s'", item.char),
			Code:     CodeUnclosedDelimiter,
		})
	}

	return diagnostics
}

// middleKeywordOwner maps each middle clause keyword to the block it
// belongs inside (issue #292). `:EXITCASE` is not here: its placement is
// exitcase_last_in_branch's.
var middleKeywordOwner = map[string]string{
	"ELSE":      "IF",
	"CATCH":     "TRY",
	"FINALLY":   "TRY",
	"CASE":      "BEGINCASE",
	"OTHERWISE": "BEGINCASE",
}

// checkUnclosedBlocks checks for unclosed block statements, end keywords
// with no block to close, and middle clause keywords with no block to sit
// in.
func checkUnclosedBlocks(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	blockPairs := map[string][]string{
		"IF":              {"ENDIF"},
		"WHILE":           {"ENDWHILE"},
		"FOR":             {"NEXT"},
		"BEGINCASE":       {"ENDCASE"},
		"BEGININLINECODE": {"ENDINLINECODE"},
		"TRY":             {"ENDTRY"},
		"PROCEDURE":       {"ENDPROC"},
		"REGION":          {"ENDREGION"},
	}

	endToStart := make(map[string][]string)
	for start, ends := range blockPairs {
		for _, end := range ends {
			endToStart[end] = append(endToStart[end], start)
		}
	}
	// `:ENDFOR` is not SSL, but it is unmistakably meant to close a `:FOR`.
	// endfor_invalid reports the token; pairing it here keeps one typo to
	// one finding instead of also reporting the `:FOR` as unclosed
	// (issue #255). It never produces a pairing diagnostic of its own.
	endToStart["ENDFOR"] = []string{"FOR"}

	type stackItem struct {
		keyword string
		token   lexer.Token
		last    bool // an :IF whose :ELSE, or a :BEGINCASE whose :OTHERWISE, has come
	}
	var stack []stackItem
	stray := func(token lexer.Token, msg string) {
		diagnostics = append(diagnostics, Diagnostic{Severity: SeverityError, Range: tokenToRange(token), Message: msg, Code: CodeStrayBlockKeyword})
	}
	type nestedProc struct {
		token, around lexer.Token
		kind          string
	}
	var nested []nestedProc
	// A middle clause whose block is open under another: stray when that
	// one closes as it should, so the clause stands inside it (the SSL
	// runner: "Unsupported directive :ELSE"); a crossed pair otherwise,
	// which the end-keyword recovery reports.
	type inside struct {
		token   lexer.Token
		keyword string
		inner   stackItem
	}
	var insides []inside
	closed := map[int]bool{} // blocks closed by their own end, by offset

	for _, token := range tokens {
		if token.Type == lexer.TokenKeyword {
			normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))

			// `:ENDFOR` is endfor_invalid's finding. When a :FOR is open on
			// top of the stack it is the intended terminator, so it closes
			// that loop for structure purposes instead of leaving a second
			// unclosed_block error on the :FOR (issue #255).
			if normalized == "ENDFOR" {
				if len(stack) > 0 && stack[len(stack)-1].keyword == "FOR" {
					stack = stack[:len(stack)-1]
				}
				continue
			}

			if _, isStart := blockPairs[normalized]; isStart {
				// A nested :BEGININLINECODE inside an open :BEGININLINECODE body
				// is stored text read by GetInlineCode(), not a nested block opener.
				if normalized == "BEGININLINECODE" && slices.ContainsFunc(stack, func(s stackItem) bool { return s.keyword == "BEGININLINECODE" }) {
					continue
				}
				// Procedures do not nest, in a procedure or in a block (the
				// SSL runner: "Unsupported directive :PROCEDURE"); in an
				// inline-code body one is text.
				// When the block around it is never closed, that is the
				// finding (unclosed_block), and this one is not reported.
				if normalized == "PROCEDURE" && !slices.ContainsFunc(stack, func(s stackItem) bool { return s.keyword == "BEGININLINECODE" }) {
					if i := slices.IndexFunc(stack, func(s stackItem) bool { return s.keyword != "REGION" }); i >= 0 {
						nested = append(nested, nestedProc{token, stack[len(stack)-1].token, stack[len(stack)-1].keyword})
					}
				}
				stack = append(stack, stackItem{keyword: normalized, token: token})
			} else if owner, isMiddle := middleKeywordOwner[normalized]; isMiddle {
				// :OTHERWISE is a :BEGINCASE's last clause (the SSL runner:
				// "Unexpected :OTHERWISE after :EXITCASE", and so for :CASE),
				// and :ELSE an :IF's ("Unsupported directive :ELSE" for a
				// second).
				if (owner == "BEGINCASE" || owner == "IF") && len(stack) > 0 && stack[len(stack)-1].keyword == owner {
					top := &stack[len(stack)-1]
					if top.last {
						lastClause := map[string]string{"BEGINCASE": "OTHERWISE", "IF": "ELSE"}[owner]
						stray(token, fmt.Sprintf("':%s' follows this block's ':%s', which must be its last clause", normalized, lastClause))
						continue
					}
					top.last = normalized == "OTHERWISE" || normalized == "ELSE"
				}
				// A middle clause keyword needs its block open somewhere
				// in the current procedure (or inline-code unit). An
				// owner deeper in the stack is a pairing problem the
				// end-keyword recovery reports; no owner at all is a
				// stray clause no other rule names (issue #292).
				inBlock := false
				for i := len(stack) - 1; i >= 0; i-- {
					k := stack[i].keyword
					if k == owner {
						inBlock = true
						if j := slices.IndexFunc(stack[i+1:], func(s stackItem) bool { return s.keyword != "REGION" }); j >= 0 {
							insides = append(insides, inside{token, normalized, stack[i+1+j]})
						}
						break
					}
					if k == "PROCEDURE" || k == "BEGININLINECODE" {
						break
					}
				}
				if !inBlock {
					stray(token, fmt.Sprintf("':%s' is outside any ':%s' block", normalized, owner))
				}
			} else if validStarts, isEnd := endToStart[normalized]; isEnd {
				silent := normalized == "ENDFOR"
				if len(stack) == 0 {
					if silent {
						continue
					}
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(token),
						Message:  fmt.Sprintf("Unexpected ':%s' without matching block start", normalized),
						Code:     CodeUnmatchedBlockEnd,
					})
				} else {
					top := stack[len(stack)-1]
					if slices.Contains(validStarts, top.keyword) {
						closed[top.token.Offset] = true
						stack = stack[:len(stack)-1]
					} else {
						// Try to find a matching opener further down the stack
						found := false
						for i := len(stack) - 1; i >= 0; i-- {
							if slices.Contains(validStarts, stack[i].keyword) {
								// Report missing closers for items above, except inside
								// :BEGININLINECODE bodies (which hold arbitrary stored text).
								if stack[i].keyword != "BEGININLINECODE" {
									for j := len(stack) - 1; j > i; j-- {
										unclosed := stack[j]
										expectedEnd := blockPairs[unclosed.keyword][0]
										diagnostics = append(diagnostics, Diagnostic{
											Severity: SeverityError,
											Range:    tokenToRange(unclosed.token),
											Message:  fmt.Sprintf("Unclosed ':%s' - expected ':%s'", unclosed.keyword, expectedEnd),
											Code:     CodeUnclosedBlock,
										})
									}
								}
								stack = stack[:i]
								found = true
								break
							}
							if stack[i].keyword == "BEGININLINECODE" {
								break
							}
						}

						inInline := slices.ContainsFunc(stack, func(s stackItem) bool { return s.keyword == "BEGININLINECODE" })
						switch {
						case found || silent || inInline:
						case top.keyword == "PROCEDURE":
							// Nothing is open inside the procedure, so the
							// end keyword is stray, exactly as at top level
							// — not a crossed pair with the procedure
							// (issue #255).
							diagnostics = append(diagnostics, Diagnostic{
								Severity: SeverityError,
								Range:    tokenToRange(token),
								Message:  fmt.Sprintf("Unexpected ':%s' without matching block start", normalized),
								Code:     CodeUnmatchedBlockEnd,
							})
						default:
							diagnostics = append(diagnostics, Diagnostic{
								Severity: SeverityError,
								Range:    tokenToRange(token),
								Message:  fmt.Sprintf("':%s' does not match ':%s'", normalized, top.keyword),
								Code:     CodeMismatchedBlockEnd,
							})
						}
					}
				}
			}
		}
	}

	// A code block that never closes holds the rest of the file, the
	// closing keywords too: one finding, on its `{` (checkUnclosedCodeBlocks).
	if endsInOpenCodeBlock(tokens) {
		return diagnostics
	}

	for _, in := range insides {
		if closed[in.inner.token.Offset] {
			stray(in.token, fmt.Sprintf("':%s' stands inside ':%s', which closes before the block it belongs to: move it out of that block", in.keyword, in.inner.keyword))
		}
	}
	for _, n := range nested {
		if !slices.ContainsFunc(stack, func(s stackItem) bool { return s.token.Offset == n.around.Offset }) {
			stray(n.token, fmt.Sprintf("':PROCEDURE' stands inside ':%s', and procedures do not nest: close it first", n.kind))
		}
	}

	// Report any remaining unclosed blocks
	for _, item := range stack {
		expectedEnd := blockPairs[item.keyword][0]
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(item.token),
			Message:  fmt.Sprintf("Unclosed ':%s' - expected ':%s'", item.keyword, expectedEnd),
			Code:     CodeUnclosedBlock,
		})
	}

	return diagnostics
}

// checkBlockDepth checks for excessive block nesting depth.
//
// Depth counts the blocks opened by a block-start keyword (:PROCEDURE,
// :IF, :WHILE, :FOR, :BEGINCASE, :TRY, :REGION, :BEGININLINECODE). The
// parser also opens a block after each middle keyword; those bodies are
// branches of the block they continue, not new nesting, so they never add
// a level of their own and are never reported separately:
//
//   - an :ELSE / :CATCH / :FINALLY body is a sibling of its :IF / :TRY
//     body and sits at the same depth — the opening block's report
//     already covers it;
//   - a :CASE / :OTHERWISE arm is a child of its :BEGINCASE block and
//     sits at the :BEGINCASE depth, because an arm body is indented one
//     level inside :BEGINCASE exactly as an :IF body is inside :IF.
func checkBlockDepth(ast *parser.Node, maxDepth int) []Diagnostic {
	var diagnostics []Diagnostic

	var checkNode func(node *parser.Node, depth int)
	checkNode = func(node *parser.Node, depth int) {
		for i, child := range node.Children {
			if child.Type != parser.NodeBlock {
				checkNode(child, depth)
				continue
			}

			starter := ""
			if i > 0 {
				starter = blockStarterKeyword(node.Children[i-1])
			}
			childDepth := depth + 1
			report := true
			switch starter {
			case "CASE", "OTHERWISE":
				childDepth = depth
				report = false
			case "ELSE", "CATCH", "FINALLY":
				report = false
			}

			if report && childDepth > maxDepth {
				// Guard against invalid line numbers
				line := child.StartLine - 1
				if line < 0 {
					line = 0
				}
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityInfo,
					Range: Range{
						Start: Position{Line: line, Character: 0},
						End:   Position{Line: line, Character: 0},
					},
					Message: fmt.Sprintf("Block nesting depth (%d) exceeds maximum (%d)", childDepth, maxDepth),
					Code:    CodeMaxBlockDepth,
				})
			}
			checkNode(child, childDepth)
		}
	}

	checkNode(ast, 0)
	return diagnostics
}

// blockStarterKeyword returns the normalized keyword (no colon, upper
// case) that leads the statement node opening a block, or "" when the
// node does not start with a keyword.
func blockStarterKeyword(stmt *parser.Node) string {
	for _, t := range stmt.Tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if t.Type != lexer.TokenKeyword {
			return ""
		}
		return strings.ToUpper(strings.TrimPrefix(t.Text, ":"))
	}
	return ""
}

func checkHungarianNotation(variables []parser.VariableInfo, prefixes []string) []Diagnostic {
	var diagnostics []Diagnostic

	if len(prefixes) == 0 {
		return diagnostics
	}

	validPrefixes := strings.Join(prefixes, ", ")

	for _, variable := range variables {
		if isHungarianExemptName(variable.Name) {
			continue
		}
		if _, ok := hasHungarianPrefix(variable.Name, prefixes); ok {
			continue
		}

		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range: Range{
				Start: Position{Line: variable.Line - 1, Character: variable.Column - 1},
				End:   Position{Line: variable.Line - 1, Character: variable.Column - 1 + len(variable.Name)},
			},
			Message: fmt.Sprintf("Variable '%s' should use a Hungarian notation prefix (%s)", variable.Name, validPrefixes),
			Code:    CodeHungarianNotation,
		})
	}

	return diagnostics
}

func hasHungarianPrefix(name string, prefixes []string) (string, bool) {
	trimmed := strings.TrimLeft(name, "_")
	if trimmed == "" {
		return "", false
	}

	lower := strings.ToLower(trimmed)
	for _, prefix := range prefixes {
		if !strings.HasPrefix(lower, prefix) {
			continue
		}

		remainder := trimmed[len(prefix):]
		remainder = strings.TrimLeft(remainder, "_")
		if remainder == "" {
			continue
		}
		firstRune := []rune(remainder)[0]
		if unicode.IsUpper(firstRune) {
			return prefix, true
		}
	}

	return "", false
}

func isHungarianExemptName(name string) bool {
	trimmed := strings.TrimLeft(name, "_")
	if trimmed == "" {
		return true
	}

	switch trimmed {
	case "i", "j", "k", "x", "y", "z":
		return true
	}

	if strings.ToUpper(trimmed) == trimmed && strings.Contains(trimmed, "_") {
		return true
	}

	return false
}

// isUnqualifiedStringTarget reports whether the first significant token at
// or after idx is a string literal whose content has no '.' qualifier — the
// provably class-local DoProc target form. Qualified
// "Category.Script.Procedure" literals and non-literal targets return false
// (issue #151, ssl-style-guide#49).
func isUnqualifiedStringTarget(tokens []lexer.Token, idx int) bool {
	arg := nextSignificantTokenIndex(tokens, idx)
	if arg < 0 || tokens[arg].Type != lexer.TokenString {
		return false
	}
	return !strings.Contains(tokens[arg].Text, ".")
}

func tokenInClassRange(token lexer.Token, classToken *lexer.Token) bool {
	if classToken == nil {
		return false
	}
	return token.Line >= classToken.Line
}

func isDeclarationIdentifier(tokens []lexer.Token, idx int) bool {
	prevIdx := previousSignificantTokenIndex(tokens, idx-1)
	if prevIdx < 0 {
		return false
	}
	prev := tokens[prevIdx]
	if prev.Type != lexer.TokenKeyword {
		return false
	}

	switch strings.ToUpper(strings.TrimPrefix(prev.Text, ":")) {
	case "DECLARE", "PARAMETERS", "DEFAULT", "PUBLIC", "PROCEDURE", "CLASS", "INHERIT":
		return true
	default:
		return false
	}
}

// keptOnDirectiveValue are the codes that may speak of a builder
// directive's value: the data source's own rules and what breaks the
// statement.
var keptOnDirectiveValue = map[string]bool{
	CodeInvariantDateColumnsQuoted: true, CodeNullAsBlankValue: true, CodeBuilderDirectiveLeftInSQL: true,
	CodeMissingSemicolon: true, CodeUnterminatedString: true, CodeUnclosedDelimiter: true,
}

// directiveValues lists the ranges of the values of the builder
// directives (`:DSN`, `:TABLENAME`, `:NULLASBLANK`,
// `:INVARIANTDATECOLUMNS`) in a header's tokens: from after `:=` to the
// statement's `;`, or the next header statement.
func directiveValues(tokens []lexer.Token) []Range {
	var out []Range
	for i := range tokens {
		if !headerKeywordAt(tokens, i) || strings.EqualFold(strings.TrimPrefix(tokens[i].Text, ":"), "PARAMETERS") || tokens[i].Text == ":" && strings.EqualFold(tokens[i+1].Text, "PARAMETERS") {
			continue
		}
		var first, last *lexer.Token
		for j := i + 1; j < len(tokens); j++ {
			t := &tokens[j]
			if t.Text == ";" || t.Type == lexer.TokenEOF || j > i+1 && headerKeywordAt(tokens, j) {
				break
			}
			if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
				continue
			}
			if first == nil {
				if t.Text == ":=" {
					first = &tokens[j] // marks the value's start, after it
					last = nil
				}
				continue
			}
			last = t
		}
		if first != nil && last != nil {
			out = append(out, Range{Start: tokenToRange(*first).End, End: tokenToRange(*last).End})
		}
	}
	return out
}

// tokenToRange converts a token to a range, its end in runes like its
// start (issue #307). A token spanning lines (a multi-line comment or
// string) ends on its last line, after its last character there; it used
// to end on its first line at the start column plus the whole token's
// length, past that line's end (issue #328).
func tokenToRange(token lexer.Token) Range {
	// A token that runs to end of input carries the final line break; the
	// range ends at its last character, not on the empty line after it.
	text := strings.TrimRight(token.Text, "\r\n")
	if text == "" {
		text = token.Text
	}
	endLine := token.Line - 1
	endChar := token.Column - 1 + utf8.RuneCountInString(text)
	if nl := strings.LastIndex(text, "\n"); nl >= 0 {
		endLine += strings.Count(text, "\n")
		endChar = utf8.RuneCountInString(text[nl+1:])
	}
	return Range{
		Start: Position{Line: token.Line - 1, Character: token.Column - 1},
		End:   Position{Line: endLine, Character: endChar},
	}
}

// checkMissingExitCase checks that every :CASE and :OTHERWISE block ends with :EXITCASE.
// The source guide recommends this unless multi-match CASE behavior is intentional.
func checkMissingExitCase(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// Use a stack to handle nested BEGINCASE blocks correctly
	type caseState struct {
		currentCaseToken *lexer.Token
		hasExitCase      bool
		lastStmtReturn   bool // clause's most recent statement starts with :RETURN
	}
	var stack []caseState

	reportMissing := func(caseToken *lexer.Token) {
		if caseToken != nil {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range:    tokenToRange(*caseToken),
				Message:  fmt.Sprintf("':%s' block should end with ':EXITCASE;'", strings.ToUpper(strings.TrimPrefix(caseToken.Text, ":"))),
				Code:     CodePreferExitCase,
			})
		}
	}

	// `EXITCASE;` and `RETURN;` without the colon are what the clause was
	// meant to end with (diag.bare_keyword_statement).
	bare := bareKeywordStatements(tokens)
	statementStart := true
	for i := range tokens {
		token := &tokens[i]
		switch token.Type {
		case lexer.TokenWhitespace, lexer.TokenComment:
			continue
		}
		if token.Type == lexer.TokenPunctuation && token.Text == ";" {
			statementStart = true
			continue
		}
		isStart := statementStart
		statementStart = false

		normalized := ""
		if token.Type == lexer.TokenKeyword {
			normalized = strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		} else if word := bare[i]; word == "EXITCASE" || word == "RETURN" {
			normalized = word
		}

		// A :RETURN as the clause's FINAL statement satisfies the rule — the
		// :EXITCASE after it would be unreachable (issue #139). Track whether
		// the most recent statement in the open clause starts with :RETURN;
		// the case-structure keywords below are boundaries, not statements
		// (except BEGINCASE, which does start a statement in the enclosing
		// clause and must clear the flag before pushing).
		switch normalized {
		case "CASE", "OTHERWISE", "EXITCASE", "ENDCASE":
			// boundary handling below reads lastStmtReturn — don't touch it
		default:
			if isStart && len(stack) > 0 && stack[len(stack)-1].currentCaseToken != nil {
				stack[len(stack)-1].lastStmtReturn = normalized == "RETURN"
			}
		}

		switch normalized {
		case "BEGINCASE":
			stack = append(stack, caseState{})

		case "CASE", "OTHERWISE":
			if len(stack) > 0 {
				top := &stack[len(stack)-1]
				// If we had a previous CASE/OTHERWISE without EXITCASE, report it
				if !top.hasExitCase && !top.lastStmtReturn {
					reportMissing(top.currentCaseToken)
				}
				top.currentCaseToken = token
				top.hasExitCase = false
				top.lastStmtReturn = false
			}

		case "EXITCASE":
			if len(stack) > 0 {
				stack[len(stack)-1].hasExitCase = true
			}

		case "ENDCASE":
			if len(stack) > 0 {
				top := &stack[len(stack)-1]
				// Check the last CASE/OTHERWISE block
				if !top.hasExitCase && !top.lastStmtReturn {
					reportMissing(top.currentCaseToken)
				}
				stack = stack[:len(stack)-1]
			}
		}
	}

	return diagnostics
}

// checkExitCaseLastInBranch reports an :EXITCASE that is not the last
// statement directly in its :CASE/:OTHERWISE branch body (issue #265). The
// compiler accepts :EXITCASE only there: a statement after it in the same
// branch, an :EXITCASE nested inside a block (:IF, :WHILE, :FOR, :TRY)
// within the branch, and an :EXITCASE outside any :BEGINCASE all fail to
// compile with "unexpected token". Comments are transparent.
func checkExitCaseLastInBranch(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// One frame per open block. A case frame is a :BEGINCASE; any other
	// frame is a nested statement block (:IF, :WHILE, :FOR, :TRY).
	type frame struct {
		isCase       bool
		inBranch     bool // a :CASE/:OTHERWISE has opened a branch
		exited       bool // a direct :EXITCASE ended the branch
		reportedTail bool // the statement after it is already reported
	}
	var stack []frame
	insideCase := func(stack []frame) bool {
		for _, f := range stack {
			if f.isCase {
				return true
			}
		}
		return false
	}

	report := func(token lexer.Token, message string) {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(token),
			Message:  message,
			Code:     CodeExitCaseLastInBranch,
		})
	}

	statementStart := true
	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		switch token.Type {
		case lexer.TokenWhitespace, lexer.TokenComment:
			continue
		case lexer.TokenEOF:
			// The end of the text is not a statement: while the block is
			// being typed the file ends directly after `:EXITCASE;`.
			continue
		}
		if isRegionKeyword(token) && statementStart {
			i = regionEnd(tokens, i) // text, no statement
			continue
		}
		if token.Type == lexer.TokenPunctuation && token.Text == ";" {
			statementStart = true
			continue
		}
		isStart := statementStart
		statementStart = false
		if !isStart {
			continue
		}

		normalized := ""
		if token.Type == lexer.TokenKeyword {
			normalized = strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		}

		// A statement after a direct :EXITCASE, before the branch ends.
		if n := len(stack); n > 0 && stack[n-1].isCase && stack[n-1].exited {
			switch normalized {
			case "CASE", "OTHERWISE", "ENDCASE", "PROCEDURE", "ENDPROC":
			default:
				if !stack[n-1].reportedTail {
					stack[n-1].reportedTail = true
					report(token, "Statement after ':EXITCASE' does not compile: ':EXITCASE' must be the last statement of its ':CASE' or ':OTHERWISE' branch")
				}
			}
		}

		switch normalized {
		case "PROCEDURE", "ENDPROC":
			// Ends every block left open before it (unclosed_block's).
			stack = stack[:0]
		case "BEGINCASE":
			stack = append(stack, frame{isCase: true})
		case "IF", "WHILE", "FOR", "TRY":
			stack = append(stack, frame{})
		case "ENDIF", "ENDWHILE", "NEXT", "ENDTRY", "ENDCASE":
			if len(stack) > 0 {
				stack = stack[:len(stack)-1]
			}
		case "CASE", "OTHERWISE":
			if n := len(stack); n > 0 && stack[n-1].isCase {
				stack[n-1] = frame{isCase: true, inBranch: true}
			}
		case "EXITCASE":
			n := len(stack)
			switch {
			case n > 0 && stack[n-1].isCase && stack[n-1].inBranch:
				stack[n-1].exited = true
			case insideCase(stack):
				report(token, "':EXITCASE' inside a nested block does not compile: it must be the last statement directly in its ':CASE' or ':OTHERWISE' branch")
			default:
				report(token, "':EXITCASE' outside a ':BEGINCASE' branch does not compile")
			}
		}
	}

	return diagnostics
}

// checkMissingOtherwise warns when a :BEGINCASE block has no :OTHERWISE clause.
// Style guide recommends including :OTHERWISE for default handling (advisory).
func checkMissingOtherwise(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	var beginCaseToken *lexer.Token
	hasOtherwise := false
	depth := 0

	for i := range tokens {
		token := &tokens[i]
		if token.Type != lexer.TokenKeyword {
			continue
		}

		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))

		switch normalized {
		case "BEGINCASE":
			if depth == 0 {
				beginCaseToken = token
				hasOtherwise = false
			}
			depth++
		case "OTHERWISE":
			if depth == 1 {
				hasOtherwise = true
			}
		case "ENDCASE":
			depth--
			if depth == 0 && beginCaseToken != nil && !hasOtherwise {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityHint,
					Range:    tokenToRange(*beginCaseToken),
					Message:  "':BEGINCASE' has no ':OTHERWISE' clause; consider adding one for default handling",
					Code:     CodeMissingOtherwise,
				})
			}
			if depth <= 0 {
				beginCaseToken = nil
				hasOtherwise = false
				depth = 0
			}
		}
	}

	return diagnostics
}

// checkBareLogicalOperators checks for AND, OR, NOT without enclosing periods.
// SSL requires .AND., .OR., .NOT. - bare operators are an error.
// operandEnd reports whether a token can end an operand expression — the
// left-hand side a binary operator would attach to.
func operandEnd(t lexer.Token) bool {
	switch t.Type {
	case lexer.TokenIdentifier, lexer.TokenNumber, lexer.TokenString, lexer.TokenCodeBlock:
		return true
	case lexer.TokenKeyword:
		// Dot-wrapped literals (.T., .F.) and NIL end an operand; control
		// keywords (:IF, :DECLARE, ...) do not.
		return strings.HasPrefix(t.Text, ".") || strings.EqualFold(t.Text, "NIL")
	case lexer.TokenPunctuation:
		return t.Text == ")" || t.Text == "]" || t.Text == "}"
	case lexer.TokenOperator:
		return t.Text == "++" || t.Text == "--" // `n++ AND b`
	case lexer.TokenUnknown:
		// A member written with a dot (`o.p AND b`), dot_property_access's.
		return len(t.Text) > 1 && t.Text[0] == '.' && extractIdentifier(t.Text[1:]) == t.Text[1:]
	}
	return false
}

// isValueKeyword reports whether a keyword token is a value: .T., .F. or
// NIL, which the lexer gives as keywords.
func isValueKeyword(t lexer.Token) bool {
	return t.Type == lexer.TokenKeyword && (strings.HasPrefix(t.Text, ".") || strings.EqualFold(t.Text, "NIL"))
}

// operandStart reports whether a token can begin an operand expression —
// the right-hand side a logical operator would attach to.
func operandStart(t lexer.Token) bool {
	switch t.Type {
	case lexer.TokenIdentifier, lexer.TokenNumber, lexer.TokenString, lexer.TokenCodeBlock:
		return true
	case lexer.TokenKeyword:
		return isValueKeyword(t)
	case lexer.TokenPunctuation:
		return t.Text == "(" || t.Text == "{"
	case lexer.TokenOperator:
		// A prefix operator opens an operand: !x, .NOT. x.
		return t.Text == "!" || strings.EqualFold(t.Text, ".NOT.")
	}
	return false
}

// checkBareLogicalOperators flags bare And/Or/Not used as logical operators —
// SSL's logical operators exist only in dotted form (.AND., .OR., .NOT.).
// A bare And/Or/Not in an identifier slot is a legal identifier (issue #165:
// WSDL-generated proxy classes declare members named And/Or), so the check
// fires only in expression-operator positions: And/Or between two operands,
// Not as a prefix before an operand. Declaration lists, member access, and
// assignment targets never flag.
func checkBareLogicalOperators(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// Bare logical operators that should be .AND., .OR., .NOT.
	bareOperators := map[string]string{
		"AND": ".AND.",
		"OR":  ".OR.",
		"NOT": ".NOT.",
	}

	diagnostics = append(diagnostics, checkColonLogicalOperators(tokens)...)

	// The bare words already taken for operators, by index: `bB AND NOT
	// bC` has two mistakes, and the AND before the NOT is no operand.
	flagged := map[int]bool{}
	for i, token := range tokens {
		// Only check identifiers - the lexer tokenizes bare AND/OR/NOT as identifiers
		if token.Type != lexer.TokenIdentifier {
			continue
		}

		upper := strings.ToUpper(token.Text)
		correct, isBare := bareOperators[upper]
		if !isBare {
			continue
		}

		prevIdx := previousSignificantTokenIndex(tokens, i-1)
		nextIdx := nextSignificantTokenIndex(tokens, i+1)

		var prev, next lexer.Token
		if prevIdx >= 0 {
			prev = tokens[prevIdx]
		}
		if nextIdx >= 0 {
			next = tokens[nextIdx]
		}

		// Member access (obj:And) is an identifier slot, never an operator.
		if prev.Type == lexer.TokenPunctuation && prev.Text == ":" {
			continue
		}
		// Unclosed `.AND`/`.OR`/`.NOT` after a dot-ended fragment (`o.p.NOT c`)
		// is reported as unexpected_token by checkDotPropertyAccessWithBound;
		// bare_logical_operator would rewrite `NOT` -> `..NOT.`.
		if isUnclosedLogicalOpAt(tokens, i) {
			continue
		}

		operatorPosition := false
		if upper == "NOT" {
			// Prefix position: an operand follows and no operand precedes
			// (`x Not y` is not a NOT expression; `Not := 1` has no operand).
			operatorPosition = nextIdx >= 0 && notOperandStart(tokens, next) && !(prevIdx >= 0 && operandEnd(prev) && !flagged[prevIdx])
		} else {
			// Infix position: operands on both sides. `o.N`, which
			// dot_property_access reports, is an operand too (operandEnd):
			// the bare word after it is the next mistake, not a name. A `[` after
			// the word lexes as a subscript, but between two operands it
			// opens the right one (`s AND [b]`, a bracket string).
			operatorPosition = prevIdx >= 0 && operandEnd(prev) &&
				nextIdx >= 0 && operandStart(next)
		}
		if !operatorPosition {
			continue
		}
		flagged[i] = true

		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(token),
			Message:  fmt.Sprintf("Use '%s' instead of '%s' for logical operations in SSL", correct, token.Text),
			Code:     CodeBareLogicalOperator,
		})
	}

	return diagnostics
}

// checkInvalidOperatorSequences detects adjacent operator tokens that form
// invalid compound operators common in other languages (e.g. !==, ===, &&, ||).
func checkInvalidOperatorSequences(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// Map of (op1 + op2) -> suggestion
	type opFix struct {
		combined    string
		suggestion  string
		description string
	}
	invalidPairs := []opFix{
		{"!==", "!=", "SSL uses '!=' or '<>' for inequality, not '!=='"},
		{"===", "==", "SSL uses '==' for exact equality, not '==='"},
	}

	// C-style logical operators with SSL equivalents
	invalidLogicalOperators := map[string]string{
		"&&": ".AND.",
		"||": ".OR.",
	}
	// Operators that are simply invalid in SSL (no direct equivalent)
	invalidOperatorSet := map[string]bool{
		"&": true,
		"|": true,
	}

	for i, token := range tokens {
		if token.Type == lexer.TokenOperator {
			if suggestion, ok := invalidLogicalOperators[token.Text]; ok {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  fmt.Sprintf("SSL uses '%s' instead of '%s'", suggestion, token.Text),
					Code:     CodeInvalidOperatorSequence,
				})
				continue
			}
			if invalidOperatorSet[token.Text] {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  fmt.Sprintf("'%s' is not a valid SSL operator", token.Text),
					Code:     CodeInvalidOperatorSequence,
				})
				continue
			}
		}

		if token.Type != lexer.TokenOperator {
			continue
		}

		// Check adjacent operator pairs for !== and ===
		if i+1 < len(tokens) && tokens[i+1].Type == lexer.TokenOperator {
			next := tokens[i+1]
			if token.Offset+token.RuneLen() == next.Offset {
				combined := token.Text + next.Text
				for _, fix := range invalidPairs {
					if combined == fix.combined {
						diagnostics = append(diagnostics, Diagnostic{
							Severity: SeverityError,
							Range: Range{
								Start: Position{Line: token.Line - 1, Character: token.Column - 1},
								End:   Position{Line: next.Line - 1, Character: next.Column - 1 + next.RuneLen()},
							},
							Message: fmt.Sprintf("%s. Use '%s' instead", fix.description, fix.suggestion),
							Code:    CodeInvalidOperatorSequence,
						})
						break
					}
				}
			}
		}
	}

	return diagnostics
}

// checkIncludeQuotedTarget reports an :INCLUDE whose target is a string
// literal (issue #266). The target is an identifier or a qualified
// identifier (`:INCLUDE Common.Helpers;`); a quoted target does not compile.
// The range covers the string token, so a client quick fix can replace it
// with its unquoted text.
func checkIncludeQuotedTarget(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword ||
			!strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "INCLUDE") {
			continue
		}
		j := i + 1
		for j < len(tokens) && (tokens[j].Type == lexer.TokenWhitespace || tokens[j].Type == lexer.TokenComment) {
			j++
		}
		if j >= len(tokens) || tokens[j].Type != lexer.TokenString {
			continue
		}
		target := tokens[j].Text
		if len(target) >= 2 {
			target = target[1 : len(target)-1]
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(tokens[j]),
			Message:  fmt.Sprintf("':INCLUDE' target must be an identifier, not a string: write ':INCLUDE %s;'", target),
			Code:     CodeIncludeQuotedTarget,
		})
	}
	return diagnostics
}

// checkIncludePlacement reports :INCLUDE directives that appear after other
// significant statements or inside procedure bodies.
// Recommended conventional order: :PARAMETERS, :DEFAULT, :INCLUDE, :PUBLIC, :DECLARE.
// :PARAMETERS and :DEFAULT are required to precede :INCLUDE, so they don't
// count as "non-include statements" for the late-placement warning.
func checkIncludePlacement(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	startOfStatement := true
	seenNonPreambleStatement := false
	procedureDepth := 0

	for _, token := range tokens {
		if token.Type == lexer.TokenWhitespace {
			continue
		}

		if token.Type == lexer.TokenComment {
			startOfStatement = true
			continue
		}

		// Track procedure nesting
		if token.Type == lexer.TokenKeyword {
			normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
			if normalized == "PROCEDURE" {
				procedureDepth++
			} else if normalized == "ENDPROC" && procedureDepth > 0 {
				procedureDepth--
			}
		}

		if !startOfStatement {
			if token.Type == lexer.TokenPunctuation && token.Text == ";" {
				startOfStatement = true
			}
			continue
		}
		if token.Type == lexer.TokenPunctuation && token.Text == ";" {
			continue // an empty statement is none
		}

		startOfStatement = false

		if token.Type == lexer.TokenKeyword {
			normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))

			if normalized == "INCLUDE" {
				if procedureDepth > 0 {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityWarning,
						Range:    tokenToRange(token),
						Message:  "':INCLUDE' inside a procedure body is not supported",
						Code:     CodeIncludeInProcedure,
					})
				} else if seenNonPreambleStatement {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityInfo,
						Range:    tokenToRange(token),
						Message:  "':INCLUDE' should appear early in the file. Recommended order: :PARAMETERS, :DEFAULT, :INCLUDE, :PUBLIC, :DECLARE",
						Code:     CodeIncludeEarly,
					})
				}
				continue
			}

			// :PARAMETERS and :DEFAULT are required to precede :INCLUDE,
			// so they don't trigger the late-placement warning.
			if normalized == "PARAMETERS" || normalized == "DEFAULT" {
				continue
			}
		}

		seenNonPreambleStatement = true
	}

	return diagnostics
}

// checkDefaultOnDeclareLine flags a :DEFAULT whose target is not a
// :PARAMETERS name of the enclosing procedure — or, outside procedures, of
// the script (diag.default_on_declare_line). :DEFAULT only supplies a
// fallback for a parameter; the classic shape is defaulting a :DECLARE'd
// local. The slug predates the re-scope (issue #255), which replaced a
// same-line heuristic that co-fired with default_after_parameters and
// missed the defect on any other line.
func checkDefaultOnDeclareLine(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// scopeOf maps each token to its scope: the index of the enclosing
	// :PROCEDURE keyword, or -1 at script level.
	scopeOf := make([]int, len(tokens))
	scope := -1
	for i, t := range tokens {
		if t.Type == lexer.TokenKeyword {
			switch strings.ToUpper(strings.TrimPrefix(t.Text, ":")) {
			case "PROCEDURE":
				scope = i
			case "ENDPROC":
				scopeOf[i] = scope
				scope = -1
				continue
			}
		}
		scopeOf[i] = scope
	}

	// First pass: every :PARAMETERS name, per scope.
	params := map[int]map[string]bool{}
	for i, t := range tokens {
		if t.Type != lexer.TokenKeyword || !strings.EqualFold(strings.TrimPrefix(t.Text, ":"), "PARAMETERS") {
			continue
		}
		names := params[scopeOf[i]]
		if names == nil {
			names = map[string]bool{}
			params[scopeOf[i]] = names
		}
		expectName := true
		depth := 0
		for j := i + 1; j < len(tokens); j++ {
			tok := tokens[j]
			if tok.Type == lexer.TokenWhitespace || tok.Type == lexer.TokenComment {
				continue
			}
			if tok.Type == lexer.TokenPunctuation {
				switch tok.Text {
				case "(", "[", "{":
					depth++
				case ")", "]", "}":
					depth--
				}
				if depth == 0 && tok.Text == ";" {
					break
				}
				if depth == 0 && tok.Text == "," {
					expectName = true
					continue
				}
			}
			// A statement keyword ends the list; `.T.`, `.F.` and NIL
			// are values.
			if tok.Type == lexer.TokenKeyword && strings.HasPrefix(tok.Text, ":") {
				break
			}
			if expectName && tok.Type == lexer.TokenIdentifier {
				names[strings.ToUpper(tok.Text)] = true
			}
			expectName = false
		}
	}

	// Second pass: judge each :DEFAULT target.
	for i, t := range tokens {
		if t.Type != lexer.TokenKeyword || !strings.EqualFold(strings.TrimPrefix(t.Text, ":"), "DEFAULT") {
			continue
		}
		if declareIdx := unterminatedDeclareBefore(tokens, i); declareIdx >= 0 {
			// `:DECLARE nCount :DEFAULT 0;` — no `;` ends the :DECLARE
			// list, so the :DEFAULT sits inside it and does not compile
			// (issue #323). The usual target check cannot see this shape:
			// the "target" is the value.
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(t),
				Message:  "':DEFAULT' cannot initialize a ':DECLARE' list - ':DECLARE' takes only names, so this does not compile; give the variable its value with an assignment on the next line",
				Code:     CodeDefaultOnDeclareLine,
			})
			continue
		}
		for _, targetIdx := range defaultTargets(tokens, i) {
			if params[scopeOf[i]][strings.ToUpper(tokens[targetIdx].Text)] {
				continue
			}
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(tokens[targetIdx]),
				Message:  fmt.Sprintf("':DEFAULT' target '%s' is not a ':PARAMETERS' name here - ':DEFAULT' only supplies a fallback for a parameter; give a ':DECLARE'd variable its value with an assignment", tokens[targetIdx].Text),
				Code:     CodeDefaultOnDeclareLine,
			})
		}
	}

	return diagnostics
}

// defaultTargets returns the token index of each name a :DEFAULT at
// tokens[kw] defaults: the first name, and the one after every second
// comma outside brackets (`:DEFAULT nA, 1, nB, 2;`).
func defaultTargets(tokens []lexer.Token, kw int) []int {
	var targets []int
	expectName, commas, depth := true, 0, 0
	for j := kw + 1; j < len(tokens); j++ {
		t := tokens[j]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if t.Type == lexer.TokenEOF || t.Type == lexer.TokenKeyword && !isValueKeyword(t) || depth == 0 && t.Type == lexer.TokenPunctuation && t.Text == ";" {
			break
		}
		if expectName {
			if t.Type != lexer.TokenIdentifier {
				break
			}
			targets = append(targets, j)
			expectName = false
			continue
		}
		switch {
		case isOpenParen(t):
			depth++
		case isCloseParen(t) && depth > 0:
			depth--
		case depth == 0 && t.Type == lexer.TokenPunctuation && t.Text == ",":
			commas++
			expectName = commas%2 == 0
		}
	}
	return targets
}

// unterminatedDeclareBefore returns the index of the :DECLARE keyword whose
// list the token at idx sits inside — no `;` between them, only names,
// commas, and other list content — or -1.
func unterminatedDeclareBefore(tokens []lexer.Token, idx int) int {
	for j := idx - 1; j >= 0; j-- {
		t := tokens[j]
		if t.Type == lexer.TokenPunctuation && t.Text == ";" {
			return -1
		}
		if t.Type == lexer.TokenKeyword {
			if strings.EqualFold(strings.TrimPrefix(t.Text, ":"), "DECLARE") {
				return j
			}
			return -1
		}
	}
	return -1
}

// checkDeclareInitializer flags inline initializers in :DECLARE and
// :PUBLIC statements (diag.declare_initializer, issue #138). Authoritative
// SSL accepts only :DECLARE ident(, ident)*; in every context — procedure
// locals, script level, class fields, and data-source files alike — and
// :PUBLIC takes the same list, so each := between the keyword and its
// terminating ; is a syntax error. Initialization belongs in a separate
// assignment statement (for class fields, in the Constructor).
func checkDeclareInitializer(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// The list ends where declarationListEnd says: after a list that is
	// missing its `;`, the `:=` of the next statement is no initializer.
	listEnd, keyword := 0, ""
	for i, token := range tokens {
		switch {
		case token.Type == lexer.TokenKeyword:
			listEnd = 0
			// :PUBLIC takes names only, as :DECLARE does. :PARAMETERS is
			// not here: its `:=` is a default, which a data source needs
			// (inline_default_outside_datasource judges it elsewhere).
			if kw := strings.ToUpper(strings.TrimPrefix(token.Text, ":")); kw == "DECLARE" || kw == "PUBLIC" {
				listEnd, keyword = declarationListEnd(tokens, i), kw
			}
		case i < listEnd && token.Type == lexer.TokenOperator && token.Text == ":=":
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  "':" + keyword + "' accepts only a comma-separated list of variable names - assign the value in a separate statement",
				Code:     CodeDeclareInitializer,
			})
		}
	}

	return diagnostics
}

// checkRaiseErrorInCatch flags RaiseError( calls whose nearest enclosing
// :TRY section is a :CATCH block (diag.raiseerror_in_catch, issue #142) —
// the RaiseError placement doctrine (ssl-style-guide schema
// error_handling.raise_error_doctrine): the error handler must not become
// the thing that crashes. A RaiseError inside a deeper :TRY body nested
// within the handler is fine; its own :CATCH contains it. Call sites come
// from the expression AST; a qualified `recv:RaiseError(...)` is a member
// call, never the built-in, and is not reported (D10).
func checkRaiseErrorInCatch(tokens []lexer.Token, calls []parser.CallSite) []Diagnostic {
	var diagnostics []Diagnostic

	// Section of the innermost open :TRY structure at each token index.
	const (
		sectionNone = iota
		sectionTry
		sectionCatch
		sectionFinally
	)
	sectionAt := make([]int, len(tokens))
	var stack []int
	for i := range tokens {
		token := &tokens[i]
		if token.Type == lexer.TokenKeyword {
			switch strings.ToUpper(strings.TrimPrefix(token.Text, ":")) {
			case "TRY":
				stack = append(stack, sectionTry)
			case "CATCH":
				if len(stack) > 0 {
					stack[len(stack)-1] = sectionCatch
				}
			case "FINALLY":
				if len(stack) > 0 {
					stack[len(stack)-1] = sectionFinally
				}
			case "ENDTRY":
				if len(stack) > 0 {
					stack = stack[:len(stack)-1]
				}
			}
		}
		if len(stack) > 0 {
			sectionAt[i] = stack[len(stack)-1]
		}
	}

	for _, site := range calls {
		if site.Qualified() || !strings.EqualFold(site.Name, "RaiseError") {
			continue
		}
		idx := site.Call.Children[0].Start
		if idx < 0 || idx >= len(tokens) || sectionAt[idx] != sectionCatch {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    tokenToRange(tokens[idx]),
			Message:  "'RaiseError' inside ':CATCH' - the error handler should not raise; move the raise into the ':TRY' block it belongs to",
			Code:     CodeRaiseErrorInCatch,
		})
	}

	return diagnostics
}

// checkExecFunctionClassTargets flags ExecFunction dispatch strings whose
// target the server resolved to class files only
// (diag.execfunction_class_target, issue #143): a class file has no script
// entry point, so the two-segment call fails at runtime and the
// three-segment form does not invoke the method. classTargets carries the
// pre-resolved verdicts; the check itself stays workspace-free.
func checkExecFunctionClassTargets(tokens []lexer.Token, classTargets []string) []Diagnostic {
	if len(classTargets) == 0 {
		return nil
	}
	targets := make(map[string]bool, len(classTargets))
	for _, t := range classTargets {
		targets[strings.ToLower(t)] = true
	}

	var diagnostics []Diagnostic
	for _, site := range ExtractCallSites(tokens) {
		if site.Kind != CallDispatch || site.IsDoProc {
			continue
		}
		if !targets[strings.ToLower(site.Raw)] {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    site.Range,
			Message: fmt.Sprintf("'ExecFunction' cannot run '%s' - the target is a class file, which has no script entry point (and class methods are not invokable this way). Instantiate with CreateUdObject and call the method on the instance.",
				site.Raw),
			Code: CodeExecFunctionClassTarget,
		})
	}
	return diagnostics
}

// paramScope tracks one open :PROCEDURE or :BEGININLINECODE block for
// checkParameterPlacement: whether the scope is still eligible for a
// leading :PARAMETERS statement.
type paramScope struct {
	kind    string // "PROCEDURE" or "BEGININLINECODE"
	waiting bool   // no statement seen yet — :PARAMETERS still allowed
}

// checkParameterPlacement enforces that procedure-level :PARAMETERS statements
// appear immediately after :PROCEDURE (likewise :BEGININLINECODE, whose named
// blocks take their own :PARAMETERS list — issue #168) and that script-level
// :PARAMETERS appears before top-level executable statements (leading
// procedures are allowed). :INCLUDE never counts as a statement at any level:
// it is resolved as a textual paste before the file runs, and the style
// guide's include_early rule wants it before :PARAMETERS (issue #168).
func checkParameterPlacement(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	startOfStatement := true
	var scopes []paramScope
	seenTopLevelStatement := false

	markStatement := func() {
		if len(scopes) > 0 {
			scopes[len(scopes)-1].waiting = false
		} else {
			seenTopLevelStatement = true
		}
	}

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type == lexer.TokenWhitespace {
			continue
		}

		if token.Type == lexer.TokenComment {
			// Comments are structurally transparent — they neither prevent
			// :PARAMETERS from being accepted after :PROCEDURE nor end the
			// enclosing statement: an inline comment mid-way through a
			// multi-line :PARAMETERS list must not make the next parameter
			// register as a body/top-level statement (issue #170). Only `;`
			// ends a statement.
			continue
		}

		if !startOfStatement {
			if token.Type == lexer.TokenPunctuation && token.Text == ";" {
				startOfStatement = true
			}
			continue
		}

		if isRegionKeyword(token) {
			i = regionEnd(tokens, i) // text, no statement
			continue
		}
		// An empty statement (`:ENDPROC;;`) is none: the SSL runner runs
		// the procedure after it, :PARAMETERS first.
		if token.Type == lexer.TokenPunctuation && token.Text == ";" {
			continue
		}
		startOfStatement = false

		if token.Type != lexer.TokenKeyword {
			markStatement()
			continue
		}

		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))

		switch normalized {
		case "PROCEDURE":
			scopes = append(scopes, paramScope{kind: "PROCEDURE", waiting: true})
		case "BEGININLINECODE":
			scopes = append(scopes, paramScope{kind: "BEGININLINECODE", waiting: true})
		case "ENDPROC", "ENDINLINECODE":
			if len(scopes) > 0 {
				scopes = scopes[:len(scopes)-1]
			}
		case "INCLUDE":
			// Structurally transparent for placement purposes: a paste-time
			// directive, not an executable statement (issue #168).
		case "PARAMETERS":
			if len(scopes) > 0 {
				top := &scopes[len(scopes)-1]
				if !top.waiting {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(token),
						Message:  fmt.Sprintf("':PARAMETERS' must appear immediately after ':%s'", top.kind),
						Code:     CodeParametersFirst,
					})
				}
				top.waiting = false
			} else if seenTopLevelStatement {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "Script-level ':PARAMETERS' must appear before top-level statements (leading ':PROCEDURE' blocks are allowed)",
					Code:     CodeParametersFirst,
				})
			} else {
				// A script-level :PARAMETERS is itself a statement: a
				// second one is judged against it, as at block level.
				seenTopLevelStatement = true
			}
		default:
			markStatement()
		}

		if token.Type == lexer.TokenPunctuation && token.Text == ";" {
			startOfStatement = true
		}
	}

	return diagnostics
}

// checkDefaultPlacement enforces that :DEFAULT statements immediately follow
// their corresponding :PARAMETERS statement with no intervening statements.
func checkDefaultPlacement(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	startOfStatement := true
	defaultsAllowed := false

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]

		if token.Type == lexer.TokenWhitespace {
			continue
		}

		if token.Type == lexer.TokenComment {
			// Comments are structurally transparent — they neither break the
			// :PARAMETERS -> :DEFAULT sequence nor end the enclosing
			// statement: an inline comment mid-way through a multi-line
			// :PARAMETERS list must not make the next parameter look like a
			// new statement (issue #170). Only `;` ends a statement.
			continue
		}

		if startOfStatement && isRegionKeyword(token) {
			i = regionEnd(tokens, i) // text, no statement
			continue
		}
		if startOfStatement {
			startOfStatement = false

			if token.Type == lexer.TokenKeyword {
				normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
				switch normalized {
				case "PARAMETERS":
					defaultsAllowed = true
				case "DEFAULT":
					if !defaultsAllowed {
						diagnostics = append(diagnostics, Diagnostic{
							Severity: SeverityError,
							Range:    tokenToRange(token),
							Message:  "':DEFAULT' must appear immediately after ':PARAMETERS'",
							Code:     CodeDefaultAfterParameters,
						})
					}
				default:
					defaultsAllowed = false
				}
			} else {
				defaultsAllowed = false
			}
		}

		if token.Type == lexer.TokenPunctuation && token.Text == ";" {
			startOfStatement = true
		}
	}

	return diagnostics
}

// checkInheritQualifiedName reports an :INHERIT whose parent is a plain
// class name (issue #269). The parent must be written as the full
// Category.ClassName; a plain name fails when the class compiles with
// "Specify the full name of the class in :INHERIT". A parent written as a
// string does not compile either (issue #372): the statement takes a name,
// so the string is reported whole, with the unquoted statement to write.
func checkInheritQualifiedName(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword ||
			!strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "INHERIT") {
			continue
		}
		var first, last *lexer.Token
		qualified, colonForm := false, false
		var written strings.Builder
		for j := i + 1; j < len(tokens); j++ {
			t := &tokens[j]
			if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
				continue
			}
			if t.Type == lexer.TokenPunctuation && t.Text == ";" {
				break
			}
			if first == nil && t.Type == lexer.TokenString {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(*t),
					Message:  quotedInheritMessage(t.Text),
					Code:     CodeInheritQualifiedName,
				})
				break
			}
			if first == nil && t.Type != lexer.TokenIdentifier {
				break
			}
			// The lexer reads `.ClassName` after the category as one token,
			// so look for the dot in the text, not as punctuation.
			if strings.Contains(t.Text, ".") {
				qualified = true
			}
			// `Category:ClassName` lexes the colon as member access or as a
			// fused `:ClassName` keyword token.
			if strings.Contains(t.Text, ":") {
				colonForm = true
			}
			written.WriteString(t.Text)
			if first == nil {
				first = t
			}
			last = t
		}
		if first == nil || qualified {
			continue
		}
		r := tokenToRange(*first)
		r.End = tokenToRange(*last).End
		message := fmt.Sprintf("':INHERIT' needs the parent's full 'Category.ClassName'; the plain name '%s' does not compile (Specify the full name of the class in :INHERIT)", first.Text)
		if colonForm {
			message = fmt.Sprintf("':INHERIT' separates category and class with '.', not ':'; write ':INHERIT %s;'", strings.ReplaceAll(written.String(), ":", "."))
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    r,
			Message:  message,
			Code:     CodeInheritQualifiedName,
		})
	}
	return diagnostics
}

// quotedInheritMessage words the finding for an :INHERIT parent written as
// a string. When the text between the delimiters is a dotted name the
// message gives the statement to write, so a client quick fix can replace
// the string with it; otherwise it says what the name must look like.
func quotedInheritMessage(quoted string) string {
	name := quoted
	if len(name) >= 2 {
		name = name[1 : len(name)-1]
	}
	if isDottedName(name) {
		return fmt.Sprintf("':INHERIT' takes the parent as a name, not a string, and a quoted parent does not compile: write ':INHERIT %s;'", name)
	}
	return "':INHERIT' takes the parent as a name, not a string, and a quoted parent does not compile: write the parent's full 'Category.ClassName' without quotes"
}

// isDottedName reports whether s is two or more identifiers joined by
// dots (`Category.ClassName`), with nothing else in it.
func isDottedName(s string) bool {
	parts := strings.Split(s, ".")
	if len(parts) < 2 {
		return false
	}
	for _, part := range parts {
		if part == "" {
			return false
		}
		for i, r := range part {
			letter := r == '_' || (r >= 'A' && r <= 'Z') || (r >= 'a' && r <= 'z')
			digit := r >= '0' && r <= '9'
			if !letter && !(digit && i > 0) {
				return false
			}
		}
	}
	return true
}

// checkInlineCodeNaming enforces the style-guide requirement that BEGININLINECODE
// blocks be named with either an identifier or a quoted string.
func checkInlineCodeNaming(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type != lexer.TokenKeyword {
			continue
		}
		if strings.ToUpper(strings.TrimPrefix(token.Text, ":")) != "BEGININLINECODE" {
			continue
		}

		nextIdx := nextSignificantTokenIndex(tokens, i+1)
		if nextIdx < 0 {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  "':BEGININLINECODE' requires a name (identifier or quoted string)",
				Code:     CodeInlineCodeNaming,
			})
			continue
		}

		next := tokens[nextIdx]
		if next.Type == lexer.TokenPunctuation && next.Text == ";" {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  "':BEGININLINECODE' requires a name (identifier or quoted string)",
				Code:     CodeInlineCodeNaming,
			})
			continue
		}

		// The compiler takes a name in double or single quotes, not in
		// brackets, and not an empty one (the SSL runner: no inline code).
		switch {
		case next.Type != lexer.TokenIdentifier && (next.Type != lexer.TokenString || strings.HasPrefix(next.Text, "[")):
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(next),
				Message:  "':BEGININLINECODE' name must be an identifier or quoted string",
				Code:     CodeInlineCodeNaming,
			})
		case next.Type == lexer.TokenString && literalContent(next) == "":
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(next),
				Message:  "':BEGININLINECODE' name must not be empty",
				Code:     CodeInlineCodeNaming,
			})
		}
	}

	return diagnostics
}

// checkBeginCaseHasCase ensures each BEGINCASE contains at least one CASE block.
func checkBeginCaseHasCase(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	type caseState struct {
		token   lexer.Token
		sawCase bool
	}
	var stack []caseState

	for _, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}

		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		switch normalized {
		case "BEGINCASE":
			stack = append(stack, caseState{token: token})
		case "CASE":
			if len(stack) > 0 {
				stack[len(stack)-1].sawCase = true
			}
		case "ENDCASE":
			if len(stack) == 0 {
				continue
			}
			state := stack[len(stack)-1]
			stack = stack[:len(stack)-1]
			if !state.sawCase {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(state.token),
					Message:  "':BEGINCASE' requires at least one ':CASE' block",
					Code:     CodeBeginCaseRequiresCase,
				})
			}
		}
	}

	return diagnostics
}

// checkTryStructure enforces TRY/CATCH/FINALLY structure rules.
func checkTryStructure(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	type tryState struct {
		token             lexer.Token
		hasCatch          bool
		hasFinally        bool
		bodyHasStatements bool
		inFinally         bool
		finallyToken      lexer.Token
		finallyHasBody    bool
		// inExtraFinally: inside a duplicate :FINALLY (diag.single_finally).
		// Its statements belong to no clause, so they must not stand in
		// for the body the first :FINALLY lacks (diag.finally_empty).
		inExtraFinally bool
	}
	var stack []tryState

	markStatement := func() {
		if len(stack) == 0 {
			return
		}

		if stack[len(stack)-1].inExtraFinally {
			return
		}

		if stack[len(stack)-1].inFinally {
			stack[len(stack)-1].finallyHasBody = true
			return
		}

		stack[len(stack)-1].bodyHasStatements = true
	}

	for _, token := range tokens {
		if token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment {
			continue
		}

		if token.Type != lexer.TokenKeyword {
			if token.Type != lexer.TokenPunctuation || token.Text != ";" {
				markStatement()
			}
			continue
		}

		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		switch normalized {
		case "PROCEDURE", "ENDPROC":
			// Ends every :TRY left open before it (unclosed_block's),
			// so a clause after it is no clause of that one.
			stack = stack[:0]
		case "TRY":
			markStatement()
			stack = append(stack, tryState{token: token})
		case "CATCH":
			if len(stack) == 0 {
				continue
			}
			// Once per :TRY, at its first handler clause.
			if top := stack[len(stack)-1]; !top.bodyHasStatements && !top.hasCatch && !top.hasFinally {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(stack[len(stack)-1].token),
					Message:  "':TRY' requires at least one statement before ':CATCH' or ':FINALLY'",
					Code:     CodeTryStructure,
				})
			}
			if stack[len(stack)-1].hasFinally {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':CATCH' must appear before ':FINALLY' in a ':TRY' block",
					Code:     CodeCatchOrderBeforeFinally,
				})
				continue
			}
			if stack[len(stack)-1].hasCatch {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "Only one ':CATCH' block is allowed per ':TRY'",
					Code:     CodeSingleCatch,
				})
				continue
			}
			stack[len(stack)-1].hasCatch = true
			stack[len(stack)-1].inFinally = false
		case "FINALLY":
			if len(stack) == 0 {
				continue
			}
			// Once per :TRY, at its first handler clause.
			if top := stack[len(stack)-1]; !top.bodyHasStatements && !top.hasCatch && !top.hasFinally {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(stack[len(stack)-1].token),
					Message:  "':TRY' requires at least one statement before ':CATCH' or ':FINALLY'",
					Code:     CodeTryStructure,
				})
			}
			if stack[len(stack)-1].hasFinally {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "Only one ':FINALLY' block is allowed per ':TRY'",
					Code:     CodeSingleFinally,
				})
				stack[len(stack)-1].inExtraFinally = true
				continue
			}
			stack[len(stack)-1].hasFinally = true
			stack[len(stack)-1].inFinally = true
			stack[len(stack)-1].finallyToken = token
		case "ENDTRY":
			if len(stack) == 0 {
				continue
			}
			state := stack[len(stack)-1]
			stack = stack[:len(stack)-1]
			if !state.hasCatch && !state.hasFinally {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(state.token),
					Message:  "':TRY' requires at least one ':CATCH' or ':FINALLY' block",
					Code:     CodeTryRequiresHandler,
				})
			}
			// An empty protected body is reported once, at the first
			// handler clause (above); bodyHasStatements only ever turns
			// true, so a second report here could never be the only one
			// (issue #255).
			if state.hasFinally && !state.finallyHasBody {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(state.finallyToken),
					Message:  "':FINALLY' must contain at least one statement",
					Code:     CodeFinallyEmpty,
				})
			}
		default:
			markStatement()
		}
	}

	return diagnostics
}

// checkErrorHandlerStructure enforces that :ERROR handlers contain at least one
// statement before :RESUME or the end of the current scope.
func checkErrorHandlerStructure(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type != lexer.TokenKeyword || strings.ToUpper(strings.TrimPrefix(token.Text, ":")) != "ERROR" {
			continue
		}

		nextIdx := -1
		for j := i + 1; j < len(tokens); j++ {
			next := tokens[j]
			if next.Type == lexer.TokenWhitespace || next.Type == lexer.TokenComment {
				continue
			}
			if next.Type == lexer.TokenPunctuation && next.Text == ";" {
				continue
			}
			nextIdx = j
			break
		}
		if nextIdx < 0 {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  "':ERROR' must contain at least one statement before ':RESUME' or the end of the current scope",
				Code:     CodeErrorHandlerStructure,
			})
			continue
		}

		next := tokens[nextIdx]
		if next.Type != lexer.TokenKeyword {
			continue
		}

		switch strings.ToUpper(strings.TrimPrefix(next.Text, ":")) {
		case "RESUME", "ENDPROC", "ENDTRY", "ENDWHILE", "NEXT", "ENDCASE", "ENDINLINECODE", "ENDREGION",
			// Any other block boundary also leaves the handler empty
			// (issue #255).
			"ENDIF", "ELSE", "CASE", "OTHERWISE", "CATCH", "FINALLY":
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  "':ERROR' must contain at least one statement before ':RESUME' or the end of the current scope",
				Code:     CodeErrorHandlerStructure,
			})
		}
	}

	return append(diagnostics, checkErrorHandlerPlacement(tokens)...)
}

// checkErrorHandlerPlacement reports the two placement defects of the
// legacy handler (issue #255, reference keywords/ERROR and RESUME): an
// `:ERROR;` with no executable statement before it in its procedure —
// the handler protects the statements before it, so placed first it
// protects nothing — and a `:RESUME;` in a procedure with no `:ERROR;`,
// which does not compile. Only the marker-statement forms count:
// `:ERROR` also appears in expression position (`LimsString(:ERROR)`).
func checkErrorHandlerPlacement(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	isMarker := func(i int) bool {
		n := nextSignificantTokenIndex(tokens, i+1)
		return n >= 0 && tokens[n].Type == lexer.TokenPunctuation && tokens[n].Text == ";"
	}

	type scopeState struct {
		protected bool // an executable statement has run before :ERROR
		hasError  bool
		resumes   []int
	}
	// Script-level statements surround the procedures, so the script
	// scope persists across them; each procedure gets its own.
	var script, proc scopeState
	inProc := false
	state := &script
	flush := func() {
		if !state.hasError {
			for _, idx := range state.resumes {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(tokens[idx]),
					Message:  "':RESUME' without an ':ERROR' handler in the same procedure does not compile",
					Code:     CodeErrorHandlerStructure,
				})
			}
		}
		*state = scopeState{}
	}

	startOfStatement := true
	for i, t := range tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if t.Type == lexer.TokenPunctuation && t.Text == ";" {
			startOfStatement = true
			continue
		}
		if !startOfStatement {
			continue
		}
		startOfStatement = false

		if t.Type != lexer.TokenKeyword {
			if !state.hasError {
				state.protected = true
			}
			continue
		}
		switch strings.ToUpper(strings.TrimPrefix(t.Text, ":")) {
		case "PROCEDURE":
			if inProc {
				flush()
			}
			inProc = true
			state = &proc
		case "ENDPROC":
			if inProc {
				flush()
			}
			inProc = false
			state = &script
		case "PARAMETERS", "DEFAULT", "DECLARE", "PUBLIC", "INCLUDE", "LABEL":
			// Declarations and markers protect nothing.
		case "ERROR":
			if !isMarker(i) {
				continue
			}
			if !state.hasError && !state.protected {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(t),
					Message:  "':ERROR' protects only the statements before it in the procedure; placed first it protects nothing. Move it to the end of the procedure",
					Code:     CodeErrorHandlerStructure,
				})
			}
			state.hasError = true
		case "RESUME":
			if isMarker(i) {
				state.resumes = append(state.resumes, i)
			}
		default:
			if !state.hasError {
				state.protected = true
			}
		}
	}
	if inProc {
		flush()
	}
	state = &script
	flush()

	return diagnostics
}

// checkCatchClauseForm enforces the source-of-truth rule that :CATCH does not
// take an exception variable or other clause content.
func checkCatchClauseForm(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type != lexer.TokenKeyword || strings.ToUpper(strings.TrimPrefix(token.Text, ":")) != "CATCH" {
			continue
		}

		nextIdx := nextSignificantTokenIndex(tokens, i+1)
		if nextIdx < 0 {
			continue
		}

		next := tokens[nextIdx]
		if next.Type == lexer.TokenPunctuation && next.Text == ";" {
			continue
		}

		// The next token on a later line is the handler's first statement:
		// the clause lost its `;` rather than gained a variable (#255).
		message := "':CATCH' does not take an exception variable; call 'GetLastSSLError()' inside the block instead"
		rng := tokenToRange(next)
		if lineLeading(tokens, nextIdx) {
			message = "':CATCH' is missing its ';' terminator - write ':CATCH;'"
			rng = tokenToRange(token)
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    rng,
			Message:  message,
			Code:     CodeCatchClauseForm,
		})
	}

	return diagnostics
}

// checkLoopAndFinallyControl validates loop control placement and FINALLY restrictions.
func checkLoopAndFinallyControl(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	type tryState struct {
		inFinally bool
	}
	var tryStack []tryState
	var loopStack []string

	inFinally := func() bool {
		for i := len(tryStack) - 1; i >= 0; i-- {
			if tryStack[i].inFinally {
				return true
			}
		}
		return false
	}

	hasLoop := func(kind string) bool {
		for i := len(loopStack) - 1; i >= 0; i-- {
			if kind == "" || loopStack[i] == kind {
				return true
			}
		}
		return false
	}

	popLoop := func(kind string) {
		for i := len(loopStack) - 1; i >= 0; i-- {
			if loopStack[i] == kind {
				loopStack = append(loopStack[:i], loopStack[i+1:]...)
				return
			}
		}
	}

	for _, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}

		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		switch normalized {
		case "PROCEDURE", "ENDPROC":
			// A block left open ends with its procedure: unclosed_block
			// says so once, and what follows is in none of it.
			tryStack, loopStack = tryStack[:0], loopStack[:0]
		case "TRY":
			tryStack = append(tryStack, tryState{})
		case "CATCH":
			if len(tryStack) > 0 {
				tryStack[len(tryStack)-1].inFinally = false
			}
		case "FINALLY":
			if len(tryStack) > 0 {
				tryStack[len(tryStack)-1].inFinally = true
			}
		case "ENDTRY":
			if len(tryStack) > 0 {
				tryStack = tryStack[:len(tryStack)-1]
			}
		case "FOR":
			loopStack = append(loopStack, "FOR")
		case "WHILE":
			loopStack = append(loopStack, "WHILE")
		case "NEXT", "ENDFOR":
			// ENDFOR is endfor_invalid's finding; it still ends the loop
			// it was meant to end (issue #255).
			popLoop("FOR")
		case "ENDWHILE":
			popLoop("WHILE")
		case "EXITFOR":
			if inFinally() {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':EXITFOR' inside a ':FINALLY' block is a compile-time error",
					Code:     CodeExitForInFinally,
				})
			}
			if !hasLoop("FOR") {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':EXITFOR' must be inside a ':FOR' loop",
					Code:     CodeExitForOutsideLoop,
				})
			}
		case "EXITWHILE":
			if inFinally() {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':EXITWHILE' inside a ':FINALLY' block is a compile-time error",
					Code:     CodeExitWhileInFinally,
				})
			}
			if !hasLoop("WHILE") {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':EXITWHILE' must be inside a ':WHILE' loop",
					Code:     CodeExitWhileOutsideLoop,
				})
			}
		case "LOOP":
			if inFinally() {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':LOOP' inside a ':FINALLY' block is a compile-time error",
					Code:     CodeLoopInFinally,
				})
			}
			if !hasLoop("") {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':LOOP' must be inside a ':WHILE' or ':FOR' loop",
					Code:     CodeLoopOutsideLoop,
				})
			}
		case "RETURN":
			if inFinally() {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "':RETURN' inside a ':FINALLY' block is a compile-time error",
					Code:     CodeReturnInFinally,
				})
			}
		}
	}

	return diagnostics
}

// checkDeprecatedKeywords reports legacy keywords that the style guide discourages in new code.
func checkDeprecatedKeywords(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for _, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}

		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		var message string
		switch {
		case normalized == "ERROR":
			message = "':ERROR' is legacy error handling. Prefer ':TRY' / ':CATCH' / ':FINALLY'"
		case normalized == "RESUME":
			message = "':RESUME' is legacy error handling. Prefer ':TRY' / ':CATCH' / ':FINALLY'"
		case normalized == "LABEL" || strings.HasPrefix(normalized, "LABEL"):
			message = "':LABEL' is legacy flow control used with Branch(); prefer structured control flow in new code"
		}

		if message != "" {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range:    tokenToRange(token),
				Message:  message,
				Code:     CodeDeprecatedKeyword,
			})
		}
	}

	return diagnostics
}

// checkNotPreferredOperators reports valid but discouraged operator forms.
func checkNotPreferredOperators(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for _, token := range tokens {
		if token.Type != lexer.TokenOperator {
			continue
		}

		switch token.Text {
		case "#":
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityInfo,
				Range:    tokenToRange(token),
				Message:  "Use '!=' instead of '#' for inequality",
				Code:     CodeNotPreferredOperator,
			})
		case "<>":
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityInfo,
				Range:    tokenToRange(token),
				Message:  "Use '!=' instead of '<>' for inequality",
				Code:     CodeNotPreferredOperator,
			})
		}
	}

	return diagnostics
}

type scientificMatch struct {
	orig                string
	suggested           string
	endIdx              int
	missingLeadingDigit bool
}

func allASCIIDigits(s string) bool {
	if len(s) == 0 {
		return false
	}
	for i := 0; i < len(s); i++ {
		if s[i] < '0' || s[i] > '9' {
			return false
		}
	}
	return true
}

// scientificNotationMatch reports whether tokens[i] starts a malformed
// scientific-notation literal (missing decimal point like `7e2` / `9E+1` or
// missing leading digit like `.5e1` / `.5e-2`). Trailing non-digit characters
// (`1e0AND`, `.5evil`) or a bare exponent letter without digits (`2e;`,
// `9E+nVar`) do not match and stay with unexpected_token.
func scientificNotationMatch(tokens []lexer.Token, i int) (scientificMatch, bool) {
	if i < 0 || i+1 >= len(tokens) || tokens[i].Type != lexer.TokenNumber {
		return scientificMatch{}, false
	}
	numTok := tokens[i]
	// Reject a number glued directly after an identifier, dot-member/unknown
	// fragment, another number, literal, keyword, or closing punctuation
	// (`o.v2e3`, `o.v2e+3`, `a[1].v2e3`, `foo.5e1`, `ExecFunction(Orders.V2e3)`).
	if i > 0 && tokens[i-1].Offset+tokens[i-1].RuneLen() == numTok.Offset {
		switch prev := tokens[i-1]; prev.Type {
		case lexer.TokenUnknown, lexer.TokenIdentifier, lexer.TokenNumber, lexer.TokenString, lexer.TokenKeyword, lexer.TokenCodeBlock:
			return scientificMatch{}, false
		case lexer.TokenOperator:
			if prev.Text == "++" || prev.Text == "--" {
				return scientificMatch{}, false
			}
		case lexer.TokenPunctuation:
			if prev.Text == ")" || prev.Text == "]" || prev.Text == "}" || prev.Text == ":" {
				return scientificMatch{}, false
			}
		}
	}
	// Reject `1e2` inside a broken double-exponent literal like `9E+1e2` where
	// tokens[i] is glued directly after `<num>E+`/`<num>e-`.
	if i >= 3 &&
		tokens[i-1].Type == lexer.TokenOperator && (tokens[i-1].Text == "+" || tokens[i-1].Text == "-") &&
		tokens[i-1].Offset+len(tokens[i-1].Text) == numTok.Offset &&
		tokens[i-2].Type == lexer.TokenIdentifier && (tokens[i-2].Text == "e" || tokens[i-2].Text == "E") &&
		tokens[i-2].Offset+len(tokens[i-2].Text) == tokens[i-1].Offset &&
		tokens[i-3].Type == lexer.TokenNumber &&
		tokens[i-3].Offset+len(tokens[i-3].Text) == tokens[i-2].Offset {
		return scientificMatch{}, false
	}
	expTok := tokens[i+1]
	if expTok.Type != lexer.TokenIdentifier || numTok.Offset+len(numTok.Text) != expTok.Offset {
		return scientificMatch{}, false
	}
	if len(expTok.Text) == 0 || (expTok.Text[0] != 'e' && expTok.Text[0] != 'E') {
		return scientificMatch{}, false
	}
	num := numTok.Text
	var prefix string
	missingLeadingDigit := false
	switch {
	case !strings.Contains(num, "."):
		prefix = num + ".0"
	case strings.HasPrefix(num, "."):
		prefix = "0" + num
		missingLeadingDigit = true
	default:
		return scientificMatch{}, false
	}

	hasGluedTrailingGarbage := func(endIdx int) bool {
		if endIdx+1 >= len(tokens) {
			return false
		}
		endTok := tokens[endIdx]
		afterTok := tokens[endIdx+1]
		if endTok.Offset+len(endTok.Text) != afterTok.Offset {
			return false
		}
		if afterTok.Type == lexer.TokenString ||
			afterTok.Type == lexer.TokenCodeBlock ||
			afterTok.Type == lexer.TokenKeyword ||
			afterTok.Type == lexer.TokenUnknown ||
			(afterTok.Type == lexer.TokenOperator && (afterTok.Text == "!" || afterTok.Text == "++" || afterTok.Text == "--" || assignmentOperators[afterTok.Text])) ||
			(afterTok.Type == lexer.TokenPunctuation && (afterTok.Text == "(" || afterTok.Text == "{" || afterTok.Text == "[" || afterTok.Text == ":")) {
			return true
		}
		return afterTok.Type == lexer.TokenIdentifier ||
			afterTok.Type == lexer.TokenNumber ||
			strings.HasPrefix(afterTok.Text, ".")
	}

	// Shape A: `7e2`, `.5e1` (exponent identifier is strictly `e<digits>`).
	if len(expTok.Text) >= 2 && allASCIIDigits(expTok.Text[1:]) {
		if hasGluedTrailingGarbage(i + 1) {
			return scientificMatch{}, false
		}
		return scientificMatch{
			orig:                num + expTok.Text,
			suggested:           prefix + expTok.Text,
			endIdx:              i + 1,
			missingLeadingDigit: missingLeadingDigit,
		}, true
	}

	// Shape B: `9E+1`, `1e-3`, `.5e-2` (bare `e`/`E` glued to `+`/`-` glued to integer digits).
	if len(expTok.Text) == 1 && i+3 < len(tokens) {
		signTok := tokens[i+2]
		digitsTok := tokens[i+3]
		if signTok.Type == lexer.TokenOperator && (signTok.Text == "+" || signTok.Text == "-") &&
			expTok.Offset+len(expTok.Text) == signTok.Offset &&
			digitsTok.Type == lexer.TokenNumber && signTok.Offset+len(signTok.Text) == digitsTok.Offset &&
			allASCIIDigits(digitsTok.Text) {
			if hasGluedTrailingGarbage(i + 3) {
				return scientificMatch{}, false
			}
			tail := expTok.Text + signTok.Text + digitsTok.Text
			return scientificMatch{
				orig:                num + tail,
				suggested:           prefix + tail,
				endIdx:              i + 3,
				missingLeadingDigit: missingLeadingDigit,
			}, true
		}
	}

	return scientificMatch{}, false
}

// checkScientificNotation detects numbers immediately followed by an exponent
// that omits the required decimal point or leading digit (e.g., 7e2 -> 7.0e2,
// 9E+1 -> 9.0E+1, .5e1 -> 0.5e1).
func checkScientificNotation(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i := 0; i < len(tokens)-1; i++ {
		m, ok := scientificNotationMatch(tokens, i)
		if !ok {
			continue
		}
		var msg string
		if m.missingLeadingDigit {
			msg = fmt.Sprintf("SSL scientific notation requires a digit before the decimal point: use '%s' instead of '%s'", m.suggested, m.orig)
		} else {
			msg = fmt.Sprintf("SSL scientific notation requires a decimal point: use '%s' instead of '%s'", m.suggested, m.orig)
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(tokens[i]),
			Message:  msg,
			Code:     CodeScientificNotation,
		})
	}

	return diagnostics
}

// checkLiteralTypeSafety reports the comparisons the style guide warns of:
// '=' on a string, and NIL compared with a default value. The operand types
// of arithmetic are judged on the expression tree (nil_in_operations,
// mixed_type_operator, arithmetic_type_mismatch).
func checkLiteralTypeSafety(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type != lexer.TokenOperator {
			continue
		}

		prevIdx := previousSignificantTokenIndex(tokens, i-1)
		nextIdx := nextSignificantTokenIndex(tokens, i+1)
		if prevIdx < 0 || nextIdx < 0 {
			continue
		}

		left := tokens[prevIdx]
		right := tokens[nextIdx]

		switch token.Text {
		case "=":
			if isNilDefaultValueComparison(left, right) {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityInfo,
					Range:    tokenToRange(token),
					Message:  "NIL is not the same as empty string, zero, or .F. Declared variables initialize to empty string, not NIL",
					Code:     CodeNilNotEmptyString,
				})
				continue
			}
			if left.Type == lexer.TokenString || right.Type == lexer.TokenString {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityInfo,
					Range:    tokenToRange(token),
					Message:  "For strings, '=' does prefix matching. Use '==' for exact string comparisons",
					Code:     CodeEqualsVsStrictEquals,
				})
			}
		case "==":
			if isNilDefaultValueComparison(left, right) {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityInfo,
					Range:    tokenToRange(token),
					Message:  "NIL is not the same as empty string, zero, or .F. Declared variables initialize to empty string, not NIL",
					Code:     CodeNilNotEmptyString,
				})
			}
		}
	}

	return diagnostics
}

func isNilDefaultValueComparison(left, right lexer.Token) bool {
	return (isNilLiteral(left) && isDefaultValueLiteral(right)) || (isNilLiteral(right) && isDefaultValueLiteral(left))
}

func isNilLiteral(token lexer.Token) bool {
	if token.Type != lexer.TokenKeyword {
		return false
	}

	canonical, ok := constants.CanonicalSSLLiteral(token.Text)
	return ok && canonical == "NIL"
}

func isEmptyStringLiteral(token lexer.Token) bool {
	if token.Type != lexer.TokenString || len(token.Text) < 2 {
		return false
	}

	switch {
	case strings.HasPrefix(token.Text, "\"") && strings.HasSuffix(token.Text, "\""):
		return len(token.Text) == 2
	case strings.HasPrefix(token.Text, "'") && strings.HasSuffix(token.Text, "'"):
		return len(token.Text) == 2
	case strings.HasPrefix(token.Text, "[") && strings.HasSuffix(token.Text, "]"):
		return len(token.Text) == 2
	default:
		return false
	}
}

func isZeroNumberLiteral(token lexer.Token) bool {
	return token.Type == lexer.TokenNumber && token.Text == "0"
}

func isFalseLiteral(token lexer.Token) bool {
	if token.Type != lexer.TokenKeyword {
		return false
	}

	canonical, ok := constants.CanonicalSSLLiteral(token.Text)
	return ok && canonical == ".F."
}

func isDefaultValueLiteral(token lexer.Token) bool {
	return isEmptyStringLiteral(token) || isZeroNumberLiteral(token) || isFalseLiteral(token)
}

func inferTypeFromName(name string) string {
	switch {
	case isHungarianExemptName(name):
		return "numeric"
	case hasStrictHungarianPrefix(name, "fn"):
		return "codeblock"
	case hasStrictHungarianPrefix(name, "s"):
		return "string"
	case hasStrictHungarianPrefix(name, "n"):
		return "numeric"
	case hasStrictHungarianPrefix(name, "b"):
		return "boolean"
	case hasStrictHungarianPrefix(name, "a"):
		return "array"
	case hasStrictHungarianPrefix(name, "o"):
		return "object"
	case hasStrictHungarianPrefix(name, "d"):
		return "date"
	default:
		return ""
	}
}

// hasStrictHungarianPrefix is the case-sensitive variant used for type
// inference. The original name must start with the lowercase prefix and the
// next non-underscore rune must be uppercase. This avoids classifying names
// like "DCUparseCat" as date-typed (its leading 'D' is the start of an
// acronym, not a Hungarian 'd' prefix).
func hasStrictHungarianPrefix(name, prefix string) bool {
	trimmed := strings.TrimLeft(name, "_")
	if !strings.HasPrefix(trimmed, prefix) {
		return false
	}
	remainder := trimmed[len(prefix):]
	remainder = strings.TrimLeft(remainder, "_")
	if remainder == "" {
		return false
	}
	return unicode.IsUpper([]rune(remainder)[0])
}

func inferFunctionReturnType(name string) string {
	sig, ok := constants.GetFunctionSignature(name)
	if !ok {
		return ""
	}

	switch strings.ToLower(sig.ReturnType) {
	case "string":
		return "string"
	case "double", "numeric", "number", "integer":
		return "numeric"
	case "boolean", "bool":
		return "boolean"
	case "array":
		return "array"
	case "date":
		return "date"
	case "object", "sslexpando", "ssldataset", "sslnetobject":
		return "object"
	case "sslfunction", "codeblock":
		return "codeblock"
	default:
		return ""
	}
}

// checkEmptyOptionalParamArrays warns when callers pass {} for trailing optional array args
// that the style guide recommends omitting entirely.
func checkEmptyOptionalParamArrays(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	targets := map[string]int{
		"DOPROC":       2,
		"EXECFUNCTION": 2,
		"GETDATASET":   2,
	}

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type != lexer.TokenIdentifier {
			continue
		}

		targetArgIndex, ok := targets[strings.ToUpper(token.Text)]
		if !ok || isMemberName(tokens, i) {
			continue
		}

		callStart := nextSignificantTokenIndex(tokens, i+1)
		if callStart < 0 || tokens[callStart].Type != lexer.TokenPunctuation || tokens[callStart].Text != "(" {
			continue
		}

		argStarts, argEnds, closeIdx := parseTopLevelCallArguments(tokens, callStart)
		if closeIdx < 0 || len(argStarts) < targetArgIndex {
			continue
		}

		argPos := targetArgIndex - 1
		if !isEmptyArrayLiteral(tokens, argStarts[argPos], argEnds[argPos]) {
			continue
		}

		hasLaterArgs := false
		for j := argPos + 1; j < len(argStarts); j++ {
			if argStarts[j] >= 0 && argEnds[j] >= argStarts[j] {
				hasLaterArgs = true
				break
			}
		}
		if hasLaterArgs {
			continue
		}

		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityInfo,
			Range: Range{
				Start: Position{Line: tokens[argStarts[argPos]].Line - 1, Character: tokens[argStarts[argPos]].Column - 1},
				End:   Position{Line: tokens[argEnds[argPos]].Line - 1, Character: tokens[argEnds[argPos]].Column - 1 + utf8.RuneCountInString(tokens[argEnds[argPos]].Text)},
			},
			Message: fmt.Sprintf("Omit the trailing empty array for '%s' instead of passing '{}'", token.Text),
			Code:    CodeEmptyOptionalParamArray,
		})
	}

	return diagnostics
}

// checkBranchTargetLabels validates literal Branch() targets
// (diag.branch_target_label). The runtime matches a target against the
// stored label text exactly — the keyword included, so `:LABEL SKIP;` is
// reached by "LABEL SKIP" — and resolves labels within the current
// procedure or script. A literal target is therefore checked against the
// labels declared in the same scope (issue #255).
func checkBranchTargetLabels(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type != lexer.TokenIdentifier || !strings.EqualFold(token.Text, "Branch") || isMemberName(tokens, i) {
			continue
		}
		if IsDotGluedName(tokens, i) {
			continue
		}

		openParenIdx := nextSignificantTokenIndex(tokens, i+1)
		if openParenIdx < 0 || tokens[openParenIdx].Type != lexer.TokenPunctuation || tokens[openParenIdx].Text != "(" {
			continue
		}

		argStarts, argEnds, closeIdx := parseTopLevelCallArguments(tokens, openParenIdx)
		if closeIdx < 0 || len(argStarts) == 0 || len(argEnds) == 0 {
			continue
		}

		argStart := argStarts[0]
		argEnd := argEnds[0]
		if argStart < 0 || argEnd < argStart || tokens[argStart].Type != lexer.TokenString || argStart != argEnd || strings.HasPrefix(tokens[argStart].Text, "[") {
			continue
		}

		target := unquoteSSLString(tokens[argStart].Text)
		if target == "" {
			continue
		}

		if !strings.HasPrefix(target, "LABEL") {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(tokens[argStart]),
				Message:  "Branch target string must include the label token text, such as \"LABEL SKIP\" or \"LABELSKIP\"",
				Code:     CodeBranchTargetLabel,
			})
			continue
		}

		labels, ok := labelsInScope(tokens, i)
		if !ok || labels[target] {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(tokens[argStart]),
			Message:  fmt.Sprintf("Branch target %q matches no ':LABEL' in this procedure; the target must equal the label text exactly, keyword included", target),
			Code:     CodeBranchTargetLabel,
		})
	}

	return diagnostics
}

// labelsInScope returns the stored texts of the labels declared in the
// procedure enclosing token idx — or, outside any procedure, at script
// level — as written, white space included: Branch() matches it exactly
// (the SSL runner: "Bad label content" for `Branch("LABEL Top")` and
// `:LABEL  Top;`). ok is false when the scope
// cannot be judged from this file alone (it pulls code in via :INCLUDE).
func labelsInScope(tokens []lexer.Token, idx int) (map[string]bool, bool) {
	// Scope bounds: the procedure that contains idx, else the whole file
	// outside procedures.
	scopeStart, scopeEnd := -1, -1
	depth := 0
	for j := 0; j < len(tokens); j++ {
		t := tokens[j]
		if t.Type != lexer.TokenKeyword {
			continue
		}
		switch strings.ToUpper(strings.TrimPrefix(t.Text, ":")) {
		case "PROCEDURE":
			if depth == 0 && j < idx {
				scopeStart = j
			}
			depth++
		case "ENDPROC":
			if depth > 0 {
				depth--
			}
			if depth == 0 && scopeStart >= 0 && scopeEnd < 0 && j > idx {
				scopeEnd = j
			}
			if depth == 0 && j < idx {
				scopeStart = -1
			}
		}
	}
	var depths []int
	if scopeStart < 0 {
		depths = procedureDepths(tokens)
	}
	inScope := func(j int) bool {
		if scopeStart >= 0 {
			return j > scopeStart && (scopeEnd < 0 || j < scopeEnd)
		}
		// Script level: outside every procedure.
		return depths[j] == 0
	}

	labels := map[string]bool{}
	// An inline-code body is text the compiler sets apart, not code of the
	// script: a label in it is none Branch() reaches (the SSL runner: "Bad
	// label content").
	var inline func(Position) bool
	for j := 0; j < len(tokens); j++ {
		t := tokens[j]
		if t.Type != lexer.TokenKeyword || !inScope(j) {
			continue
		}
		if inline == nil {
			inline = InlineBodyAt(tokens)
		}
		if inline(tokenToRange(t).Start) {
			continue
		}
		name := strings.TrimPrefix(t.Text, ":")
		if strings.EqualFold(name, "INCLUDE") {
			return nil, false
		}
		if !strings.HasPrefix(strings.ToUpper(name), "LABEL") {
			continue
		}
		var b strings.Builder
		b.WriteString(name)
		for k := j + 1; k < len(tokens); k++ {
			if tokens[k].Type == lexer.TokenPunctuation && tokens[k].Text == ";" {
				break
			}
			if tokens[k].Type == lexer.TokenComment {
				continue
			}
			b.WriteString(tokens[k].Text)
		}
		labels[b.String()] = true
	}
	return labels, true
}

// procedureDepths returns the :PROCEDURE nesting depth at each token; a
// :PROCEDURE or :ENDPROC keyword itself counts as inside.
func procedureDepths(tokens []lexer.Token) []int {
	depths := make([]int, len(tokens))
	depth := 0
	for k, t := range tokens {
		if t.Type == lexer.TokenKeyword {
			switch strings.ToUpper(strings.TrimPrefix(t.Text, ":")) {
			case "PROCEDURE":
				depth++
				depths[k] = depth
				continue
			case "ENDPROC":
				depths[k] = depth
				if depth > 0 {
					depth--
				}
				continue
			}
		}
		depths[k] = depth
	}
	return depths
}

func unquoteSSLString(text string) string {
	if len(text) >= 2 {
		switch {
		case text[0] == '"' && text[len(text)-1] == '"':
			return text[1 : len(text)-1]
		case text[0] == '\'' && text[len(text)-1] == '\'':
			return text[1 : len(text)-1]
		case text[0] == '[' && text[len(text)-1] == ']':
			return text[1 : len(text)-1]
		}
	}
	return text
}

// checkPublicVariables warns on :PUBLIC usage because the style guide treats it
// as risky shared state.
func checkPublicVariables(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for _, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}
		if strings.ToUpper(strings.TrimPrefix(token.Text, ":")) != "PUBLIC" {
			continue
		}

		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityInfo,
			Range:    tokenToRange(token),
			Message:  "':PUBLIC' variables persist across procedures and risk namespace pollution. Prefer ':DECLARE' with parameter passing",
			Code:     CodeLimitPublicVars,
		})
	}

	return diagnostics
}

// checkProcedureParameterCounts reports procedures whose parameter count
// exceeds the style guide's recommended maximum (8), with a sharper
// message past the platform's own warning threshold (20). Both tiers are
// info severity under one code; the range is the procedure name.
func checkProcedureParameterCounts(tokens []lexer.Token, procedures []parser.ProcedureInfo) []Diagnostic {
	var diagnostics []Diagnostic

	for _, proc := range procedures {
		count := len(proc.Parameters)
		if count <= 8 {
			continue
		}
		message := fmt.Sprintf("Procedure '%s' has %d parameters; style guide recommends at most 8 per procedure", proc.Name, count)
		if count > 20 {
			message = fmt.Sprintf("Procedure '%s' has %d parameters; procedures with more than 20 parameters should be refactored", proc.Name, count)
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityInfo,
			Range:    ProcedureNameRange(tokens, proc),
			Message:  message,
			Code:     CodeMaxParamsWarning,
		})
	}

	return diagnostics
}

// checkNameLengths warns when variable or procedure names exceed style guide limits.
// Style guide: variable names max 20 characters (excluding Hungarian prefix),
// procedure names max 30 characters.
func checkNameLengths(variables []parser.VariableInfo, procedures []parser.ProcedureInfo, prefixes []string) []Diagnostic {
	var diagnostics []Diagnostic

	for _, v := range variables {
		// Strip Hungarian prefix to get the effective name length
		effectiveName := v.Name
		trimmed := strings.TrimLeft(v.Name, "_")
		if trimmed != "" {
			lower := strings.ToLower(trimmed)
			for _, prefix := range prefixes {
				if strings.HasPrefix(lower, prefix) {
					rest := trimmed[len(prefix):]
					if len(rest) > 0 && unicode.IsUpper([]rune(rest)[0]) {
						effectiveName = rest
						break
					}
				}
			}
		}

		if len(effectiveName) > 20 {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityInfo,
				Range: Range{
					Start: Position{Line: v.Line - 1, Character: v.Column - 1},
					End:   Position{Line: v.Line - 1, Character: v.Column - 1 + len(v.Name)},
				},
				Message: fmt.Sprintf("Variable name '%s' exceeds 20-character limit (effective length %d excluding prefix)", v.Name, len(effectiveName)),
				Code:    CodeIdentifierTooLong,
			})
		}
	}

	for _, proc := range procedures {
		if len(proc.Name) > 30 {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityInfo,
				Range: Range{
					Start: Position{Line: proc.StartLine - 1, Character: 0},
					End:   Position{Line: proc.StartLine - 1, Character: len(proc.Name)},
				},
				Message: fmt.Sprintf("Procedure name '%s' exceeds 30-character limit (length %d)", proc.Name, len(proc.Name)),
				Code:    CodeIdentifierTooLong,
			})
		}
	}

	return diagnostics
}

// checkVisibilityAnnotations validates /*@private; and /*@protected;
// annotations. The one effective placement is the exact lowercase form on
// its own line immediately before a script :PROCEDURE; everything else the
// author plainly meant as an annotation is inert and reported, because the
// procedure silently stays public (issue #255). Class methods are always
// public, so any annotation in a class file is inert too. An effective
// annotation instead gets the info-tier visibility_annotation_usage note
// (issue #198) for teams that prefer procedures unannotated, unless it is
// the `/*@private;` the style guide requires on a raise-only helper (issue
// #371). At most one of the two rules speaks per annotation, and the
// verdict matches parser.ProcedureInfo.IsPrivate.
func checkVisibilityAnnotations(tokens []lexer.Token, calls []parser.CallSite) []Diagnostic {
	var diagnostics []Diagnostic

	raiseOnly := raiseOnlyProcedures(tokens, calls)
	inClass := false
	warn := func(token lexer.Token, msg string) {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    tokenToRange(token),
			Message:  msg,
			Code:     CodeVisibilityAnnotation,
		})
	}

	for i, token := range tokens {
		if token.Type == lexer.TokenKeyword {
			normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
			if normalized == "CLASS" {
				inClass = true
			}
		}

		if token.Type != lexer.TokenComment {
			continue
		}

		content, exact := parser.ParseVisibilityAnnotation(token.Text)
		nearContent, nearMiss := parser.ParseNearMissVisibilityAnnotation(token.Text)
		if !exact && !nearMiss {
			continue
		}
		attach, nextIdx := parser.VisibilityAnnotationAttachment(tokens, i)

		if inClass {
			if exact || attach != parser.AnnotationNoProcedure {
				if !exact {
					content = nearContent
				}
				warn(token, fmt.Sprintf("Visibility annotation '/*@%s;' has no effect on class methods — class methods are always public/virtual", content))
			}
			continue
		}

		if nearMiss {
			// A near-miss spelling is ordinary comment text; only one that
			// stands before a :PROCEDURE is plainly an annotation attempt.
			if attach != parser.AnnotationNoProcedure {
				warn(token, fmt.Sprintf("'%s' is not a recognized visibility annotation, so the procedure stays public — write exactly '/*@%s;' (lowercase, no spaces)", strings.TrimSpace(token.Text), nearContent))
			}
			continue
		}

		switch attach {
		case parser.AnnotationAttached:
			// The convention's one required exception: a raise-only helper
			// is marked private, so its annotation is not a finding.
			if content == "private" && raiseOnly[nextIdx] {
				continue
			}
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityInfo,
				Range:    tokenToRange(token),
				Message:  fmt.Sprintf("Visibility annotation '/*@%s;' - this team convention prefers procedures unannotated; the one exception is a raise-only helper, marked '/*@private;'", content),
				Code:     CodeVisibilityAnnotationUsage,
			})
		case parser.AnnotationDetached:
			warn(token, fmt.Sprintf("Visibility annotation '/*@%s;' must sit on its own line immediately before ':PROCEDURE' — a blank line, another comment, or a shared line breaks the association, so the procedure stays public", content))
		default:
			// Followed by another keyword: provably misplaced. Followed by
			// an expression statement or nothing: left alone, since
			// annotation-shaped comments also serve as prose markers.
			if nextIdx >= 0 && tokens[nextIdx].Type == lexer.TokenKeyword {
				warn(token, fmt.Sprintf("Visibility annotation '/*@%s;' should appear on its own line immediately before ':PROCEDURE'", content))
			}
		}
	}

	return diagnostics
}

// raiseOnlyProcedures reports, by the token index of its `:PROCEDURE`
// keyword, each procedure that reports failure by raising: its body holds a
// `RaiseError(...)` call that no `:TRY` body of the same procedure with a
// `:CATCH` encloses, so the error leaves the procedure. That is the helper
// the style guide requires to be `/*@private;`
// (private_raise_only_helpers), because only the entry point that catches
// its error may call it. A raise the procedure catches itself does not
// count, nor does a member call `recv:RaiseError(...)`, which is not the
// built-in (D10). A legacy `:ERROR;` marker in the procedure catches like a
// `:CATCH`: it goes last and protects the statements before it, so a raise
// ahead of it does not leave, while one inside the handler does.
func raiseOnlyProcedures(tokens []lexer.Token, calls []parser.CallSite) map[int]bool {
	// Each :TRY's body, [start, end), and whether a :CATCH follows it.
	type tryFrame struct {
		start, end int
		hasCatch   bool
	}
	var frames []tryFrame
	var open []int // indices into frames, innermost last
	procAt := make([]int, len(tokens))
	// errorMarker is the procedure's first `:ERROR;` statement, by the
	// procedure's keyword index. `:ERROR` in an expression is not one.
	errorMarker := map[int]int{}
	proc := -1
	for i := range tokens {
		procAt[i] = proc
		if tokens[i].Type != lexer.TokenKeyword {
			continue
		}
		switch strings.ToUpper(strings.TrimPrefix(tokens[i].Text, ":")) {
		case "PROCEDURE":
			proc = i
			procAt[i] = i
		case "ENDPROC":
			proc = -1
		case "ERROR":
			if _, seen := errorMarker[proc]; proc >= 0 && !seen {
				next := nextSignificantTokenIndex(tokens, i+1)
				prev := previousSignificantTokenIndex(tokens, i-1)
				if next >= 0 && tokens[next].Text == ";" && (prev < 0 || tokens[prev].Text == ";") {
					errorMarker[proc] = i
				}
			}
		case "TRY":
			frames = append(frames, tryFrame{start: i, end: len(tokens)})
			open = append(open, len(frames)-1)
		case "CATCH", "FINALLY":
			if len(open) > 0 {
				f := &frames[open[len(open)-1]]
				if f.end == len(tokens) {
					f.end = i
				}
				if strings.EqualFold(strings.TrimPrefix(tokens[i].Text, ":"), "CATCH") {
					f.hasCatch = true
				}
			}
		case "ENDTRY":
			if len(open) > 0 {
				f := &frames[open[len(open)-1]]
				if f.end == len(tokens) {
					f.end = i
				}
				open = open[:len(open)-1]
			}
		}
	}

	raiseOnly := map[int]bool{}
	for _, site := range calls {
		if site.Qualified() || !strings.EqualFold(site.Name, "RaiseError") {
			continue
		}
		idx := site.Call.Children[0].Start
		if idx < 0 || idx >= len(tokens) || procAt[idx] < 0 {
			continue
		}
		marker, hasMarker := errorMarker[procAt[idx]]
		caught := hasMarker && idx < marker
		for _, f := range frames {
			// A :TRY of another procedure cannot enclose this call: a
			// procedure's blocks end with it.
			if f.hasCatch && f.start < idx && idx < f.end && procAt[f.start] == procAt[idx] {
				caught = true
				break
			}
		}
		if !caught {
			raiseOnly[procAt[idx]] = true
		}
	}
	return raiseOnly
}

// checkNilMethodCalls detects patterns where methods are called on NIL values.
// Style guide: "Do NOT call instance methods on NIL (raises error)".
// This uses conservative analysis — only flags cases where a variable is
// compared to NIL or known to be NIL from assignment context.
//
// Tracking replays assignments in source order, with two flow-aware
// guards (issue #304): a use guarded by a negated-emptiness test of the
// same variable (`!Empty(v)`, `v != NIL`) in an enclosing :IF/:WHILE
// condition or an earlier `.AND.` operand of the same condition is
// skipped, and a NIL assignment inside an :IF branch or loop body that
// ends in :RETURN does not reach code after that branch.
func checkNilMethodCalls(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// Track variables assigned NIL
	nilVars := make(map[string]bool)
	flow := newNilFlow()
	// condGuards marks, per token index inside an :IF/:WHILE condition,
	// the variables an earlier `.AND.` operand proved non-empty.
	condGuards := make(map[int]map[string]bool)

	// isQualified reports whether the identifier at idx is a `:`-qualified
	// member (`Me:oClient`, `oOuter:oInner`) rather than a bare local —
	// members are object state, not the locals this check tracks
	// (issue #207: `Me:oClient := NIL;` in a teardown must not poison the
	// bare name for the whole file).
	isQualified := func(idx int) bool {
		prev := previousSignificantTokenIndex(tokens, idx-1)
		return prev >= 0 && tokens[prev].Type == lexer.TokenPunctuation && tokens[prev].Text == ":"
	}

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]

		// Locals live per procedure; tracking resets at each boundary.
		if token.Type == lexer.TokenKeyword {
			kw := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
			switch kw {
			case "PROCEDURE", "ENDPROC":
				nilVars = make(map[string]bool)
				flow = newNilFlow()
			case "IF", "WHILE":
				end, body, inCond := nilConditionGuards(tokens, i+1)
				for idx, vars := range inCond {
					condGuards[idx] = vars
				}
				flow.open(body, end)
			case "FOR":
				flow.open(nil, i)
			case "BEGINCASE", "TRY":
				flow.openOpaque()
			case "ELSE":
				flow.branch(nilVars)
			case "ENDIF", "ENDWHILE", "NEXT":
				flow.close(nilVars)
			case "ENDCASE", "ENDTRY":
				flow.closeOpaque()
			case "RETURN":
				flow.markReturned()
			case "EXITWHILE", "EXITFOR", "LOOP":
				flow.markJumped()
			}
		}

		// Track NIL assignments: x := NIL;
		if token.Type == lexer.TokenOperator && token.Text == ":=" {
			prevIdx := previousSignificantTokenIndex(tokens, i-1)
			nextIdx := nextSignificantTokenIndex(tokens, i+1)
			if prevIdx >= 0 && nextIdx >= 0 &&
				tokens[prevIdx].Type == lexer.TokenIdentifier && !isQualified(prevIdx) {
				nextTok := tokens[nextIdx]
				name := strings.ToUpper(tokens[prevIdx].Text)
				isNilAssign := strings.EqualFold(nextTok.Text, "NIL") &&
					(nextTok.Type == lexer.TokenIdentifier || nextTok.Type == lexer.TokenKeyword)
				if isNilAssign {
					flow.recordNil(name, nilVars[name])
					nilVars[name] = true
				} else {
					// Any non-NIL assignment clears the flag
					delete(nilVars, name)
				}
			}
		}

		// Check for method calls on NIL literal: NIL:Method()
		isNilToken := strings.EqualFold(token.Text, "NIL") &&
			(token.Type == lexer.TokenIdentifier || token.Type == lexer.TokenKeyword)
		if isNilToken {
			nextIdx := nextSignificantTokenIndex(tokens, i+1)
			if nextIdx >= 0 {
				nextTok := tokens[nextIdx]
				// NIL has no members: `NIL:ToString()` does not compile, even
				// where it never runs (the SSL runner: "CallMethod. Expecting
				// ME,BASE,IDENT,COLON,CALL"), so this path is an error.
				if nextTok.Type == lexer.TokenPunctuation && nextTok.Text == ":" {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(token),
						Message:  "NIL has no members: the compiler takes no `NIL:Name`, even where it never runs.",
						Code:     CodeNilMethodCall,
					})
				}
			}
		}

		// Check for method calls on variables known to be NIL. A
		// `:`-qualified occurrence is a member in a chain
		// (`Me:oClient:Send(...)`), not the tracked local.
		upper := strings.ToUpper(token.Text)
		if token.Type == lexer.TokenIdentifier && nilVars[upper] && !isQualified(i) &&
			!condGuards[i][upper] && !flow.guarded(upper, i) {
			nextIdx := nextSignificantTokenIndex(tokens, i+1)
			if nextIdx >= 0 && tokens[nextIdx].Type == lexer.TokenPunctuation && tokens[nextIdx].Text == ":" {
				// Check it's a member access, not assignment
				memberIdx := nextSignificantTokenIndex(tokens, nextIdx+1)
				if memberIdx >= 0 && tokens[memberIdx].Type == lexer.TokenIdentifier {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityWarning,
						Range:    tokenToRange(token),
						Message:  fmt.Sprintf("Variable '%s' may be NIL at this point. Calling methods on NIL raises an error.", token.Text),
						Code:     CodeNilMethodCall,
					})
				}
			}
		}
	}

	return diagnostics
}

// nilFrame is one open block for checkNilMethodCalls' flow guards.
type nilFrame struct {
	// opaque frames (:BEGINCASE, :TRY) neither guard nor restore: a CASE
	// branch can fall through to the next, and a :CATCH runs after part
	// of the :TRY body, so their sections are not isolated paths.
	opaque bool
	// guards are the variables the condition proved non-empty for the
	// current branch, active after token index guardsFrom (the
	// condition's `;`). Cleared at :ELSE and when the variable is
	// reassigned NIL inside the branch.
	guards     map[string]bool
	guardsFrom int
	// returned is set by a :RETURN directly in the current branch;
	// jumped by :EXITWHILE/:EXITFOR/:LOOP anywhere inside, which can
	// leave the branch before that :RETURN.
	returned, jumped bool
	// saved holds, for each variable assigned NIL in the current branch,
	// its state before the branch's first such assignment.
	saved map[string]bool
	// mayNil collects the NIL assignments that reach the end of an
	// earlier branch of this :IF, re-applied at :ENDIF.
	mayNil map[string]bool
}

type nilFlowState struct {
	frames []*nilFrame
}

func newNilFlow() *nilFlowState { return &nilFlowState{} }

func (f *nilFlowState) open(guards map[string]bool, guardsFrom int) {
	f.frames = append(f.frames, &nilFrame{
		guards:     guards,
		guardsFrom: guardsFrom,
		saved:      map[string]bool{},
		mayNil:     map[string]bool{},
	})
}

func (f *nilFlowState) openOpaque() {
	f.frames = append(f.frames, &nilFrame{opaque: true, saved: map[string]bool{}, mayNil: map[string]bool{}})
}

func (f *nilFlowState) top() *nilFrame {
	if len(f.frames) == 0 {
		return nil
	}
	return f.frames[len(f.frames)-1]
}

// recordNil notes a NIL assignment: the innermost non-opaque frame
// remembers the variable's prior state, and every open frame stops
// guarding it.
func (f *nilFlowState) recordNil(name string, prior bool) {
	for _, fr := range f.frames {
		delete(fr.guards, name)
	}
	if fr := f.top(); fr != nil {
		if _, seen := fr.saved[name]; !seen {
			fr.saved[name] = prior
		}
	}
}

func (f *nilFlowState) markReturned() {
	if fr := f.top(); fr != nil {
		fr.returned = true
	}
}

func (f *nilFlowState) markJumped() {
	for _, fr := range f.frames {
		fr.jumped = true
	}
}

// endBranch settles the current branch of the top frame: NIL assignments
// that reach its end are kept in mayNil, and every NIL assignment made in
// the branch is undone so the next branch (or the code after a branch
// that returned) starts from the state before it.
func (f *nilFlowState) endBranch(fr *nilFrame, nilVars map[string]bool) {
	reaches := !fr.returned || fr.jumped
	for name, prior := range fr.saved {
		if reaches && nilVars[name] {
			fr.mayNil[name] = true
		}
		if prior {
			nilVars[name] = true
		} else {
			delete(nilVars, name)
		}
	}
	fr.saved = map[string]bool{}
	fr.returned = false
}

// branch handles :ELSE: the THEN branch's NIL assignments cannot reach
// the ELSE branch, and the ELSE branch is not guarded by the condition.
func (f *nilFlowState) branch(nilVars map[string]bool) {
	fr := f.top()
	if fr == nil || fr.opaque {
		return
	}
	f.endBranch(fr, nilVars)
	fr.guards = nil
}

// close handles the end of an :IF or loop: assignments that reached the
// end of any branch apply after the block, and the frame's remaining
// prior states pass to the enclosing frame.
func (f *nilFlowState) close(nilVars map[string]bool) {
	fr := f.top()
	if fr == nil || fr.opaque {
		return
	}
	f.endBranch(fr, nilVars)
	f.frames = f.frames[:len(f.frames)-1]
	for name := range fr.mayNil {
		prior := nilVars[name]
		f.recordNil(name, prior)
		nilVars[name] = true
	}
}

func (f *nilFlowState) closeOpaque() {
	fr := f.top()
	if fr == nil || !fr.opaque {
		return
	}
	f.frames = f.frames[:len(f.frames)-1]
	// Assignments inside pass through unchanged; the enclosing frame
	// still owns their prior states.
	if parent := f.top(); parent != nil {
		for name, prior := range fr.saved {
			if _, seen := parent.saved[name]; !seen {
				parent.saved[name] = prior
			}
		}
	}
}

func (f *nilFlowState) guarded(name string, idx int) bool {
	for _, fr := range f.frames {
		if idx > fr.guardsFrom && fr.guards[name] {
			return true
		}
	}
	return false
}

// nilConditionGuards reads an :IF/:WHILE condition starting at token
// index start, through its terminating `;`. It returns the `;` index,
// the variables the whole condition proves non-empty (an operand
// `!Empty(v)`, `.NOT. Empty(v)`, or `v != NIL` that must hold for the
// condition to hold), and, per later token index, the variables proven by
// an earlier operand of the same `.AND.` chain — `.AND.` short-circuits, so
// `!Empty(v) .AND. v:Prop` never reaches `v:Prop` when v is empty (issue
// #304). Parentheses group without changing any of it.
func nilConditionGuards(tokens []lexer.Token, start int) (int, map[string]bool, map[int]map[string]bool) {
	end := start
	for end < len(tokens) && (tokens[end].Type != lexer.TokenPunctuation || tokens[end].Text != ";") {
		end++
	}
	cond, _ := parser.ParseExpression(tokens[:end], start)

	inCond := map[int]map[string]bool{}
	var walk func(e *parser.Expr, proven map[string]bool)
	walk = func(e *parser.Expr, proven map[string]bool) {
		if e == nil {
			return
		}
		if e.Kind == parser.ExprIdentifier && len(proven) > 0 {
			inCond[e.Start] = proven
		}
		if e.Kind == parser.ExprBinary && strings.EqualFold(e.Op, ".AND.") && len(e.Children) == 2 {
			walk(e.Children[0], proven)
			walk(e.Children[1], unionNames(proven, provenNonEmpty(e.Children[0])))
			return
		}
		for _, child := range e.Children {
			walk(child, proven)
		}
	}
	walk(cond, nil)
	return end, provenNonEmpty(cond), inCond
}

// provenNonEmpty returns the upper-cased names of the variables that cannot
// be empty when e is true.
func provenNonEmpty(e *parser.Expr) map[string]bool {
	e = stripGroups(e)
	if e == nil {
		return nil
	}
	switch {
	case e.Kind == parser.ExprBinary && len(e.Children) == 2:
		left, right := stripGroups(e.Children[0]), stripGroups(e.Children[1])
		switch strings.ToUpper(e.Op) {
		case ".AND.":
			return unionNames(provenNonEmpty(left), provenNonEmpty(right))
		case "!=", "<>", "#":
			if isNilExpr(left) {
				left, right = right, left
			}
			if isNilExpr(right) && left != nil && left.Kind == parser.ExprIdentifier {
				return map[string]bool{strings.ToUpper(left.Name): true}
			}
		}
	case e.Kind == parser.ExprUnary && len(e.Children) == 1 && (e.Op == "!" || strings.EqualFold(e.Op, ".NOT.")):
		call := stripGroups(e.Children[0])
		if call == nil || call.Kind != parser.ExprCall || len(call.Children) != 2 ||
			call.Children[0].Kind != parser.ExprIdentifier || !strings.EqualFold(call.Children[0].Name, "Empty") {
			return nil
		}
		if arg := stripGroups(call.Children[1]); arg != nil && arg.Kind == parser.ExprIdentifier {
			return map[string]bool{strings.ToUpper(arg.Name): true}
		}
	}
	return nil
}

func unionNames(a, b map[string]bool) map[string]bool {
	if len(a) == 0 {
		return b
	}
	if len(b) == 0 {
		return a
	}
	out := make(map[string]bool, len(a)+len(b))
	for name := range a {
		out[name] = true
	}
	for name := range b {
		out[name] = true
	}
	return out
}

func nextSignificantTokenIndex(tokens []lexer.Token, start int) int {
	for i := start; i < len(tokens); i++ {
		if tokens[i].Type == lexer.TokenWhitespace || tokens[i].Type == lexer.TokenComment {
			continue
		}
		return i
	}
	return -1
}

func parseTopLevelCallArguments(tokens []lexer.Token, openParenIdx int) ([]int, []int, int) {
	var argStarts []int
	var argEnds []int

	parenDepth := 0
	bracketDepth := 0
	braceDepth := 0
	argStart := -1

	for i := openParenIdx; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type == lexer.TokenComment || token.Type == lexer.TokenWhitespace {
			continue
		}

		if token.Type == lexer.TokenPunctuation {
			switch token.Text {
			case "(":
				parenDepth++
				if parenDepth == 1 {
					continue
				}
			case ")":
				if parenDepth == 1 {
					if argStart >= 0 {
						argStarts = append(argStarts, argStart)
						argEnds = append(argEnds, previousSignificantTokenIndex(tokens, i-1))
					}
					return argStarts, argEnds, i
				}
				parenDepth--
			case "[":
				bracketDepth++
			case "]":
				bracketDepth--
			case "{":
				braceDepth++
			case "}":
				braceDepth--
			case ",":
				if parenDepth == 1 && bracketDepth == 0 && braceDepth == 0 {
					if argStart >= 0 {
						argStarts = append(argStarts, argStart)
						argEnds = append(argEnds, previousSignificantTokenIndex(tokens, i-1))
						argStart = -1
					} else {
						argStarts = append(argStarts, -1)
						argEnds = append(argEnds, -1)
					}
					continue
				}
			}
		}

		if parenDepth == 1 && argStart < 0 {
			argStart = i
		}
	}

	return nil, nil, -1
}

func previousSignificantTokenIndex(tokens []lexer.Token, start int) int {
	for i := start; i >= 0; i-- {
		if tokens[i].Type == lexer.TokenWhitespace || tokens[i].Type == lexer.TokenComment {
			continue
		}
		return i
	}
	return -1
}

func isEmptyArrayLiteral(tokens []lexer.Token, startIdx, endIdx int) bool {
	if startIdx < 0 || endIdx < startIdx {
		return false
	}

	significant := make([]lexer.Token, 0, endIdx-startIdx+1)
	for i := startIdx; i <= endIdx; i++ {
		if tokens[i].Type == lexer.TokenWhitespace || tokens[i].Type == lexer.TokenComment {
			continue
		}
		significant = append(significant, tokens[i])
	}

	return len(significant) == 2 &&
		significant[0].Type == lexer.TokenPunctuation && significant[0].Text == "{" &&
		significant[1].Type == lexer.TokenPunctuation && significant[1].Text == "}"
}

// checkGlobalAssignment checks for assignment to global variables.
// Global variables are pre-declared and should not be assigned to.
// Always checks SSLWriteCheckedGlobals (MYUSERNAME); also checks user-configured globals.
// An in-file declaration (:DECLARE/:PARAMETERS/:PUBLIC) suppresses the check
// for that name (issue #169): a declared local that happens to collide with a
// status keyword (loop variable iS vs IS) is the author's own variable, and a
// :PUBLIC declaration marks this file as the initializer that creates the
// global — "globals are read-only" holds for consumers, not the declarer.
func checkGlobalAssignment(tokens []lexer.Token, declared []parser.VariableInfo, globals []string) []Diagnostic {
	var diagnostics []Diagnostic

	declaredSet := make(map[string]bool)
	for _, v := range declared {
		declaredSet[strings.ToUpper(v.Name)] = true
	}

	// Build a case-insensitive set of global variable names.
	// Always include built-in predefined globals and status keywords.
	globalSet := make(map[string]bool)
	for _, g := range constants.SSLWriteCheckedGlobals {
		globalSet[strings.ToUpper(g)] = true
	}
	for _, g := range constants.SSLStatusKeywords {
		globalSet[strings.ToUpper(g)] = true
	}
	for _, g := range globals {
		globalSet[strings.ToUpper(g)] = true
	}

	// Look for assignment patterns: identifier := value
	for i := 0; i < len(tokens); i++ {
		token := tokens[i]

		// Skip non-identifiers
		if token.Type != lexer.TokenIdentifier {
			continue
		}

		// Check if this identifier is a global
		if !globalSet[strings.ToUpper(token.Text)] {
			continue
		}

		// A qualified member belongs to its object, even when its name
		// matches a predefined or configured global (oSummary:pending).
		if prev := previousSignificantTokenIndex(tokens, i-1); prev >= 0 &&
			tokens[prev].Type == lexer.TokenPunctuation && tokens[prev].Text == ":" {
			continue
		}
		if IsDotGluedName(tokens, i) {
			continue
		}

		// Declared in this file — the author's own variable, or the
		// initializer script that creates the global (issue #169).
		if declaredSet[strings.ToUpper(token.Text)] {
			continue
		}

		// Look ahead for := assignment operator
		j := i + 1
		for j < len(tokens) && tokens[j].Type == lexer.TokenWhitespace {
			j++
		}

		if j < len(tokens) && tokens[j].Type == lexer.TokenOperator && tokens[j].Text == ":=" {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range:    tokenToRange(token),
				Message:  fmt.Sprintf("Assignment to global variable '%s' changes it for every routine that reads it", token.Text),
				Code:     CodeGlobalAssignment,
			})
		}
	}

	return diagnostics
}

// checkUndeclaredVariables checks for usage of undeclared variables.
// This implements the logic specified in DIAGNOSTICS_SPECIFICATION.md Section 5.
// It addresses GitHub issues:
//   - Issue #55: Globals config should recognize variables as pre-declared
//   - Issue #56: :INCLUDE paths should be skipped from checking
//   - Issue #2: 'Me' should be recognized as a built-in identifier
//   - Issue #53: Function calls (identifier followed by '(') should be skipped
//
// It reports the first undeclared use of each name; undeclaredUses holds the
// verdict, which feature.semantic_tokens shares.
func checkUndeclaredVariables(tokens []lexer.Token, p *parser.Parser, globals []string, includeDeclared []string, isEndpoint bool) []Diagnostic {
	var diagnostics []Diagnostic

	// Track which undeclared variables we've already reported (once per scope)
	reported := make(map[string]bool)
	// `EXITFOR;` is a keyword without its colon (diag.bare_keyword_statement).
	keywords := bareKeywordStatements(tokens)

	for _, i := range undeclaredUses(tokens, p, globals, includeDeclared, isEndpoint) {
		if keywords[i] != "" {
			continue
		}
		token := tokens[i]
		upperName := strings.ToUpper(token.Text)

		// Report undeclared variable (once per name)
		if !reported[upperName] {
			reported[upperName] = true
			message := fmt.Sprintf("Variable '%s' is not declared", token.Text)
			if use, ok := constants.SSLNonBaseGlobals[upperName]; ok {
				message += fmt.Sprintf("; a base installation does not declare it as a global, use %s instead", use)
			}
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range:    tokenToRange(token),
				Message:  message,
				Code:     CodeUndeclaredVariable,
			})
		}
	}

	return diagnostics
}

// checkUndeclaredAssignments reports each variable that only an assignment
// makes, at the first one (diag.undeclared_assignment, issue #417).
func checkUndeclaredAssignments(tokens []lexer.Token, p *parser.Parser, globals []string, includeDeclared []string, isEndpoint bool) []Diagnostic {
	var diagnostics []Diagnostic
	_, assigned := namesUndeclared(tokens, p, globals, includeDeclared, isEndpoint)
	for _, i := range assigned {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    tokenToRange(tokens[i]),
			Message:  fmt.Sprintf("Variable '%s' is assigned and declared nowhere in this file. Add it to a :DECLARE, or correct the name if another variable was meant", tokens[i].Text),
			Code:     CodeUndeclaredAssignment,
		})
	}
	return diagnostics
}

// firstUndeclaredAssignments keeps one undeclared_assignment for a name, the
// first in the file: the bodies of code blocks are read apart from the code
// around them, so a name assigned in both is found twice.
func firstUndeclaredAssignments(diagnostics []Diagnostic) []Diagnostic {
	// The messages differ in the name alone.
	first := map[string]Position{}
	for _, d := range diagnostics {
		key := strings.ToUpper(d.Message)
		if at, seen := first[key]; d.Code == CodeUndeclaredAssignment && (!seen || comparePositions(d.Range.Start, at) < 0) {
			first[key] = d.Range.Start
		}
	}
	return slices.DeleteFunc(diagnostics, func(d Diagnostic) bool {
		return d.Code == CodeUndeclaredAssignment && d.Range.Start != first[strings.ToUpper(d.Message)]
	})
}

// undeclaredUses returns the token index of every use of an undeclared
// variable, in source order. An assignment declares its target from that
// point on, so a use after it is declared and a use before it is not.
func undeclaredUses(tokens []lexer.Token, p *parser.Parser, globals []string, includeDeclared []string, isEndpoint bool) []int {
	uses, _ := namesUndeclared(tokens, p, globals, includeDeclared, isEndpoint)
	return uses
}

// namesUndeclared returns undeclaredUses, and with them the token index of
// the assignment that makes each variable nothing declares: the first one.
func namesUndeclared(tokens []lexer.Token, p *parser.Parser, globals []string, includeDeclared []string, isEndpoint bool) (uses, assigned []int) {
	pathTokens := unquotedPathTokens(tokens)

	// Build set of declared variables from the token stream, ignoring stored
	// text inside :BEGININLINECODE bodies so inline declarations never hide
	// undeclared variables in real code.
	declaredVars := make(map[string]bool)
	inline := InlineBodyAt(tokens)
	variables := p.ExtractVariables()
	for _, v := range variables {
		if inline(Position{Line: v.Line - 1, Character: v.Column - 1}) {
			continue
		}
		declaredVars[strings.ToUpper(v.Name)] = true
	}

	// Add configured globals to declared variables (Issue #55)
	for _, g := range globals {
		declaredVars[strings.ToUpper(g)] = true
	}

	// Names declared by resolved :INCLUDE targets count as declared —
	// :INCLUDE splices the included script's full text
	// (spec feature.cross_file_resolution/A18-A19).
	for _, g := range includeDeclared {
		declaredVars[strings.ToUpper(g)] = true
	}

	// Endpoint ambients: in endpoint scripts, Request and Response are
	// pre-injected runtime objects in scope. Treat them as declared so
	// they don't fire `undeclared_variable`. In non-endpoint files we
	// leave them out — using them there is a real bug.
	if isEndpoint {
		declaredVars["REQUEST"] = true
		declaredVars["RESPONSE"] = true
	}

	// Build set of built-in identifiers to skip
	builtins := buildBuiltinSet()

	// Token positions that bind a name rather than use one.
	declarationSpans := parser.DeclarationSpans(tokens)

	// Track if we're inside an :INCLUDE / :INHERIT / :CLASS statement whose
	// identifiers are declarations or module references, not variable uses
	// (issues #56, #149, #155).
	inInclude := false

	// Process tokens
	for i := 0; i < len(tokens); i++ {
		token := tokens[i]

		// Skip whitespace, comments, and stored text inside :BEGININLINECODE bodies
		if token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment || inline(tokenToRange(token).Start) {
			continue
		}

		// Detect :INCLUDE (issue #56) / :INHERIT (issue #149) / :CLASS
		// (issue #155) / :LABEL, :REGION, :BEGININLINECODE (issue #272)
		// keywords and skip until semicolon — the identifiers that follow
		// are module references (:INCLUDE, :INHERIT), the class-name
		// declaration (:CLASS), or a label or block name, not variable uses.
		if token.Type == lexer.TokenKeyword {
			normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
			switch normalized {
			case "INCLUDE", "INHERIT", "CLASS", "LABEL", "REGION", "BEGININLINECODE":
				inInclude = true
			}
			// Other keywords are not variables
			continue
		}

		// End of :INCLUDE statement
		if inInclude {
			if token.Type == lexer.TokenPunctuation && token.Text == ";" {
				inInclude = false
			}
			// Skip all tokens in :INCLUDE path
			continue
		}

		// Only check identifiers
		if token.Type != lexer.TokenIdentifier {
			continue
		}

		upperName := strings.ToUpper(token.Text)

		// Skip built-in identifiers (functions, classes, literals, operators)
		if builtins[upperName] {
			continue
		}

		// One typo is one finding (issue #255): a fragment another rule
		// already reports is not an undeclared variable too (issue #328) —
		// a bare AND/OR/NOT (bare_logical_operator), the exponent glued to
		// a number in `7e2` (scientific_notation), a segment of an unquoted
		// ExecFunction path (execfunction_missing_quotes).
		if upperName == "AND" || upperName == "OR" || upperName == "NOT" {
			continue
		}
		if _, ok := scientificNotationMatch(tokens, i-1); ok {
			continue
		}
		if pathTokens[i] {
			continue
		}

		// Skip 'Me' - class self-reference (Issue #2)
		if upperName == "ME" {
			continue
		}

		// Check if preceded by ':' (property access, e.g., object:property)
		if i > 0 {
			prevIdx := i - 1
			for prevIdx > 0 && tokens[prevIdx].Type == lexer.TokenWhitespace {
				prevIdx--
			}
			if prevIdx >= 0 && tokens[prevIdx].Type == lexer.TokenPunctuation && tokens[prevIdx].Text == ":" {
				continue
			}
		}

		// Check if followed by '(' (function call) (Issue #53)
		nextIdx := i + 1
		for nextIdx < len(tokens) && tokens[nextIdx].Type == lexer.TokenWhitespace {
			nextIdx++
		}
		if nextIdx < len(tokens) && tokens[nextIdx].Type == lexer.TokenPunctuation && tokens[nextIdx].Text == "(" {
			continue
		}

		// A name followed by `{` on its line is class instantiation
		// (`FormDto{}`), not a variable read — the class may be one the
		// published inventory does not list (issue #304).
		if nextIdx < len(tokens) && tokens[nextIdx].Line == token.Line &&
			tokens[nextIdx].Type == lexer.TokenPunctuation && tokens[nextIdx].Text == "{" {
			continue
		}

		// Check if on left side of ':=' (assignment target - this declares the variable)
		if nextIdx < len(tokens) && tokens[nextIdx].Type == lexer.TokenOperator && tokens[nextIdx].Text == ":=" {
			// This is a dynamic declaration, add to declared set
			if !declaredVars[upperName] && !declarationSpans[i] && !IsDotGluedName(tokens, i) {
				assigned = append(assigned, i)
			}
			declaredVars[upperName] = true
			continue
		}

		// Skip positions inside a statement that binds names rather than
		// using them — a declaration, or a :PROCEDURE header
		// (issue #184). Read from the statement, not the line: a
		// declaration written as a bare `:DECLARE` with its names on
		// later lines used to flag every one of its own names.
		if declarationSpans[i] {
			continue
		}

		// Check if declared
		if declaredVars[upperName] {
			continue
		}

		uses = append(uses, i)
	}

	return uses, assigned
}

// buildBuiltinSet creates a case-insensitive set of all built-in identifiers.
func buildBuiltinSet() map[string]bool {
	builtins := make(map[string]bool)

	// Add all SSL function names
	for _, fn := range constants.SSLFunctionNames {
		builtins[strings.ToUpper(fn)] = true
	}

	// Add all SSL class names
	for _, cls := range constants.SSLClassNames {
		builtins[strings.ToUpper(cls)] = true
	}

	// Add SSL literals
	for _, lit := range constants.SSLLiterals {
		builtins[strings.ToUpper(lit)] = true
	}

	// Add SSL operators (the text form)
	for _, op := range constants.SSLLogicalOperators {
		builtins[strings.ToUpper(op)] = true
	}

	// Add base-installation predefined globals (always recognized, never flagged as undeclared)
	for _, g := range constants.SSLPredefinedGlobals {
		builtins[strings.ToUpper(g)] = true
	}
	for _, g := range constants.SSLStatusKeywords {
		builtins[strings.ToUpper(g)] = true
	}

	// Add special identifiers
	builtins["ME"] = true          // Class self-reference
	builtins["BASE"] = true        // Parent-class reference
	builtins["CONSTRUCTOR"] = true // Reserved constructor identifier
	builtins["NIL"] = true         // Null value

	return builtins
}

// checkUnusedVariables checks for declared variables that are never used.
func checkUnusedVariables(tokens []lexer.Token, ast *parser.Node, p *parser.Parser) []Diagnostic {
	var diagnostics []Diagnostic

	// Extract all declared variables (ignoring stored text inside :BEGININLINECODE).
	variables := nonInlineVariables(tokens, p.ExtractVariables())
	if len(variables) == 0 {
		return diagnostics
	}

	// Extract procedures for scope awareness
	procedures := p.ExtractProcedures(ast)
	spans := buildProcSpans(tokens, procedures)
	isClass := IsClassFile(tokens)

	uses := variableUses(tokens)
	for _, v := range variables {
		// A class-level :DECLARE is a field — part of the class's public
		// interface, read by callers in other files this check cannot see
		// (issue #328).
		if isClass && findProcAtPos(spans, procedures, v.Line, v.Column) == nil {
			continue
		}
		if !isVariableUsed(uses, v, procedures, spans) {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityHint,
				Range: Range{
					Start: Position{Line: v.Line - 1, Character: v.Column - 1},
					End:   Position{Line: v.Line - 1, Character: v.Column - 1 + len(v.Name)},
				},
				Message: fmt.Sprintf("Variable '%s' is declared but never used", v.Name),
				Code:    CodeUnusedVariable,
			})
		}
	}

	return diagnostics
}

// nameUse is one place the code names a variable.
type nameUse struct {
	line, column int
}

// variableUses lists, per uppercased name, every place the tokens name a
// variable, in source order: identifiers, and the ?name? markers of a SQL
// string, which read the variable at run time (SQLExecute substitution,
// issue #270; the same string scan as invalid_sql_param, so the two rules
// agree on which markers name a variable). A marker has the position of its
// string. A code block uses the names it reads from outside: not its own
// parameters, nor a name one of them hides.
func variableUses(tokens []lexer.Token) map[string][]nameUse {
	uses := make(map[string][]nameUse)
	inline := InlineBodyAt(tokens)
	for _, token := range tokens {
		if inline(tokenToRange(token).Start) {
			continue
		}
		at := nameUse{token.Line, token.Column}
		switch token.Type {
		case lexer.TokenIdentifier:
			name := strings.ToUpper(token.Text)
			uses[name] = append(uses[name], at)
		case lexer.TokenString:
			for _, name := range sqlMarkerReads(token.Text) {
				uses[name] = append(uses[name], at)
			}
		case lexer.TokenCodeBlock:
			var block occurrenceScanner
			block.token([]lexer.Token{token}, 0, parser.RoleUnclassified, Position{}, nil)
			for _, o := range block.out {
				if o.binding == 0 {
					name := strings.ToUpper(o.lower)
					uses[name] = append(uses[name], nameUse{o.Range.Start.Line + 1, o.Range.Start.Character + 1})
				}
			}
		}
	}
	return uses
}

// isVariableUsed reports whether the code names v anywhere but in its own
// declaration. A local or a parameter is looked for in its procedure only.
func isVariableUsed(uses map[string][]nameUse, v parser.VariableInfo, procedures []parser.ProcedureInfo, spans []procSpan) bool {
	named := uses[strings.ToUpper(v.Name)]
	last := math.MaxInt
	var declSpan *procSpan
	if v.Scope == parser.ScopeLocal || v.Scope == parser.ScopeParameter {
		if len(spans) > 0 {
			if sp := findProcSpan(spans, v.Line, v.Column); sp != nil {
				declSpan = sp
				first := sort.Search(len(named), func(i int) bool { return named[i].line >= sp.startLine })
				named, last = named[first:], sp.endLine
			}
		} else {
			for _, proc := range procedures {
				if v.Line >= proc.StartLine && v.Line <= proc.EndLine {
					first := sort.Search(len(named), func(i int) bool { return named[i].line >= proc.StartLine })
					named, last = named[first:], proc.EndLine
					break
				}
			}
		}
	}
	for _, use := range named {
		if use.line > last {
			return false
		}
		if declSpan != nil && !procSpanContains(*declSpan, use.line, use.column) {
			continue
		}
		if use.line != v.Line || use.column != v.Column {
			return true
		}
	}
	return false
}

// sqlMarkerReads returns the uppercased names of the variables the named
// ?name? placeholders of a string literal read.
func sqlMarkerReads(text string) []string {
	if len(text) < 2 || !strings.Contains(text, "?") {
		return nil
	}
	var names []string
	for _, ph := range ParseSQLPlaceholders(text[1 : len(text)-1]) {
		if !ph.IsNamed {
			continue
		}
		if !isSimpleNamedPlaceholder(ph.Name) || strings.Contains(ph.Name, "(") {
			// A complex placeholder or call (`?sPrefix + sSuffix?`,
			// `?Len(aIds)?`) is an SSL expression evaluated at run time:
			// every variable it names is read (issue #328).
			names = append(names, expressionReads(ph.Name)...)
			continue
		}
		names = append(names, strings.ToUpper(extractBaseVarName(ph.Name)))
	}
	return names
}

// expressionReads returns the uppercased names an SSL expression reads:
// identifiers that are not a member name (after ':') or a called function
// (before '(').
func expressionReads(expr string) []string {
	toks := lexer.NewLexer(expr).Tokenize()
	var sig []lexer.Token
	for _, t := range toks {
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenEOF {
			sig = append(sig, t)
		}
	}
	var names []string
	for i, t := range sig {
		if t.Type != lexer.TokenIdentifier {
			continue
		}
		if i > 0 && sig[i-1].Text == ":" {
			continue
		}
		if i+1 < len(sig) && sig[i+1].Text == "(" {
			continue
		}
		names = append(names, strings.ToUpper(t.Text))
	}
	return names
}

// checkSQLParameterValidation checks that SQL parameters (?param?) match declared variables.
// This validation ensures that named parameters in SQL strings reference variables
// that are actually declared in the current scope (case-insensitive).
func checkSQLParameterValidation(tokens []lexer.Token, ast *parser.Node, p *parser.Parser, globals []string, includeDeclared []string) []Diagnostic {
	var diagnostics []Diagnostic

	// Build set of all declared variables (case-insensitive)
	declaredVars := make(map[string]bool)
	variables := p.ExtractVariables()
	for _, v := range variables {
		declaredVars[strings.ToUpper(v.Name)] = true
	}

	// Names declared by resolved :INCLUDE targets count as declared —
	// :INCLUDE splices the included script's full text
	// (spec feature.cross_file_resolution/A18-A19).
	for _, g := range includeDeclared {
		declaredVars[strings.ToUpper(g)] = true
	}

	// Add built-in predefined globals (MYUSERNAME, etc.) and status keywords
	for _, g := range constants.SSLPredefinedGlobals {
		declaredVars[strings.ToUpper(g)] = true
	}
	for _, g := range constants.SSLStatusKeywords {
		declaredVars[strings.ToUpper(g)] = true
	}

	// Add configured globals
	for _, g := range globals {
		declaredVars[strings.ToUpper(g)] = true
	}

	// A variable created by assignment (`sName := ...;` with no
	// :DECLARE) exists at run time, so ?sName? substitutes it. This is the
	// same rule undeclared_variable applies: the assignment target counts
	// as declared. Without it the two --strict rules disagreed about one
	// name, and every ?name? marker for an assigned variable was reported.
	for k, tok := range tokens {
		if tok.Type != lexer.TokenIdentifier {
			continue
		}
		next := nextSignificantTokenIndex(tokens, k+1)
		if next < 0 || tokens[next].Type != lexer.TokenOperator || tokens[next].Text != ":=" {
			continue
		}
		if prev := previousSignificantTokenIndex(tokens, k-1); prev >= 0 &&
			tokens[prev].Type == lexer.TokenPunctuation && tokens[prev].Text == ":" {
			continue // a member assignment, oObj:Name := ...
		}
		declaredVars[strings.ToUpper(tok.Text)] = true
	}

	// Add procedure parameters to declared vars
	procedures := p.ExtractProcedures(ast)
	for _, proc := range procedures {
		for _, param := range proc.Parameters {
			declaredVars[strings.ToUpper(param)] = true
		}
	}

	// Track reported parameters to avoid duplicate warnings
	reported := make(map[string]map[int]bool) // paramName -> line -> reported

	// Scan all string tokens for SQL parameters
	for _, token := range tokens {
		if token.Type != lexer.TokenString {
			continue
		}

		// Extract string content (remove quotes)
		content := token.Text
		if len(content) < 2 {
			continue
		}
		content = content[1 : len(content)-1]

		// Parse SQL placeholders from the string
		placeholders := ParseSQLPlaceholders(content)

		for _, ph := range placeholders {
			// Only validate named parameters (skip complex expressions with operators)
			if !ph.IsNamed || !isSimpleNamedPlaceholder(ph.Name) {
				continue
			}

			// Extract base variable name from property/array/function access
			// e.g., oUser:ID -> oUser, aArr[1] -> aArr, Today() -> Today
			baseName := extractBaseVarName(ph.Name)
			paramUpper := strings.ToUpper(baseName)

			// Skip function calls (Today(), etc.) — they're not variables
			if strings.Contains(ph.Name, "(") {
				continue
			}

			// Initialize reported map for this parameter if needed
			if reported[paramUpper] == nil {
				reported[paramUpper] = make(map[int]bool)
			}

			// Skip if already reported on this line
			if reported[paramUpper][token.Line] {
				continue
			}

			// Check if the parameter matches a declared variable
			if !declaredVars[paramUpper] {
				reported[paramUpper][token.Line] = true

				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityWarning,
					Range:    stringContentRange(token, ph.Start, len(ph.Name)+2), // +2 for surrounding ?
					Message:  fmt.Sprintf("SQL parameter '%s' does not match any declared variable", ph.Name),
					Code:     CodeInvalidSqlParam,
				})
			}
		}
	}

	return diagnostics
}

// extractBaseVarName extracts the root variable name from a SQL placeholder.
// For example: "oUser:ID" -> "oUser", "aArr[1]" -> "aArr", "Today()" -> "Today".
func extractBaseVarName(name string) string {
	for i, ch := range name {
		if ch == ':' || ch == '[' || ch == '(' {
			return name[:i]
		}
	}
	return name
}

// unknownTokenName names an unknown token in its problem: the text between
// quotes, or, for a character that does not show (a byte-order mark away
// from the start of the file, a zero-width space, a control character),
// its code point. Quoted, such a character reads as two quotes with
// nothing between them.
func unknownTokenName(text string) string {
	runes := []rune(text)
	if len(runes) != 1 || unicode.IsPrint(runes[0]) {
		return "'" + text + "'"
	}
	if runes[0] == '\uFEFF' {
		return "U+FEFF, a byte-order mark that is not at the start of the file"
	}
	return fmt.Sprintf("U+%04X, a character that does not show", runes[0])
}

// checkRedeclaredVariables warns when the same variable is declared more than once
// in the same scope. Per the schema, re-declaring is silently ignored by the runtime
// but is almost always a mistake.
func checkRedeclaredVariables(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// Track declared variables per scope (procedure or global)
	type scopeInfo struct {
		declared map[string]lexer.Token // variable name -> first declaration token
	}

	currentScope := &scopeInfo{declared: make(map[string]lexer.Token)}
	scopeStack := []*scopeInfo{currentScope}

	for i, token := range tokens {
		if token.Type == lexer.TokenKeyword {
			normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
			if normalized == "PROCEDURE" {
				// New scope
				currentScope = &scopeInfo{declared: make(map[string]lexer.Token)}
				scopeStack = append(scopeStack, currentScope)
			} else if normalized == "ENDPROC" {
				// Pop scope
				if len(scopeStack) > 1 {
					scopeStack = scopeStack[:len(scopeStack)-1]
					currentScope = scopeStack[len(scopeStack)-1]
				}
			} else if normalized == "DECLARE" || normalized == "PARAMETERS" {
				// Collect the identifiers of this list, which ends at its
				// semicolon or where it is missing one.
				// A name in a default (`nNext := nLab + 1`, data source)
				// is a use, not a declaration.
				inDefault, depth := false, 0
				for j, end := i+1, declarationListEnd(tokens, i); j < end; j++ {
					t := tokens[j]
					switch {
					case t.Type == lexer.TokenOperator && t.Text == ":=":
						inDefault = true
					case t.Type == lexer.TokenPunctuation && (t.Text == "(" || t.Text == "[" || t.Text == "{"):
						depth++
					case t.Type == lexer.TokenPunctuation && (t.Text == ")" || t.Text == "]" || t.Text == "}"):
						depth--
					case t.Type == lexer.TokenPunctuation && t.Text == "," && depth <= 0:
						inDefault = false
					}
					if t.Type == lexer.TokenIdentifier && !inDefault {
						upper := strings.ToUpper(t.Text)
						if firstDecl, exists := currentScope.declared[upper]; exists {
							message := fmt.Sprintf("Variable '%s' is already declared (first declared at line %d). Re-declaration is silently ignored at runtime.", t.Text, firstDecl.Line)
							if normalized == "PARAMETERS" && tokenBefore(tokens[i], firstDecl) {
								// Named twice in one list, the name takes the
								// later argument (the SSL runner: [2, 3] for
								// `:PARAMETERS a, a, b;` given {1, 2, 3}).
								message = fmt.Sprintf("Parameter '%s' is named twice in this :PARAMETERS list; it takes the later argument.", t.Text)
							}
							diagnostics = append(diagnostics, Diagnostic{
								Severity: SeverityHint,
								Range:    tokenToRange(t),
								Message:  message,
								Code:     CodeRedeclareIsNoop,
							})
						} else {
							currentScope.declared[upper] = t
						}
					}
				}
			}
		}
	}

	return diagnostics
}

// checkNestedIIF detects nested IIF() calls which reduce readability.
// Schema: no_nested_ternaries: true
func checkNestedIIF(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	// An inner IIF is found once per enclosing IIF scan; report it once.
	reported := make(map[int]bool)

	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier {
			continue
		}
		if !strings.EqualFold(token.Text, "IIF") || isMemberName(tokens, i) {
			continue
		}
		// Check this is a function call (followed by `(`)
		nextIdx := nextSignificantTokenIndex(tokens, i+1)
		if nextIdx < 0 || tokens[nextIdx].Text != "(" {
			continue
		}

		// Scan inside the IIF(...) for nested IIF calls
		parenDepth := 0
		for j := nextIdx; j < len(tokens); j++ {
			if tokens[j].Text == "(" {
				parenDepth++
			} else if tokens[j].Text == ")" {
				parenDepth--
				if parenDepth == 0 {
					break
				}
			}
			if parenDepth > 0 && tokens[j].Type == lexer.TokenIdentifier && strings.EqualFold(tokens[j].Text, "IIF") && !isMemberName(tokens, j) {
				// Check it's a call
				nIdx := nextSignificantTokenIndex(tokens, j+1)
				if nIdx >= 0 && tokens[nIdx].Text == "(" && !reported[j] {
					reported[j] = true
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityInfo,
						Range:    tokenToRange(tokens[j]),
						Message:  "Nested IIF() reduces readability. Consider using :BEGINCASE/:CASE or :IF/:ELSE instead.",
						Code:     CodeNestedIif,
					})
				}
			}
		}
	}

	return diagnostics
}

// checkNegativeLogic flags :IF blocks with negated conditions that have :ELSE blocks,
// suggesting the logic be inverted for readability.
// Schema: prefer_positive_logic: true
func checkNegativeLogic(tokens []lexer.Token, stmts []parser.StatementExprs) []Diagnostic {
	var diagnostics []Diagnostic
	conditions := conditionExprsByKeyword(stmts)

	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}
		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		if normalized != "IF" {
			continue
		}

		// Check if the condition starts with a negation
		nextIdx := nextSignificantTokenIndex(tokens, i+1)
		if nextIdx < 0 {
			continue
		}

		isNegated := false
		negToken := tokens[nextIdx]
		if negToken.Type == lexer.TokenOperator {
			upper := strings.ToUpper(negToken.Text)
			if upper == ".NOT." || upper == "!" {
				isNegated = true
			}
		}

		if !isNegated {
			continue
		}
		// The negation must govern the whole condition: in
		// `.NOT. bA .AND. bB` it binds only bA, and swapping the branches
		// cannot remove it.
		if !negationGovernsCondition(conditions[i]) {
			continue
		}

		// Look for matching :ELSE — scan forward tracking IF/ENDIF depth
		depth := 1
		hasElse := false
		for j := nextIdx + 1; j < len(tokens); j++ {
			if tokens[j].Type != lexer.TokenKeyword {
				continue
			}
			kw := strings.ToUpper(strings.TrimPrefix(tokens[j].Text, ":"))
			if kw == "IF" {
				depth++
			} else if kw == "ENDIF" {
				depth--
				if depth == 0 {
					break
				}
			} else if kw == "ELSE" && depth == 1 {
				hasElse = true
				break
			}
		}

		if hasElse {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityInfo,
				Range:    tokenToRange(negToken),
				Message:  "Consider inverting this condition to use positive logic: swap the :IF and :ELSE branches and remove the negation.",
				Code:     CodeNegativeLogic,
			})
		}
	}

	return diagnostics
}

// checkStepSpacing warns when :STEP has no space before it in FOR loops.
// Source of truth: ssl_agent_instructions.md gotcha #16.
func checkStepSpacing(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}
		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		if normalized != "STEP" {
			continue
		}
		// Check the preceding token — it should be whitespace
		if i > 0 && tokens[i-1].Type != lexer.TokenWhitespace {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range:    tokenToRange(token),
				Message:  "':STEP' should have a space before it: ':FOR i := 1 :TO 10 :STEP 2;'",
				Code:     CodeStepSpacing,
			})
		}
	}

	return diagnostics
}

// checkRegionEndMismatch flags a /* endregion; marker with no open
// /* region; to close. The canonical closer takes no name (trailing text
// before the ';' is prose); pairing is innermost-first, mirroring
// ExtractRegions (symbols.go). An orphan endregion closes nothing, so
// without this signal the broken region structure is silent.
func checkRegionEndMismatch(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	regionStartPattern := regexp.MustCompile(`(?i)^/\*\s*region\b`)
	regionEndPattern := regexp.MustCompile(`(?i)^/\*\s*endregion\b`)

	openRegions := 0
	for _, token := range tokens {
		if token.Type != lexer.TokenComment {
			continue
		}
		text := strings.TrimSpace(strings.TrimSuffix(token.Text, ";"))

		if regionEndPattern.MatchString(text) {
			if openRegions == 0 {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityHint,
					Range:    tokenToRange(token),
					Message:  "'endregion' has no open '/* region' to close",
					Code:     CodeRegionEndMismatch,
				})
				continue
			}
			openRegions--
			continue
		}

		if regionStartPattern.MatchString(text) {
			openRegions++
		}
	}

	return diagnostics
}

// checkCodeBlockStructure validates code block literals {|params| expr}.
// Source of truth: ssl_agent_instructions.md — code blocks require at least one bound variable.
func checkCodeBlockStructure(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for _, token := range tokens {
		if token.Type != lexer.TokenCodeBlock {
			continue
		}
		// A block that never closes is unclosed_delimiter's alone: while
		// `{|` is being typed there is no parameter list to judge yet.
		if token.Unterminated {
			continue
		}
		text := token.Text
		// Check for empty parameter list: {|| expr} or {| | expr} (with whitespace)
		// Source of truth: ssl-ebnf-grammar.md — at least one parameter required between pipes.
		// White space or a comment may stand before the first pipe too:
		// the SSL runner refuses `{ || 1}` ("Expected IDENT, found |").
		first := blankEnd(text, 1)
		if len(text) >= 3 && text[0] == '{' && first < len(text) && text[first] == '|' {
			// White space, a line break and a comment (which ends at its
			// `;`) are no parameter: the SSL runner refuses `{| | 1}` and
			// `{| /* c; | 1}` alike ("Expected IDENT, found |").
			at := blankEnd(text, first+1)
			hasParam := at < len(text) && text[at] != '|'
			if hasParam && !strings.Contains(text[first+1:], "|") {
				// The parameter list never ends: the SSL runner refuses
				// `{|a}` and `{|a + 1}` ("Expected |, found }").
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "A code block's parameters end with a second '|' before its expression: {|x| expr} - this one has none and does not compile",
					Code:     CodeCodeBlockStructure,
				})
				continue
			}
			if !hasParam {
				// A compile-time error (reference: special-forms/code-block),
				// so error severity (issue #255).
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  "Code blocks require at least one bound variable between the pipes: {|x| expr} - '{|| ...}' does not compile",
					Code:     CodeCodeBlockStructure,
				})
			}
		}
	}

	return diagnostics
}

// checkKeywordFormsDataSource is the data-source variant of checkKeywordForms.
// It accepts builder directives (:DSN, :TABLENAME, :NULLASBLANK, :INVARIANTDATECOLUMNS)
// as valid colon-prefixed forms instead of flagging them as unknown keywords.
func checkKeywordFormsDataSource(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for _, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}

		text := token.Text
		normalized := strings.ToUpper(strings.TrimPrefix(text, ":"))

		if strings.HasPrefix(text, ":") {
			if isLegacyLabelKeywordForm(text) {
				if !strings.HasPrefix(text, ":LABEL") {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(token),
						Message:  "SSL label keyword forms are case-sensitive: use ':LABEL Name;' or ':LABELName;'",
						Code:     CodeLabelKeywordForm,
					})
				}
				continue
			}

			// Builder directives are valid in data source files
			if constants.IsBuilderDirective(normalized) {
				canonical := ":" + normalized
				if text != canonical {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(token),
						Message:  fmt.Sprintf("Builder directives must be uppercase: use '%s'", canonical),
						Code:     CodeBuilderDirectiveCase,
					})
				}
				continue
			}

			if !constants.IsKeyword(normalized) {
				if normalized == "ENDFOR" {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(token),
						Message:  "':ENDFOR' is not SSL — a ':FOR' loop ends with ':NEXT'",
						Code:     CodeEndForInvalid,
					})
				} else if d, ok := knownInvalidKeyword(token, normalized, true); ok {
					diagnostics = append(diagnostics, d)
				} else {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityWarning,
						Range:    tokenToRange(token),
						Message:  fmt.Sprintf("Unknown SSL keyword: '%s'", text),
						Code:     CodeUnknownKeyword,
					})
				}
				continue
			}

			canonical := ":" + normalized
			if text != canonical {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(token),
					Message:  fmt.Sprintf("SSL keywords are case-sensitive and must be uppercase: use '%s'", canonical),
					Code:     CodeKeywordUppercase,
				})
			}
		}
	}

	return diagnostics
}

// parametersEntry is one name in a :PARAMETERS statement and whether it
// carries an inline := default.
type parametersEntry struct {
	name       lexer.Token
	assign     lexer.Token // the := token, when hasDefault
	hasDefault bool
	// emptyDefault: the := is followed by nothing before the next ',' or
	// ';' (`nA :=, nB := 2;`), which the builder reads as no default.
	emptyDefault bool
}

// parametersStatements returns, in source order, each :PARAMETERS
// statement's entries and the procedure it sits in (procedureOrdinals).
// After a name, a := default is consumed through the next top-level , or ;
// so identifiers inside a default value (including in parentheses, braces
// or brackets) are never read as parameter names.
func parametersStatements(tokens []lexer.Token) (stmts [][]parametersEntry, procs []int) {
	ordinals := procedureOrdinals(tokens)
	for i := 0; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type != lexer.TokenKeyword || !strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "PARAMETERS") {
			continue
		}
		proc := ordinals[i]

		var entries []parametersEntry
		expectName := true
		depth := 0
		j := i + 1
		for ; j < len(tokens); j++ {
			t := tokens[j]
			if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
				continue
			}
			if t.Type == lexer.TokenPunctuation {
				switch t.Text {
				case "(", "{", "[":
					depth++
					continue
				case ")", "}", "]":
					if depth > 0 {
						depth--
					}
					continue
				case ",":
					if depth == 0 {
						expectName = true
					}
					continue
				case ";":
					if depth == 0 {
						goto done
					}
					continue
				}
			}
			if expectName && depth == 0 && t.Type == lexer.TokenIdentifier {
				entry := parametersEntry{name: t}
				k := j + 1
				for k < len(tokens) && (tokens[k].Type == lexer.TokenWhitespace || tokens[k].Type == lexer.TokenComment) {
					k++
				}
				if k < len(tokens) && tokens[k].Type == lexer.TokenOperator && tokens[k].Text == ":=" {
					entry.hasDefault = true
					entry.assign = tokens[k]
					j = k
					v := k + 1
					for v < len(tokens) && (tokens[v].Type == lexer.TokenWhitespace || tokens[v].Type == lexer.TokenComment) {
						v++
					}
					entry.emptyDefault = v >= len(tokens) || tokens[v].Type == lexer.TokenEOF || tokens[v].Type == lexer.TokenPunctuation && (tokens[v].Text == "," || tokens[v].Text == ";")
				}
				entries = append(entries, entry)
				expectName = false
			}
		}
	done:
		stmts = append(stmts, entries)
		procs = append(procs, proc)
		i = j
	}
	return stmts, procs
}

// procedureOrdinals gives each token the number of the :PROCEDURE body it
// sits in, counting from 1, or 0 outside every procedure.
func procedureOrdinals(tokens []lexer.Token) []int {
	ordinals := make([]int, len(tokens))
	current, count, depth := 0, 0, 0
	for i, t := range tokens {
		if t.Type == lexer.TokenKeyword {
			switch strings.ToUpper(strings.TrimPrefix(t.Text, ":")) {
			case "PROCEDURE":
				if depth == 0 {
					count++
					current = count
				}
				depth++
			case "ENDPROC":
				if depth > 0 {
					depth--
				}
				if depth == 0 {
					ordinals[i] = current
					current = 0
					continue
				}
			}
		}
		ordinals[i] = current
	}
	return ordinals
}

// parametersCutByComment returns a comment inside the first :PARAMETERS
// statement of a SQL data source's header that its ';' ends, with no '*/':
// the data source builder cuts the list at that ';', and the rest is no
// SQL. The header reaches the rules with each comment closed by '*/'
// rewritten to end at a ';' (positions kept), so a comment is read in
// written, the header as written.
func parametersCutByComment(tokens []lexer.Token, written string) (lexer.Token, bool) {
	runes := []rune(written)
	asWritten := func(c lexer.Token) string {
		if end := c.Offset + c.RuneLen(); c.Offset >= 0 && end <= len(runes) {
			return string(runes[c.Offset:end])
		}
		return c.Text
	}
	for i, t := range tokens {
		if t.Type != lexer.TokenKeyword || !strings.EqualFold(strings.TrimPrefix(t.Text, ":"), "PARAMETERS") {
			continue
		}
		depth := 0
		for _, u := range tokens[i+1:] {
			switch {
			case u.Type == lexer.TokenComment && strings.Contains(asWritten(u), ";") && !strings.Contains(asWritten(u), "*/"):
				return u, true
			case u.Type == lexer.TokenPunctuation && (u.Text == "(" || u.Text == "{" || u.Text == "["):
				depth++
			case u.Type == lexer.TokenPunctuation && (u.Text == ")" || u.Text == "}" || u.Text == "]") && depth > 0:
				depth--
			case u.Type == lexer.TokenPunctuation && u.Text == ";" && depth == 0:
				return lexer.Token{}, false
			}
		}
		return lexer.Token{}, false
	}
	return lexer.Token{}, false
}

// checkDataSourceParameterDefaults reports what the data source builder
// refuses in a data source's parameters (issues #263, #269). The builder
// reads the first :PARAMETERS in the file as the data source's own and
// rewrites its inline := defaults into :DEFAULT lines; every later
// :PARAMETERS is plain SSL. So:
//
//   - a list the builder refuses, or a name of it without an inline
//     default, fails when the data source runs, whatever the caller passes
//     (datasource_default_required);
//   - in an SSL data source (laterStatements), an inline default on a later
//     :PARAMETERS does not compile, as in a script
//     (inline_default_outside_datasource).
//
// An SSL data source is read from its text as the builder reads it
// (sslBuilderParameters); a SQL data source's header, which reaches the
// rules rewritten, from its tokens.
func checkDataSourceParameterDefaults(tokens []lexer.Token, laterStatements bool, written string) []Diagnostic {
	required := func(r Range, message string) Diagnostic {
		return Diagnostic{Severity: SeverityError, Range: r, Message: message, Code: CodeDatasourceDefaultRequired}
	}
	var diagnostics []Diagnostic
	stmts, _ := parametersStatements(tokens)
	own := 0 // the statement the builder takes; -1 for none of them
	if laterStatements {
		var found bool
		diagnostics, own, found = builderFindings(tokensText(tokens), tokens, stmts, required)
		if !found {
			return diagnostics
		}
	} else {
		if c, ok := parametersCutByComment(tokens, written); ok {
			diagnostics = append(diagnostics, required(tokenToRange(c),
				"The data source builder ends ':PARAMETERS' at the first ';', the one in this comment, and the rest of the list no longer reads: the data source fails when it runs. Move the comment after the statement's ';'"))
		}
		if c, ok := emptyParameterItem(tokens); ok {
			diagnostics = append(diagnostics, required(tokenToRange(c),
				"This ',' leaves an empty item in the data source's ':PARAMETERS'; the builder refuses the list and the data source fails when it runs (Incorrect syntax in :PARAMETERS)"))
		}
	}
	for s, entries := range stmts {
		for _, e := range entries {
			switch {
			case s == own && !laterStatements && !e.hasDefault:
				diagnostics = append(diagnostics, required(tokenToRange(e.name),
					fmt.Sprintf("Data source parameter '%s' needs an inline ':=' default; without one the data source fails when it runs (No default value for one or more parameters)", e.name.Text)))
			case s == own && !laterStatements && e.emptyDefault:
				r := tokenToRange(e.name)
				r.End = tokenToRange(e.assign).End
				diagnostics = append(diagnostics, required(r,
					fmt.Sprintf("Data source parameter '%s' has ':=' and no value after it; the data source fails when it runs (No default value for one or more parameters)", e.name.Text)))
			case s != own && own >= 0 && e.hasDefault && laterStatements:
				r := tokenToRange(e.name)
				r.End = tokenToRange(e.assign).End
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range:    r,
					Message:  fmt.Sprintf("Only a data source's first ':PARAMETERS' takes inline ':=' defaults; this one is plain SSL, so move the default for '%s' to a ':DEFAULT' line after it", e.name.Text),
					Code:     CodeInlineDefaultOutsideDatasource,
				})
			}
		}
	}
	return diagnostics
}

// builderFindings reports how the builder reads an SSL data source's
// own :PARAMETERS (sslBuilderParameters), and which of stmts it takes:
// -1 when it takes none of them (one in a :REGION body, or none at all).
// found is false when what it reads leaves the statements nothing more to
// report.
func builderFindings(text string, tokens []lexer.Token, stmts [][]parametersEntry, required func(Range, string) Diagnostic) (diagnostics []Diagnostic, own int, found bool) {
	b := sslBuilderParameters(text)
	// The comment a byte offset of text stands in, if any.
	commentAt := func(from, to int) (lexer.Token, bool) {
		lo, hi := utf8.RuneCountInString(text[:from]), utf8.RuneCountInString(text[:to])
		for _, t := range tokens {
			if t.Type == lexer.TokenComment && t.Offset < hi && t.Offset+t.RuneLen() > lo {
				return t, true
			}
		}
		return lexer.Token{}, false
	}
	if b.at < 0 {
		// The statements' first :PARAMETERS is not the builder's: its
		// inline defaults are plain SSL, which does not compile.
		for _, e := range firstOf(stmts) {
			if e.hasDefault {
				r := tokenToRange(e.name)
				r.End = tokenToRange(e.assign).End
				diagnostics = append(diagnostics, required(r,
					"The data source builder does not take this ':PARAMETERS': it reads one written in capitals alone, outside quotes and comments, and a quote opened before this one (in a :REGION body, a comment or a string) runs past it. Its inline defaults are then plain SSL, and the data source fails when it runs"))
				break
			}
		}
		return diagnostics, -1, false
	}
	if inRegion(tokens, utf8.RuneCountInString(text[:b.at])) {
		at := builderPosition(text, b.at)
		diagnostics = append(diagnostics, required(Range{Start: at, End: Position{Line: at.Line, Character: at.Character + len(":PARAMETERS")}},
			"The data source builder takes the first ':PARAMETERS' in the file, this one in a ':REGION' body, as the data source's own: it rewrites the region's text, and leaves the data source's own ':PARAMETERS' plain SSL, where an inline default does not compile. Move the region after the data source's ':PARAMETERS'"))
		return diagnostics, -1, false
	}
	own = -1
	for s, entries := range stmts {
		if len(entries) > 0 && len(b.items) > 0 && entries[0].name.Offset >= utf8.RuneCountInString(text[:b.at]) {
			own = s
			break
		}
	}
	if b.fail != "" {
		r := builderRange(text, b.failAt, min(b.failAt+1, len(text)))
		where := ""
		if c, ok := commentAt(b.failAt, b.failAt+1); ok {
			r, where = tokenToRange(c), ", in this comment, which the builder reads as part of the list"
		}
		diagnostics = append(diagnostics, required(r,
			fmt.Sprintf("The data source builder refuses this ':PARAMETERS' list: it finds %s%s. It reads the list as text up to the first ';' outside quotes and brackets, and counts the quotes and brackets in a comment too: the data source fails when it runs (Incorrect syntax in :PARAMETERS)", b.fail, where)))
		return diagnostics, own, true
	}
	for _, item := range b.items {
		name, value, hasValue := strings.Cut(text[item[0]:item[1]], ":=")
		r := builderRange(text, item[0], item[0]+len(name))
		if c, ok := commentAt(item[0], item[1]); ok && (!hasValue || strings.TrimFunc(value, builderSpace) == "") {
			diagnostics = append(diagnostics, required(tokenToRange(c),
				fmt.Sprintf("The data source builder reads ':PARAMETERS' as text up to the first ';' and splits it at every ',', those in this comment too: it reads '%s' as a parameter with no default, and the data source fails when it runs. Move the comment after the statement's ';'", strings.TrimFunc(text[item[0]:item[1]], builderSpace))))
			continue
		}
		switch {
		case !hasValue:
			diagnostics = append(diagnostics, required(r,
				fmt.Sprintf("Data source parameter '%s' needs an inline ':=' default; without one the data source fails when it runs (No default value for one or more parameters)", strings.TrimFunc(name, builderSpace))))
		case strings.TrimFunc(value, builderSpace) == "":
			r.End = builderPosition(text, item[0]+len(name)+2)
			diagnostics = append(diagnostics, required(r,
				fmt.Sprintf("Data source parameter '%s' has ':=' and no value after it; the data source fails when it runs (No default value for one or more parameters)", strings.TrimFunc(name, builderSpace))))
		}
	}
	// The builder writes each item as `:DEFAULT name, value;`, and SSL
	// ends a comment at the next ';'. One that the item's own text does not
	// end takes that line's ';': the next item's :DEFAULT, or after the
	// last the file's next statement, continues the expression (RunDS:
	// "Expected ;, found nA"); only the rest of a statement that goes on
	// with the value runs (`"a" + /* c;` then `"b";`, `Max(2 /* c; , 3)`).
	// One ended at a ';' the builder skipped (in brackets or quotes to it)
	// leaves the item's text after it as code (`1 /* [a;, nB := [b]`).
	if len(diagnostics) == 0 {
		if c, ok := builderCommentCut(text, tokens, b.items); ok {
			diagnostics = append(diagnostics, required(tokenToRange(c),
				"The data source builder writes each parameter's default as ':DEFAULT name, value;', and SSL ends this comment at the next ';', which leaves that line no longer reading as one: the data source fails when it runs. Move the comment after the statement's ';'"))
		} else if c, ok := quoteInAComment(tokens, utf8.RuneCountInString(text[:b.at]), utf8.RuneCountInString(text[:b.items[len(b.items)-1][1]])); ok {
			diagnostics = append(diagnostics, required(tokenToRange(c),
				"The data source builder counts the quotes in this comment: it pairs this one with the next quote of the list, a string's, and ends ':PARAMETERS' at a ';' in that string, which SSL does not: the data source fails when it runs. Move the comment after the statement's ';'"))
		} else if s, ok := builderStringCut(text, tokens, b.items); ok {
			diagnostics = append(diagnostics, required(tokenToRange(s),
				"The data source builder does not nest bracket strings and ends this string at its first ']', splitting ':PARAMETERS' inside the SSL string literal: the data source fails when it runs. Use another quote style or avoid nested brackets containing ',' or ';'"))
		} else if u, ok := builderItemUnread(text, tokens, b.items); ok {
			diagnostics = append(diagnostics, required(tokenToRange(u),
				fmt.Sprintf("The data source builder writes each parameter as ':DEFAULT name, value;', a name and one expression, and '%s' here is neither: the data source fails when it runs (a ',' may be missing between two parameters)", u.Text)))
		}
	}
	return diagnostics, own, true
}

// builderItemUnread returns the first token of the builder's items (each
// `name := value`, from b.items) that the `:DEFAULT name, value;` it
// writes does not read: a name that is not one name, or what follows
// the value's one expression (`nA := 1` then `nB := 2;` with the comma
// missing; RunDS: "Expected ;, found nB").
func builderItemUnread(text string, tokens []lexer.Token, items [][2]int) (lexer.Token, bool) {
	runeAt := func(b int) int { return utf8.RuneCountInString(text[:b]) }
	for _, item := range items {
		name, _, _ := strings.Cut(text[item[0]:item[1]], ":=")
		from, assign, end := runeAt(item[0]), runeAt(item[0]+len(name)), runeAt(item[1])
		var names []lexer.Token
		value := -1 // the index of the value's first token
		closer := -1
		for i, t := range tokens {
			switch {
			case t.Offset < from || t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment:
			case t.Offset < assign:
				names = append(names, t)
			case t.Offset == assign:
				value = i + 1
			case t.Offset == end:
				closer = i
			}
			if closer >= 0 || t.Offset > end {
				break
			}
		}
		if len(names) > 1 || len(names) == 1 && names[0].Type != lexer.TokenIdentifier {
			return names[min(1, len(names)-1)], true
		}
		if value < 0 || closer < value {
			continue
		}
		// A number glued to its exponent (`1e2`) is scientific_notation's
		// (the SSL runner: RunDS gives 100).
		if se := parser.ExtractValueExpressions(tokens[value : closer+1]); len(se) == 1 && se[0].Unexpected >= 0 && value+se[0].Unexpected <= closer && !gluedExponent(tokens, value+se[0].Unexpected) {
			return tokens[value+se[0].Unexpected], true
		}
	}
	return lexer.Token{}, false
}

// builderStringCut reports when the data source builder split an item (at a
// ',' or ';') strictly inside an SSL string token — e.g. a nested bracket
// string `[a [y]; b]` where the builder ends the string at the first ']'.
func builderStringCut(text string, tokens []lexer.Token, items [][2]int) (lexer.Token, bool) {
	for _, item := range items {
		end := utf8.RuneCountInString(text[:item[1]])
		for _, t := range tokens {
			if t.Offset >= end {
				break
			}
			if t.Type == lexer.TokenString && t.Offset < end && end < t.Offset+t.RuneLen() {
				return t, true
			}
		}
	}
	return lexer.Token{}, false
}

// quoteInAComment returns the comment of the list from the rune offset
// from whose quote the builder pairs with a string's, so that the ';' it
// ends the list at, at the rune offset end, stands in an SSL string.
func quoteInAComment(tokens []lexer.Token, from, end int) (lexer.Token, bool) {
	in := slices.IndexFunc(tokens, func(t lexer.Token) bool { return t.Offset <= end && end < t.Offset+t.RuneLen() })
	if in < 0 || tokens[in].Type != lexer.TokenString {
		return lexer.Token{}, false
	}
	for _, t := range tokens[:in] {
		if t.Type == lexer.TokenComment && t.Offset >= from && strings.ContainsAny(t.Text, `'"`) {
			return t, true
		}
	}
	return lexer.Token{}, false
}

// builderCommentCut returns the first comment in the builder's items
// (sslBuilderParameters) that leaves its :DEFAULT line failing.
func builderCommentCut(text string, tokens []lexer.Token, items [][2]int) (lexer.Token, bool) {
	for k, item := range items {
		lo, hi := utf8.RuneCountInString(text[:item[0]]), utf8.RuneCountInString(text[:item[1]])
		assign := hi // the name's end: the builder writes name and value apart
		if at := strings.Index(text[item[0]:item[1]], ":="); at >= 0 {
			assign = utf8.RuneCountInString(text[:item[0]+at])
		}
		first := -1 // the item's first comment
		for ci, c := range tokens {
			if c.Type != lexer.TokenComment || c.Offset < lo || c.Offset >= hi {
				continue
			}
			if first < 0 {
				first = ci
				// A bracket or quote in it hid a ',' of the list from the
				// builder: the value it writes holds the next item.
				value := slices.IndexFunc(tokens, func(t lexer.Token) bool { return t.Offset >= assign+2 })
				if assign < hi && value >= 0 && listGoesOn(tokens[value:max(value, slices.IndexFunc(tokens, func(t lexer.Token) bool { return t.Offset >= hi }))], 0) {
					return c, true
				}
			}
			rest := tokens[ci+1:]
			depth := valueDepth(tokens, lo, c.Offset)
			switch {
			case c.Offset < assign && c.Offset+c.RuneLen() > assign:
				// Begun in the name and run past its `:=`: in the line
				// the builder writes it takes the ',' after the name
				// (RunDS: "Expected IDENT, found :").
				return c, true
			case c.Offset+c.RuneLen() <= hi:
				// Ended in the item: what follows of its name, or of its
				// value, is code.
				end := hi
				if c.Offset < assign {
					end = assign
				}
				if listGoesOn(rest[:max(0, slices.IndexFunc(rest, func(t lexer.Token) bool { return t.Offset >= end }))], depth) {
					return c, true
				}
				continue
			}
			// It takes the line's ';'. In an item before the last, the
			// builder's next line goes on from it, which never reads
			// (`nA := 1, nB := 1 /* e;;`, RunDS: "Expected ;, found :"). After the last default the statement goes on,
			// through any further comment of it, and must read as the
			// value's code (defaultLineReads).
			if k < len(items)-1 || !defaultLineReads(tokens, assign+2, ci, tokens[ci+1:]) {
				return c, true
			}
			break
		}
	}
	return lexer.Token{}, false
}

// defaultLineReads reports whether the `:DEFAULT` line the builder writes
// for the last item still reads when the comment at tokens[ci] takes its
// ';': the value's code from the rune offset from to the comment, then
// rest's to the ';' that ends their statement (RunDS: `:= /* a;b */ 3`,
// "Expected expression, found /"; `:= /* x; 2` gives 2).
func defaultLineReads(tokens []lexer.Token, from, ci int, rest []lexer.Token) bool {
	var b strings.Builder
	b.WriteString(":DEFAULT n, ")
	for _, t := range tokens[:ci] {
		if t.Offset >= from {
			b.WriteString(t.Text)
		}
	}
	b.WriteByte(' ')
	depth := 0
	for _, t := range rest {
		b.WriteString(t.Text)
		if t.Type != lexer.TokenPunctuation {
			continue
		}
		switch t.Text {
		case "(", "{", "[":
			depth++
		case ")", "}", "]":
			depth = max(0, depth-1)
		}
		if t.Text == ";" && depth == 0 {
			break
		}
	}
	stmts := parser.ExtractStatementExpressions(lexer.NewLexer(b.String()).Tokenize())
	return len(stmts) > 0 && stmts[0].Unexpected < 0
}

// listGoesOn reports whether a ',' or ':=' at depth 0 comes before the ';'
// that ends the statement, the tokens starting at the given bracket depth:
// the builder's list goes on as code.
func listGoesOn(tokens []lexer.Token, depth int) bool {
	for _, u := range tokens {
		if u.Text == ":=" && depth == 0 {
			return true
		}
		if u.Type != lexer.TokenPunctuation {
			continue
		}
		switch u.Text {
		case "(", "{", "[":
			depth++
		case ")", "}", "]":
			depth = max(0, depth-1)
		case ",":
			if depth == 0 {
				return true
			}
		case ";":
			if depth == 0 {
				return false
			}
		}
	}
	return false
}

// valueDepth is how many brackets the code between the rune offsets from
// and to leaves open.
func valueDepth(tokens []lexer.Token, from, to int) int {
	depth := 0
	for _, t := range tokens {
		if t.Offset < from || t.Offset >= to || t.Type != lexer.TokenPunctuation {
			continue
		}
		switch t.Text {
		case "(", "{", "[":
			depth++
		case ")", "}", "]":
			depth = max(0, depth-1)
		}
	}
	return depth
}

// tokensText is the text tokens were read from: the lexer keeps every
// character in a token.
func tokensText(tokens []lexer.Token) string {
	var b strings.Builder
	for _, t := range tokens {
		b.WriteString(t.Text)
	}
	return b.String()
}

// firstOf is the first of stmts, nil for none.
func firstOf(stmts [][]parametersEntry) []parametersEntry {
	if len(stmts) == 0 {
		return nil
	}
	return stmts[0]
}

// inRegion reports whether the rune offset at stands in a :REGION body.
func inRegion(tokens []lexer.Token, at int) bool {
	for _, t := range tokens {
		if t.Type == lexer.TokenRegionBody && t.Offset <= at && at < t.Offset+t.RuneLen() {
			return true
		}
	}
	return false
}

// emptyParameterItem returns the first top-level comma of the data
// source's own (first) :PARAMETERS that has no item before it or, as the
// last one, after it: `, nA := 1`, `nA := 1,, nB := 2`, `nA := 1,;`.
func emptyParameterItem(tokens []lexer.Token) (lexer.Token, bool) {
	start := -1
	for i, t := range tokens {
		if t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":PARAMETERS") {
			start = i
			break
		}
	}
	if start < 0 {
		return lexer.Token{}, false
	}
	depth, item := 0, false
	var last lexer.Token
	for _, t := range tokens[start+1:] {
		switch {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment:
			continue
		case t.Type == lexer.TokenPunctuation && (t.Text == "(" || t.Text == "{" || t.Text == "["):
			depth++
		case t.Type == lexer.TokenPunctuation && (t.Text == ")" || t.Text == "}" || t.Text == "]"):
			if depth > 0 {
				depth--
			}
		case depth == 0 && t.Type == lexer.TokenPunctuation && t.Text == ",":
			if !item {
				return t, true
			}
			item, last = false, t
			continue
		case depth == 0 && (t.Type == lexer.TokenPunctuation && t.Text == ";" || t.Type == lexer.TokenEOF):
			if !item && last.Text == "," {
				return last, true
			}
			return lexer.Token{}, false
		}
		item = true
	}
	return lexer.Token{}, false
}

// checkInlineDefaultOutsideDataSource reports an inline := default on a
// :PARAMETERS name in a file that is not a data source (issue #264). Only
// data sources accept the inline form; in a script or procedure the
// statement takes names only and does not compile. The range runs from the
// name through the := so a client fix can rewrite it as a :DEFAULT line.
func checkInlineDefaultOutsideDataSource(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	stmts, _ := parametersStatements(tokens)
	for _, entries := range stmts {
		for _, e := range entries {
			if !e.hasDefault {
				continue
			}
			r := tokenToRange(e.name)
			r.End = tokenToRange(e.assign).End
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    r,
				Message:  fmt.Sprintf("Inline ':=' defaults on ':PARAMETERS' are valid only in data source files; move the default for '%s' to a ':DEFAULT' line after ':PARAMETERS'", e.name.Text),
				Code:     CodeInlineDefaultOutsideDatasource,
			})
		}
	}
	return diagnostics
}

// checkDataSourceDefaultUsage flags :DEFAULT statements in data source
// files. A data source's own parameters take inline := defaults in its
// first :PARAMETERS, not separate :DEFAULT statements. A procedure that
// does not hold that :PARAMETERS is plain SSL the builder leaves alone: an
// inline default does not compile there, and :DEFAULT is how it defaults a
// parameter.
func checkDataSourceDefaultUsage(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	ordinals := procedureOrdinals(tokens)
	// The scope the builder rewrites: the one holding the data source's
	// own :PARAMETERS (the first written in capitals, the only form the
	// builder reads), or the script level when there is none. Elsewhere
	// the code is plain SSL, where :DEFAULT is how a parameter is
	// defaulted (the SSL runner: RunDS gives '6' for a helper's
	// `:parameters p;` and `:DEFAULT p, 5;`).
	stmts, procs := parametersStatements(tokens)
	own, k := -1, 0
	for _, t := range tokens {
		if t.Type == lexer.TokenKeyword && strings.EqualFold(strings.TrimPrefix(t.Text, ":"), "PARAMETERS") {
			if t.Text == ":PARAMETERS" {
				own = k
				break
			}
			k++
		}
	}
	scope := 0
	if own >= 0 {
		scope = procs[own]
	}
	// Another :PARAMETERS in that scope is plain SSL too: the :DEFAULT
	// that defaults one of its names is how it takes a default, and the
	// form inline_default_outside_datasource asks for.
	plain := map[string]bool{}
	for s := range stmts {
		if s != own && procs[s] == scope {
			for _, e := range stmts[s] {
				plain[strings.ToUpper(e.name.Text)] = true
			}
		}
	}

	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword || ordinals[i] != scope {
			continue
		}
		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
		if normalized == "DEFAULT" {
			if n := nextSignificantTokenIndex(tokens, i+1); n >= 0 && plain[strings.ToUpper(tokens[n].Text)] {
				continue
			}
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(token),
				Message:  "Data source files use inline ':=' defaults in ':PARAMETERS', not separate ':DEFAULT' statements",
				Code:     CodeNoDefaultStatementsInDatasource,
			})
		}
	}

	return diagnostics
}

// plainDefaultsInDataSource reports, in an SSL data source, the :DEFAULT
// mistakes of a script: the builder rewrites only the data source's own
// :PARAMETERS, and the rest is plain SSL, where a misplaced :DEFAULT or one
// naming no parameter does not compile (default_after_parameters,
// default_on_declare_line). A :DEFAULT already reported, by
// no_default_statements_in_datasource, gets no second finding.
func plainDefaultsInDataSource(tokens []lexer.Token, reported []Diagnostic) []Diagnostic {
	seen := map[Position]bool{}
	for _, d := range reported {
		if d.Code == CodeNoDefaultStatementsInDatasource {
			seen[d.Range.Start] = true
		}
	}
	var diagnostics []Diagnostic
	for _, d := range append(checkDefaultPlacement(tokens), checkDefaultOnDeclareLine(tokens)...) {
		if !seen[d.Range.Start] {
			diagnostics = append(diagnostics, d)
		}
	}
	return diagnostics
}

// checkSQLConcatenationInjection detects string concatenation in the first
// argument of a SQL function call, which may indicate a SQL injection
// vulnerability (diag.sql_injection).
// Source of truth: ssl-style-guide.schema.yaml lints.security.prevent_sql_injection.
//
// The argument is judged on its expression tree (issue #255): the `+`
// chain is flattened into operands, and the call is flagged when at least
// one operand is a string literal (the concatenation builds SQL text) and
// at least one is a runtime value — anything but a string or number
// literal, a logical/NIL literal, or a call to a known-safe SQL builder.
// Constant-only concatenation stays silent, a safe builder no longer hides
// a later spliced value, and identifier + identifier (no literal SQL text)
// stays out of scope. The range is the `+` adjoining the first runtime
// operand; one diagnostic per call.
func checkSQLConcatenationInjection(tokens []lexer.Token, calls []parser.CallSite) []Diagnostic {
	var diagnostics []Diagnostic

	for _, call := range calls {
		if call.Qualified() || !constants.IsSQLFunction(call.Name) {
			continue
		}
		if call.Call != nil && IsDotGluedName(tokens, call.Call.Start) {
			continue
		}
		args := call.EffectiveArgs()
		if len(args) == 0 {
			continue
		}
		operands, ops := flattenConcatenation(tokens, args[0])
		if len(operands) < 2 {
			continue
		}
		hasSQLText := false
		firstRuntime := -1
		for i, operand := range operands {
			switch {
			case isStringLiteralExpr(operand):
				hasSQLText = true
			case isConstantLiteralExpr(operand), isSafeSQLBuilderExpr(operand):
			default:
				if firstRuntime < 0 {
					firstRuntime = i
				}
			}
		}
		if !hasSQLText || firstRuntime < 0 {
			continue
		}
		// ops[i] is the `+` between operands[i] and operands[i+1]: use the
		// one before the runtime operand, or after it when it leads.
		opIdx := ops[0]
		if firstRuntime > 0 {
			opIdx = ops[firstRuntime-1]
		}
		if opIdx < 0 {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    tokenToRange(tokens[opIdx]),
			Message:  fmt.Sprintf("String concatenation in '%s' argument may cause SQL injection. Use parameterized queries instead.", call.Name),
			Code:     CodeSqlInjection,
		})
	}

	return diagnostics
}

// safeSQLBuilderFunctions lists functions that produce safe SQL fragments
// (e.g. properly escaped IN-clause value lists). Concatenating their return
// value into a SQL string is not an injection risk.
var safeSQLBuilderFunctions = map[string]bool{
	"BUILDSTRINGFORIN": true,
}

// flattenConcatenation splits a `+` chain (parentheses unwrapped) into its
// operands in source order, plus the token index of each `+` between
// consecutive operands (-1 when it cannot be located). A non-`+`
// expression is a single operand.
func flattenConcatenation(tokens []lexer.Token, e *parser.Expr) ([]*parser.Expr, []int) {
	var operands []*parser.Expr
	var ops []int
	var walk func(e *parser.Expr)
	walk = func(e *parser.Expr) {
		for e != nil && e.Kind == parser.ExprGroup && len(e.Children) == 1 {
			e = e.Children[0]
		}
		if e != nil && e.Kind == parser.ExprBinary && e.Op == "+" && len(e.Children) == 2 {
			walk(e.Children[0])
			ops = append(ops, findOperatorToken(tokens, e.Children[0].End+1, e.Children[1].Start-1, "+"))
			walk(e.Children[1])
			return
		}
		operands = append(operands, e)
	}
	walk(e)
	return operands, ops
}

// findOperatorToken returns the index of the first token in [from, to]
// whose text is op, or -1.
func findOperatorToken(tokens []lexer.Token, from, to int, op string) int {
	for i := from; i <= to && i < len(tokens); i++ {
		if i >= 0 && tokens[i].Text == op {
			return i
		}
	}
	return -1
}

func isStringLiteralExpr(e *parser.Expr) bool {
	if e == nil || e.Kind != parser.ExprLiteral || e.Name == "" {
		return false
	}
	switch e.Name[0] {
	case '"', '\'', '[':
		return true
	}
	return false
}

// isConstantLiteralExpr reports a non-string literal: a number, .T./.F.,
// or NIL. Concatenating one cannot carry injected SQL.
func isConstantLiteralExpr(e *parser.Expr) bool {
	return e != nil && e.Kind == parser.ExprLiteral && !isStringLiteralExpr(e)
}

// isSafeSQLBuilderExpr reports a call to a known-safe SQL builder
// (BuildStringForIn(...)), whose escaped output may be concatenated.
func isSafeSQLBuilderExpr(e *parser.Expr) bool {
	if e == nil || e.Kind != parser.ExprCall || len(e.Children) == 0 {
		return false
	}
	callee := e.Children[0]
	return callee.Kind == parser.ExprIdentifier && safeSQLBuilderFunctions[strings.ToUpper(callee.Name)]
}

// checkClassNameCollision warns when a `:CLASS Foo;` declaration uses a
// name that collides with one of the published built-in SSL classes. Such
// declarations are confusing because the user-defined class shadows the
// built-in only in the file's local scope, and `Foo{}` instantiation may
// resolve to the built-in elsewhere.
func checkClassNameCollision(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}
		if strings.ToUpper(strings.TrimPrefix(token.Text, ":")) != "CLASS" {
			continue
		}

		// Find the next non-whitespace, non-comment token — the class name.
		for j := i + 1; j < len(tokens); j++ {
			next := tokens[j]
			if next.Type == lexer.TokenWhitespace || next.Type == lexer.TokenComment {
				continue
			}
			if next.Type != lexer.TokenIdentifier {
				break
			}
			if constants.IsSSLClass(next.Text) {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityWarning,
					Range:    tokenToRange(next),
					Message: fmt.Sprintf(
						"':CLASS %s' shadows the built-in SSL class %q. "+
							"Pick a different name to avoid confusion when readers reach for the built-in.",
						next.Text, next.Text),
					Code: CodeClassNameCollision,
				})
			}
			break
		}
	}

	return diagnostics
}

// checkStepZeroLiteral flags a :FOR loop whose :STEP is a literal zero
// (diag.step_zero_literal, issue #199): a zero step never advances the loop
// variable, so the loop cannot terminate once entered. Only provable
// literals flag: the whole step expression, read from the expression AST,
// must be a numeric literal whose value is zero, optionally negated. A
// variable or a larger expression (`:STEP 0 + nInc`) is left alone.
func checkStepZeroLiteral(tokens []lexer.Token, stmts []parser.StatementExprs) []Diagnostic {
	var diagnostics []Diagnostic

	for _, se := range stmts {
		if se.Kind != parser.StmtFor || len(se.Exprs) < 4 {
			continue
		}
		step := se.Exprs[3]
		for step != nil && step.Kind == parser.ExprUnary && (step.Op == "-" || step.Op == "+") && len(step.Children) == 1 {
			step = step.Children[0]
		}
		if step == nil || step.Kind != parser.ExprLiteral || step.Start != step.End ||
			step.Start < 0 || step.Start >= len(tokens) {
			continue
		}
		num := tokens[step.Start]
		if num.Type != lexer.TokenNumber {
			continue
		}
		if strings.Trim(strings.ReplaceAll(num.Text, ".", ""), "0") != "" {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    tokenToRange(num),
			Message:  "':STEP 0' never advances the loop variable - the ':FOR' loop cannot terminate once entered",
			Code:     CodeStepZeroLiteral,
		})
	}

	return diagnostics
}

// checkExitCaseAfterReturn flags an :EXITCASE that immediately follows a
// branch-level :RETURN statement inside a :BEGINCASE structure
// (diag.exitcase_after_return, issue #190): the :RETURN already leaves the
// procedure, so the :EXITCASE is unreachable. The pair is a common
// generated/refactored pattern because general guidance says to end every
// :CASE with :EXITCASE.
func checkExitCaseAfterReturn(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	caseDepth := 0
	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}
		switch strings.ToUpper(strings.TrimPrefix(token.Text, ":")) {
		case "BEGINCASE":
			caseDepth++
		case "ENDCASE":
			if caseDepth > 0 {
				caseDepth--
			}
		case "RETURN":
			if caseDepth == 0 {
				continue
			}
			// Find the end of the :RETURN statement — the terminating
			// semicolon at top nesting level.
			parenDepth, braceDepth, bracketDepth := 0, 0, 0
			end := -1
			for j := i + 1; j < len(tokens); j++ {
				t := tokens[j]
				if t.Type != lexer.TokenPunctuation {
					continue
				}
				switch t.Text {
				case "(":
					parenDepth++
				case ")":
					parenDepth--
				case "{":
					braceDepth++
				case "}":
					braceDepth--
				case "[":
					bracketDepth++
				case "]":
					bracketDepth--
				case ";":
					if parenDepth == 0 && braceDepth == 0 && bracketDepth == 0 {
						end = j
					}
				}
				if end >= 0 {
					break
				}
			}
			if end < 0 {
				continue
			}
			nextIdx := nextSignificantTokenIndex(tokens, end+1)
			if nextIdx < 0 || tokens[nextIdx].Type != lexer.TokenKeyword {
				continue
			}
			if !strings.EqualFold(strings.TrimPrefix(tokens[nextIdx].Text, ":"), "EXITCASE") {
				continue
			}
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityHint,
				Range:    tokenToRange(tokens[nextIdx]),
				Message:  "Unreachable ':EXITCASE' - the preceding ':RETURN' already leaves the procedure",
				Code:     CodeExitCaseAfterReturn,
			})
		}
	}

	return diagnostics
}

// checkMixedErrorHandlingFamilies flags a procedure that combines the legacy
// :ERROR/:RESUME handler family with structured :TRY/:CATCH handling
// (diag.mixed_error_handling_families, issue #191): the legacy handler can
// intercept a raised error before the :CATCH sees it, producing confusing
// control flow that is rarely intentional. One diagnostic per span, ranged
// on the first token of whichever family appears later.
//
// Each :PROCEDURE ... :ENDPROC is its own span. All top-level script code
// is one further span, however many procedures sit between its pieces:
// the grammar puts a script's legacy handler after the statements it
// protects (Program ::= {Statement} [ErrorHandler]), so a top-level :TRY
// before the procedures and a top-level :ERROR after them still meet.
func checkMixedErrorHandlingFamilies(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	// span tracks the first occurrence of each family; -1 means not seen.
	type span struct{ legacy, structured int }
	newSpan := func() span { return span{-1, -1} }
	flush := func(sp span, where, advice string) {
		if sp.legacy < 0 || sp.structured < 0 {
			return
		}
		later := sp.legacy
		if sp.structured > later {
			later = sp.structured
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    tokenToRange(tokens[later]),
			Message:  "Legacy ':ERROR'/':RESUME' and structured ':TRY'/':CATCH' are mixed in " + where + " - the legacy handler can intercept errors before ':CATCH' sees them; use one family " + advice,
			Code:     CodeMixedErrorHandlingFamilies,
		})
	}

	topLevel, proc := newSpan(), newSpan()
	inProc := false
	current := func() *span {
		if inProc {
			return &proc
		}
		return &topLevel
	}

	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}
		switch strings.ToUpper(strings.TrimPrefix(token.Text, ":")) {
		case "PROCEDURE":
			if inProc {
				flush(proc, "the same procedure", "per procedure")
			}
			proc = newSpan()
			inProc = true
		case "ENDPROC":
			if inProc {
				flush(proc, "the same procedure", "per procedure")
				proc = newSpan()
			}
			inProc = false
		case "ERROR", "RESUME":
			// Only the marker-statement forms `:ERROR;` / `:RESUME;` are
			// legacy handlers. `:ERROR` also appears in expression position
			// (e.g. `LimsString(:ERROR)` inside a :CATCH, corpus-observed) —
			// that is not the legacy family.
			sp := current()
			if sp.legacy >= 0 {
				continue
			}
			if n := nextSignificantTokenIndex(tokens, i+1); n >= 0 &&
				tokens[n].Type == lexer.TokenPunctuation && tokens[n].Text == ";" {
				sp.legacy = i
			}
		case "TRY", "CATCH":
			if sp := current(); sp.structured < 0 {
				sp.structured = i
			}
		}
	}
	if inProc {
		flush(proc, "the same procedure", "per procedure")
	}
	// The top-level span is the script body, not a procedure (issue #328).
	flush(topLevel, "the top-level script code", "in the script body")

	return diagnostics
}

// validLimsTypeExResults is the complete result set of LimsTypeEx.
var validLimsTypeExResults = map[string]bool{
	"NIL": true, "STRING": true, "NUMERIC": true, "LOGIC": true,
	"DATE": true, "ARRAY": true, "CODEBLOCK": true, "OBJECT": true,
	"SSLVALUE": true,
}

// checkInvalidLimsTypeExComparison flags a comparison between a
// LimsTypeEx(...) call and a string literal outside the function's fixed
// result set (diag.invalid_limstypeex_comparison, issue #187): LimsTypeEx
// returns exactly one of NIL, STRING, NUMERIC, LOGIC, DATE, ARRAY,
// CODEBLOCK, OBJECT, SSLVALUE, so a guard against any other literal (the
// chronic one is "NUMBER") can never pass. Both operand orders are checked.
func checkInvalidLimsTypeExComparison(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	isComparison := func(idx int) bool {
		if idx < 0 || tokens[idx].Type != lexer.TokenOperator {
			return false
		}
		switch tokens[idx].Text {
		case "=", "==", "!=", "<>", "#":
			return true
		}
		return false
	}
	// An operator that binds closer than a comparison next to either side
	// makes that side more than the call or the literal: `"N" +
	// LimsTypeEx(x) == "NNUMERIC"` is true (the SSL runner).
	binds := func(idx int) bool {
		if idx < 0 || tokens[idx].Type != lexer.TokenOperator {
			return false
		}
		switch tokens[idx].Text {
		case "+", "-", "*", "/", "^", "%", "$", "**":
			return true
		}
		return false
	}
	// String comparison is case-sensitive and `=` is a prefix match
	// (reference: operators/equals), so the literal is judged exactly as
	// written and `=` is judged by its prefix semantics (issue #255).
	flagIfInvalid := func(strIdx, opIdx int, literalOnLeft bool) {
		literal := unquoteSSLString(tokens[strIdx].Text)
		op := tokens[opIdx].Text
		possible := false
		if op == "=" {
			for result := range validLimsTypeExResults {
				if literalOnLeft && strings.HasPrefix(literal, result) {
					possible = true
				}
				// `LimsTypeEx(x) = ""` is always true; equals_empty_string
				// owns that shape.
				if !literalOnLeft && (literal == "" || strings.HasPrefix(result, literal)) {
					possible = true
				}
			}
		} else {
			possible = validLimsTypeExResults[literal]
		}
		if possible {
			return
		}
		verdict := "this comparison can never be true"
		if op == "!=" || op == "<>" || op == "#" {
			verdict = "this comparison is always true"
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(tokens[strIdx]),
			Message:  fmt.Sprintf("LimsTypeEx never returns %q - %s. Valid results (uppercase, compared case-sensitively): NIL, STRING, NUMERIC, LOGIC, DATE, ARRAY, CODEBLOCK, OBJECT, SSLVALUE", literal, verdict),
			Code:     CodeInvalidLimsTypeExComparison,
		})
	}

	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier || !strings.EqualFold(token.Text, "LimsTypeEx") || isMemberName(tokens, i) {
			continue
		}
		openIdx := nextSignificantTokenIndex(tokens, i+1)
		if openIdx < 0 || tokens[openIdx].Type != lexer.TokenPunctuation || tokens[openIdx].Text != "(" {
			continue
		}

		// Forward order: LimsTypeEx(...) <op> "literal".
		depth := 0
		closeIdx := -1
		for j := openIdx; j < len(tokens); j++ {
			if tokens[j].Type != lexer.TokenPunctuation {
				continue
			}
			switch tokens[j].Text {
			case "(":
				depth++
			case ")":
				depth--
				if depth == 0 {
					closeIdx = j
				}
			}
			if closeIdx >= 0 {
				break
			}
		}
		if closeIdx >= 0 && !binds(previousSignificantTokenIndex(tokens, i-1)) {
			opIdx := nextSignificantTokenIndex(tokens, closeIdx+1)
			if isComparison(opIdx) {
				strIdx := nextSignificantTokenIndex(tokens, opIdx+1)
				if strIdx >= 0 && tokens[strIdx].Type == lexer.TokenString {
					if !binds(nextSignificantTokenIndex(tokens, strIdx+1)) {
						flagIfInvalid(strIdx, opIdx, false)
					}
					continue
				}
			}
		}

		// Reversed order: "literal" <op> LimsTypeEx(...).
		opIdx := previousSignificantTokenIndex(tokens, i-1)
		if isComparison(opIdx) && closeIdx >= 0 && !binds(nextSignificantTokenIndex(tokens, closeIdx+1)) {
			strIdx := previousSignificantTokenIndex(tokens, opIdx-1)
			if strIdx >= 0 && tokens[strIdx].Type == lexer.TokenString && !binds(previousSignificantTokenIndex(tokens, strIdx-1)) {
				flagIfInvalid(strIdx, opIdx, true)
			}
		}
	}

	return diagnostics
}

// sqlCallFirstArgStrings iterates call sites of the recognized embedded-SQL
// functions (SQLExecute plus the positional family) and yields the string
// tokens that make up each call's first argument — including the pieces of a
// concatenated SQL string. A like-named method of an object (`oDb:RunSQL(...)`)
// is not one of those functions (DECISIONS.md D10). yield receives the call's function-name token
// index and the string token index.
func sqlCallFirstArgStrings(tokens []lexer.Token, yield func(callIdx, strIdx int)) {
	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier || !constants.IsSQLFunction(token.Text) || isMemberName(tokens, i) {
			continue
		}
		openIdx := nextSignificantTokenIndex(tokens, i+1)
		if openIdx < 0 || tokens[openIdx].Type != lexer.TokenPunctuation || tokens[openIdx].Text != "(" {
			continue
		}
		argStarts, argEnds, _ := parseTopLevelCallArguments(tokens, openIdx)
		if len(argStarts) == 0 || argStarts[0] < 0 {
			continue
		}
		for j := argStarts[0]; j <= argEnds[0]; j++ {
			if tokens[j].Type == lexer.TokenString {
				yield(i, j)
			}
		}
	}
}

// checkRunSQLNonDML flags RunSQL calls whose SQL string is a result-returning
// statement (diag.runsql_non_dml, issue #195): RunSQL is for DML; a query
// whose first keyword is SELECT or WITH should use a result-returning API
// (LSearch/LSelect/GetDataSet/...) instead. SELECT ... INTO and WITH-wrapped
// DML are left alone — those write. Call sites come from the expression
// AST: the first argument must begin with a string literal (its leading
// keyword decides), every string piece of that argument feeds the write
// guards, and a qualified `recv:RunSQL(...)` is a member call — never the
// built-in — and is not reported (D10).
func checkRunSQLNonDML(tokens []lexer.Token, calls []parser.CallSite) []Diagnostic {
	var diagnostics []Diagnostic

	for _, site := range calls {
		if site.Qualified() || !strings.EqualFold(site.Name, "RunSQL") || len(site.Args) == 0 {
			continue
		}
		if site.Call != nil && IsDotGluedName(tokens, site.Call.Start) {
			continue
		}
		arg := site.Args[0]
		// The leftmost operand of the argument holds the statement's
		// leading keyword; only a string literal there is provable.
		lead := arg
		for lead != nil && (lead.Kind == parser.ExprBinary || lead.Kind == parser.ExprGroup) && len(lead.Children) > 0 {
			lead = lead.Children[0]
		}
		if lead == nil || lead.Kind != parser.ExprLiteral || lead.Start < 0 || lead.Start >= len(tokens) ||
			tokens[lead.Start].Type != lexer.TokenString {
			continue
		}
		strIdx := lead.Start
		// Every string piece of the argument, lexed as SQL, so a word in a
		// character literal or a comment is not taken for a keyword.
		var full strings.Builder
		for j := strIdx; j <= arg.End && j < len(tokens); j++ {
			if tokens[j].Type == lexer.TokenString {
				full.WriteString(unquoteSSLString(tokens[j].Text))
				full.WriteByte(' ')
			}
		}
		toks := NewSQLLexer(full.String()).Tokenize()
		word := ""
		for _, t := range toks {
			if t.Type == SQLTokenWhitespace || t.Type == SQLTokenComment || t.Type == SQLTokenHint {
				continue
			}
			if t.Type == SQLTokenKeyword || t.Type == SQLTokenIdentifier || t.Type == SQLTokenFunction {
				word = strings.ToUpper(t.Text)
			}
			break
		}
		if word != "SELECT" && word != "WITH" {
			continue
		}
		// A SELECT ... INTO writes; a WITH wrapping INSERT/UPDATE/DELETE/
		// MERGE writes. Both are legitimate RunSQL statements.
		if word == "SELECT" && hasSQLWord(toks, "INTO") {
			continue
		}
		if word == "WITH" && (hasSQLWord(toks, "INSERT") || hasSQLWord(toks, "UPDATE") ||
			hasSQLWord(toks, "DELETE") || hasSQLWord(toks, "MERGE")) {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    tokenToRange(tokens[strIdx]),
			Message:  fmt.Sprintf("RunSQL is for DML statements - this '%s' query returns a result RunSQL discards. Use a result-returning API (LSearch, LSelect, GetDataSet, ...) instead", word),
			Code:     CodeRunSQLNonDML,
		})
	}

	return diagnostics
}

// checkUnicodeLiteralPrefix flags N'...' Unicode literal prefixes in
// embedded SQL (diag.unicode_literal_prefix, issue #196). Info-tier style
// note: most schemas don't need the prefix and it creeps in via
// copy-paste. Detection runs over the SQL lexer's token stream — an `N`
// identifier immediately followed by a '…' literal — so a 'N' flag
// literal, a ?'N'? placeholder, or N'…' text in a SQL comment never
// matches (issue #255). One diagnostic per string token.
func checkUnicodeLiteralPrefix(tokens []lexer.Token, pieces []sqlArgPiece) []Diagnostic {
	var diagnostics []Diagnostic

	for _, p := range pieces {
		strIdx := p.strIdx
		if !hasUnicodeLiteralPrefix(p.toks) {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityInfo,
			Range:    tokenToRange(tokens[strIdx]),
			Message:  "Unicode literal prefix N'...' in embedded SQL - drop the prefix unless the target column genuinely requires it",
			Code:     CodeUnicodeLiteralPrefix,
		})
	}

	return diagnostics
}

// checkCollateJustification flags COLLATE in embedded SQL when no comment
// directly precedes the containing statement (diag.unjustified_collate,
// issue #197). COLLATE is matched as a lexed SQL word, never inside a SQL
// character literal or comment (issue #255). Info-tier style note: forcing collation is occasionally
// necessary but should carry a documented reason; an unexplained COLLATE
// is usually cargo-culted.
func checkCollateJustification(tokens []lexer.Token, pieces []sqlArgPiece) []Diagnostic {
	var diagnostics []Diagnostic

	for _, p := range pieces {
		callIdx, strIdx := p.callIdx, p.strIdx
		if !hasSQLWord(p.toks, "COLLATE") {
			continue
		}
		// Justified when a comment sits between the previous statement's
		// terminator and this statement's first token.
		justified := false
		for j := callIdx - 1; j >= 0; j-- {
			t := tokens[j]
			if t.Type == lexer.TokenComment {
				justified = true
				break
			}
			if t.Type == lexer.TokenPunctuation && t.Text == ";" {
				break
			}
		}
		if justified {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityInfo,
			Range:    tokenToRange(tokens[strIdx]),
			Message:  "COLLATE in embedded SQL without a justification comment - document why the forced collation is needed in a comment directly above this statement",
			Code:     CodeUnjustifiedCollate,
		})
	}

	return diagnostics
}

// skipCommaRun is an inclusive token-index span from the first to the last
// comma of a run of skip-commas.
type skipCommaRun struct{ first, last int }

// trailingSkipCommaRuns returns, in source order, the run of commas that
// follows the last real argument of each call whose argument list ends in
// skipped slots (`Foo(a,,)`, `Foo(a,)`). Call sites come from the
// expression AST; qualified `recv:Name(...)` member calls are excluded —
// the runtime's NIL padding of missing trailing arguments is a property of
// SSL calls, not of whatever a member call dispatches to (D10). A `DoProc`
// call whose array slot is the skipped one (`DoProc(x,)`) is excluded too:
// that comma is not unnecessary, the call fails with it
// (diag.doproc_args_not_array_literal).
func trailingSkipCommaRuns(tokens []lexer.Token, calls []parser.CallSite) []skipCommaRun {
	var runs []skipCommaRun
	for _, site := range calls {
		n := len(site.Args)
		if site.Qualified() || n == 0 || site.Args[n-1].Kind != parser.ExprSkipped {
			continue
		}
		if n >= 2 && site.Args[1].Kind == parser.ExprSkipped && strings.EqualFold(site.Name, "DoProc") {
			continue
		}
		// IIf's count is checked when it compiles: a skipped slot is an
		// argument there, and builtin_excess_arguments reports it. Eval
		// passes the slot on to its code block, which counts it: the SSL
		// runner gives "none" for `Eval({|a, b| IIf(Empty(b), "none", b)},
		// 1,)` and fails without the comma.
		if lower := strings.ToLower(site.Name); exactArity[lower] > 0 || lower == "eval" {
			continue
		}
		from := site.Call.Children[0].End + 1
		for k := n - 1; k >= 0; k-- {
			if site.Args[k].Kind != parser.ExprSkipped {
				from = site.Args[k].End + 1
				break
			}
		}
		run := skipCommaRun{first: -1, last: -1}
		for j := from; j < site.Call.End && j < len(tokens); j++ {
			if tokens[j].Type == lexer.TokenPunctuation && tokens[j].Text == "," {
				if run.first < 0 {
					run.first = j
				}
				run.last = j
			}
		}
		if run.first >= 0 {
			runs = append(runs, run)
		}
	}
	sort.Slice(runs, func(a, b int) bool { return runs[a].first < runs[b].first })
	return runs
}

// hasUnicodeLiteralPrefix reports whether a lexed SQL fragment holds an
// N'…' literal: one string token starting `N'`, or an `N` word token
// immediately followed (no whitespace) by a single-quoted string token.
func hasUnicodeLiteralPrefix(toks []SQLToken) bool {
	for i := 0; i < len(toks); i++ {
		t := toks[i]
		// The SQL lexer reads a prefixed literal as one string token
		// (`N'x'`, issue #258).
		if t.Type == SQLTokenString && len(t.Text) > 1 && (t.Text[0] == 'N' || t.Text[0] == 'n') && t.Text[1] == '\'' {
			return true
		}
		if i+1 >= len(toks) {
			break
		}
		if (t.Type == SQLTokenIdentifier || t.Type == SQLTokenKeyword) && strings.EqualFold(t.Text, "N") &&
			toks[i+1].Type == SQLTokenString && strings.HasPrefix(toks[i+1].Text, "'") {
			return true
		}
	}
	return false
}

// hasSQLWord reports whether a lexed SQL fragment holds the word (keyword,
// function, or identifier — case-insensitive) outside literals and
// comments.
func hasSQLWord(toks []SQLToken, word string) bool {
	for _, t := range toks {
		switch t.Type {
		case SQLTokenIdentifier, SQLTokenKeyword, SQLTokenFunction:
			if strings.EqualFold(t.Text, word) {
				return true
			}
		}
	}
	return false
}

// checkTrailingSkipCommas flags skip-commas immediately preceding a call's
// closing parenthesis (diag.trailing_skip_commas, issue #193): trailing
// skipped arguments are unnecessary — the runtime pads missing trailing
// arguments with NIL, so `Foo(a,,)` is `Foo(a)`. The range covers the
// comma run. Info tier: it is the comma form of the style guide's
// "omit trailing optional parameters" clause, whose `{}` form is
// diag.empty_optional_param_array.
func checkTrailingSkipCommas(tokens []lexer.Token, runs []skipCommaRun) []Diagnostic {
	var diagnostics []Diagnostic

	for _, run := range runs {
		// With no real argument before the run (`Empty(,)`), the commas
		// are what the call is given: the SSL runner gives .T. for
		// `Empty(,)` and fails `Empty()`.
		if p := previousSignificantTokenIndex(tokens, run.first-1); p >= 0 && tokens[p].Text == "(" {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityInfo,
			Range: Range{
				Start: tokenToRange(tokens[run.first]).Start,
				End:   tokenToRange(tokens[run.last]).End,
			},
			Message: "Trailing skipped arguments before ')' pass nothing the call needs; omit them",
			Code:    CodeTrailingSkipCommas,
		})
	}

	return diagnostics
}

// checkSpacedSkipCommas flags skip-comma pairs written with whitespace
// between them (diag.spaced_skip_commas, issue #193). Info-tier style
// note: `, ,` is valid syntax, but the adjacent form `,,` makes the
// skipped argument visually deliberate. One diagnostic per run. A run that
// diag.trailing_skip_commas already reports is left to it: deleting the
// run fixes both, so one finding per cause.
func checkSpacedSkipCommas(tokens []lexer.Token, trailing []skipCommaRun) []Diagnostic {
	var diagnostics []Diagnostic

	ownedByTrailing := make(map[int]bool, len(trailing))
	for _, run := range trailing {
		ownedByTrailing[run.last] = true
	}

	for i := 0; i < len(tokens); i++ {
		if tokens[i].Type != lexer.TokenPunctuation || tokens[i].Text != "," {
			continue
		}
		// Extend a run of commas where at least one adjacent pair has
		// whitespace (and nothing else) between the commas.
		last := i
		spaced := false
		for j := last + 1; j < len(tokens); j++ {
			if tokens[j].Type == lexer.TokenWhitespace {
				continue
			}
			if tokens[j].Type == lexer.TokenPunctuation && tokens[j].Text == "," {
				if j > last+1 {
					spaced = true
				}
				last = j
				continue
			}
			break
		}
		if !spaced || ownedByTrailing[last] {
			i = last
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityInfo,
			Range: Range{
				Start: tokenToRange(tokens[i]).Start,
				End:   tokenToRange(tokens[last]).End,
			},
			Message: "Spaced skip-commas - write the skip form with adjacent commas (',,') so the skipped argument reads as deliberate",
			Code:    CodeSpacedSkipCommas,
		})
		i = last
	}

	return diagnostics
}

// checkCStyleCommentClosers flags SSL comments whose text ends with a
// C-style `*/` immediately before the terminating `;`
// (diag.c_style_comment_closer, issue #208 discussion). The construct is
// valid — SSL reads the `*/` as literal comment text and the `;` as the
// real terminator — so this is a pure info-tier style observation: the
// `*/` suggests a mental model where it closes the comment, which in SSL
// it never does.
// codeAfterCStyleCloser reports the first statement-looking fragment that
// follows a `*/` inside a comment token, if any. It is what the comment
// swallowed past the point the author thought it ended.
func codeAfterCStyleCloser(commentText string) (string, bool) {
	idx := cStyleCloserIndex(commentText)
	if idx < 0 {
		return "", false
	}
	rest := strings.TrimRight(commentText[idx+2:], "; \t\r\n")
	for _, line := range strings.Split(rest, "\n") {
		line = strings.TrimSpace(line)
		if line == "" {
			continue
		}
		// Banner decoration is not code.
		if strings.Trim(line, "*=-_+#~ \t") == "" {
			continue
		}
		// Only report when it actually looks like a statement: an
		// assignment, a colon keyword, or a call.
		if !strings.Contains(line, ":=") &&
			!(strings.HasPrefix(line, ":") && len(line) > 2) &&
			!strings.Contains(line, "(") {
			continue
		}
		if len(line) > 48 {
			line = line[:45] + "..."
		}
		return "'" + line + "'", true
	}
	return "", false
}

// cStyleCloserIndex returns the index of the first `*/` in a comment's text
// that its author can have meant as a closer, or -1. The `*/` in `/*/` is
// not one: its `*` belongs to the `/*` before it. A line commented out with
// `/*/`, or commented out again (`/*/*/* code;`), holds only those.
func cStyleCloserIndex(text string) int {
	for from := 0; ; {
		i := strings.Index(text[from:], "*/")
		if i < 0 {
			return -1
		}
		if i += from; i == 0 || text[i-1] != '/' {
			return i
		}
		from = i + 1
	}
}

func checkCStyleCommentClosers(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic

	for _, token := range tokens {
		if token.Type != lexer.TokenComment {
			continue
		}
		text := strings.TrimRight(strings.TrimRight(strings.TrimSpace(token.Text), ";"), " \t")
		if strings.HasSuffix(text, "*/") && cStyleCloserIndex(text) >= 0 {
			// `/* ... */;` — the `*/` is the last thing before the real
			// terminator, so it is inert text and nothing is hidden.
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityInfo,
				Range:    tokenToRange(token),
				Message:  "SSL comments end at ';' - the '*/' before it is literal comment text, not a closer (valid; stylistic)",
				Code:     CodeCStyleCommentCloser,
			})
			continue
		}
		// `/* ... */` with no `;` after it: the comment did NOT end at the
		// `*/`, it ran on to the next `;` and took whatever was in between
		// with it. The author believed they closed the comment, so the
		// swallowed statement looks like live code in the editor while
		// never executing. This is the dangerous half of the C-style
		// confusion and the one the validator used to miss entirely —
		// a swallowed `:PROCEDURE` surfaced only as a puzzling
		// `unmatched_block_end` elsewhere, and a swallowed assignment
		// surfaced as nothing at all (issue #249).
		if swallowed, ok := codeAfterCStyleCloser(token.Text); ok {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range:    tokenToRange(token),
				Message: fmt.Sprintf(
					"This comment does not end at its '*/' - SSL comments end at ';', so it runs on and swallows %s. That code never executes. End the comment with ';'",
					swallowed),
				Code: CodeCommentSwallowsCode,
			})
		}
	}

	return diagnostics
}

// tokenBefore reports whether a starts before b in the text.
func tokenBefore(a, b lexer.Token) bool {
	return a.Line < b.Line || a.Line == b.Line && a.Column < b.Column
}

// statementNameCodes are the rules about the name of a :LABEL, :REGION or
// :BEGININLINECODE itself.
var statementNameCodes = map[string]bool{
	CodeLabelKeywordForm:  true,
	CodeInlineCodeNaming:  true,
	CodeBranchTargetLabel: true,
	CodeRegionEndMismatch: true,
	CodeMissingSemicolon:  true,
	CodeUnexpectedToken:   true, // the name's shape: two names, a string
}

// dropStatementNameFindings drops what other rules say inside the name of
// a :LABEL, :REGION or :BEGININLINECODE, which is text, not an expression:
// `:LABEL SKIP AND EXIT;` and `:REGION Me;` run in the SSL runner, and a
// bare_logical_operator fix there made a label that does not compile.
func dropStatementNameFindings(tokens []lexer.Token, diagnostics []Diagnostic) []Diagnostic {
	var spans []Range
	for i, t := range tokens {
		if t.Type != lexer.TokenKeyword {
			continue
		}
		switch strings.ToUpper(t.Text) {
		case ":LABEL", ":REGION", ":BEGININLINECODE":
		default:
			if !isLabelKeywordMashed(t.Text) { // `:LABELSTEP A OR B;`
				continue
			}
		}
		end := tokenToRange(t).End
		for j := i + 1; j < len(tokens) && tokens[j].Text != ";" && tokens[j].Type != lexer.TokenKeyword &&
			tokens[j].Type != lexer.TokenRegionBody && tokens[j].Type != lexer.TokenEOF; j++ {
			end = tokenToRange(tokens[j]).End
		}
		spans = append(spans, Range{Start: tokenToRange(t).End, End: end})
	}
	if len(spans) == 0 {
		return diagnostics
	}
	return slices.DeleteFunc(diagnostics, func(d Diagnostic) bool {
		return !statementNameCodes[d.Code] && slices.ContainsFunc(spans, func(r Range) bool {
			return !positionBefore(d.Range.Start, r.Start) && positionBefore(d.Range.Start, r.End)
		})
	})
}

// blankEnd returns the index of the first byte from i on that is not white
// space or part of a `/* … ;` comment.
func blankEnd(text string, i int) int {
	for i < len(text) {
		switch {
		case strings.ContainsRune(" \t\r\n\f\v", rune(text[i])):
			i++
		case strings.HasPrefix(text[i:], "/*"):
			end := strings.IndexByte(text[i:], ';')
			if end < 0 {
				return len(text)
			}
			i += end + 1
		default:
			return i
		}
	}
	return i
}

// declaresHere reports whether the token at k, a keyword or a ',' before a
// name, is in a :PARAMETERS or :DECLARE list.
func declaresHere(tokens []lexer.Token, k int) bool {
	for ; k >= 0; k = previousSignificantTokenIndex(tokens, k-1) {
		switch t := tokens[k]; {
		case t.Type == lexer.TokenKeyword:
			return strings.EqualFold(t.Text, ":PARAMETERS") || strings.EqualFold(t.Text, ":DECLARE")
		case t.Text == ";":
			return false
		}
	}
	return false
}

// dottedNameFrom returns, lower-cased, the name with dots written from
// tokens[i], a name, on (`x.y`, `o.p.q`), and the index after it; "" when
// no dot follows it. Stops before a glued or unclosed logical operator word
// (`o.p.q.r.AND.c`, `o.p.q.r.AND c`).
func dottedNameFrom(tokens []lexer.Token, i int) (string, int) {
	return dottedNameFromOpt(tokens, i, true)
}

func dottedNameFromOpt(tokens []lexer.Token, i int, stopUnclosed bool) (string, int) {
	name := tokens[i].Text
	j := i + 1
	stoppedAtLogicalOp := false
scan:
	for ; j < len(tokens); j++ {
		t := tokens[j]
		if isGluedLogicalWord(tokens, j) {
			stoppedAtLogicalOp = true
			break scan
		}
		if stopUnclosed && isUnclosedLogicalOpAt(tokens, j) {
			stoppedAtLogicalOp = true
			break scan
		}
		switch {
		case t.Type == lexer.TokenUnknown && strings.HasPrefix(t.Text, ".") && !strings.HasSuffix(name, ".") &&
			tokens[j-1].Line == t.Line && tokens[j-1].Column+tokens[j-1].RuneLen() == t.Column:
			part := strings.TrimRightFunc(t.Text, func(r rune) bool { return r != '.' && !isIdentifierChar(byte(r)) })
			name += part
			if part != t.Text {
				j++
				break scan
			}
		case t.Type == lexer.TokenIdentifier && strings.HasSuffix(name, ".") &&
			tokens[j-1].Line == t.Line && tokens[j-1].Column+tokens[j-1].RuneLen() == t.Column:
			name += t.Text
		case t.Type == lexer.TokenIdentifier && !strings.HasSuffix(name, ".") && strings.Contains(name, ".") &&
			(tokens[j-1].Type == lexer.TokenUnknown || tokens[j-1].Type == lexer.TokenNumber) &&
			tokens[j-1].Offset+tokens[j-1].RuneLen() == t.Offset:
			name += t.Text
		case t.Type == lexer.TokenNumber && !strings.ContainsAny(t.Text, ".eE") &&
			strings.Contains(name, ".") && !strings.HasSuffix(name, ".") &&
			tokens[j-1].Offset+tokens[j-1].RuneLen() == t.Offset:
			name += t.Text
		default:
			break scan
		}
	}
	if stoppedAtLogicalOp {
		name = strings.TrimSuffix(name, ".")
	}
	if !stoppedAtLogicalOp && j < len(tokens) &&
		tokens[j-1].Line == tokens[j].Line && tokens[j-1].Column+tokens[j-1].RuneLen() == tokens[j].Column &&
		(tokens[j].Type == lexer.TokenNumber ||
			(tokens[j].Type == lexer.TokenKeyword && (strings.EqualFold(tokens[j].Text, ".T.") || strings.EqualFold(tokens[j].Text, ".F.")))) {
		return "", j
	}
	if !strings.Contains(name, ".") || strings.HasSuffix(name, ".") {
		return "", j
	}
	return strings.ToLower(name), j
}

// dottedNameAround returns the dotted name the `.name` at tokens[i] is
// part of, from the name it starts with.
func dottedNameAround(tokens []lexer.Token, i int) string {
	k := i - 1
	for k > 0 && (tokens[k].Type == lexer.TokenIdentifier && tokens[k-1].Type == lexer.TokenUnknown && strings.HasSuffix(tokens[k-1].Text, ".") ||
		tokens[k].Type == lexer.TokenUnknown && strings.HasPrefix(tokens[k].Text, ".") ||
		((tokens[k].Type == lexer.TokenNumber && !strings.ContainsAny(tokens[k].Text, ".eE")) ||
			(tokens[k].Type == lexer.TokenIdentifier && (tokens[k-1].Type == lexer.TokenUnknown || tokens[k-1].Type == lexer.TokenNumber))) &&
			(tokens[k-1].Type == lexer.TokenUnknown && strings.HasPrefix(tokens[k-1].Text, ".") ||
				tokens[k-1].Type == lexer.TokenNumber && !strings.ContainsAny(tokens[k-1].Text, ".eE")) &&
			tokens[k-1].Offset+tokens[k-1].RuneLen() == tokens[k].Offset) {
		k--
	}
	if k < 0 || tokens[k].Type != lexer.TokenIdentifier {
		return ""
	}
	name, end := dottedNameFrom(tokens, k)
	if i >= end {
		return ""
	}
	return name
}

// joinDeclaredDottedNames returns tokens with each use of a dotted name
// that tokens declare (:DECLARE, :PARAMETERS, :PUBLIC, a code block's
// parameters) written as one identifier; nil when there is none.
func joinDeclaredDottedNames(tokens []lexer.Token) []lexer.Token {
	if !slices.ContainsFunc(tokens, func(t lexer.Token) bool { return t.Type == lexer.TokenUnknown && strings.HasPrefix(t.Text, ".") }) {
		return nil
	}
	return joinDottedNamesWith(tokens, declaredNamesOf(tokens))
}

func joinDottedNamesWith(tokens []lexer.Token, declared map[string]bool) []lexer.Token {
	if len(declared) == 0 || !slices.ContainsFunc(tokens, func(t lexer.Token) bool { return t.Type == lexer.TokenUnknown && strings.HasPrefix(t.Text, ".") }) {
		return nil
	}
	var out []lexer.Token
	for i := 0; i < len(tokens); i++ {
		t := tokens[i]
		if t.Type == lexer.TokenIdentifier {
			if raw, rawEnd := dottedNameFromOpt(tokens, i, false); raw != "" && declared[raw] {
				var text strings.Builder
				for _, part := range tokens[i:rawEnd] {
					text.WriteString(part.Text)
				}
				if strings.EqualFold(text.String(), raw) {
					if out == nil {
						out = append(make([]lexer.Token, 0, len(tokens)), tokens[:i]...)
					}
					t.Text = text.String()
					out = append(out, t)
					i = rawEnd - 1
					continue
				}
			}
			if name, end := dottedNameFrom(tokens, i); name != "" && declared[name] {
				var text strings.Builder
				for _, part := range tokens[i:end] {
					text.WriteString(part.Text)
				}
				// The whole of each token is the name's.
				if strings.EqualFold(text.String(), name) {
					if out == nil {
						out = append(make([]lexer.Token, 0, len(tokens)), tokens[:i]...)
					}
					t.Text = text.String()
					out = append(out, t)
					i = end - 1
					continue
				}
			}
		}
		if out != nil {
			out = append(out, t)
		}
	}
	return out
}

// declaredNamesOf is the declared half of namesBoundIn.
func declaredNamesOf(tokens []lexer.Token) map[string]bool {
	declared, _ := namesBoundIn(tokens)
	return declared
}

// namesBoundIn lists, lower-cased, the host-code names tokens declare
// (:DECLARE, :PARAMETERS, :PUBLIC) and those they assign (`name :=`), a name
// with dots in it whole (`x.y`). :BEGININLINECODE bodies are excluded (D23),
// and code-block parameters are scoped per block in checkCodeBlockBodies so
// they never leak into host code or sibling blocks.
func namesBoundIn(tokens []lexer.Token) (declared, assigned map[string]bool) {
	declared, assigned = map[string]bool{}, map[string]bool{}
	inInlineBody := InlineBodyAt(tokens)
	declaring := false
	inDefaultExpr := false
	defaultDepth := 0
	for i := 0; i < len(tokens); i++ {
		t := tokens[i]
		if inInlineBody(tokenToRange(t).Start) {
			continue
		}
		switch {
		case t.Type == lexer.TokenKeyword:
			switch strings.ToUpper(t.Text) {
			case ":DECLARE", ":PARAMETERS", ":PUBLIC":
				declaring = true
				inDefaultExpr = false
				defaultDepth = 0
			}
		case t.Text == ";":
			declaring = false
			inDefaultExpr = false
			defaultDepth = 0
		case declaring && !inDefaultExpr && t.Text == ":=":
			inDefaultExpr = true
			defaultDepth = 0
		case declaring && inDefaultExpr:
			switch t.Text {
			case "(", "[", "{":
				defaultDepth++
			case ")", "]", "}":
				if defaultDepth > 0 {
					defaultDepth--
				}
			case ",":
				if defaultDepth == 0 {
					inDefaultExpr = false
				}
			}
		case t.Type == lexer.TokenIdentifier:
			name, end := dottedNameFromOpt(tokens, i, !declaring)
			if name == "" {
				name = strings.ToLower(t.Text)
			}
			next := nextSignificantTokenIndex(tokens, end)
			switch {
			case declaring:
				declared[name] = true
			case !isMemberName(tokens, i) && next >= 0 && tokens[next].Text == ":=":
				assigned[name] = true
			}
			i = end - 1
		}
	}
	return declared, assigned
}
