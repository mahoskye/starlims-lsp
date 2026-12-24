package providers

import (
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

type codeBlockEntry struct {
	body   []lexer.Token
	params map[string]bool // lower-cased parameter names of this block and enclosing blocks
}

func codeBlockHeaderParams(block *CodeBlockPosition) map[string]bool {
	var params map[string]bool
	header := block.Tokens[:block.header]
	for i := 0; i < len(header); i++ {
		if header[i].Type != lexer.TokenIdentifier {
			continue
		}
		name, end := dottedNameFromOpt(header, i, false)
		if name == "" {
			name = strings.ToLower(header[i].Text)
		}
		if params == nil {
			params = map[string]bool{}
		}
		params[name] = true
		i = end - 1
	}
	return params
}

func mergeNameMaps(a, b map[string]bool) map[string]bool {
	if len(b) == 0 {
		return a
	}
	if len(a) == 0 {
		return b
	}
	out := make(map[string]bool, len(a)+len(b))
	for k := range a {
		out[k] = true
	}
	for k := range b {
		out[k] = true
	}
	return out
}

// codeBlockBodies returns the body of every code block in tokens and of
// the blocks inside those, each as its own token run with line and column
// counted in the document. A run ends with the block's closing `}`, which
// is what ends the value (parser.ExtractValueExpressions). A block inside
// a body stays the single token the lexer made of it there, and has a run
// of its own. A block that never closes holds the rest of the file and
// is not judged; checkUnclosedCodeBlocks reports it.
func codeBlockBodies(tokens []lexer.Token) [][]lexer.Token {
	entries := codeBlockBodiesDepth(tokens, 0)
	out := make([][]lexer.Token, len(entries))
	for i, e := range entries {
		out[i] = e.body
	}
	return out
}

func codeBlockBodiesDepth(tokens []lexer.Token, depth int) []codeBlockEntry {
	if depth >= maxNestedCodeBlockDepth {
		return nil
	}
	var out []codeBlockEntry
	for _, tok := range tokens {
		if tok.Type != lexer.TokenCodeBlock {
			continue
		}
		block := readCodeBlock(tok)
		if block == nil || tok.Unterminated || !strings.HasSuffix(tok.Text, "}") {
			continue
		}
		body := block.body()
		inside := strings.TrimSuffix(tok.Text, "}")
		line, column := positionAfter(tok.Line, tok.Column, inside)
		closing := lexer.Token{Type: lexer.TokenPunctuation, Text: "}", Line: line, Column: column}
		if len(body) > 0 {
			closing.Offset = body[len(body)-1].Offset + body[len(body)-1].RuneLen()
		}
		body = append(body[:len(body):len(body)], closing)
		params := codeBlockHeaderParams(block)
		out = append(out, codeBlockEntry{body: body, params: params})
		before := len(out)
		out = append(out, codeBlockBodiesDepth(body, depth+1)...)
		for k := before; k < len(out); k++ {
			out[k].params = mergeNameMaps(params, out[k].params)
		}
	}
	return out
}

// checkCodeBlockBodies runs the rules that judge an expression on the body
// of every code block (feature.diagnostics_pipeline A39). The lexer keeps
// a block as one token, so every rule that reads tokens or statement
// trees saw nothing of it: `{|n| n > 1 and n < 5}` got no report where
// the same text in a statement is an error.
//
// The rules here are the ones whose finding is about an expression and
// nothing around it. Rules about statements, declarations and structure
// have nothing to judge in a block, and nested_iif leaves a block alone
// by its own description. The two rules whose advice is to write a
// statement of its own (one_assignment_per_statement,
// increment_as_statement) are not run either: a block holds one
// expression and has no statement to move anything to.
func checkCodeBlockBodies(tokens []lexer.Token, procedures []parser.ProcedureInfo, opts DiagnosticOptions) []Diagnostic {
	var diagnostics []Diagnostic
	entries := codeBlockBodiesDepth(tokens, 0)
	if len(entries) == 0 {
		return nil
	}
	class := classReferenceContextOf(tokens)
	procIndex := indexProcsByName(procedures)
	fileDotted := declaredNamesOf(tokens)
	fileBound := boundNamesMap(tokens)
	for _, entry := range entries {
		body := entry.body
		dotted := mergeNameMaps(fileDotted, entry.params)
		bound := mergeNameMaps(fileBound, entry.params)
		if joined := joinDottedNamesWith(body, dotted); joined != nil {
			body = joined
		}
		stmts := parser.ExtractValueExpressions(body)
		calls := parser.CollectCallsIn(stmts)

		// What the lexer could not read and the delimiters, on the body
		// without the `}` that closes the block: that one has its opener
		// outside.
		inner := body[:len(body)-1]
		diagnostics = append(diagnostics, checkTokenErrors(inner)...)
		diagnostics = append(diagnostics, checkUnterminatedStrings(inner)...)
		diagnostics = append(diagnostics, checkUnmatchedDelimiters(inner)...)
		diagnostics = append(diagnostics, checkCodeBlockBodyGrammar(body, stmts)...)
		// A word after a colon that is no keyword is named as one in a
		// statement (`"abc":Nope()`), and so here. The other findings
		// of the keyword rule are about statements.
		for _, d := range checkKeywordForms(inner) {
			if d.Code == CodeUnknownKeyword {
				diagnostics = append(diagnostics, d)
			}
		}
		diagnostics = append(diagnostics, checkInvalidNativeMember(body, stmts)...)
		diagnostics = append(diagnostics, checkBareLogicalOperators(body)...)
		diagnostics = append(diagnostics, checkInvalidOperatorSequences(body)...)
		diagnostics = append(diagnostics, checkNotPreferredOperators(body)...)
		diagnostics = append(diagnostics, checkNilInOperations(body, stmts)...)
		diagnostics = append(diagnostics, checkMixedTypePlus(body, stmts)...)
		diagnostics = append(diagnostics, checkOperatorOperandTypes(body, stmts)...)
		diagnostics = append(diagnostics, checkEqualsEmptyString(body, stmts)...)
		trailingRuns := trailingSkipCommaRuns(body, calls)
		diagnostics = append(diagnostics, checkTrailingSkipCommas(body, trailingRuns)...)
		diagnostics = append(diagnostics, checkSpacedSkipCommas(body, trailingRuns)...)
		diagnostics = append(diagnostics, checkFormatArgNotArray(body, calls)...)
		diagnostics = append(diagnostics, checkDoProcArgsNotArrayLiteral(body, calls)...)
		diagnostics = append(diagnostics, checkSQLValuesMisplaced(body, calls)...)
		diagnostics = append(diagnostics, checkIIfGuardIneffective(body, calls)...)
		diagnostics = append(diagnostics, checkBuiltinExcessArguments(body, calls)...)
		diagnostics = append(diagnostics, checkNilMethodCalls(body)...)
		diagnostics = append(diagnostics, checkDotPropertyAccessWithBound(body, dotted, bound)...)
		diagnostics = append(diagnostics, checkGluedLogicalOperators(body)...)
		diagnostics = append(diagnostics, checkClassInstantiationSyntax(body)...)
		diagnostics = append(diagnostics, checkCreateUdObjectBuiltinClassMisuse(body)...)
		diagnostics = append(diagnostics, checkNamedSQLParamsWithWrongFunction(body)...)
		diagnostics = append(diagnostics, checkRunSQLNonDML(body, calls)...)
		diagnostics = append(diagnostics, checkDirectProcedureCalls(body, procIndex)...)
		diagnostics = append(diagnostics, checkMissingQuotesInExecFunctionWithBound(body, bound)...)
		diagnostics = append(diagnostics, checkNegatedComparison(body, stmts)...)
		diagnostics = append(diagnostics, checkArrayIndexWholeNumber(body, stmts)...)
		diagnostics = append(diagnostics, checkMixedLogical(body, stmts)...)
		diagnostics = append(diagnostics, checkStringMinus(body, stmts, opts.CheckHungarianTypes)...)
		diagnostics = append(diagnostics, checkScientificNotation(body)...)
		diagnostics = append(diagnostics, checkInvalidLimsTypeExComparison(body)...)
		diagnostics = append(diagnostics, checkSQLConcatenationInjection(body, calls)...)
		diagnostics = append(diagnostics, checkComplexSQLPlaceholders(body)...)
		diagnostics = append(diagnostics, checkUDObjectArrayInClause(body)...)
		sqlPieces := sqlCallFirstArgPieces(body)
		diagnostics = append(diagnostics, checkSQLAdvisories(body, sqlPieces, opts)...)
		diagnostics = append(diagnostics, checkUnicodeLiteralPrefix(body, sqlPieces)...)
		diagnostics = append(diagnostics, checkCollateJustification(body, sqlPieces)...)
		diagnostics = append(diagnostics, checkEmptyOptionalParamArrays(body)...)
		diagnostics = append(diagnostics, checkLiteralTypeSafety(body)...)
		diagnostics = append(diagnostics, checkBranchLiteralTarget(body, calls)...)
		diagnostics = append(diagnostics, checkNonLogicalCondition(body, stmts)...)
		diagnostics = append(diagnostics, checkClassReferenceFormsIn(body, class)...)
		diagnostics = append(diagnostics, checkCodeBlockStructure(body)...)
	}
	return diagnostics
}

// checkCodeBlockBodyGrammar reports the token that keeps the body of a
// code block from being one expression (diag.unexpected_token): a second
// expression after a comma, a word where an operator was due, or the
// closing `}` where the expression is cut short. What ends the value is
// the `}`, so that is what the message names where a statement's would
// name the `;`. A token another rule reports is left to that rule, as in
// a statement.
func checkCodeBlockBodyGrammar(body []lexer.Token, stmts []parser.StatementExprs) []Diagnostic {
	var diagnostics []Diagnostic
	for i := range stmts {
		se := &stmts[i]
		idx := se.Unexpected
		if idx < 0 || idx >= len(body) {
			continue
		}
		// The closing `}` is a token of this rule's here: it is not a
		// closer with no opener, which is what the delimiter rules own.
		if idx != se.End && deferredToOtherRule(body, se, idx) {
			continue
		}
		// An opener never closed in the body is unclosed_delimiter's, and
		// a string with no end is unterminated_string's: the `}` the
		// parser stopped on is a symptom of either.
		if idx == se.End && (unclosedOpenerIn(body, se.Start, se.End-1) || endsInOpenString(body[:se.End])) {
			continue
		}
		expected := se.Expected
		if expected == "" {
			expected = expectedAt(body, se, idx)
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(body[idx]),
			Message:  "Unexpected " + describeToken(body[idx]) + " - expected " + strings.ReplaceAll(expected, "';'", "'}'"),
			Code:     CodeUnexpectedToken,
		})
	}
	return diagnostics
}

// endsInOpenString reports whether the last token of tokens that is not
// white space is a string with no closing quote.
func endsInOpenString(tokens []lexer.Token) bool {
	for i := len(tokens) - 1; i >= 0; i-- {
		if tokens[i].Type == lexer.TokenWhitespace {
			continue
		}
		return tokens[i].Type == lexer.TokenString && tokens[i].Unterminated
	}
	return false
}

// checkUnclosedCodeBlocks reports a code block whose braces never balance
// (diag.unclosed_delimiter). The lexer reads such a block to the end of
// the file, so everything after its `{` is inside one token and no other
// rule sees it: `fn := {|q| q + 1;` and the whole rest of the script got
// no report. The range is the `{`, as for any other opener.
func checkUnclosedCodeBlocks(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	for _, tok := range tokens {
		if tok.Type != lexer.TokenCodeBlock || !tok.Unterminated {
			continue
		}
		start := Position{Line: tok.Line - 1, Character: tok.Column - 1}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    Range{Start: start, End: Position{Line: start.Line, Character: start.Character + 1}},
			Message:  "Unclosed '{' - the code block has no closing '}', so the rest of the file is read as its body",
			Code:     CodeUnclosedDelimiter,
		})
	}
	return diagnostics
}

// endsInOpenCodeBlock reports whether the file ends inside a code block
// that never closes. Such a block is the last token before the end.
func endsInOpenCodeBlock(tokens []lexer.Token) bool {
	for i := len(tokens) - 1; i >= 0; i-- {
		if tokens[i].Type == lexer.TokenEOF || tokens[i].Type == lexer.TokenWhitespace {
			continue
		}
		return tokens[i].Type == lexer.TokenCodeBlock && tokens[i].Unterminated
	}
	return false
}
