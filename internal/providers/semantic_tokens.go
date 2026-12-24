package providers

// Semantic tokens: the names a TextMate grammar cannot tell apart, classified
// from what the parser and the undeclared-variable check already know.
// Normative behavior: catalog/features/semantic_tokens.md.

import (
	"sort"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// Semantic token types, as indices into SemanticTokenTypes.
const (
	SemanticFunction = iota
	SemanticMethod
	SemanticParameter
	SemanticVariable
	SemanticProperty
	SemanticClass
	SemanticLabel
)

// SemanticTokenTypes names the token types, in the legend's order. `label`
// is the newest of them (LSP 3.18) and sits last, so the earlier indices
// are the ones every released legend had.
var SemanticTokenTypes = []string{"function", "method", "parameter", "variable", "property", "class", "label"}

// Semantic token modifiers, as bits; bit n is SemanticTokenModifiers[n].
const (
	SemanticDeclaration = 1 << iota
	SemanticDefaultLibrary
	SemanticReadonly
	SemanticPublic
	SemanticUnknown
)

// SemanticTokenModifiers names the modifiers, in the legend's order. `public`
// and `unknown` are this server's own (D20); the others are standard LSP.
var SemanticTokenModifiers = []string{"declaration", "defaultLibrary", "readonly", "public", "unknown"}

// SemanticToken is one classified name. Its range lies on one line.
type SemanticToken struct {
	Range     Range
	Type      int
	Modifiers int
}

// SemanticTokenOptions carries what the classification needs from outside
// the document, the way DiagnosticOptions does for the undeclared check.
type SemanticTokenOptions struct {
	IsDataSourceFile bool
	IsEndpointFile   bool
	GlobalVariables  []string
	// IncludeDeclaredVariables are the names resolved :INCLUDE targets
	// declare; IncludesResolved says every target was read.
	IncludeDeclaredVariables []string
	IncludesResolved         bool
	// Resolver resolves cross-file dispatch targets; nil resolves none.
	Resolver WorkspaceResolver
	// IncludedProcedure reports whether a script the document includes has
	// the procedure a one-part DoProc names; nil finds none.
	IncludedProcedure func(name string) bool
}

// GetSemanticTokens classifies the document's names, sorted by position.
// tokens and ast are the document's cached parse; ast may be nil.
func GetSemanticTokens(text string, tokens []lexer.Token, ast *parser.Node, opts SemanticTokenOptions) []SemanticToken {
	if opts.IsDataSourceFile {
		// An SQL body is not SSL; only a directive header above one is
		// (feature.diagnostics_pipeline A10). The header is a
		// position-preserving prefix, so ranges line up unchanged.
		header, body := SplitDataSourceHeader(text)
		if IsSQLModeDataSourceSplit(text, header, body) {
			if strings.TrimSpace(header) == "" {
				return nil
			}
			tokens, ast = lexer.NewLexer(header).Tokenize(), nil
		}
	}
	if len(tokens) == 0 {
		return nil
	}
	tokens, closers := blankStrandedClosers(tokens)
	if closers != nil {
		ast = nil
	}

	p := parser.NewParser(tokens)
	if ast == nil {
		ast = p.Parse()
	}
	procedures := p.ExtractProcedures(ast)
	stmts := parser.ExtractStatementExpressions(tokens)
	unparsed := unparsedTokens(tokens, stmts, closers)
	names := newSemanticNames(tokens, procedures, opts)
	unknown := unknownUses(tokens, p, unparsed, opts)
	roles := parser.IdentifierRoles(tokens)

	procedureType := SemanticFunction
	if IsClassFile(tokens) {
		procedureType = SemanticMethod
	}

	var out []SemanticToken
	add := func(token lexer.Token, tokenType, modifiers int) {
		out = append(out, SemanticToken{Range: tokenToRange(token), Type: tokenType, Modifiers: modifiers})
	}
	inline := InlineBodyAt(tokens)
	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier || unparsed[i] || inline(tokenToRange(token).Start) {
			continue
		}
		if unknown[i] {
			add(token, SemanticVariable, SemanticUnknown)
			continue
		}
		// The name a `:CLASS` or `:LABEL` statement declares. The parser
		// gives it no role, because it is no part of an expression.
		if tokenType, ok := statementNameType(tokens, i); ok {
			add(token, tokenType, SemanticDeclaration)
			continue
		}
		switch roles[i] {
		case parser.RoleProcedureName:
			r := tokenToRange(token)
			if written := parser.WrittenName(tokens, i); len(written) > len(token.Text) {
				r.End.Character = r.Start.Character + utf8.RuneCountInString(written)
			}
			out = append(out, SemanticToken{Range: r, Type: procedureType, Modifiers: SemanticDeclaration})
		case parser.RoleDeclaredName:
			if tokenType, modifiers, ok := names.classify(token); ok {
				add(token, tokenType, modifiers|SemanticDeclaration)
			}
		case parser.RoleVariable:
			if tokenType, modifiers, ok := names.classify(token); ok {
				add(token, tokenType, modifiers)
			}
		case parser.RoleCall:
			if IsDotGluedName(tokens, i) {
				continue
			}
			add(token, SemanticFunction, libraryModifier(constants.IsSSLFunction(token.Text)))
		case parser.RoleInstantiation:
			if IsDotGluedName(tokens, i) {
				continue
			}
			add(token, SemanticClass, libraryModifier(constants.IsSSLClass(token.Text)))
		case parser.RoleMember:
			memberType := SemanticProperty
			if next := nextSignificantTokenIndex(tokens, i+1); next >= 0 && tokens[next].Text == "(" {
				memberType = SemanticMethod
			}
			add(token, memberType, 0)
		}
	}

	for _, site := range resolvedDispatchSites(tokens, procedures, opts.Resolver, opts.IncludedProcedure, unparsed) {
		out = append(out, SemanticToken{Range: site.Range, Type: SemanticFunction})
	}

	sort.Slice(out, func(a, b int) bool {
		return positionBefore(out[a].Range.Start, out[b].Range.Start)
	})
	return out
}

// statementNameType classifies the identifier at i when it is the name a
// `:CLASS Name;` or `:LABEL Name;` statement declares: the first token
// after the keyword that opens the statement.
func statementNameType(tokens []lexer.Token, i int) (int, bool) {
	prev := previousSignificantTokenIndex(tokens, i-1)
	if prev < 0 || tokens[prev].Type != lexer.TokenKeyword {
		return 0, false
	}
	before := previousSignificantTokenIndex(tokens, prev-1)
	if before >= 0 && tokens[before].Text != ";" {
		return 0, false // the keyword does not open its statement
	}
	switch strings.ToUpper(tokens[prev].Text) {
	case ":CLASS":
		return SemanticClass, true
	case ":LABEL":
		return SemanticLabel, true
	}
	return 0, false
}

func libraryModifier(inLibrary bool) int {
	if inLibrary {
		return SemanticDefaultLibrary
	}
	return 0
}

// unparsedTokens marks the tokens of the statements whose words are not
// code: those diag.undeclared_variable defers to the comment-termination
// check and those that fail to parse on their first line.
func unparsedTokens(tokens []lexer.Token, stmts []parser.StatementExprs, closers []strandedCloser) []bool {
	marked := make([]bool, len(tokens))
	_, stranded := checkCommentTermination(tokens, stmts, closers)
	for _, sp := range append(stranded, unparsedLineSpans(tokens, stmts)...) {
		if sp.start < 0 || sp.end >= len(tokens) {
			continue
		}
		for i := sp.start; i <= sp.end; i++ {
			marked[i] = true
		}
	}
	return marked
}

// unknownUses marks the uses of the names diag.undeclared_variable reports,
// under the same gates: never in a data source, nor in a file with an
// :INCLUDE that was not read. The check reports a name at its first
// undeclared use, and a finding in unparsed text is dropped, so such a name
// is not reported and is not unknown anywhere.
func unknownUses(tokens []lexer.Token, p *parser.Parser, unparsed []bool, opts SemanticTokenOptions) map[int]bool {
	if opts.IsDataSourceFile || (!opts.IncludesResolved && len(ExtractIncludeTargets(tokens)) > 0) {
		return nil
	}
	unknown := make(map[int]bool)
	reported := make(map[string]bool)
	for _, i := range undeclaredUses(tokens, p, opts.GlobalVariables, opts.IncludeDeclaredVariables, opts.IsEndpointFile) {
		name := strings.ToUpper(tokens[i].Text)
		if _, seen := reported[name]; !seen {
			reported[name] = !unparsed[i]
		}
		if reported[name] {
			unknown[i] = true
		}
	}
	return unknown
}

// resolvedDispatchSites returns the DoProc and ExecFunction targets that
// resolve, the way go to definition resolves them: a one-part DoProc target
// names a procedure of this file or, by included, of a script it includes;
// any dotted one goes through the workspace.
// Targets inside unparsed statements or stranded comment tails are excluded
// (feature.semantic_tokens A10).
func resolvedDispatchSites(tokens []lexer.Token, procedures []parser.ProcedureInfo, resolver WorkspaceResolver, included func(string) bool, unparsed []bool) []CallSite {
	var unparsedSpans []Range
	for i, skip := range unparsed {
		if skip && i < len(tokens) {
			unparsedSpans = append(unparsedSpans, tokenToRange(tokens[i]))
		}
	}
	inUnparsed := func(pos Position) bool {
		for _, r := range unparsedSpans {
			if rangeContainsPosition(r, pos) {
				return true
			}
		}
		return false
	}

	inline := InlineBodyAt(tokens)
	localProcs := make(map[string]bool, len(procedures))
	for _, proc := range procedures {
		if !inline(ProcedureNameRange(tokens, proc).Start) {
			localProcs[strings.ToLower(proc.Name)] = true
		}
	}

	var out []CallSite
	verdicts := make(map[string]bool)
	for _, site := range ExtractCallSites(tokens) {
		if site.Kind != CallDispatch || inUnparsed(site.Range.Start) {
			continue
		}
		key := strings.ToLower(site.Raw)
		if !site.IsDoProc {
			key = "\x00" + key
		}
		resolves, known := verdicts[key]
		if !known {
			if strings.Contains(site.Raw, ".") {
				resolves = resolver != nil && len(resolver.ResolveDispatch(site.Raw)) > 0
				if !resolves && site.IsDoProc {
					resolves = localProcs[strings.ToLower(site.Raw)]
				}
			} else {
				resolves = site.IsDoProc && (localProcs[strings.ToLower(site.Raw)] || included != nil && included(site.Raw))
			}
			verdicts[key] = resolves
		}
		if resolves {
			out = append(out, site)
		}
	}
	return out
}

// procSpan locates one procedure's token span (1-based line/column) so two
// procedures sharing a single line keep distinct scopes.
type procSpan struct {
	proc      *parser.ProcedureInfo
	startLine int
	startCol  int
	endLine   int
	endCol    int
}

// procedureKeywordToken returns the exact :PROCEDURE keyword token stored on
// proc.Node, when available, so same-line procedures (including ones shadowed
// by an earlier :BEGININLINECODE block on the same line) match by column.
func procedureKeywordToken(proc parser.ProcedureInfo) (lexer.Token, bool) {
	if proc.Node == nil {
		return lexer.Token{}, false
	}
	for _, t := range proc.Node.Tokens {
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment {
			return t, true
		}
	}
	return lexer.Token{}, false
}

func buildProcSpans(tokens []lexer.Token, procedures []parser.ProcedureInfo) []procSpan {
	if len(procedures) == 0 || len(tokens) == 0 {
		return nil
	}
	inline := InlineBodyAt(tokens)
	spans := make([]procSpan, 0, len(procedures))
	cur := -1
	nextIdx := 0
	sawInlineProc := false
	for i, tok := range tokens {
		if tok.Type != lexer.TokenKeyword {
			continue
		}
		inInline := inline(tokenToRange(tok).Start)
		switch strings.ToUpper(strings.TrimPrefix(tok.Text, ":")) {
		case "PROCEDURE":
			if inInline {
				sawInlineProc = true
				for nextIdx < len(procedures) && procedures[nextIdx].StartLine < tok.Line {
					nextIdx++
				}
				if nextIdx < len(procedures) && procedures[nextIdx].StartLine == tok.Line {
					if kw, ok := procedureKeywordToken(procedures[nextIdx]); ok {
						if kw.Line == tok.Line && kw.Column == tok.Column {
							nextIdx++
						}
					} else if name := nextSignificantToken(tokens, i+1); name >= 0 && strings.EqualFold(parser.WrittenName(tokens, name), procedures[nextIdx].Name) {
						nextIdx++
					}
				}
				continue
			}
			for nextIdx < len(procedures) {
				p := procedures[nextIdx]
				if p.StartLine < tok.Line {
					nextIdx++
					continue
				}
				if kw, ok := procedureKeywordToken(p); ok && (kw.Line < tok.Line || (kw.Line == tok.Line && kw.Column < tok.Column)) {
					nextIdx++
					continue
				}
				break
			}
			if nextIdx < len(procedures) && tok.Line == procedures[nextIdx].StartLine {
				if name := nextSignificantToken(tokens, i+1); name >= 0 && strings.EqualFold(parser.WrittenName(tokens, name), procedures[nextIdx].Name) {
					if cur >= 0 {
						spans[cur].endLine = tok.Line
						spans[cur].endCol = tok.Column
					}
					spans = append(spans, procSpan{
						proc:      &procedures[nextIdx],
						startLine: tok.Line,
						startCol:  tok.Column,
						endLine:   procedures[nextIdx].EndLine,
						endCol:    1<<30 - 1,
					})
					cur = len(spans) - 1
					nextIdx++
				}
			}
		case "ENDPROC":
			if inInline {
				continue
			}
			if cur >= 0 {
				endTok := tok
				if semi := nextSignificantToken(tokens, i+1); semi >= 0 && tokens[semi].Type == lexer.TokenPunctuation && tokens[semi].Text == ";" {
					endTok = tokens[semi]
				}
				spans[cur].endLine = endTok.Line
				spans[cur].endCol = endTok.Column + endTok.RuneLen()
				cur = -1
			}
		}
	}
	if len(spans) == 0 && !sawInlineProc {
		return nil
	}
	return spans
}

func procSpanContains(s procSpan, line, col int) bool {
	afterStart := line > s.startLine || (line == s.startLine && col >= s.startCol)
	beforeEnd := line < s.endLine || (line == s.endLine && col <= s.endCol)
	return afterStart && beforeEnd
}

func findProcSpan(spans []procSpan, line, col int) *procSpan {
	if len(spans) == 0 {
		return nil
	}
	idx := sort.Search(len(spans), func(i int) bool {
		return spans[i].startLine > line || (spans[i].startLine == line && spans[i].startCol > col)
	})
	if idx >= 2 && procSpanContains(spans[idx-2], line, col) {
		return &spans[idx-2]
	}
	if idx >= 1 && procSpanContains(spans[idx-1], line, col) {
		return &spans[idx-1]
	}
	return nil
}

func findProcAtPos(spans []procSpan, procedures []parser.ProcedureInfo, line, col int) *parser.ProcedureInfo {
	if spans != nil {
		if sp := findProcSpan(spans, line, col); sp != nil {
			return sp.proc
		}
		return nil
	}
	return parser.FindProcedureAtLine(procedures, line)
}

func procKey(spans []procSpan, p *parser.ProcedureInfo) int {
	for i := range spans {
		if spans[i].proc == p {
			return i + 1
		}
	}
	return p.StartLine
}

// semanticScope is a declaration's place: a procedure, or nil for the top
// level of the file.
type semanticScope struct {
	procedure *parser.ProcedureInfo
	name      string
}

// semanticNames answers what a bare name is at a position.
type semanticNames struct {
	procedures []parser.ProcedureInfo
	procSpans  []procSpan
	// declared holds each :DECLARE and :PARAMETERS by its scope, the first
	// declaration winning.
	declared map[semanticScope]parser.VariableScope
	// public holds the :PUBLIC names and the configured globals.
	public map[string]bool
	// anywhere holds the names declared in any scope of the file or by an
	// included script: SSL's caller-scope lookup lets a procedure read
	// what its caller declares (diag.undeclared_variable).
	anywhere map[string]bool
	// isDataSource: a data source's undeclared names are directive values
	// or SQL, not variables.
	isDataSource bool
}

func (n *semanticNames) procAt(line, col int) *parser.ProcedureInfo {
	return findProcAtPos(n.procSpans, n.procedures, line, col)
}

func newSemanticNames(tokens []lexer.Token, procedures []parser.ProcedureInfo, opts SemanticTokenOptions) *semanticNames {
	names := &semanticNames{
		procedures:   procedures,
		procSpans:    buildProcSpans(tokens, procedures),
		declared:     make(map[semanticScope]parser.VariableScope),
		public:       make(map[string]bool),
		anywhere:     make(map[string]bool),
		isDataSource: opts.IsDataSourceFile,
	}
	inline := InlineBodyAt(tokens)
	for _, decl := range parser.CollectDeclarations(tokens) {
		for _, v := range decl.Names {
			if inline(Position{Line: v.Line - 1, Character: v.Column - 1}) {
				continue
			}
			name := strings.ToUpper(v.Name)
			names.anywhere[name] = true
			if decl.Scope == parser.ScopePublic {
				names.public[name] = true
				continue
			}
			scope := semanticScope{names.procAt(v.Line, v.Column), name}
			if _, taken := names.declared[scope]; !taken {
				names.declared[scope] = decl.Scope
			}
		}
	}
	for _, g := range opts.GlobalVariables {
		names.public[strings.ToUpper(g)] = true
	}
	for _, v := range opts.IncludeDeclaredVariables {
		names.anywhere[strings.ToUpper(v)] = true
	}
	return names
}

// classify resolves a bare name the way go to definition does, a procedure's
// own declaration over a file-wide one (feature.definition A4). ok is false
// for a name that gets no token.
func (n *semanticNames) classify(token lexer.Token) (tokenType, modifiers int, ok bool) {
	name := strings.ToUpper(token.Text)
	proc := n.procAt(token.Line, token.Column)

	if scope, found := n.declared[semanticScope{proc, name}]; found {
		return declaredType(scope), 0, true
	}
	if n.public[name] {
		return SemanticVariable, SemanticPublic, true
	}
	if scope, found := n.declared[semanticScope{nil, name}]; found {
		return declaredType(scope), 0, true
	}
	if n.anywhere[name] {
		return SemanticVariable, 0, true
	}

	switch {
	case constants.IsPredefinedGlobal(name), constants.IsStatusKeyword(name):
		return SemanticVariable, SemanticDefaultLibrary | SemanticReadonly, true
	case name == "ME", name == "BASE":
		return SemanticVariable, SemanticDefaultLibrary, true
	case n.isDataSource, semanticBuiltins[name]:
		return 0, 0, false
	}
	// Assigned without a declaration, which declares it from there on, or
	// in a file whose :INCLUDE could not be read.
	return SemanticVariable, 0, true
}

func declaredType(scope parser.VariableScope) int {
	if scope == parser.ScopeParameter {
		return SemanticParameter
	}
	return SemanticVariable
}

// semanticBuiltins are the names the grammar colours: a literal, a logical
// operator's text, and a function or class named without its call.
var semanticBuiltins = func() map[string]bool {
	set := buildBuiltinSet()
	set["AND"], set["OR"], set["NOT"] = true, true, true
	return set
}()
