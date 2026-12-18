package providers

import (
	"fmt"
	"sort"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// CodeActionKind constants matching LSP 3.16 CodeActionKind values.
const (
	CodeActionKindQuickFix     = "quickfix"
	CodeActionKindSourceFixAll = "source.fixAll"
)

// CodeAction is a provider-level code action with provider-coordinate (0-based
// line, 0-based rune column) text edits against the current document.
type CodeAction struct {
	Title       string
	Kind        string
	Diagnostics []Diagnostic
	IsPreferred bool
	Edits       []TextEdit
}

// CodeActionContext carries request filtering options into GetCodeActions.
type CodeActionContext struct {
	// Only filters returned kinds when non-empty (exact match or hierarchical
	// prefix, e.g. "source" matches "source.fixAll").
	Only []string
}

// GetCodeActions computes quick fixes and source.fixAll actions for a document
// using the server's own lexer tokens, syntax tree, procedures, and active
// diagnostics. Plain SQL data sources emit no SSL actions (feature.code_actions A8).
func GetCodeActions(
	text string,
	tokens []lexer.Token,
	ast *parser.Node,
	procedures []parser.ProcedureInfo,
	diagnostics []Diagnostic,
	reqRange Range,
	ctx CodeActionContext,
	isDataSource bool,
) []CodeAction {
	sqlBodyStartLine := -1
	inHybridSQLMode := false
	effectiveText := text
	if isDataSource {
		header, body := SplitDataSourceHeader(text)
		if IsSQLModeDataSourceSplit(text, header, body) {
			if strings.TrimSpace(header) == "" {
				return nil
			}
			inHybridSQLMode = true
			if strings.HasSuffix(header, "\n") {
				sqlBodyStartLine = strings.Count(header, "\n")
			}
			// Re-lex/parse the masked header so tokens align 1:1 with
			// GetDiagnostics even when a leading SQL `/* ... */` banner exists.
			effectiveText = header
			tokens = lexer.NewLexer(header).Tokenize()
			p := parser.NewParser(tokens)
			ast = p.Parse()
			procedures = p.ExtractProcedures(ast)
		}
	}
	if len(diagnostics) == 0 {
		return nil
	}
	if tokens == nil {
		tokens = lexer.NewLexer(effectiveText).Tokenize()
	}
	// A data source can be SQL and still read as SSL, when comments hide the
	// end of its header. SSL edits would rewrite the query (`t.a` to `t:a`).
	if isDataSource && !inHybridSQLMode && hasBareSQLStatement(tokens) {
		return nil
	}
	if ast == nil || procedures == nil {
		p := parser.NewParser(tokens)
		if ast == nil {
			ast = p.Parse()
		}
		if procedures == nil {
			procedures = p.ExtractProcedures(ast)
		}
	}

	wantQuickFix := codeActionKindAllowed(CodeActionKindQuickFix, ctx.Only)
	wantFixAll := codeActionKindAllowed(CodeActionKindSourceFixAll, ctx.Only)
	if !wantQuickFix && !wantFixAll {
		return nil
	}

	docEOL := "\n"
	if strings.Contains(text, "\r\n") {
		docEOL = "\r\n"
	}
	lines := strings.Split(text, "\n")
	lineStarts := computeLineRuneStarts(lines)
	inClassFile := hasClassDeclaration(tokens)
	procByLower := make(map[string]parser.ProcedureInfo, len(procedures))
	for _, p := range procedures {
		procByLower[strings.ToLower(p.Name)] = p
	}
	var tree []*SyntaxNode
	getTree := func() []*SyntaxNode {
		if tree == nil {
			tree = BuildSyntaxTree(effectiveText, tokens, ast)
		}
		return tree
	}

	// Sort a shallow copy of diagnostics in deterministic source order so quick
	// fixes appear top-to-bottom and source.fixAll's earliest-edit-wins overlap
	// rule does not depend on diagnostic rule emission order.
	sortedDiags := make([]Diagnostic, len(diagnostics))
	copy(sortedDiags, diagnostics)
	sort.SliceStable(sortedDiags, func(i, j int) bool {
		if c := comparePositions(sortedDiags[i].Range.Start, sortedDiags[j].Range.Start); c != 0 {
			return c < 0
		}
		if c := comparePositions(sortedDiags[i].Range.End, sortedDiags[j].Range.End); c != 0 {
			return c < 0
		}
		return sortedDiags[i].Code < sortedDiags[j].Code
	})

	blocks := codeBlockSpans(tokens)
	var actions []CodeAction
	type fixAllCandidate struct {
		diag  Diagnostic
		edits []TextEdit
	}
	var fixAllCandidates []fixAllCandidate

	for _, d := range sortedDiags {
		// In hybrid data sources, SQL-mode body lines carry no SSL tokens and
		// SSL @ssl-disable-next-line comments do not apply there.
		if sqlBodyStartLine >= 0 && d.Range.Start.Line >= sqlBodyStartLine {
			continue
		}
		// No fix edits the text of a code block: a block is one token, and
		// the fixes are written for the tokens of a statement
		// (feature.code_actions A15). The finding keeps its suppression.
		var fix CodeAction
		ok := false
		if !blocks.holds(d.Range.Start) {
			fix, ok = buildDiagnosticFix(d, effectiveText, lines, docEOL, tokens, procedures, procByLower, inClassFile, getTree)
		}
		if ok && fix.IsPreferred && len(fix.Edits) > 0 {
			fixAllCandidates = append(fixAllCandidates, fixAllCandidate{diag: d, edits: fix.Edits})
		}

		if !wantQuickFix || !rangesOverlap(d.Range, reqRange) {
			continue
		}
		if ok {
			actions = append(actions, fix)
		}
		// SQL-mode .ds headers do not reliably round-trip inserted SSL suppression comments
		// through SplitDataSourceHeader (leading banners are masked; inline SSL comments stop header parsing).
		if !inHybridSQLMode {
			if sup, supOK := buildSuppressionAction(d, lines, docEOL, tokens); supOK {
				actions = append(actions, sup)
			}
		}
	}

	if wantFixAll && len(fixAllCandidates) > 0 {
		var combined []TextEdit
		var fixedDiags []Diagnostic
		type span struct{ start, end int }
		var used []span

		for _, cand := range fixAllCandidates {
			candSpans := make([]span, 0, len(cand.edits))
			conflict := false
			for _, ed := range cand.edits {
				s := posToRuneOffset(ed.Range.Start, lineStarts, lines)
				e := posToRuneOffset(ed.Range.End, lineStarts, lines)
				if e < s {
					conflict = true
					break
				}
				for _, u := range used {
					if spansOverlap(s, e, u.start, u.end) {
						conflict = true
						break
					}
				}
				if conflict {
					break
				}
				for _, prev := range candSpans {
					if spansOverlap(s, e, prev.start, prev.end) {
						conflict = true
						break
					}
				}
				if conflict {
					break
				}
				candSpans = append(candSpans, span{start: s, end: e})
			}
			if conflict {
				continue
			}
			used = append(used, candSpans...)
			combined = append(combined, cand.edits...)
			fixedDiags = append(fixedDiags, cand.diag)
		}

		if len(combined) > 0 {
			sort.SliceStable(combined, func(i, j int) bool {
				return comparePositions(combined[i].Range.Start, combined[j].Range.Start) < 0
			})
			actions = append(actions, CodeAction{
				Title:       fmt.Sprintf("Fix all auto-fixable SSL issues (%d)", len(fixedDiags)),
				Kind:        CodeActionKindSourceFixAll,
				Diagnostics: fixedDiags,
				IsPreferred: false,
				Edits:       combined,
			})
		}
	}

	return actions
}

// IsPlainSQLDataSource reports whether a data-source document has no SSL
// code (plain SQL body only), reusing the server's authoritative DS classifier.
func IsPlainSQLDataSource(text string) bool {
	header, body := SplitDataSourceHeader(text)
	return IsSQLModeDataSourceSplit(text, header, body) && strings.TrimSpace(header) == ""
}

func codeActionKindAllowed(kind string, only []string) bool {
	if len(only) == 0 {
		return true
	}
	for _, want := range only {
		want = strings.TrimSpace(want)
		if want == "" {
			continue
		}
		if kind == want || strings.HasPrefix(kind, want+".") {
			return true
		}
	}
	return false
}

func buildDiagnosticFix(
	d Diagnostic,
	text string,
	lines []string,
	docEOL string,
	tokens []lexer.Token,
	procedures []parser.ProcedureInfo,
	procByLower map[string]parser.ProcedureInfo,
	inClassFile bool,
	getTree func() []*SyntaxNode,
) (CodeAction, bool) {
	tokIdx := tokenIndexAtRange(tokens, d.Range)

	switch d.Code {
	case CodeKeywordUppercase:
		if tokIdx < 0 {
			return CodeAction{}, false
		}
		upper := strings.ToUpper(tokens[tokIdx].Text)
		if upper == tokens[tokIdx].Text {
			return CodeAction{}, false
		}
		return CodeAction{
			Title:       fmt.Sprintf("Change keyword to '%s'", upper),
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits:       []TextEdit{{Range: d.Range, NewText: upper}},
		}, true

	case CodeEndForInvalid:
		return CodeAction{
			Title:       "Replace ':ENDFOR' with ':NEXT'",
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits:       []TextEdit{{Range: d.Range, NewText: ":NEXT"}},
		}, true

	case CodeBareLogicalOperator:
		if tokIdx < 0 {
			return CodeAction{}, false
		}
		var replacement string
		switch strings.ToUpper(tokens[tokIdx].Text) {
		case "AND":
			replacement = ".AND."
		case "OR":
			replacement = ".OR."
		case "NOT":
			replacement = ".NOT."
		default:
			return CodeAction{}, false
		}
		return CodeAction{
			Title:       fmt.Sprintf("Replace '%s' with '%s'", tokens[tokIdx].Text, replacement),
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits:       []TextEdit{{Range: d.Range, NewText: replacement}},
		}, true

	case CodeNotPreferredOperator:
		if tokIdx < 0 {
			return CodeAction{}, false
		}
		if tokens[tokIdx].Text != "<>" && tokens[tokIdx].Text != "#" {
			return CodeAction{}, false
		}
		return CodeAction{
			Title:       fmt.Sprintf("Replace '%s' with '!='", tokens[tokIdx].Text),
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits:       []TextEdit{{Range: d.Range, NewText: "!="}},
		}, true

	case CodeDotPropertyAccess:
		if tokIdx < 0 || !strings.HasPrefix(tokens[tokIdx].Text, ".") {
			return CodeAction{}, false
		}
		dotRange := Range{
			Start: d.Range.Start,
			End:   Position{Line: d.Range.Start.Line, Character: d.Range.Start.Character + 1},
		}
		return CodeAction{
			Title:       "Replace '.' with ':' for property access",
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits:       []TextEdit{{Range: dotRange, NewText: ":"}},
		}, true

	case CodeCStyleCommentCloser:
		if tokIdx < 0 || tokens[tokIdx].Type != lexer.TokenComment {
			return CodeAction{}, false
		}
		raw := tokens[tokIdx].Text
		if !strings.HasSuffix(raw, ";") {
			return CodeAction{}, false
		}
		beforeSemi := strings.TrimRight(raw[:len(raw)-1], " \t")
		if !strings.HasPrefix(beforeSemi, "/*") {
			return CodeAction{}, false
		}
		// Peel repeated trailing `*/` closers while always preserving the opening `/*`
		// (guards against `/*/;` where `*` belongs to the opener and handles `/* foo */*/;`).
		trimmed := beforeSemi
		for len(trimmed) >= 4 && strings.HasSuffix(trimmed, "*/") {
			trimmed = strings.TrimRight(trimmed[:len(trimmed)-2], " \t")
		}
		if trimmed == beforeSemi {
			return CodeAction{}, false
		}
		cleaned := trimmed + ";"
		return CodeAction{
			Title:       "Remove C-style '*/' comment closer",
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits:       []TextEdit{{Range: d.Range, NewText: cleaned}},
		}, true

	case CodeSpacedSkipCommas:
		if hasCommentInRange(tokens, d.Range) {
			return CodeAction{}, false
		}
		commaCount := countTokensInRange(tokens, d.Range, lexer.TokenPunctuation, ",")
		if commaCount < 2 {
			return CodeAction{}, false
		}
		compact := strings.Repeat(",", commaCount)
		return CodeAction{
			Title:       fmt.Sprintf("Tighten skip-commas to '%s'", compact),
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits:       []TextEdit{{Range: d.Range, NewText: compact}},
		}, true

	case CodeTrailingSkipCommas:
		delRange := d.Range
		// Consume any trailing horizontal whitespace between the last removed comma
		// and the closing ')' so `Fn(1, , )` becomes `Fn(1)` cleanly.
		if delRange.End.Line >= 0 && delRange.End.Line < len(lines) {
			runes := []rune(strings.TrimSuffix(lines[delRange.End.Line], "\r"))
			col := delRange.End.Character
			for col < len(runes) && (runes[col] == ' ' || runes[col] == '\t') {
				col++
			}
			if col < len(runes) && runes[col] == ')' {
				delRange.End.Character = col
			}
		}
		if hasCommentInRange(tokens, delRange) {
			return CodeAction{}, false
		}
		return CodeAction{
			Title:       "Remove trailing skip-commas",
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits:       []TextEdit{{Range: delRange, NewText: ""}},
		}, true

	case CodeClassInstantiationCurly:
		if tokIdx < 0 {
			return CodeAction{}, false
		}
		openIdx := nextSignificantToken(tokens, tokIdx+1)
		if openIdx < 0 || tokens[openIdx].Text != "(" {
			return CodeAction{}, false
		}
		closeIdx := findMatchingDelimiter(tokens, openIdx, "(", ")")
		if closeIdx < 0 || accessFollows(tokens, closeIdx) {
			return CodeAction{}, false
		}
		return CodeAction{
			Title:       fmt.Sprintf("Use curly braces for '%s{}'", tokens[tokIdx].Text),
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits: []TextEdit{
				{Range: tokenToRange(tokens[openIdx]), NewText: "{"},
				{Range: tokenToRange(tokens[closeIdx]), NewText: "}"},
			},
		}, true

	case CodeCreateUdObjectBuiltinMisuse:
		return buildCreateUdObjectFix(d, text, tokens, tokIdx)

	case CodeDirectProcedureCall:
		// Refuse inside :CLASS files and refuse self-calls (both SeverityWarning
		// under default settings AND explicitly when the call site lies inside a
		// same-named procedure even if ssl.diagnostics.rules overrides severity to
		// "error" — rewriting a wrapper for an uncataloged vendor built-in to
		// DoProc would introduce infinite recursion; feature.code_actions A9).
		if inClassFile || tokIdx < 0 || d.Severity != SeverityError {
			return CodeAction{}, false
		}
		procName := tokens[tokIdx].Text
		proc, exists := procByLower[strings.ToLower(procName)]
		if !exists {
			return CodeAction{}, false
		}
		callLine := tokens[tokIdx].Line
		for _, p := range procedures {
			if strings.EqualFold(p.Name, procName) && callLine >= p.StartLine && callLine <= p.EndLine {
				return CodeAction{}, false
			}
		}
		openIdx := nextSignificantToken(tokens, tokIdx+1)
		if openIdx < 0 || tokens[openIdx].Text != "(" {
			return CodeAction{}, false
		}
		closeIdx := findMatchingDelimiter(tokens, openIdx, "(", ")")
		if closeIdx < 0 {
			return CodeAction{}, false
		}
		callRange := Range{
			Start: tokenToRange(tokens[tokIdx]).Start,
			End:   tokenToRange(tokens[closeIdx]).End,
		}
		argsInner := strings.TrimSpace(sliceBetweenTokens(text, tokens[openIdx], tokens[closeIdx]))
		var newText string
		if argsInner == "" {
			newText = fmt.Sprintf(`DoProc("%s")`, proc.Name)
		} else {
			newText = fmt.Sprintf(`DoProc("%s", {%s})`, proc.Name, argsInner)
		}
		return CodeAction{
			Title:       fmt.Sprintf(`Convert to DoProc("%s", ...)`, proc.Name),
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: true,
			Edits:       []TextEdit{{Range: callRange, NewText: newText}},
		}, true

	case CodeDoProcInClass:
		return buildDoProcInClassFix(d, text, tokens, tokIdx)

	case CodeUnqualifiedFieldRead, CodeUnqualifiedFieldAssignment:
		return buildQualifyFieldFix(d, tokens, procedures, tokIdx)

	case CodePreferExitCase:
		return buildPreferExitCaseFix(d, lines, docEOL, getTree())

	case CodeEqualsVsStrictEquals:
		if tokIdx < 0 || tokens[tokIdx].Text != "=" {
			return CodeAction{}, false
		}
		return CodeAction{
			Title:       "Use '==' for exact string comparison",
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: false, // Prefix matching may be intentional; never auto-run in source.fixAll.
			Edits:       []TextEdit{{Range: d.Range, NewText: "=="}},
		}, true
	}

	return CodeAction{}, false
}

func buildCreateUdObjectFix(d Diagnostic, text string, tokens []lexer.Token, argTokIdx int) (CodeAction, bool) {
	if argTokIdx < 0 || tokens[argTokIdx].Type != lexer.TokenString {
		return CodeAction{}, false
	}
	// Walk back past '(' to CreateUdObject.
	openIdx := prevSignificantToken(tokens, argTokIdx-1)
	if openIdx < 0 || tokens[openIdx].Text != "(" {
		return CodeAction{}, false
	}
	calleeIdx := prevSignificantToken(tokens, openIdx-1)
	if calleeIdx < 0 || tokens[calleeIdx].Type != lexer.TokenIdentifier || !strings.EqualFold(tokens[calleeIdx].Text, "CreateUdObject") {
		return CodeAction{}, false
	}
	closeIdx := findMatchingDelimiter(tokens, openIdx, "(", ")")
	if closeIdx < 0 || accessFollows(tokens, closeIdx) {
		return CodeAction{}, false
	}
	className := strings.TrimSpace(unquoteSSLString(tokens[argTokIdx].Text))
	if className == "" || !constants.IsSSLClass(className) {
		return CodeAction{}, false
	}
	canonicalClass := canonicalClassName(className)

	nextIdx := nextSignificantToken(tokens, argTokIdx+1)
	var newText string
	keptFrom, keptTo := closeIdx, closeIdx // the arguments the rewrite copies
	if nextIdx == closeIdx {
		newText = canonicalClass + "{}"
	} else if nextIdx >= 0 && tokens[nextIdx].Text == "," {
		// Second argument must be a brace array literal `{...}` to rewrite safely (A9).
		arrOpen := nextSignificantToken(tokens, nextIdx+1)
		if arrOpen < 0 || tokens[arrOpen].Text != "{" {
			return CodeAction{}, false
		}
		arrClose := findMatchingDelimiter(tokens, arrOpen, "{", "}")
		if arrClose < 0 {
			return CodeAction{}, false
		}
		afterArr := nextSignificantToken(tokens, arrClose+1)
		if afterArr != closeIdx {
			return CodeAction{}, false
		}
		keptFrom, keptTo = arrOpen, arrClose
		inner := strings.TrimSpace(sliceBetweenTokens(text, tokens[arrOpen], tokens[arrClose]))
		newText = fmt.Sprintf("%s{%s}", canonicalClass, inner)
	} else {
		return CodeAction{}, false
	}

	if hasCommentBetween(tokens, calleeIdx, keptFrom, keptTo, closeIdx) {
		return CodeAction{}, false
	}
	callRange := Range{
		Start: tokenToRange(tokens[calleeIdx]).Start,
		End:   tokenToRange(tokens[closeIdx]).End,
	}
	return CodeAction{
		Title:       fmt.Sprintf("Replace with '%s'", newText),
		Kind:        CodeActionKindQuickFix,
		Diagnostics: []Diagnostic{d},
		IsPreferred: true,
		Edits:       []TextEdit{{Range: callRange, NewText: newText}},
	}, true
}

func buildDoProcInClassFix(d Diagnostic, text string, tokens []lexer.Token, doProcIdx int) (CodeAction, bool) {
	if doProcIdx < 0 || tokens[doProcIdx].Type != lexer.TokenIdentifier || !strings.EqualFold(tokens[doProcIdx].Text, "DoProc") || isMemberName(tokens, doProcIdx) {
		return CodeAction{}, false
	}
	openIdx := nextSignificantToken(tokens, doProcIdx+1)
	if openIdx < 0 || tokens[openIdx].Text != "(" {
		return CodeAction{}, false
	}
	closeIdx := findMatchingDelimiter(tokens, openIdx, "(", ")")
	if closeIdx < 0 {
		return CodeAction{}, false
	}
	firstArg := nextSignificantToken(tokens, openIdx+1)
	if firstArg < 0 || tokens[firstArg].Type != lexer.TokenString {
		return CodeAction{}, false
	}
	target := strings.TrimSpace(unquoteSSLString(tokens[firstArg].Text))
	if target == "" || strings.Contains(target, ".") || !isValidIdentifier(target) {
		return CodeAction{}, false
	}

	nextIdx := nextSignificantToken(tokens, firstArg+1)
	var newText string
	keptFrom, keptTo := closeIdx, closeIdx // the arguments the rewrite copies
	if nextIdx == closeIdx {
		newText = fmt.Sprintf("Me:%s()", target)
	} else if nextIdx >= 0 && tokens[nextIdx].Text == "," {
		arrOpen := nextSignificantToken(tokens, nextIdx+1)
		if arrOpen < 0 || tokens[arrOpen].Text != "{" {
			return CodeAction{}, false
		}
		arrClose := findMatchingDelimiter(tokens, arrOpen, "{", "}")
		if arrClose < 0 {
			return CodeAction{}, false
		}
		if nextSignificantToken(tokens, arrClose+1) != closeIdx {
			return CodeAction{}, false
		}
		keptFrom, keptTo = arrOpen, arrClose
		inner := strings.TrimSpace(sliceBetweenTokens(text, tokens[arrOpen], tokens[arrClose]))
		newText = fmt.Sprintf("Me:%s(%s)", target, inner)
	} else {
		return CodeAction{}, false
	}

	if hasCommentBetween(tokens, doProcIdx, keptFrom, keptTo, closeIdx) {
		return CodeAction{}, false
	}
	callRange := Range{
		Start: tokenToRange(tokens[doProcIdx]).Start,
		End:   tokenToRange(tokens[closeIdx]).End,
	}
	return CodeAction{
		Title:       fmt.Sprintf("Replace with '%s'", newText),
		Kind:        CodeActionKindQuickFix,
		Diagnostics: []Diagnostic{d},
		IsPreferred: true,
		Edits:       []TextEdit{{Range: callRange, NewText: newText}},
	}, true
}

// hasCommentBetween reports whether a comment lies between tokens from and
// to but outside keptFrom..keptTo, where a rewrite of the call would drop it.
func hasCommentBetween(tokens []lexer.Token, from, keptFrom, keptTo, to int) bool {
	for i := from; i <= to; i++ {
		if tokens[i].Type == lexer.TokenComment && (i < keptFrom || i > keptTo) {
			return true
		}
	}
	return false
}

// buildQualifyFieldFix prefixes a class field with `Me:` at every bare use
// in the method. Qualifying only the reported one splits the name in two: the
// write would reach the field while the method's other uses still read the
// local that the write no longer creates. It stays off source.fixAll because
// the method then works on the field instead of a local.
//
// It is refused where `Me:name` cannot stand in for the bare name: a :FOR
// loop variable, a use inside a code block, and a `?name?` placeholder.
func buildQualifyFieldFix(d Diagnostic, tokens []lexer.Token, procedures []parser.ProcedureInfo, tokIdx int) (CodeAction, bool) {
	if tokIdx < 0 || tokens[tokIdx].Type != lexer.TokenIdentifier {
		return CodeAction{}, false
	}
	name := tokens[tokIdx].Text
	method := parser.FindProcedureAtLine(procedures, tokens[tokIdx].Line)
	if method == nil {
		return CodeAction{}, false
	}
	plain := make(map[Position]int)
	for i := range tokens {
		if tokens[i].Type == lexer.TokenIdentifier {
			plain[tokenToRange(tokens[i]).Start] = i
		}
	}
	var edits []TextEdit
	for _, o := range scanOccurrences(tokens) {
		line := o.Range.Start.Line + 1
		if o.lower != strings.ToLower(name) || o.binding != 0 || line < method.StartLine || line > method.EndLine {
			continue
		}
		if family := symbolFamily(o.role); family != familyVariable && family != familyNone {
			continue
		}
		i, isCode := plain[o.Range.Start]
		if !isCode {
			return CodeAction{}, false
		}
		if prev := prevSignificantToken(tokens, i-1); prev >= 0 && strings.EqualFold(tokens[prev].Text, ":FOR") {
			return CodeAction{}, false
		}
		edits = append(edits, TextEdit{Range: Range{Start: o.Range.Start, End: o.Range.Start}, NewText: "Me:"})
	}
	if len(edits) == 0 {
		return CodeAction{}, false
	}
	title := fmt.Sprintf("Qualify class field as 'Me:%s'", name)
	if len(edits) > 1 {
		title += fmt.Sprintf(" (%d uses in this method)", len(edits))
	}
	return CodeAction{
		Title:       title,
		Kind:        CodeActionKindQuickFix,
		Diagnostics: []Diagnostic{d},
		IsPreferred: false,
		Edits:       edits,
	}, true
}

// hasBareSQLStatement reports whether some statement is SQL text rather than
// SSL: it opens with a query verb that a name, number or `*` follows, which
// no SSL statement can.
func hasBareSQLStatement(tokens []lexer.Token) bool {
	opensStatement := true
	for i, t := range tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if opensStatement && t.Type == lexer.TokenIdentifier {
			switch strings.ToUpper(t.Text) {
			case "SELECT", "WITH", "INSERT", "UPDATE", "DELETE":
				next := nextSignificantToken(tokens, i+1)
				if next >= 0 && (tokens[next].Type == lexer.TokenIdentifier ||
					tokens[next].Type == lexer.TokenNumber || tokens[next].Text == "*") {
					return true
				}
			}
		}
		opensStatement = t.Type == lexer.TokenPunctuation && t.Text == ";"
	}
	return false
}

// accessFollows reports whether a member access or subscript is applied to
// the call that closes at closeIdx. A `Name{...}` literal cannot carry one
// directly, so a call written that way has no brace form to offer.
func accessFollows(tokens []lexer.Token, closeIdx int) bool {
	next := nextSignificantToken(tokens, closeIdx+1)
	return next >= 0 && (tokens[next].Text == "[" || strings.HasPrefix(tokens[next].Text, ":") && tokens[next].Text != ":=" ||
		strings.HasPrefix(tokens[next].Text, "[") && tokens[next].Type == lexer.TokenString)
}

func buildPreferExitCaseFix(d Diagnostic, lines []string, docEOL string, tree []*SyntaxNode) (CodeAction, bool) {
	branch := findCaseBranchAt(tree, d.Range.Start)
	if branch == nil || branch.Header == nil {
		return CodeAction{}, false
	}
	// Determine indentation from the last statement in the branch (or branch header + tab).
	indent := "\t"
	if branch.Header.Start.Line >= 0 && branch.Header.Start.Line < len(lines) {
		indent = leadingWhitespace(lines[branch.Header.Start.Line]) + "\t"
	}
	insertPos := branch.Header.End
	for i := len(branch.Children) - 1; i >= 0; i-- {
		ch := branch.Children[i]
		if ch.Kind == SyntaxBlankLines {
			continue
		}
		insertPos = ch.Range.End
		if ch.Range.Start.Line >= 0 && ch.Range.Start.Line < len(lines) {
			indent = leadingWhitespace(lines[ch.Range.Start.Line])
		}
		break
	}
	if insertPos.Line < 0 || insertPos.Line >= len(lines) {
		return CodeAction{}, false
	}
	lineText := strings.TrimSuffix(lines[insertPos.Line], "\r")
	runes := []rune(lineText)
	col := insertPos.Character
	if col > len(runes) {
		col = len(runes)
	}
	restOfLine := string(runes[col:])
	if strings.TrimSpace(restOfLine) != "" {
		// Single-line branch (e.g. `:CASE n == 1; s := "one"; :ENDCASE;`):
		// insert inline right after the branch's last statement and before what follows.
		pos := Position{Line: insertPos.Line, Character: col}
		return CodeAction{
			Title:       "Insert ':EXITCASE;'",
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: false, // Ends a multi-match block early: the author decides.
			Edits:       []TextEdit{{Range: Range{Start: pos, End: pos}, NewText: " :EXITCASE;"}},
		}, true
	}
	endCol := len(runes)
	pos := Position{Line: insertPos.Line, Character: endCol}
	return CodeAction{
		Title:       "Insert ':EXITCASE;'",
		Kind:        CodeActionKindQuickFix,
		Diagnostics: []Diagnostic{d},
		IsPreferred: false, // Ends a multi-match block early: the author decides.
		Edits:       []TextEdit{{Range: Range{Start: pos, End: pos}, NewText: docEOL + indent + ":EXITCASE;"}},
	}, true
}

func findCaseBranchAt(nodes []*SyntaxNode, pos Position) *SyntaxNode {
	for _, n := range nodes {
		if !rangeContainsPosition(n.Range, pos) {
			continue
		}
		if n.Kind == SyntaxBranch && (n.Keyword == "CASE" || n.Keyword == "OTHERWISE") && n.Header != nil && rangeContainsPosition(*n.Header, pos) {
			return n
		}
		if found := findCaseBranchAt(n.Children, pos); found != nil {
			return found
		}
	}
	return nil
}

func buildSuppressionAction(d Diagnostic, lines []string, docEOL string, tokens []lexer.Token) (CodeAction, bool) {
	if d.Code == "" || d.Code == CodeInternalError {
		return CodeAction{}, false
	}
	line := d.Range.Start.Line
	if line < 0 || line >= len(lines) {
		return CodeAction{}, false
	}
	fileForm := func() (CodeAction, bool) {
		return CodeAction{
			Title:       fmt.Sprintf("Suppress '%s' in this file", d.Code),
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			IsPreferred: false,
			Edits:       []TextEdit{{NewText: fmt.Sprintf("/* @ssl-disable %s;%s", d.Code, docEOL)}},
		}, true
	}
	// A size finding is about the whole file and is always reported on its
	// first line, which no comment can precede: only the file form works.
	if d.Code == CodeScriptSizeCeiling || d.Code == CodeScriptSizeReview {
		return fileForm()
	}
	// The comment goes on a line of its own above `anchor`, the line the
	// problem is on. A `:PROCEDURE` line with a visibility annotation
	// directly above it is the exception: `/*@private;` takes effect only
	// on the line immediately before its procedure, and a comment put
	// between the two leaves the procedure public
	// (diag.visibility_annotation). There the comment goes above the
	// annotation, from where it covers the procedure line too
	// (annotatedProcedureLine).
	anchor := line
	for i, t := range tokens {
		if t.Type != lexer.TokenComment || t.Line != line {
			continue
		}
		if _, ok := parser.ParseVisibilityAnnotation(t.Text); !ok {
			continue
		}
		if attach, _ := parser.VisibilityAnnotationAttachment(tokens, i); attach != parser.AnnotationAttached {
			continue
		}
		// An annotation that shares its line with code has no line of
		// its own to write above; the form for the file moves nothing.
		if !firstOnItsLine(tokens, i) {
			return fileForm()
		}
		anchor = t.Line - 1
	}

	// Never inject `/* @ssl-disable-next-line ...;` on an interior line of a
	// multi-line string, comment, region body, or code block — doing so corrupts
	// the literal (e.g. multi-line SQL strings or :REGION payloads) and cannot
	// suppress the diagnostic. Count raw newlines directly so trailing `\n` in
	// TokenRegionBody (trimmed by tokenToRange) still protects `:endregion;`.
	for _, t := range tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenEOF {
			continue
		}
		startLine := t.Line - 1
		rawEndLine := startLine + strings.Count(t.Text, "\n")
		if startLine < anchor && anchor <= rawEndLine {
			// A code block is code, and a rule can report a line inside
			// it; the comment cannot stand there, so the fix is the form
			// for the whole file (feature.code_actions A15).
			if t.Type == lexer.TokenCodeBlock {
				return fileForm()
			}
			return CodeAction{}, false
		}
	}

	// Check if the immediately preceding line already carries a @ssl-disable-next-line comment.
	if anchor > 0 {
		for _, t := range tokens {
			if t.Type != lexer.TokenComment {
				continue
			}
			extraLines := strings.Count(t.Text, "\n")
			if t.Line+extraLines != anchor {
				continue
			}
			idx := strings.Index(t.Text, "@ssl-disable-next-line")
			if idx < 0 {
				continue
			}
			tail := t.Text[idx+len("@ssl-disable-next-line"):]
			existingRules := parseRuleList(tail)
			for _, existing := range existingRules {
				if existing == "*" || strings.EqualFold(existing, d.Code) {
					return CodeAction{}, false
				}
			}
			// Insert `, <code>` (or ` <code>` if the directive had no rules yet)
			// right after the existing rule list (before `;` or reason separator).
			insertOff := len(t.Text)
			if semi := strings.Index(tail, ";"); semi >= 0 {
				insertOff = idx + len("@ssl-disable-next-line") + semi
			}
			for _, sep := range []string{"--", "—", ":"} {
				if si := strings.Index(tail, sep); si >= 0 {
					cand := idx + len("@ssl-disable-next-line") + si
					if cand < insertOff {
						insertOff = cand
					}
				}
			}
			rawBefore := t.Text[:insertOff]
			prefix := strings.TrimRight(rawBefore, " \t\r\n,")
			midWS := strings.ReplaceAll(rawBefore[len(prefix):], ",", "")
			suffix := t.Text[insertOff:]
			joiner := ", "
			if len(existingRules) == 0 {
				joiner = " "
			}
			newComment := prefix + joiner + d.Code + midWS + suffix
			return CodeAction{
				Title:       fmt.Sprintf("Suppress '%s' on this line", d.Code),
				Kind:        CodeActionKindQuickFix,
				Diagnostics: []Diagnostic{d},
				IsPreferred: false,
				Edits:       []TextEdit{{Range: tokenToRange(t), NewText: newComment}},
			}, true
		}
	}

	indent := leadingWhitespace(lines[anchor])
	pos := Position{Line: anchor, Character: 0}
	return CodeAction{
		Title:       fmt.Sprintf("Suppress '%s' on this line", d.Code),
		Kind:        CodeActionKindQuickFix,
		Diagnostics: []Diagnostic{d},
		IsPreferred: false,
		Edits: []TextEdit{{
			Range:   Range{Start: pos, End: pos},
			NewText: fmt.Sprintf("%s/* @ssl-disable-next-line %s;%s", indent, d.Code, docEOL),
		}},
	}, true
}

// firstOnItsLine reports whether only white space stands before tokens[idx]
// on the line it starts on.
func firstOnItsLine(tokens []lexer.Token, idx int) bool {
	for j := idx - 1; j >= 0; j-- {
		if tokens[j].Type != lexer.TokenWhitespace {
			return false
		}
		if strings.Contains(tokens[j].Text, "\n") {
			return true
		}
	}
	return true
}

func hasClassDeclaration(tokens []lexer.Token) bool {
	for _, t := range tokens {
		if t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":CLASS") {
			return true
		}
	}
	return false
}

func tokenIndexAtRange(tokens []lexer.Token, r Range) int {
	for i, t := range tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenEOF {
			continue
		}
		tr := tokenToRange(t)
		if tr.Start == r.Start && tr.End == r.End {
			return i
		}
	}
	// Fallback: first non-whitespace token starting at r.Start.
	for i, t := range tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenEOF {
			continue
		}
		if tokenToRange(t).Start == r.Start {
			return i
		}
	}
	return -1
}

func nextSignificantToken(tokens []lexer.Token, start int) int {
	for i := start; i < len(tokens); i++ {
		if tokens[i].Type == lexer.TokenWhitespace || tokens[i].Type == lexer.TokenComment {
			continue
		}
		if tokens[i].Type == lexer.TokenEOF {
			return -1
		}
		return i
	}
	return -1
}

func prevSignificantToken(tokens []lexer.Token, start int) int {
	for i := start; i >= 0; i-- {
		if tokens[i].Type == lexer.TokenWhitespace || tokens[i].Type == lexer.TokenComment {
			continue
		}
		return i
	}
	return -1
}

func findMatchingDelimiter(tokens []lexer.Token, openIdx int, openText, closeText string) int {
	depth := 0
	for i := openIdx; i < len(tokens); i++ {
		if tokens[i].Type == lexer.TokenPunctuation {
			if tokens[i].Text == openText {
				depth++
			} else if tokens[i].Text == closeText {
				depth--
				if depth == 0 {
					return i
				}
			}
		}
	}
	return -1
}

func countTokensInRange(tokens []lexer.Token, r Range, typ lexer.TokenType, txt string) int {
	n := 0
	for _, t := range tokens {
		if t.Type != typ || t.Text != txt {
			continue
		}
		tr := tokenToRange(t)
		if comparePositions(tr.Start, r.Start) >= 0 && comparePositions(tr.End, r.End) <= 0 {
			n++
		}
	}
	return n
}

func hasCommentInRange(tokens []lexer.Token, r Range) bool {
	for _, t := range tokens {
		if t.Type != lexer.TokenComment {
			continue
		}
		tr := tokenToRange(t)
		if comparePositions(tr.End, r.Start) > 0 && comparePositions(tr.Start, r.End) < 0 {
			return true
		}
	}
	return false
}

func sliceBetweenTokens(text string, openTok, closeTok lexer.Token) string {
	// Token.Offset is a rune offset; convert to byte offsets cleanly.
	startRune := openTok.Offset + utf8.RuneCountInString(openTok.Text)
	endRune := closeTok.Offset
	if endRune <= startRune {
		return ""
	}
	startByte := runeOffsetToByte(text, startRune)
	endByte := runeOffsetToByte(text, endRune)
	if startByte < 0 || endByte < startByte || endByte > len(text) {
		return ""
	}
	return text[startByte:endByte]
}

func runeOffsetToByte(s string, targetRune int) int {
	if targetRune <= 0 {
		return 0
	}
	count := 0
	for byteIdx := range s {
		if count == targetRune {
			return byteIdx
		}
		count++
	}
	return len(s)
}

func canonicalClassName(name string) string {
	for _, cls := range constants.SSLClassNames {
		if strings.EqualFold(cls, name) {
			return cls
		}
	}
	return name
}

func leadingWhitespace(line string) string {
	line = strings.TrimSuffix(line, "\r")
	var b strings.Builder
	for _, r := range line {
		if r == ' ' || r == '\t' {
			b.WriteRune(r)
		} else {
			break
		}
	}
	return b.String()
}

func computeLineRuneStarts(lines []string) []int {
	starts := make([]int, len(lines))
	off := 0
	for i, l := range lines {
		starts[i] = off
		off += utf8.RuneCountInString(l) + 1
	}
	return starts
}

func posToRuneOffset(p Position, lineStarts []int, lines []string) int {
	if p.Line < 0 {
		return 0
	}
	if p.Line >= len(lineStarts) {
		if len(lineStarts) == 0 {
			return 0
		}
		last := len(lineStarts) - 1
		return lineStarts[last] + utf8.RuneCountInString(lines[last])
	}
	col := p.Character
	if col < 0 {
		col = 0
	}
	return lineStarts[p.Line] + col
}

func rangesOverlap(a, b Range) bool {
	if comparePositions(a.End, b.Start) < 0 {
		return false
	}
	if comparePositions(b.End, a.Start) < 0 {
		return false
	}
	return true
}

func spansOverlap(aStart, aEnd, bStart, bEnd int) bool {
	// Two identical zero-width insertions at the exact same offset collide too.
	if aStart == aEnd && bStart == bEnd {
		return aStart == bStart
	}
	if aStart == aEnd {
		return aStart >= bStart && aStart < bEnd
	}
	if bStart == bEnd {
		return bStart >= aStart && bStart < aEnd
	}
	return aStart < bEnd && bStart < aEnd
}

func comparePositions(a, b Position) int {
	if a.Line != b.Line {
		if a.Line < b.Line {
			return -1
		}
		return 1
	}
	if a.Character != b.Character {
		if a.Character < b.Character {
			return -1
		}
		return 1
	}
	return 0
}

func rangeContainsPosition(r Range, p Position) bool {
	return comparePositions(r.Start, p) <= 0 && comparePositions(p, r.End) <= 0
}

// blockSpans are the places of a document's code blocks, in order.
type blockSpans []Range

// codeBlockSpans returns the range of every code block token.
func codeBlockSpans(tokens []lexer.Token) blockSpans {
	var spans blockSpans
	for _, t := range tokens {
		if t.Type == lexer.TokenCodeBlock {
			spans = append(spans, tokenToRange(t))
		}
	}
	return spans
}

// holds reports whether pos lies inside a code block, after its `{`. A
// finding on the block itself starts at the `{` and is not inside.
func (s blockSpans) holds(pos Position) bool {
	i := sort.Search(len(s), func(i int) bool { return comparePositions(s[i].End, pos) > 0 })
	return i < len(s) && comparePositions(s[i].Start, pos) < 0
}
