package providers

import (
	"fmt"
	"slices"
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
	// IsClassOnlyTarget, when non-nil, reports whether a dispatch target string
	// resolves exclusively to a `:CLASS` file in the workspace so the quoting
	// quick fix for `ExecFunction(Category.Class)` is withheld instead of
	// introducing `execfunction_class_target` (feature.code_actions/A13).
	IsClassOnlyTarget func(target string) bool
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
	// The rules read the code without its stranded closers.
	tokens, closers := blankStrandedClosers(tokens)
	if closers != nil {
		ast, procedures = nil, nil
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
	inline := InlineBodyAt(tokens)
	var actions []CodeAction
	type fixAllCandidate struct {
		diag  Diagnostic
		edits []TextEdit
	}
	var fixAllCandidates []fixAllCandidate
	// The fixes of a data source's SQL, which none of the header's meets.
	var sqlFixes []fixAllCandidate

	for _, d := range sortedDiags {
		// In hybrid data sources, SQL-mode body lines carry no SSL tokens and
		// SSL @ssl-disable-next-line comments do not apply there.
		// The one fix there is of the SQL's own text.
		if inHybridSQLMode && d.Code == CodeDatasourceSQLColonPlaceholder {
			fix := colonPlaceholderFix(d, lines)
			sqlFixes = append(sqlFixes, fixAllCandidate{diag: d, edits: fix.Edits})
			if wantQuickFix && rangesOverlap(d.Range, reqRange) {
				actions = append(actions, fix)
			}
			continue
		}
		if sqlBodyStartLine >= 0 && d.Range.Start.Line >= sqlBodyStartLine {
			continue
		}
		// No fix edits the text of a code block: a block is one token, and
		// the fixes are written for the tokens of a statement
		// (feature.code_actions A15). Nor that of an inline-code body, which
		// is text the code reads (GetInlineCode, and the data source
		// builder: a `:parameters` there made `:PARAMETERS` is taken for the
		// data source's own). The finding keeps its suppression.
		var fix CodeAction
		ok := false
		dsCheck := isDataSource && !inHybridSQLMode
		if !blocks.holds(d.Range.Start) && !inline(d.Range.Start) {
			if d.Code == CodeCommentTextAfterTerminator {
				fix, ok = strandedCloserFix(d, closers)
			} else {
				fix, ok = buildDiagnosticFix(d, effectiveText, lines, docEOL, tokens, procedures, procByLower, inClassFile, dsCheck, ctx.IsClassOnlyTarget, getTree)
			}
		}
		if ok && isDataSource && !inHybridSQLMode && d.Code == CodeKeywordUppercase && takesTheBuilder(effectiveText, tokens, d.Range.Start) {
			ok = false
		}
		if ok && d.Code == CodeDotPropertyAccess {
			if fix.Title == "Replace '.' with ':' for property access" {
				if editsAddDotFixError(effectiveText, lines, lineStarts, fix.Edits, dsCheck) {
					ok = false
				}
			} else if editsAddError(effectiveText, lines, lineStarts, fix.Edits, dsCheck) {
				ok = false
			}
		}
		if ok && fixCheckedWhole[d.Code] && editsAddError(effectiveText, lines, lineStarts, fix.Edits, dsCheck) {
			ok = false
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
			if sup, supOK := buildSuppressionAction(d, lines, docEOL, tokens, isDataSource); supOK {
				actions = append(actions, sup)
			}
		}
	}

	if wantFixAll && len(fixAllCandidates)+len(sqlFixes) > 0 {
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

		if len(combined)+len(sqlFixes) > 0 {
			dsCheck := isDataSource && !inHybridSQLMode
			// Verify source.fixAll does not introduce a new SeverityError (A13),
			// whether from one candidate or from multiple edits interacting
			// (e.g. `o.a[1e-1]` -> `o:a[1.0e-1]`).
			if len(fixedDiags) > 0 && editsAddError(effectiveText, lines, lineStarts, combined, dsCheck) {
				included := make([]fixAllCandidate, 0, len(fixedDiags))
				for _, cand := range fixAllCandidates {
					for _, fd := range fixedDiags {
						if fd == cand.diag {
							included = append(included, cand)
							break
						}
					}
				}
				// First try dropping scientific_notation candidates (common case for `o.a[1e-1]`).
				var nonSciEdits []TextEdit
				var nonSciDiags []Diagnostic
				hasSci := false
				for _, cand := range included {
					if cand.diag.Code == CodeScientificNotation {
						hasSci = true
						continue
					}
					nonSciEdits = append(nonSciEdits, cand.edits...)
					nonSciDiags = append(nonSciDiags, cand.diag)
				}
				if hasSci && len(nonSciEdits) > 0 && !editsAddError(effectiveText, lines, lineStarts, nonSciEdits, dsCheck) {
					combined, fixedDiags = nonSciEdits, nonSciDiags
				} else {
					var safeEdits []TextEdit
					var safeDiags []Diagnostic
					for _, cand := range included {
						trial := make([]TextEdit, 0, len(safeEdits)+len(cand.edits))
						trial = append(trial, safeEdits...)
						trial = append(trial, cand.edits...)
						if !editsAddError(effectiveText, lines, lineStarts, trial, dsCheck) {
							safeEdits = trial
							safeDiags = append(safeDiags, cand.diag)
						}
					}
					combined, fixedDiags = safeEdits, safeDiags
				}
			}
			for _, cand := range sqlFixes {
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
	}

	return actions
}

// fixCheckedWhole are the rules whose fix is offered only when the file it
// gives has no error the file did not have (A13): the operator or the
// keyword may stand where SSL takes none (`EXITFOR;` outside a loop), and
// code a comment let go of may not parse.
var fixCheckedWhole = map[string]bool{
	CodeBareLogicalOperator:  true,
	CodeBareKeywordStatement: true,
	CodeCommentSwallowsCode:  true,
}

// dotMemberEnds reports whether t is a `.Name.` the lexer reads from a
// chain of dots (`o.r.s`), whose last dot goes with the name after it.
func dotMemberEnds(t lexer.Token) bool {
	return t.Type == lexer.TokenUnknown && len(t.Text) > 2 && t.Text[0] == '.' && strings.HasSuffix(t.Text, ".") &&
		extractIdentifier(t.Text[1:]) == t.Text[1:len(t.Text)-1]
}

// dottedNameAfterLogicalWord returns the lower-cased dotted identifier starting
// at the `.root.` token immediately following a glued logical word (`OR.x.r.s`,
// `o.p.OR.x.r.s`, `b OR.o.p.q.AND.c`), walking forward over adjacent dotted
// chain tokens and stopping before any glued logical operator on the right.
func dottedNameAfterLogicalWord(tokens []lexer.Token, dotIdx int) string {
	return dottedNameAfterLogicalWordOpt(tokens, dotIdx, true)
}

func dottedNameAfterLogicalWordOpt(tokens []lexer.Token, dotIdx int, stopUnclosed bool) string {
	if dotIdx < 0 || dotIdx >= len(tokens) || !dotMemberEnds(tokens[dotIdx]) {
		return ""
	}
	var b strings.Builder
	b.WriteString(tokens[dotIdx].Text[1:])
	last := dotIdx
	for j := dotIdx + 1; j < len(tokens); j++ {
		prev, t := tokens[last], tokens[j]
		if prev.Offset+prev.RuneLen() != t.Offset {
			break
		}
		if isGluedLogicalWord(tokens, j) {
			break
		}
		if stopUnclosed && isUnclosedLogicalOpAt(tokens, j) {
			break
		}
		switch {
		case t.Type == lexer.TokenIdentifier:
			b.WriteString(t.Text)
			last = j
		case t.Type == lexer.TokenUnknown && strings.HasPrefix(t.Text, "."):
			b.WriteString(t.Text)
			last = j
		case t.Type == lexer.TokenKeyword && (strings.EqualFold(t.Text, ".t.") || strings.EqualFold(t.Text, ".f.")):
			b.WriteString(t.Text)
			last = j
		case t.Type == lexer.TokenNumber && !strings.ContainsAny(t.Text, ".eE"):
			b.WriteString(t.Text)
			last = j
		default:
			goto done
		}
	}
done:
	return strings.ToLower(strings.TrimSuffix(b.String(), "."))
}

// hasParityShiftedDotKeywordAhead reports whether the adjacent dotted chain
// continuing from tokens[dotIdx] contains a parity-shifted `.t.`/`.f.`
// TokenKeyword (`OR.r.s.t.u`, `OR.r.s.t.OR c`). Deferring the `:` rewrite to
// the next pass lets `OR.` -> `.OR. ` restore true dot parity first.
func hasParityShiftedDotKeywordAhead(tokens []lexer.Token, dotIdx int) bool {
	last := dotIdx
	for j := dotIdx + 1; j < len(tokens); j++ {
		prev, t := tokens[last], tokens[j]
		if prev.Offset+prev.RuneLen() != t.Offset {
			return false
		}
		if isGluedLogicalWord(tokens, j) || isUnclosedLogicalOpAt(tokens, j) {
			return false
		}
		if isParityShiftedDotKeyword(tokens, j) {
			return true
		}
		if !isDotChainToken(t) {
			return false
		}
		last = j
	}
	return false
}

// gluedTrailingOpEdits collects edits for every chained glued binary
// `.AND.`/`.OR.` operator along the adjacent dotted chain starting at
// tokens[startIdx] (`b OR.o.p.q.AND.c`, `b OR.o.p.q.AND.r.AND.c`,
// `o.p.AND.r.AND.s.AND.c`, `b OR.r.s.t.u.v.AND.c`), so the single
// `Replace 'OR.'` / `Replace 'AND.'` fix spaces out every glued binary
// operator in the chain without exposing glued_logical_operator (A13).
func gluedTrailingOpEdits(tokens []lexer.Token, startIdx int) []TextEdit {
	var edits []TextEdit
	last := startIdx
	for j := startIdx + 1; j < len(tokens); {
		prev, t := tokens[last], tokens[j]
		if prev.Offset+prev.RuneLen() != t.Offset {
			break
		}
		if t.Type == lexer.TokenOperator && (strings.EqualFold(t.Text, ".AND.") || strings.EqualFold(t.Text, ".OR.")) {
			last = j
			j++
			continue
		}
		upper := strings.ToUpper(t.Text)
		gluedParityOp := j+1 < len(tokens) && t.Type == lexer.TokenIdentifier &&
			(upper == "AND" || upper == "OR" || upper == "NOT") &&
			t.Offset+t.RuneLen() == tokens[j+1].Offset &&
			((prev.Type == lexer.TokenUnknown && strings.HasSuffix(prev.Text, ".")) || isParityShiftedDotKeyword(tokens, j-1)) &&
			isParityShiftedDotKeyword(tokens, j+1)
		if isGluedLogicalWord(tokens, j) || gluedParityOp {
			op, isOp := logicalWordBefore(tokens, j+1)
			if !isOp || (op != "AND" && op != "OR") {
				break
			}
			prevEnd := tokenEnd(tokens[j-1])
			nextStart := tokenToRange(tokens[j+1]).Start
			edits = append(edits, TextEdit{
				Range: Range{
					Start: Position{Line: prevEnd.Line, Character: prevEnd.Character - 1},
					End:   Position{Line: nextStart.Line, Character: nextStart.Character + 1},
				},
				NewText: " ." + op + ". ",
			})
			last = j + 1
			j += 2
			continue
		}
		if isDotChainToken(t) || isParityShiftedDotKeyword(tokens, j) {
			last = j
			j++
			continue
		}
		break
	}
	return edits
}

// parityChainColonEdits returns `:` edits for every internal dot in the
// adjacent dotted chain starting at dot-ended tokens[dotIdx] (`.r.` in
// `OR.r.s.t.u`, or `.t.` in `OR.t.u.v`), stopping before any glued or unclosed
// logical operator so Pass 1 fixes the entire bound chain cleanly with 0 error increase.
func parityChainColonEdits(tokens []lexer.Token, dotIdx int) []TextEdit {
	var edits []TextEdit
	dotEnd := tokenEnd(tokens[dotIdx])
	if !(dotIdx+1 < len(tokens) && (isGluedLogicalWord(tokens, dotIdx+1) || isUnclosedLogicalOpAt(tokens, dotIdx+1))) {
		edits = append(edits, TextEdit{
			Range:   Range{Start: Position{Line: dotEnd.Line, Character: dotEnd.Character - 1}, End: dotEnd},
			NewText: ":",
		})
	}
	last := dotIdx
	for j := dotIdx + 1; j < len(tokens); j++ {
		prev, t := tokens[last], tokens[j]
		if prev.Offset+prev.RuneLen() != t.Offset {
			break
		}
		if isGluedLogicalWord(tokens, j) || isUnclosedLogicalOpAt(tokens, j) {
			break
		}
		if isParityShiftedDotKeyword(tokens, j) || (t.Type == lexer.TokenUnknown && strings.HasPrefix(t.Text, ".") && validDotSegment(t.Text)) {
			start := tokenToRange(t).Start
			edits = append(edits, TextEdit{
				Range:   Range{Start: start, End: Position{Line: start.Line, Character: start.Character + 1}},
				NewText: ":",
			})
			if strings.HasSuffix(t.Text, ".") &&
				!(j+1 < len(tokens) && (isGluedLogicalWord(tokens, j+1) || isUnclosedLogicalOpAt(tokens, j+1))) {
				end := tokenEnd(t)
				edits = append(edits, TextEdit{
					Range:   Range{Start: Position{Line: end.Line, Character: end.Character - 1}, End: end},
					NewText: ":",
				})
			}
			last = j
			continue
		}
		if isDotChainToken(t) {
			last = j
			continue
		}
		break
	}
	return edits
}

// gluedParityChainEdits checks whether bare logical operator tokens[opIdx] is
// glued directly to a parity-shifted `.t.`/`.f.` TokenKeyword followed adjacently
// by an identifier (`b OR.t.u.v`, `NOT.t.u.v == 1`, `b OR.t.OR c`). When true,
// returns any extra colon edits for bound undeclared chains and any trailing
// glued binary-operator edit.
func gluedParityChainEdits(tokens []lexer.Token, opIdx int) ([]TextEdit, bool) {
	if opIdx+2 >= len(tokens) {
		return nil, false
	}
	nextTok := tokens[opIdx+1]
	if tokens[opIdx].Offset+tokens[opIdx].RuneLen() != nextTok.Offset ||
		!isParityShiftedDotKeyword(tokens, opIdx+1) ||
		nextTok.Offset+nextTok.RuneLen() != tokens[opIdx+2].Offset ||
		tokens[opIdx+2].Type != lexer.TokenIdentifier {
		return nil, false
	}
	var extra []TextEdit
	declared, assigned := namesBoundIn(tokens)
	var cb strings.Builder
	cb.WriteString(nextTok.Text[1:])
	last := opIdx + 1
	for j := opIdx + 2; j < len(tokens); j++ {
		prev, t := tokens[last], tokens[j]
		if prev.Offset+prev.RuneLen() != t.Offset || isGluedLogicalWord(tokens, j) || isUnclosedLogicalOpAt(tokens, j) {
			break
		}
		if isDotChainToken(t) || isParityShiftedDotKeyword(tokens, j) {
			cb.WriteString(t.Text)
			last = j
			continue
		}
		break
	}
	chain := strings.ToLower(strings.TrimSuffix(cb.String(), "."))
	root := strings.ToLower(strings.Trim(nextTok.Text, "."))
	if !declared[chain] && (declared[root] || assigned[root]) {
		extra = append(extra, parityChainColonEdits(tokens, opIdx+1)...)
	}
	extra = append(extra, gluedTrailingOpEdits(tokens, opIdx+1)...)
	return extra, true
}

// editsAddError reports whether applying edits to text introduces any new
// SeverityError diagnostic (any error code whose count exceeds its before-count).
func editsAddError(text string, lines []string, lineStarts []int, edits []TextEdit, isDataSource bool) bool {
	return editsAddErrorExcluding(text, lines, lineStarts, edits, isDataSource, "")
}

// editsAddDotFixError reports whether a plain colon dot_property_access fix
// introduces any new SeverityError diagnostic (unexpected_token,
// array_index_whole_number, non_logical_condition, etc., A13).
// glued_logical_operator is handled by the dedicated syntactic guard inside
// CodeDotPropertyAccess.
func editsAddDotFixError(text string, lines []string, lineStarts []int, edits []TextEdit, isDataSource bool) bool {
	return editsAddErrorExcluding(text, lines, lineStarts, edits, isDataSource, CodeGluedLogicalOperator)
}

func editsAddErrorExcluding(text string, lines []string, lineStarts []int, edits []TextEdit, isDataSource bool, excludeCode string) bool {
	if len(text) > 512*1024 || len(edits) == 0 {
		return false
	}
	type indexedEdit struct {
		start, end int
		newText    string
	}
	ie := make([]indexedEdit, 0, len(edits))
	for _, ed := range edits {
		s := posToRuneOffset(ed.Range.Start, lineStarts, lines)
		e := posToRuneOffset(ed.Range.End, lineStarts, lines)
		if s < 0 || e < s {
			return false
		}
		ie = append(ie, indexedEdit{start: s, end: e, newText: ed.NewText})
	}
	sort.Slice(ie, func(i, j int) bool { return ie[i].start < ie[j].start })
	runes := []rune(text)
	var b strings.Builder
	cur := 0
	for _, ed := range ie {
		if ed.start < cur || ed.end > len(runes) {
			return false
		}
		b.WriteString(string(runes[cur:ed.start]))
		b.WriteString(ed.newText)
		cur = ed.end
	}
	b.WriteString(string(runes[cur:]))
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = isDataSource
	before := map[string]int{}
	for _, d := range GetDiagnostics(text, opts) {
		if d.Severity == SeverityError && (excludeCode == "" || d.Code != excludeCode) {
			before[d.Code]++
		}
	}
	after := map[string]int{}
	for _, d := range GetDiagnostics(b.String(), opts) {
		if d.Severity == SeverityError && (excludeCode == "" || d.Code != excludeCode) {
			after[d.Code]++
		}
	}
	for code, n := range after {
		if n > before[code] {
			return true
		}
	}
	return false
}

// scientificFixAddsError checks whether replacing tokens[tokIdx..endIdx] with
// suggested introduces any new SeverityError diagnostic (e.g. non_logical_condition,
// unexpected_token, array_index_whole_number, step_zero_literal, mixed_type_operator).
func scientificFixAddsError(text string, tokens []lexer.Token, tokIdx, endIdx int, suggested string, isDataSource bool) bool {
	if len(text) > 512*1024 {
		return false
	}
	runes := []rune(text)
	startOff := tokens[tokIdx].Offset
	endOff := tokens[endIdx].Offset + tokens[endIdx].RuneLen()
	if startOff < 0 || endOff > len(runes) || startOff >= endOff {
		return false
	}
	updated := string(runes[:startOff]) + suggested + string(runes[endOff:])
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = isDataSource
	before := map[string]int{}
	for _, d := range GetDiagnostics(text, opts) {
		if d.Severity == SeverityError {
			before[d.Code]++
		}
	}
	after := map[string]int{}
	for _, d := range GetDiagnostics(updated, opts) {
		if d.Severity == SeverityError {
			after[d.Code]++
		}
	}
	for code, n := range after {
		if n > before[code] {
			return true
		}
	}
	return false
}

// scientificBeforeBareLogicalOp reports whether the numeric literal at
// tokens[tokIdx..endIdx] stands directly as the left operand of a bare `AND`/`OR`
// (`:IF 7e2 OR b;`, `x := 7e2 AND b;`) so Fix All fixing both would introduce
// non_logical_condition. Comparisons like `:IF n > 1e5 OR b;` return false.
func scientificBeforeBareLogicalOp(tokens []lexer.Token, tokIdx, endIdx int) bool {
	left := tokIdx
	right := endIdx
	for {
		p := previousSignificantTokenIndex(tokens, left-1)
		if p >= 0 && tokens[p].Type == lexer.TokenOperator && (tokens[p].Text == "+" || tokens[p].Text == "-") {
			pp := previousSignificantTokenIndex(tokens, p-1)
			if pp < 0 || !operandEnd(tokens[pp]) {
				left = p
				continue
			}
		}
		n := nextSignificantTokenIndex(tokens, right+1)
		if p >= 0 && n >= 0 && tokens[p].Type == lexer.TokenPunctuation && tokens[p].Text == "(" &&
			tokens[n].Type == lexer.TokenPunctuation && tokens[n].Text == ")" {
			left, right = p, n
			continue
		}
		break
	}
	next := nextSignificantTokenIndex(tokens, right+1)
	if next < 0 || !bareLogicalOperatorPosition(tokens, next) {
		return false
	}
	upper := strings.ToUpper(tokens[next].Text)
	if upper != "AND" && upper != "OR" {
		return false
	}
	prev := previousSignificantTokenIndex(tokens, left-1)
	if prev < 0 {
		return true
	}
	pt := tokens[prev]
	if pt.Type == lexer.TokenKeyword || (pt.Type == lexer.TokenPunctuation && (pt.Text == "(" || pt.Text == "," || pt.Text == ";")) {
		return true
	}
	if pt.Type == lexer.TokenOperator && (assignmentOperators[pt.Text] || strings.EqualFold(pt.Text, ".AND.") || strings.EqualFold(pt.Text, ".OR.")) {
		return true
	}
	return bareLogicalOperatorPosition(tokens, prev)
}

// quickFix is the preferred fix of one finding: its title and edits.
func quickFix(d Diagnostic, title string, edits []TextEdit) CodeAction {
	return CodeAction{Title: title, Kind: CodeActionKindQuickFix, Diagnostics: []Diagnostic{d}, IsPreferred: true, Edits: edits}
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
	isDataSource bool,
	isClassOnlyTarget func(target string) bool,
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
		return quickFix(d, fmt.Sprintf("Change keyword to '%s'", upper), []TextEdit{{Range: d.Range, NewText: upper}}), true

	case CodeEndForInvalid:
		// Only where it ends a :FOR: elsewhere `:NEXT` ends nothing, or
		// the wrong block, and is an error of its own.
		if tokIdx < 0 || !forOpenAt(tokens, tokIdx) {
			return CodeAction{}, false
		}
		return quickFix(d, "Replace ':ENDFOR' with ':NEXT'", []TextEdit{{Range: d.Range, NewText: ":NEXT"}}), true

	case CodeBareLogicalOperator:
		if tokIdx < 0 {
			return CodeAction{}, false
		}
		if fix, ok := colonLogicalOperatorFix(d, tokens, tokIdx); ok {
			return fix, true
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
		// Glued to a whole number (`0AND`), `.AND.` would be read as the
		// number's decimal point (diag.glued_logical_operator): a space
		// keeps it the operator.
		newText := replacement
		if tokIdx > 0 && endsInWordChar(tokens[tokIdx-1]) {
			newText = " " + replacement
		}
		// `NOT n == 1` means the comparison negated; `.NOT.` binds before
		// `==`, so it takes the comparison in parentheses
		// (diag.parenthesize_negated_comparison): `.NOT. n == 1` fails in
		// the SSL runner.
		if replacement == ".NOT." {
			if end, ok := negatedComparisonEnd(tokens, tokIdx+1); ok {
				// The space after NOT goes: `.NOT. (n == 1)`. A comment
				// there stays, with the parenthesis after it.
				r := d.Range
				endPos := negatedComparisonEndPos(tokens, end)
				if extra, gluedParity := gluedParityChainEdits(tokens, tokIdx); gluedParity {
					r.End.Character++
					edits := append([]TextEdit{{Range: r, NewText: newText + " ("}}, extra...)
					edits = append(edits, TextEdit{Range: Range{Start: endPos, End: endPos}, NewText: ")"})
					return quickFix(d, "Replace 'NOT' with '.NOT.' around the comparison", edits), true
				}
				if first := nextSignificantToken(tokens, tokIdx+1); first >= 0 {
					if hasCommentInRange(tokens, Range{Start: tokenEnd(tokens[tokIdx]), End: tokenToRange(tokens[first]).Start}) {
						at := tokenToRange(tokens[first]).Start
						return quickFix(d, "Replace 'NOT' with '.NOT.' around the comparison", []TextEdit{
							{Range: r, NewText: newText},
							{Range: Range{Start: at, End: at}, NewText: "("},
							{Range: Range{Start: endPos, End: endPos}, NewText: ")"},
						}), true
					}
					r.End = tokenToRange(tokens[first]).Start
				}
				return quickFix(d, "Replace 'NOT' with '.NOT.' around the comparison", []TextEdit{
					{Range: r, NewText: newText + " ("},
					{Range: Range{Start: endPos, End: endPos}, NewText: ")"},
				}), true
			}
		}
		// Glued directly to a dot-prefixed token:
		// - `b OR.t.u.v` / `NOT.t.u.v` / `b OR.t.OR c` (parity-shifted `.t.`/`.f.`
		//   followed adjacently by an identifier): consume the leading `.` as the
		//   operator's closing dot (`b .OR. t.u.v`) and rewrite bound undeclared chains.
		// - `b OR.T.` / `b OR.5e1` / `NOT.7e2`: add a space after `.OR.` (no `..`);
		//   GetCodeActions refuses the fix if it introduces a new SeverityError.
		if tokIdx+1 < len(tokens) && tokens[tokIdx].Offset+tokens[tokIdx].RuneLen() == tokens[tokIdx+1].Offset &&
			strings.HasPrefix(tokens[tokIdx+1].Text, ".") {
			if extra, gluedParity := gluedParityChainEdits(tokens, tokIdx); gluedParity {
				editRange := d.Range
				editRange.End.Character++
				edits := append([]TextEdit{{Range: editRange, NewText: newText + " "}}, extra...)
				return quickFix(d, fmt.Sprintf("Replace '%s' with '%s'", tokens[tokIdx].Text, replacement), edits), true
			}
			return quickFix(d, fmt.Sprintf("Replace '%s' with '%s'", tokens[tokIdx].Text, replacement), []TextEdit{{Range: d.Range, NewText: newText + " "}}), true
		}
		return quickFix(d, fmt.Sprintf("Replace '%s' with '%s'", tokens[tokIdx].Text, replacement), []TextEdit{{Range: d.Range, NewText: newText}}), true

	case CodeNotPreferredOperator:
		if tokIdx < 0 {
			return CodeAction{}, false
		}
		if tokens[tokIdx].Text != "<>" && tokens[tokIdx].Text != "#" {
			return CodeAction{}, false
		}
		return quickFix(d, fmt.Sprintf("Replace '%s' with '!='", tokens[tokIdx].Text), []TextEdit{{Range: d.Range, NewText: "!="}}), true

	case CodeDotPropertyAccess:
		if tokIdx < 0 || !strings.HasPrefix(tokens[tokIdx].Text, ".") {
			return CodeAction{}, false
		}
		// `NOT.bDone` is the operator with its dots lost, not a member of
		// a variable NOT: as `NOT:bDone` it still fails (the SSL runner:
		// "Variable [NOT] is undefined!"), as `.NOT. bDone` it runs.
		if op, ok := logicalWordBefore(tokens, tokIdx); ok {
			// `.OR..NOT.b`: the dots before the word are two operators'
			// run together, and a fix that writes `.NOT.` leaves `..`
			// standing; which dots the author meant is theirs to say.
			if p := tokIdx - 2; p >= 0 && strings.Trim(tokens[p].Text, ".") == "" {
				return CodeAction{}, false
			}
			// `.NOT.` is unary prefix only; rewriting `<expr>.NOT.<expr>` or
			// `<expr> NOT.<expr>` into `<expr> .NOT. <expr>` adds unexpected_token.
			if op == "NOT" {
				if p := previousSignificantTokenIndex(tokens, tokIdx-2); p >= 0 &&
					(operandEnd(tokens[p]) || dotMemberEnds(tokens[p])) &&
					!bareLogicalOperatorPosition(tokens, p) {
					return CodeAction{}, false
				}
			}
			start := tokenToRange(tokens[tokIdx-1]).Start
			newText := "." + strings.ToUpper(tokens[tokIdx-1].Text) + ". "
			if prev := tokIdx - 2; prev >= 0 && tokens[prev].Type != lexer.TokenWhitespace && tokens[prev].Text != "(" {
				newText = " " + newText
				// `o.p.AND.b` lexes `.p.` before AND: its last dot is
				// the operator's, and goes with it (`o.p .AND. b`),
				// where `o:p. .AND. b` failed ("Property not found").
				if p := tokens[prev].Text; (tokens[prev].Type == lexer.TokenUnknown && len(p) > 2 && p[0] == '.' && strings.HasSuffix(p, ".")) || isParityShiftedDotKeyword(tokens, prev) {
					end := tokenEnd(tokens[prev])
					start = Position{Line: end.Line, Character: end.Character - 1}
				}
			}
			end := Position{Line: d.Range.Start.Line, Character: d.Range.Start.Character + 1}
			cmpEnd := -1
			if op == "NOT" {
				if e, hasCmp := negatedComparisonEnd(tokens, tokIdx); hasCmp {
					cmpEnd = e
					newText += "("
				}
			}
			edits := []TextEdit{{Range: Range{Start: start, End: end}, NewText: newText}}
			// `b AND.o.p` lexes `.o.` then `p`: the last dot is o's member
			// access, which the rule reports only after this fix, so the
			// fix takes it too (`b .AND. o:p`) where the file has o.
			if text := tokens[tokIdx].Text; len(text) > 2 && strings.HasSuffix(text, ".") && extractIdentifier(text[1:]) == text[1:len(text)-1] &&
				tokIdx+1 < len(tokens) && tokens[tokIdx+1].Type == lexer.TokenIdentifier &&
				!isGluedLogicalWord(tokens, tokIdx+1) && !isUnclosedLogicalOpAt(tokens, tokIdx+1) {
				declared, assigned := namesBoundIn(tokens)
				chain := dottedNameAfterLogicalWord(tokens, tokIdx)
				if !declared[chain] {
					if raw := dottedNameAfterLogicalWordOpt(tokens, tokIdx, false); declared[raw] {
						chain = raw
					}
				}
				if name := strings.ToLower(text[1 : len(text)-1]); !declared[chain] && (declared[name] || assigned[name] || name == "me" || name == "request" || name == "response") {
					if hasParityShiftedDotKeywordAhead(tokens, tokIdx) {
						edits = append(edits, parityChainColonEdits(tokens, tokIdx)...)
					} else {
						at := d.Range.Start.Character + len(text) - 1
						edits = append(edits, TextEdit{Range: Range{Start: Position{Line: d.Range.Start.Line, Character: at}, End: Position{Line: d.Range.Start.Line, Character: at + 1}}, NewText: ":"})
					}
				}
			}
			if trail := gluedTrailingOpEdits(tokens, tokIdx); len(trail) > 0 {
				edits = append(edits, trail...)
			}
			if cmpEnd >= 0 {
				endPos := negatedComparisonEndPos(tokens, cmpEnd)
				edits = append(edits, TextEdit{Range: Range{Start: endPos, End: endPos}, NewText: ")"})
				return quickFix(d, fmt.Sprintf("Replace '%s.' with '.%s.' around the comparison", tokens[tokIdx-1].Text, op), edits), true
			}
			return quickFix(d, fmt.Sprintf("Replace '%s.' with '.%s.'", tokens[tokIdx-1].Text, op), edits), true
		}
		// `o.p.AND.x` becomes `o:p.AND.x`, where SSL reads the dot as
		// part of the name p (diag.glued_logical_operator): no fix then.
		glued := tokens[tokIdx].Text
		for k := tokIdx + 1; k < len(tokens) && k <= tokIdx+3 && tokens[k].Type != lexer.TokenWhitespace; k++ {
			glued += tokens[k].Text
		}
		rest := strings.ToUpper(strings.TrimLeft(glued[1:], "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_"))
		if strings.HasPrefix(rest, ".AND.") || strings.HasPrefix(rest, ".OR.") || strings.HasPrefix(rest, ".NOT.") {
			return CodeAction{}, false
		}
		// `x.y := 5;` with no variable x in the file sets a variable named
		// x.y, and runs; `x:y` fails ("Variable [x] is undefined!" in the
		// SSL runner). The colon is offered only for a receiver the file
		// has (walking back across any preceding `.member` chain so
		// `ExecFunction(A.B .C)` on undeclared `A` is also refused), `Me`,
		// `Request`/`Response` (D4 ambients), or one a call, a subscript or
		// a member gives (`o:q.r`). So is a name after `.o.` where the file
		// has o (`b OR.o.r.s`), which this rule's fix makes a member
		// (`b .OR. o:r:s`).
		prev := previousSignificantTokenIndex(tokens, tokIdx-1)
		afterLogicalWord := false
		for prev >= 0 {
			if tokens[prev].Type == lexer.TokenIdentifier && prev > 1 &&
				tokens[prev-1].Type == lexer.TokenNumber && !strings.ContainsAny(tokens[prev-1].Text, ".eE") &&
				tokens[prev-1].Offset+tokens[prev-1].RuneLen() == tokens[prev].Offset &&
				tokens[prev-2].Offset+tokens[prev-2].RuneLen() == tokens[prev-1].Offset && dotMemberAt(tokens, prev-2) {
				prev = previousSignificantTokenIndex(tokens, prev-3)
				continue
			}
			if tokens[prev].Type == lexer.TokenNumber && !strings.ContainsAny(tokens[prev].Text, ".eE") &&
				prev > 0 && tokens[prev-1].Offset+tokens[prev-1].RuneLen() == tokens[prev].Offset && dotMemberAt(tokens, prev-1) {
				prev = previousSignificantTokenIndex(tokens, prev-2)
				continue
			}
			if tokens[prev].Type == lexer.TokenUnknown && dotMemberAt(tokens, prev) {
				prev = previousSignificantTokenIndex(tokens, prev-1)
				continue
			}
			if tokens[prev].Type == lexer.TokenIdentifier && prev > 0 && isParityShiftedDotKeyword(tokens, prev-1) &&
				tokens[prev-1].Offset+tokens[prev-1].RuneLen() == tokens[prev].Offset {
				return CodeAction{}, false
			}
			if tokens[prev].Type == lexer.TokenIdentifier && prev > 0 && dotMemberEnds(tokens[prev-1]) {
				if isGluedLogicalWord(tokens, prev) {
					if _, isOp := logicalWordBefore(tokens, prev+1); isOp {
						return CodeAction{}, false
					}
				}
				if _, isOp := logicalWordBefore(tokens, prev-1); isOp {
					afterLogicalWord = true
					break
				}
				prev = previousSignificantTokenIndex(tokens, prev-2)
				continue
			}
			break
		}
		if prev >= 0 && tokens[prev].Type == lexer.TokenKeyword {
			return CodeAction{}, false
		}
		if afterLogicalWord {
			declared, assigned := namesBoundIn(tokens)
			root := strings.ToLower(strings.Trim(tokens[prev-1].Text, "."))
			chain := dottedNameAfterLogicalWord(tokens, prev-1)
			if !declared[chain] {
				if raw := dottedNameAfterLogicalWordOpt(tokens, prev-1, false); declared[raw] {
					chain = raw
				}
			}
			if declared[chain] || (root != "me" && root != "request" && root != "response" && !declared[root] && !assigned[root]) {
				return CodeAction{}, false
			}
		} else if prev > 0 && tokens[prev].Type == lexer.TokenIdentifier && tokens[prev-1].Type == lexer.TokenUnknown &&
			strings.HasPrefix(tokens[prev-1].Text, ".") && tokens[prev-1].Offset+tokens[prev-1].RuneLen() == tokens[prev].Offset {
			return CodeAction{}, false
		} else if prev >= 0 && tokens[prev].Type == lexer.TokenIdentifier && !strings.EqualFold(tokens[prev].Text, "me") && !memberAt(tokens, prev) {
			declared, assigned := namesBoundIn(tokens)
			bound := func(name string) bool {
				lower := strings.ToLower(name)
				return declared[lower] || assigned[lower] || lower == "request" || lower == "response"
			}
			if !bound(tokens[prev].Text) {
				return CodeAction{}, false
			}
		}
		dotRange := Range{
			Start: d.Range.Start,
			End:   Position{Line: d.Range.Start.Line, Character: d.Range.Start.Character + 1},
		}
		edits := []TextEdit{{Range: dotRange, NewText: ":"}}
		// `o.Name.Length` lexes as `.Name.` then `Length`: the second dot
		// is this token's last character, and the rule reports it only
		// after this fix, so the fix takes it too.
		if text := tokens[tokIdx].Text; len(text) > 2 && strings.HasSuffix(text, ".") && extractIdentifier(text[1:]) == text[1:len(text)-1] &&
			tokIdx+1 < len(tokens) && tokens[tokIdx+1].Type == lexer.TokenIdentifier && !isUnclosedLogicalOpAt(tokens, tokIdx+1) {
			at := d.Range.Start.Character + len(text) - 1
			edits = append(edits, TextEdit{Range: Range{Start: Position{Line: d.Range.Start.Line, Character: at}, End: Position{Line: d.Range.Start.Line, Character: at + 1}}, NewText: ":"})
		}
		return quickFix(d, "Replace '.' with ':' for property access", edits), true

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
		return quickFix(d, "Remove C-style '*/' comment closer", []TextEdit{{Range: d.Range, NewText: cleaned}}), true

	case CodeSpacedSkipCommas:
		if hasCommentInRange(tokens, d.Range) {
			return CodeAction{}, false
		}
		commaCount := countTokensInRange(tokens, d.Range, lexer.TokenPunctuation, ",")
		if commaCount < 2 {
			return CodeAction{}, false
		}
		compact := strings.Repeat(",", commaCount)
		return quickFix(d, fmt.Sprintf("Tighten skip-commas to '%s'", compact), []TextEdit{{Range: d.Range, NewText: compact}}), true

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
		return quickFix(d, "Remove trailing skip-commas", []TextEdit{{Range: delRange, NewText: ""}}), true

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
		// Only a constructor the class has: `SSLExpando{}` and
		// `SSLRegex{}` do not compile.
		if !constants.ConstructorTakes(tokens[tokIdx].Text, argumentCount(tokens, openIdx)) {
			return CodeAction{}, false
		}
		return quickFix(d, fmt.Sprintf("Use curly braces for '%s{}'", tokens[tokIdx].Text), []TextEdit{
			{Range: tokenToRange(tokens[openIdx]), NewText: "{"},
			{Range: tokenToRange(tokens[closeIdx]), NewText: "}"},
		}), true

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
		// A comment between the name and `(` has no place in the rewrite,
		// which would drop it.
		for _, tok := range tokens[tokIdx+1 : openIdx] {
			if tok.Type == lexer.TokenComment {
				return CodeAction{}, false
			}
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
		return quickFix(d, fmt.Sprintf(`Convert to DoProc("%s", ...)`, proc.Name), []TextEdit{{Range: callRange, NewText: newText}}), true

	case CodeDoProcInClass:
		return buildDoProcInClassFix(d, text, tokens, tokIdx)

	case CodeUnqualifiedFieldRead, CodeUnqualifiedFieldAssignment:
		return buildQualifyFieldFix(d, tokens, procedures, tokIdx)

	case CodePreferExitCase:
		return buildPreferExitCaseFix(d, lines, docEOL, getTree())

	case CodeExecFunctionMissingQuotes:
		return buildQuoteNamespacePathFix(d, lines, tokens, tokIdx, isClassOnlyTarget)

	case CodeScientificNotation:
		if tokIdx < 0 {
			return CodeAction{}, false
		}
		m, ok := scientificNotationMatch(tokens, tokIdx)
		if !ok {
			return CodeAction{}, false
		}
		// Refuse auto-fixing when the replacement would introduce any new
		// SeverityError (`non_logical_condition`, `unexpected_token`,
		// `array_index_whole_number`, `step_zero_literal`, `mixed_type_operator`)
		// or when standing directly before a bare `AND`/`OR` (`:IF 7e2 OR b;`).
		if scientificBeforeBareLogicalOp(tokens, tokIdx, m.endIdx) ||
			scientificFixAddsError(text, tokens, tokIdx, m.endIdx, m.suggested, isDataSource) {
			return CodeAction{}, false
		}
		fullRange := Range{
			Start: tokenToRange(tokens[tokIdx]).Start,
			End:   tokenToRange(tokens[m.endIdx]).End,
		}
		return quickFix(d, fmt.Sprintf("Replace '%s' with '%s'", m.orig, m.suggested), []TextEdit{{Range: fullRange, NewText: m.suggested}}), true

	case CodeBareKeywordStatement:
		if tokIdx < 0 {
			return CodeAction{}, false
		}
		keyword := ":" + strings.ToUpper(tokens[tokIdx].Text)
		return quickFix(d, fmt.Sprintf("Replace '%s' with '%s'", tokens[tokIdx].Text, keyword), []TextEdit{{Range: d.Range, NewText: keyword}}), true

	case CodeCommentSwallowsCode:
		// It brings the code after the `*/` to life, which changes what
		// the script does: the author's to choose, never source.fixAll's.
		if tokIdx < 0 || tokens[tokIdx].Type != lexer.TokenComment {
			return CodeAction{}, false
		}
		closer := cStyleCloserIndex(tokens[tokIdx].Text)
		if closer < 0 {
			return CodeAction{}, false
		}
		upToCloser := tokens[tokIdx]
		upToCloser.Text = upToCloser.Text[:closer+len("*/")]
		at := tokenEnd(upToCloser)
		return CodeAction{
			Title:       "End the comment at its '*/' with ';'",
			Kind:        CodeActionKindQuickFix,
			Diagnostics: []Diagnostic{d},
			Edits:       []TextEdit{{Range: Range{Start: at, End: at}, NewText: ";"}},
		}, true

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

// buildQuoteNamespacePathFix wraps an unquoted dotted namespace path in double
// quotes (e.g. ExecFunction(Utils.Helper) -> ExecFunction("Utils.Helper")) when
// the path is single-line, contains no whitespace, comments, or quotes, and
// stands alone as the first argument (followed by ',' or ')').
func buildQuoteNamespacePathFix(d Diagnostic, lines []string, tokens []lexer.Token, startTokIdx int, isClassOnlyTarget func(target string) bool) (CodeAction, bool) {
	if startTokIdx < 0 || d.Range.Start.Line != d.Range.End.Line || d.Range.Start.Line < 0 || d.Range.Start.Line >= len(lines) {
		return CodeAction{}, false
	}
	if hasCommentInRange(tokens, d.Range) {
		return CodeAction{}, false
	}
	lineRunes := []rune(strings.TrimSuffix(lines[d.Range.Start.Line], "\r"))
	if d.Range.Start.Character < 0 || d.Range.End.Character > len(lineRunes) || d.Range.End.Character <= d.Range.Start.Character {
		return CodeAction{}, false
	}
	raw := string(lineRunes[d.Range.Start.Character:d.Range.End.Character])
	if strings.ContainsAny(raw, " \t\r\n\"'[]") || strings.HasPrefix(raw, ".") || strings.HasSuffix(raw, ".") || strings.Contains(raw, "..") {
		return CodeAction{}, false
	}
	bound := boundNamesMap(tokens)
	if isKnownReceiverName(tokens[startTokIdx].Text, bound) || isKnownReceiverName(raw, bound) {
		return CodeAction{}, false
	}
	// Do not quote `ExecFunction(Category.Class)` when the target resolves
	// exclusively to a `:CLASS` file in the workspace — quoting it would
	// introduce `execfunction_class_target` (A13).
	if isClassOnlyTarget != nil {
		if openIdx := previousSignificantTokenIndex(tokens, startTokIdx-1); openIdx >= 0 && tokens[openIdx].Text == "(" {
			if calleeIdx := previousSignificantTokenIndex(tokens, openIdx-1); calleeIdx >= 0 &&
				tokens[calleeIdx].Type == lexer.TokenIdentifier && strings.EqualFold(tokens[calleeIdx].Text, "ExecFunction") &&
				isClassOnlyTarget(raw) {
				return CodeAction{}, false
			}
		}
	}
	// Verify the unquoted path ends cleanly at ',' or ')' (so expressions like
	// `ExecFunction(Utils.Helper + sSuffix)` or `ExecFunction(o.GetName())` are never quoted).
	lastIdx := startTokIdx
	for k := startTokIdx + 1; k < len(tokens); k++ {
		tr := tokenToRange(tokens[k])
		if comparePositions(tr.Start, d.Range.End) >= 0 {
			break
		}
		lastIdx = k
	}
	after := nextSignificantToken(tokens, lastIdx+1)
	if after < 0 || tokens[after].Type != lexer.TokenPunctuation || (tokens[after].Text != "," && tokens[after].Text != ")") {
		return CodeAction{}, false
	}
	return quickFix(d, fmt.Sprintf(`Quote namespace path as "%s"`, raw), []TextEdit{{Range: d.Range, NewText: `"` + raw + `"`}}), true
}

func buildCreateUdObjectFix(d Diagnostic, text string, tokens []lexer.Token, argTokIdx int) (CodeAction, bool) {
	if argTokIdx < 0 || tokens[argTokIdx].Type != lexer.TokenString {
		return CodeAction{}, false
	}
	// Walk back past '(' to CreateUdObject.
	openIdx := previousSignificantTokenIndex(tokens, argTokIdx-1)
	if openIdx < 0 || tokens[openIdx].Text != "(" {
		return CodeAction{}, false
	}
	calleeIdx := previousSignificantTokenIndex(tokens, openIdx-1)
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
		// CreateUdObject() makes an SSLExpando, which has no curly form;
		// another class only one its constructors have.
		switch {
		case strings.EqualFold(className, "SSLExpando"):
			newText = "CreateUdObject()"
		case constants.ConstructorTakes(className, 0):
			newText = canonicalClass + "{}"
		default:
			return CodeAction{}, false
		}
	} else if arrOpen, arrClose, ok := arrayArgument(tokens, nextIdx, closeIdx); ok {
		// The second argument must be a brace array literal `{...}` to
		// rewrite safely (A9).
		keptFrom, keptTo = arrOpen, arrClose
		if !constants.ConstructorTakes(className, argumentCount(tokens, arrOpen)) {
			return CodeAction{}, false
		}
		inner := strings.TrimSpace(sliceBetweenTokens(text, tokens[arrOpen], tokens[arrClose]))
		newText = fmt.Sprintf("%s{%s}", canonicalClass, inner)
	} else {
		return CodeAction{}, false
	}
	return callRewrite(d, tokens, calleeIdx, keptFrom, keptTo, closeIdx, newText)
}

// arrayArgument finds, after the comma at comma, a brace array literal
// that is a call's last argument, the call closing at closeIdx.
func arrayArgument(tokens []lexer.Token, comma, closeIdx int) (open, close int, ok bool) {
	if comma < 0 || tokens[comma].Text != "," {
		return 0, 0, false
	}
	open = nextSignificantToken(tokens, comma+1)
	if open < 0 || tokens[open].Text != "{" {
		return 0, 0, false
	}
	close = findMatchingDelimiter(tokens, open, "{", "}")
	if close < 0 || nextSignificantToken(tokens, close+1) != closeIdx {
		return 0, 0, false
	}
	return open, close, true
}

// callRewrite replaces the call from tokens from to closeIdx with
// newText, unless a comment there outside keptFrom..keptTo, the arguments
// it copies, would be lost.
func callRewrite(d Diagnostic, tokens []lexer.Token, from, keptFrom, keptTo, closeIdx int, newText string) (CodeAction, bool) {
	if hasCommentBetween(tokens, from, keptFrom, keptTo, closeIdx) {
		return CodeAction{}, false
	}
	callRange := Range{
		Start: tokenToRange(tokens[from]).Start,
		End:   tokenToRange(tokens[closeIdx]).End,
	}
	return quickFix(d, fmt.Sprintf("Replace with '%s'", newText), []TextEdit{{Range: callRange, NewText: newText}}), true
}

// takesTheBuilder reports whether the lowercase `:parameters` at pos in
// an SSL data source, written in capitals, would be one the data source
// builder takes and fails on, as it reads the first in capitals: a
// helper's before the data source's own, or one with no inline defaults.
// Written so, the data source has more of the builder's findings.
func takesTheBuilder(text string, tokens []lexer.Token, pos Position) bool {
	for _, t := range tokens {
		if t.Type != lexer.TokenKeyword || tokenToRange(t).Start != pos {
			continue
		}
		if !strings.EqualFold(t.Text, ":PARAMETERS") {
			return false
		}
		runes := []rune(text)
		end := t.Offset + t.RuneLen()
		if t.Offset < 0 || end > len(runes) {
			return false
		}
		upper := string(runes[:t.Offset]) + ":PARAMETERS" + string(runes[end:])
		return len(checkDataSourceParameterDefaults(lexer.NewLexer(upper).Tokenize(), true, "")) >
			len(checkDataSourceParameterDefaults(tokens, true, ""))
	}
	return false
}

// argumentCount is how many items the list that the bracket at open
// starts holds: its top-level commas, and one more unless it is empty.
func argumentCount(tokens []lexer.Token, open int) int {
	n, depth, empty := 1, 0, true
	for _, t := range tokens[open+1:] {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if t.Type == lexer.TokenPunctuation {
			switch t.Text {
			case "(", "{", "[":
				depth++
			case ")", "}", "]":
				if depth == 0 {
					if empty {
						return 0
					}
					return n
				}
				depth--
			case ",":
				if depth == 0 {
					n++
				}
			}
		}
		empty = false
	}
	return n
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
	} else if arrOpen, arrClose, ok := arrayArgument(tokens, nextIdx, closeIdx); ok {
		keptFrom, keptTo = arrOpen, arrClose
		inner := strings.TrimSpace(sliceBetweenTokens(text, tokens[arrOpen], tokens[arrClose]))
		newText = fmt.Sprintf("Me:%s(%s)", target, inner)
	} else {
		return CodeAction{}, false
	}
	return callRewrite(d, tokens, doProcIdx, keptFrom, keptTo, closeIdx, newText)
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
		if prev := previousSignificantTokenIndex(tokens, i-1); prev >= 0 && strings.EqualFold(tokens[prev].Text, ":FOR") {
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
					tokens[next].Type == lexer.TokenNumber || tokens[next].Text == "*" ||
					// A placeholder: `SELECT @nA AS v`, `SELECT ?sA? ...`.
					strings.HasPrefix(tokens[next].Text, "@") || strings.HasPrefix(tokens[next].Text, "?")) {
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

func buildSuppressionAction(d Diagnostic, lines []string, docEOL string, tokens []lexer.Token, isDataSource bool) (CodeAction, bool) {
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

	// A data source's builder ends `:PARAMETERS` and `:DEFAULT` at the
	// first `;`, a comment's among them (the SSL runner: "No default value
	// for one or more parameters"), so a line inside such a list takes the
	// form for the whole file. The list runs to that `;`, whatever its
	// defaults are: `.T.`, NIL or `.AND.` included.
	if isDataSource {
		for i, t := range tokens {
			if t.Type != lexer.TokenKeyword || !strings.EqualFold(t.Text, ":PARAMETERS") && !strings.EqualFold(t.Text, ":DEFAULT") || t.Line-1 >= anchor {
				continue
			}
			end := i + 1
			for end < len(tokens) && tokens[end].Type != lexer.TokenEOF && (tokens[end].Type != lexer.TokenPunctuation || tokens[end].Text != ";") {
				end++
			}
			if anchor <= tokens[min(end, len(tokens)-1)].Line-1 {
				return fileForm()
			}
		}
	}

	// A line before the one that closes an inline-code body, code after
	// `:ENDINLINECODE;`, would stand in the body, which is text the code
	// reads (the SSL runner: GetInlineCode gains the comment) and where it
	// suppresses nothing; the fix is the form for the whole file.
	if inline := InlineCodeLines(tokens); inline(anchor+1) || slices.ContainsFunc(tokens, func(t lexer.Token) bool {
		return t.Line == anchor+1 && t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":ENDINLINECODE")
	}) {
		return fileForm()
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
			// Nor in a string, comment or region body, where it would be
			// text; the file form suppresses it all the same (A5).
			return fileForm()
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
			// Match applySuppressionComments (D3): a directive must open the comment
			// body and end at a delimiter (whitespace, `;`, or EOF); prose or
			// extended names like `@ssl-disable-next-line-extra` are ignored.
			commentBody := strings.TrimLeft(strings.TrimPrefix(t.Text, "/*"), " \t")
			tail, ok := hasDirectivePrefix(commentBody, "@ssl-disable-next-line")
			if !ok {
				continue
			}
			idx := len(t.Text) - len(commentBody)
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
	if canonical, ok := constants.CanonicalClassName(name); ok {
		return canonical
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

// forOpenAt reports whether the innermost block open before tokens[at] is
// a :FOR, which a `:NEXT` there would end.
func forOpenAt(tokens []lexer.Token, at int) bool {
	ends := map[string]string{"ENDIF": "IF", "ENDWHILE": "WHILE", "NEXT": "FOR", "ENDFOR": "FOR", "ENDCASE": "BEGINCASE",
		"ENDINLINECODE": "BEGININLINECODE", "ENDTRY": "TRY", "ENDPROC": "PROCEDURE", "ENDREGION": "REGION"}
	starts := map[string]bool{}
	for _, s := range ends {
		starts[s] = true
	}
	var stack []string
	for _, t := range tokens[:at] {
		if t.Type != lexer.TokenKeyword {
			continue
		}
		word := strings.ToUpper(strings.TrimPrefix(t.Text, ":"))
		if starts[word] {
			stack = append(stack, word)
		} else if start, ok := ends[word]; ok && len(stack) > 0 && stack[len(stack)-1] == start {
			stack = stack[:len(stack)-1]
		}
	}
	return len(stack) > 0 && stack[len(stack)-1] == "FOR"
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

// negatedComparisonEnd returns the last token of a comparison that starts
// at from, when the operand there is compared (`n == 1`, `a.b <> "x"`): the
// right side runs to the next AND or OR, `;`, `,` or closing bracket at its
// own depth.
func negatedComparisonEnd(tokens []lexer.Token, from int) (int, bool) {
	depth, compared, last := 0, false, -1
	for i := from; i < len(tokens); i++ {
		t := tokens[i]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		upper := strings.ToUpper(t.Text)
		switch {
		case t.Text == "(" || t.Text == "[" || t.Text == "{":
			depth++
		case t.Text == ")" || t.Text == "]" || t.Text == "}":
			if depth == 0 {
				return last, compared && last >= 0
			}
			depth--
		case depth == 0 && (t.Text == ";" || t.Text == "," || t.Type == lexer.TokenEOF || t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":") ||
			upper == ".AND." || upper == ".OR." || isNegatedComparisonStopOp(tokens, i)):
			return last, compared && last >= 0
		case depth == 0 && t.Type == lexer.TokenOperator && isComparisonOperator(t.Text):
			compared = true
		}
		last = i
	}
	return last, compared && last >= 0
}

// negatedComparisonEndPos returns the insertion point for the closing `)` of a
// negated comparison ending at tokens[endIdx]. When tokens[endIdx] is a
// dot-ended token glued directly to a trailing logical operator (`o.p.OR b`,
// `o.p.AND.b`), the trailing `.` belongs to that operator so `)` goes before it.
func negatedComparisonEndPos(tokens []lexer.Token, endIdx int) Position {
	pos := tokenEnd(tokens[endIdx])
	if endIdx+1 < len(tokens) && tokens[endIdx].Offset+tokens[endIdx].RuneLen() == tokens[endIdx+1].Offset {
		prev := tokens[endIdx]
		prevDotEnded := (prev.Type == lexer.TokenUnknown && strings.HasSuffix(prev.Text, ".")) ||
			isParityShiftedDotKeyword(tokens, endIdx)
		if prevDotEnded && isNegatedComparisonStopOp(tokens, endIdx+1) {
			pos.Character--
		}
	}
	return pos
}

// declaredDottedEndingAt reports whether tokens[i] is the trailing segment of a
// host-code declared dotted variable (`:DECLARE o.p.AND;`, `NOT.o.p.AND + 1 == 2`,
// `NOT o.p.AND + 1 == 2`).
func declaredDottedEndingAt(tokens []lexer.Token, i int) bool {
	if i <= 0 {
		return false
	}
	start := i
	for start > 0 {
		prev, cur := tokens[start-1], tokens[start]
		if prev.Offset+prev.RuneLen() != cur.Offset {
			break
		}
		if prev.Type == lexer.TokenIdentifier && isGluedLogicalWord(tokens, start-1) {
			break
		}
		if cur.Type == lexer.TokenUnknown && strings.HasPrefix(cur.Text, ".") {
			if _, isOp := logicalWordBefore(tokens, start); isOp {
				break
			}
		}
		if isDotChainToken(prev) || isParityShiftedDotKeyword(tokens, start-1) {
			start--
			continue
		}
		break
	}
	if start == i {
		return false
	}
	var b strings.Builder
	for k := start; k <= i; k++ {
		b.WriteString(tokens[k].Text)
	}
	cand := strings.ToLower(strings.TrimPrefix(b.String(), "."))
	return declaredNamesOf(tokens)[cand]
}

// isNegatedComparisonStopOp reports whether tokens[i] is an unquoted logical
// AND/OR boundary that ends a negated comparison (`NOT n == 1 AND b`,
// `NOT.n == 1 AND.b`, `NOT.n == 1 .OR b`, `NOT.o.p.q.AND.b == 1`), while
// ignoring colon-accessed members (`o:OR`, `o:AND`) and host-code declared
// variables named `OR`/`AND` or dotted `o.p.AND` (excluding :BEGININLINECODE
// bodies per D23).
func isNegatedComparisonStopOp(tokens []lexer.Token, i int) bool {
	if tokens[i].Type == lexer.TokenUnknown && strings.HasPrefix(tokens[i].Text, ".") {
		u := strings.ToUpper(tokens[i].Text[1:])
		if u == "AND" || u == "OR" {
			if declaredDottedEndingAt(tokens, i) {
				return false
			}
			return isUnclosedLogicalOpAt(tokens, i)
		}
		return false
	}
	if tokens[i].Type != lexer.TokenIdentifier || memberAt(tokens, i) {
		return false
	}
	upper := strings.ToUpper(tokens[i].Text)
	if upper != "AND" && upper != "OR" {
		return false
	}
	if declaredDottedEndingAt(tokens, i) {
		return false
	}
	if hasHostDeclaration(tokens, upper) {
		return false
	}
	if bareLogicalOperatorPosition(tokens, i) || isUnclosedLogicalOpAt(tokens, i) {
		return true
	}
	if i+1 < len(tokens) && tokens[i].Offset+tokens[i].RuneLen() == tokens[i+1].Offset &&
		((tokens[i+1].Type == lexer.TokenUnknown && strings.HasPrefix(tokens[i+1].Text, ".")) || isParityShiftedDotKeyword(tokens, i+1)) {
		return true
	}
	return false
}

// hasHostDeclaration reports whether any host-code declaration in tokens
// (excluding :BEGININLINECODE bodies per D23) names target case-insensitively.
func hasHostDeclaration(tokens []lexer.Token, target string) bool {
	inline := InlineBodyAt(tokens)
	for _, d := range parser.CollectDeclarations(tokens) {
		for _, v := range d.Names {
			if inline(Position{Line: v.Line - 1, Character: v.Column - 1}) {
				continue
			}
			if strings.EqualFold(v.Name, target) {
				return true
			}
		}
	}
	return false
}

// isComparisonOperator reports whether op compares two values.
func isComparisonOperator(op string) bool {
	switch op {
	case "==", "=", "<>", "!=", "#", "<", ">", "<=", ">=", "$":
		return true
	}
	return false
}

// logicalWordBefore reports whether the token right before the one at i
// is a bare NOT, AND or OR that no host-code declaration in the file names
// (excluding :BEGININLINECODE bodies per D23): the operator written without its dots.
func logicalWordBefore(tokens []lexer.Token, i int) (string, bool) {
	if i < 1 || tokens[i-1].Type != lexer.TokenIdentifier || memberAt(tokens, i-1) {
		return "", false
	}
	op := strings.ToUpper(tokens[i-1].Text)
	if op != "NOT" && op != "AND" && op != "OR" {
		return "", false
	}
	if hasHostDeclaration(tokens, op) {
		return "", false
	}
	return op, true
}
