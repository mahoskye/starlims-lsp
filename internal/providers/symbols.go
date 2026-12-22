package providers

import (
	"fmt"
	"regexp"
	"sort"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// SymbolKind represents the kind of a symbol.
type SymbolKind int

const (
	SymbolKindFile          SymbolKind = 1
	SymbolKindModule        SymbolKind = 2
	SymbolKindNamespace     SymbolKind = 3
	SymbolKindPackage       SymbolKind = 4
	SymbolKindClass         SymbolKind = 5
	SymbolKindMethod        SymbolKind = 6
	SymbolKindProperty      SymbolKind = 7
	SymbolKindField         SymbolKind = 8
	SymbolKindConstructor   SymbolKind = 9
	SymbolKindEnum          SymbolKind = 10
	SymbolKindInterface     SymbolKind = 11
	SymbolKindFunction      SymbolKind = 12
	SymbolKindVariable      SymbolKind = 13
	SymbolKindConstant      SymbolKind = 14
	SymbolKindString        SymbolKind = 15
	SymbolKindNumber        SymbolKind = 16
	SymbolKindBoolean       SymbolKind = 17
	SymbolKindArray         SymbolKind = 18
	SymbolKindObject        SymbolKind = 19
	SymbolKindKey           SymbolKind = 20
	SymbolKindNull          SymbolKind = 21
	SymbolKindEnumMember    SymbolKind = 22
	SymbolKindStruct        SymbolKind = 23
	SymbolKindEvent         SymbolKind = 24
	SymbolKindOperator      SymbolKind = 25
	SymbolKindTypeParameter SymbolKind = 26
)

// DocumentSymbol represents a symbol in a document.
type DocumentSymbol struct {
	Name           string
	Detail         string
	Kind           SymbolKind
	Range          Range
	SelectionRange Range
	Children       []DocumentSymbol
}

// FoldingRange represents a folding range in a document.
type FoldingRange struct {
	StartLine int
	EndLine   int
	Kind      string // "comment", "imports", "region"
}

// RegionInfo contains information about a region.
type RegionInfo struct {
	Name      string
	StartLine int
	EndLine   int
	// NameLine (1-based), NameColumn (0-based), and NameLength (runes) locate
	// the region's name on its opening marker — the `region` keyword itself for
	// an unnamed region. NameLine may differ from StartLine when the marker
	// comment spans multiple lines (e.g. `/*\nregion Foo;`).
	NameLine   int
	NameColumn int
	NameLength int
	// End is the position just after the closing marker, or the end of the
	// text for a region that is not closed. EndLine is the line folding
	// ends on, which is the marker's last line.
	End Position
}

type regionEvent struct {
	Line       int
	Name       string
	IsStart    bool
	NameLine   int
	NameColumn int
	NameLength int
	// End is the position just after a closing marker.
	End Position
}

// GetDocumentSymbolsFromTokens returns document symbols from cached tokens/AST.
func GetDocumentSymbolsFromTokens(tokens []lexer.Token, ast *parser.Node) []DocumentSymbol {
	if len(tokens) == 0 {
		return nil
	}

	p := parser.NewParser(tokens)
	if ast == nil {
		ast = p.Parse()
	}

	return buildDocumentSymbols(tokens, ast, p)
}

func buildDocumentSymbols(tokens []lexer.Token, ast *parser.Node, p *parser.Parser) []DocumentSymbol {
	// Extract all elements first
	inline := InlineBodyAt(tokens)
	allProcs := p.ExtractProcedures(ast)
	procedures := make([]parser.ProcedureInfo, 0, len(allProcs))
	for _, proc := range allProcs {
		if inline(ProcedureNameRange(tokens, proc).Start) {
			continue
		}
		procedures = append(procedures, proc)
	}
	variables := p.ExtractVariables()
	regions := ExtractRegions(tokens)
	spans := buildProcSpans(tokens, procedures)
	procsOnLine := map[int]int{}
	for _, proc := range procedures {
		procsOnLine[proc.StartLine]++
	}

	// The parameters in line order, so each procedure finds its own by a
	// search rather than a walk over every variable of the file.
	var params []parser.VariableInfo
	for _, v := range variables {
		if v.Scope == parser.ScopeParameter && !inline(Position{Line: v.Line - 1, Character: v.Column - 1}) {
			params = append(params, v)
		}
	}
	sort.SliceStable(params, func(a, b int) bool {
		if params[a].Line != params[b].Line {
			return params[a].Line < params[b].Line
		}
		return params[a].Column < params[b].Column
	})

	// Build procedure symbols
	spanByProc := make(map[*parser.ProcedureInfo]*procSpan, len(spans))
	for j := range spans {
		spanByProc[spans[j].proc] = &spans[j]
	}
	procSymbols := make([]DocumentSymbol, 0, len(procedures))
	for i := range procedures {
		proc := procedures[i]
		span := spanByProc[&procedures[i]]
		startChar := 0
		if span != nil && procsOnLine[proc.StartLine] > 1 {
			startChar = span.startCol - 1
		}
		procSymbol := DocumentSymbol{
			Name: proc.Name,
			Kind: SymbolKindFunction,
			Range: Range{
				Start: Position{Line: proc.StartLine - 1, Character: startChar},
				End:   procedureEnd(tokens, proc),
			},
			SelectionRange: ProcedureNameRange(tokens, proc),
			Children:       nil,
		}

		// Parameter children come from statement-based declaration
		// resolution, so a bare `:PARAMETERS` with its names on the
		// following lines still yields them, each ranged over its own name
		// (issue #255). The procedure's extracted parameter list is the
		// fallback when no declaration info is available.
		var paramNames []string
		first := sort.Search(len(params), func(k int) bool { return params[k].Line >= proc.StartLine })
		for _, v := range params[first:] {
			if v.Line > proc.EndLine {
				break
			}
			if span != nil && !procSpanContains(*span, v.Line, v.Column) {
				continue
			}
			paramNames = append(paramNames, v.Name)
			nameRange := Range{
				Start: Position{Line: v.Line - 1, Character: v.Column - 1},
				End:   Position{Line: v.Line - 1, Character: v.Column - 1 + len(v.Name)},
			}
			procSymbol.Children = append(procSymbol.Children, DocumentSymbol{
				Name:           v.Name,
				Kind:           SymbolKindVariable,
				Range:          nameRange,
				SelectionRange: nameRange,
				Detail:         "parameter",
			})
		}
		if len(paramNames) == 0 {
			paramNames = proc.Parameters
			for _, param := range proc.Parameters {
				approx := Range{
					Start: Position{Line: proc.StartLine - 1, Character: startChar},
					End:   Position{Line: proc.StartLine - 1, Character: startChar + len(param)},
				}
				procSymbol.Children = append(procSymbol.Children, DocumentSymbol{
					Name:           param,
					Kind:           SymbolKindVariable,
					Range:          approx,
					SelectionRange: approx,
					Detail:         "parameter",
				})
			}
		}
		if len(paramNames) > 0 {
			procSymbol.Detail = fmt.Sprintf("(%s)", strings.Join(paramNames, ", "))
		}

		procSymbols = append(procSymbols, procSymbol)
	}

	// Build public variable symbols
	varSymbols := make([]DocumentSymbol, 0)
	for _, v := range variables {
		if v.Scope == parser.ScopePublic && !inline(Position{Line: v.Line - 1, Character: v.Column - 1}) {
			varSymbols = append(varSymbols, DocumentSymbol{
				Name: v.Name,
				Kind: SymbolKindVariable,
				Range: Range{
					Start: Position{Line: v.Line - 1, Character: v.Column - 1},
					End:   Position{Line: v.Line - 1, Character: v.Column - 1 + len(v.Name)},
				},
				SelectionRange: Range{
					Start: Position{Line: v.Line - 1, Character: v.Column - 1},
					End:   Position{Line: v.Line - 1, Character: v.Column - 1 + len(v.Name)},
				},
				Detail: "public variable",
			})
		}
	}

	// Regions nest: each region's parent is the innermost other region that
	// contains it, and each procedure or public belongs to the innermost
	// region containing it — so a symbol appears exactly once (issue #255).
	sort.SliceStable(regions, func(a, b int) bool {
		if regions[a].StartLine != regions[b].StartLine {
			return regions[a].StartLine < regions[b].StartLine
		}
		return regions[a].EndLine > regions[b].EndLine
	})
	// With regions sorted outer-before-inner, the innermost container of a
	// span is the LAST region in order that contains it; a region's parent
	// can only come before it.
	innermost := func(startLine, endLine, limit int) int {
		best := -1
		for r := 0; r < limit; r++ {
			if regions[r].StartLine <= startLine && endLine <= regions[r].EndLine {
				best = r
			}
		}
		return best
	}

	regionParent := make([]int, len(regions))
	for r := range regions {
		regionParent[r] = innermost(regions[r].StartLine, regions[r].EndLine, r)
	}
	procRegion := make([]int, len(procSymbols))
	for i := range procSymbols {
		// By the lines folding uses: a range may end a line further on.
		procRegion[i] = innermost(procedures[i].StartLine, procedures[i].EndLine, len(regions))
	}
	varRegion := make([]int, len(varSymbols))
	for i, varSym := range varSymbols {
		line := varSym.Range.Start.Line + 1
		varRegion[i] = innermost(line, line, len(regions))
	}

	var buildRegion func(r int) DocumentSymbol
	buildRegion = func(r int) DocumentSymbol {
		region := regions[r]
		nameLine := region.NameLine
		if nameLine <= 0 {
			nameLine = region.StartLine
		}
		sym := DocumentSymbol{
			Name: region.Name,
			Kind: SymbolKindNamespace,
			Range: Range{
				Start: Position{Line: region.StartLine - 1, Character: 0},
				End:   region.End,
			},
			SelectionRange: Range{
				Start: Position{Line: nameLine - 1, Character: region.NameColumn},
				End:   Position{Line: nameLine - 1, Character: region.NameColumn + region.NameLength},
			},
			Detail: "region",
		}
		for i, procSym := range procSymbols {
			if procRegion[i] == r {
				sym.Children = append(sym.Children, procSym)
			}
		}
		for i, varSym := range varSymbols {
			if varRegion[i] == r {
				sym.Children = append(sym.Children, varSym)
			}
		}
		for child := range regions {
			if regionParent[child] == r {
				sym.Children = append(sym.Children, buildRegion(child))
			}
		}
		return sym
	}

	// Build final result: ungrouped procedures, ungrouped publics, then the
	// top-level region containers (which now hold their children).
	var symbols []DocumentSymbol
	for i, procSym := range procSymbols {
		if procRegion[i] < 0 {
			symbols = append(symbols, procSym)
		}
	}
	for i, varSym := range varSymbols {
		if varRegion[i] < 0 {
			symbols = append(symbols, varSym)
		}
	}
	for r := range regions {
		if regionParent[r] < 0 {
			symbols = append(symbols, buildRegion(r))
		}
	}

	return symbols
}

// procedureEnd returns the position just after the statement that ends
// proc: the `;` of its :ENDPROC, or the keyword itself while the `;` is not
// typed yet. A procedure with no :ENDPROC runs to the end of the text, as
// its EndLine does. An editor asks which symbol's range holds the caret, so
// a range that stopped at the start of the :ENDPROC line left that line
// outside its own procedure.
func procedureEnd(tokens []lexer.Token, proc parser.ProcedureInfo) Position {
	// The :ENDPROC that ends proc is the first one after its header, ignoring
	// stored text inside :BEGININLINECODE blocks.
	inline := InlineBodyAt(tokens)
	kw, hasKW := procedureKeywordToken(proc)
	header := -1
	for i := firstTokenOnLine(tokens, proc.StartLine); i < len(tokens); i++ {
		token := tokens[i]
		if token.Line > proc.EndLine {
			break
		}
		if token.Type != lexer.TokenKeyword || inline(tokenToRange(token).Start) {
			continue
		}
		switch strings.ToUpper(strings.TrimPrefix(token.Text, ":")) {
		case "PROCEDURE":
			if header < 0 && token.Line == proc.StartLine {
				if hasKW && token.Column != kw.Column {
					continue
				}
				if name := nextSignificantToken(tokens, i+1); name >= 0 && strings.EqualFold(parser.WrittenName(tokens, name), proc.Name) {
					header = i
				}
			}
		case "ENDPROC":
			if header < 0 {
				continue
			}
			if next := nextSignificantToken(tokens, i+1); next >= 0 && tokens[next].Type == lexer.TokenPunctuation && tokens[next].Text == ";" {
				return tokenEnd(tokens[next])
			}
			return tokenEnd(token)
		}
	}
	return textEnd(tokens)
}

// firstTokenOnLine returns the index of the first token that starts on line
// (1-based) or later. Tokens are in source order, so it is found by binary
// search: every procedure of a file looks up its own header, and a walk
// from the start for each was quadratic in the file.
func firstTokenOnLine(tokens []lexer.Token, line int) int {
	return sort.Search(len(tokens), func(i int) bool { return tokens[i].Line >= line })
}

// textEnd returns the position just after the last character the tokens
// were read from.
func textEnd(tokens []lexer.Token) Position {
	for i := len(tokens) - 1; i >= 0; i-- {
		if tokens[i].Type != lexer.TokenEOF {
			return tokenEnd(tokens[i])
		}
	}
	return Position{}
}

// ProcedureNameRange returns the range covering exactly the procedure's
// name on its declaration line, in characters — not the :PROCEDURE
// keyword, whitespace, or the trailing semicolon (spec
// feature.document_symbols/A4): where a jump to the procedure lands, in its
// own file or from another one. Falls back to a start-of-line range when
// the name token cannot be located.
func ProcedureNameRange(tokens []lexer.Token, proc parser.ProcedureInfo) Range {
	kw, hasKW := procedureKeywordToken(proc)
	var inline func(Position) bool
	if !hasKW {
		inline = InlineBodyAt(tokens)
	}
	for i := firstTokenOnLine(tokens, proc.StartLine); i < len(tokens) && tokens[i].Line == proc.StartLine; i++ {
		token := tokens[i]
		if token.Type != lexer.TokenKeyword ||
			!strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "PROCEDURE") {
			continue
		}
		if hasKW {
			if token.Column != kw.Column {
				continue
			}
		} else if inline(tokenToRange(token).Start) {
			continue
		}
		for j := i + 1; j < len(tokens); j++ {
			next := tokens[j]
			if next.Type == lexer.TokenWhitespace || next.Type == lexer.TokenComment {
				continue
			}
			// A dotted name is written whole (`:PROCEDURE A.B`).
			if next.Type == lexer.TokenIdentifier && strings.EqualFold(parser.WrittenName(tokens, j), proc.Name) {
				r := tokenToRange(next)
				r.End.Character = r.Start.Character + utf8.RuneCountInString(proc.Name)
				return r
			}
			break
		}
	}
	return Range{
		Start: Position{Line: proc.StartLine - 1, Character: 0},
		End:   Position{Line: proc.StartLine - 1, Character: len(proc.Name)},
	}
}

// ExtractRegions pairs the region comment markers in tokens the way folding
// does (feature.folding A5): each closer ends the innermost open region, and
// a region left open runs to the last line. Lines are 1-based.
var (
	regionStartMarkerRe = regexp.MustCompile(`(?i)^/\*\s*region\b\s*(.*?)(?:\s*;?\s*)?$`)
	regionEndMarkerRe   = regexp.MustCompile(`(?i)^/\*\s*endregion\b`)
)

func isRegionMarkerComment(text string) bool {
	trimmed := strings.TrimSpace(strings.TrimSuffix(text, ";"))
	return regionStartMarkerRe.MatchString(trimmed) || regionEndMarkerRe.MatchString(trimmed)
}

func ExtractRegions(tokens []lexer.Token) []RegionInfo {
	var events []regionEvent
	lastLine := 0

	// Match region comments, handling optional trailing semicolon and whitespace.
	// SSL comments are: /* comment text ;
	regionStartPattern := regionStartMarkerRe
	regionEndPattern := regionEndMarkerRe

	inline := InlineBodyAt(tokens)
	for _, token := range tokens {
		if token.Type != lexer.TokenEOF {
			endLine := token.Line + strings.Count(token.Text, "\n")
			if endLine > lastLine {
				lastLine = endLine
			}
		}

		if token.Type == lexer.TokenComment && !inline(tokenToRange(token).Start) {
			text := strings.TrimSuffix(token.Text, ";")
			text = strings.TrimSpace(text)

			if matches := regionStartPattern.FindStringSubmatch(text); matches != nil {
				name := strings.TrimSpace(matches[1])
				name = strings.TrimSuffix(name, ";")
				name = strings.TrimSpace(name)
				// Locate the name (or, unnamed, the `region` keyword) within
				// the marker for an exact selection range.
				located := name
				if name == "" {
					name = "Region"
					located = ""
				}
				nameLine, col, length := regionNameSpanPos(token, located)
				events = append(events, regionEvent{Line: token.Line, Name: name, IsStart: true, NameLine: nameLine, NameColumn: col, NameLength: length})
				continue
			}

			if regionEndPattern.MatchString(text) {
				endLine := token.Line + strings.Count(token.Text, "\n")
				events = append(events, regionEvent{Line: endLine, IsStart: false, End: tokenEnd(token)})
			}
		}
	}

	var regions []RegionInfo
	type stackItem struct {
		name      string
		startLine int
		nameLine  int
		nameCol   int
		nameLen   int
	}
	var regionStack []stackItem

	for _, event := range events {
		if event.IsStart {
			regionStack = append(regionStack, stackItem{name: event.Name, startLine: event.Line, nameLine: event.NameLine, nameCol: event.NameColumn, nameLen: event.NameLength})
			continue
		}
		if len(regionStack) == 0 {
			continue
		}

		// The canonical closer is a bare '/* endregion;' — it takes no name
		// and closes the innermost open region (LIFO). Any trailing text
		// before the ';' is prose and ignored for pairing. An endregion
		// with no open region closes nothing (diag.region_end_mismatch).
		start := regionStack[len(regionStack)-1]
		regionStack = regionStack[:len(regionStack)-1]
		regions = append(regions, RegionInfo{
			Name:       start.name,
			StartLine:  start.startLine,
			EndLine:    event.Line,
			NameLine:   start.nameLine,
			NameColumn: start.nameCol,
			NameLength: start.nameLen,
			End:        event.End,
		})
	}

	for _, region := range regionStack {
		regions = append(regions, RegionInfo{
			Name:       region.name,
			StartLine:  region.startLine,
			EndLine:    lastLine,
			NameLine:   region.nameLine,
			NameColumn: region.nameCol,
			NameLength: region.nameLen,
			End:        textEnd(tokens),
		})
	}

	return regions
}

// regionNameSpanPos returns the 1-based line, 0-based character column, and
// single-line rune length of name within a region-marker comment token; an
// empty name locates the `region` keyword instead. Handles multi-line markers
// such as `/*\nregion Foo;` without emitting an out-of-line column.
func regionNameSpanPos(token lexer.Token, name string) (int, int, int) {
	lower := strings.ToLower(token.Text)
	kw := strings.Index(lower, "region")
	if kw < 0 {
		return token.Line, token.Column - 1, 0
	}
	start := kw
	target := "region"
	if name != "" {
		after := kw + len("region")
		if idx := strings.Index(token.Text[after:], name); idx >= 0 {
			start = after + idx
			target = name
		}
	}
	prefix := token.Text[:start]
	line := token.Line + strings.Count(prefix, "\n")
	var col int
	if nl := strings.LastIndexByte(prefix, '\n'); nl >= 0 {
		col = utf8.RuneCountInString(prefix[nl+1:])
	} else {
		col = token.Column - 1 + utf8.RuneCountInString(prefix)
	}
	if nl := strings.IndexByte(target, '\n'); nl >= 0 {
		target = target[:nl]
	}
	return line, col, utf8.RuneCountInString(target)
}

// GetFoldingRangesFromTokens returns folding ranges from cached tokens/AST.
func GetFoldingRangesFromTokens(tokens []lexer.Token, ast *parser.Node) []FoldingRange {
	if len(tokens) == 0 {
		return nil
	}

	p := parser.NewParser(tokens)
	if ast == nil {
		ast = p.Parse()
	}

	return buildFoldingRanges(tokens, ast, p)
}

func buildFoldingRanges(tokens []lexer.Token, ast *parser.Node, p *parser.Parser) []FoldingRange {
	var ranges []FoldingRange
	inline := InlineBodyAt(tokens)

	// Get procedure ranges (single-line procedures produce no range)
	procedures := p.ExtractProcedures(ast)
	for _, proc := range procedures {
		if proc.StartLine == proc.EndLine || inline(ProcedureNameRange(tokens, proc).Start) {
			continue
		}
		ranges = append(ranges, FoldingRange{
			StartLine: proc.StartLine - 1,
			EndLine:   proc.EndLine - 1,
			Kind:      "region",
		})
	}

	// Get region ranges (single-line region pairs produce no range)
	regions := ExtractRegions(tokens)
	for _, region := range regions {
		if region.StartLine == region.EndLine || inline(Position{Line: region.StartLine - 1, Character: region.NameColumn}) {
			continue
		}
		ranges = append(ranges, FoldingRange{
			StartLine: region.StartLine - 1,
			EndLine:   region.EndLine - 1,
			Kind:      "region",
		})
	}

	// Get control flow block ranges (IF, WHILE, FOR, BEGINCASE, TRY)
	// Exclude tokens inside :BEGININLINECODE stored text so inner :IF blocks do not fold.
	nonInlineTokens := make([]lexer.Token, 0, len(tokens))
	for _, tok := range tokens {
		if !inline(tokenToRange(tok).Start) {
			nonInlineTokens = append(nonInlineTokens, tok)
		}
	}
	controlFlowBlocks := parser.ExtractControlFlowBlocks(nonInlineTokens)
	for _, block := range controlFlowBlocks {
		// Only include multi-line blocks (startLine != endLine)
		if block.StartLine != block.EndLine {
			ranges = append(ranges, FoldingRange{
				StartLine: block.StartLine - 1,
				EndLine:   block.EndLine - 1,
				Kind:      "region",
			})
		}
	}

	// Get comment block ranges
	commentRanges := findCommentBlocks(nonInlineTokens)
	for _, cr := range commentRanges {
		ranges = append(ranges, FoldingRange{
			StartLine: cr.StartLine - 1,
			EndLine:   cr.EndLine - 1,
			Kind:      "comment",
		})
	}

	return ranges
}

// CommentBlockRange represents a comment block range.
type CommentBlockRange struct {
	StartLine int
	EndLine   int
}

// findCommentBlocks finds multi-line comment blocks (excluding region markers,
// which fold as kind "region" per feature.folding A7).
func findCommentBlocks(tokens []lexer.Token) []CommentBlockRange {
	var blocks []CommentBlockRange

	for _, token := range tokens {
		if token.Type == lexer.TokenComment && !isRegionMarkerComment(token.Text) {
			lines := strings.Split(token.Text, "\n")
			if len(lines) > 1 {
				blocks = append(blocks, CommentBlockRange{
					StartLine: token.Line,
					EndLine:   token.Line + len(lines) - 1,
				})
			}
		}
	}

	return blocks
}
