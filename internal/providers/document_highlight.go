package providers

import (
	"sort"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// DocumentHighlightKind matches LSP 3.16 DocumentHighlightKind values.
type DocumentHighlightKind int

const (
	DocumentHighlightText  DocumentHighlightKind = 1
	DocumentHighlightRead  DocumentHighlightKind = 2
	DocumentHighlightWrite DocumentHighlightKind = 3
)

// DocumentHighlight is an in-document symbol occurrence with Read/Write classification.
type DocumentHighlight struct {
	Range Range
	Kind  DocumentHighlightKind
}

// GetDocumentHighlights returns scope- and role-aware highlights for the symbol
// at 1-based (line, column) in text, reusing FindReferencesWithScope so highlight
// scope, shadowing, role separation, and keyword/literal exclusion match
// references exactly (feature.document_highlight).
func GetDocumentHighlights(
	text string,
	line, column int,
	uri string,
	tokens []lexer.Token,
	procedures []parser.ProcedureInfo,
	variables []parser.VariableInfo,
) []DocumentHighlight {
	if text == "" {
		return nil
	}
	if tokens == nil {
		tokens = lexShared(text)
	}

	lines := strings.Split(text, "\n")
	if line < 1 || line > len(lines) {
		return nil
	}
	lineStarts := computeLineRuneStarts(lines)

	if dp := dottedProcedureAt(tokens, line, column, procedures); dp != nil {
		locs := FindReferencesWithScope(text, line, column, uri, true, procedures, variables)
		if len(locs) == 0 {
			return nil
		}
		highlights := make([]DocumentHighlight, 0, len(locs))
		for _, loc := range locs {
			highlights = append(highlights, DocumentHighlight{
				Range: loc.Range,
				Kind:  classifyHighlightKind(tokens, loc.Range, lineStarts),
			})
		}
		return highlights
	}

	// Locate the exact word span under the cursor and verify its token kind
	// before resolving references so comments, non-dispatch strings, dotted
	// cross-file dispatch targets, keywords, operators, numbers, and member
	// names after ':' stay silent (feature.document_highlight A5).
	wordStart, _, ok := wordSpanAtPosition(lines[line-1], column)
	if !ok {
		return nil
	}
	wordOffset := lineStarts[line-1] + wordStart

	tokIdx := tokenIndexAtOffset(tokens, wordOffset)
	if tokIdx < 0 {
		return nil
	}
	around := tokens
	if tokens[tokIdx].Type == lexer.TokenCodeBlock {
		block := CodeBlockAt(tokens, line, wordStart+1)
		if block == nil {
			return nil
		}
		around = block.Tokens
		if tokIdx = tokenCovering(around, line, wordStart+1); tokIdx < 0 {
			return nil
		}
	}
	if _, rng, _, ok := dottedIdentifierAt(tokens, line, column); ok {
		locs := FindReferencesWithScope(text, rng.Start.Line+1, rng.Start.Character+1, uri, true, procedures, variables)
		if len(locs) == 0 {
			return nil
		}
		highlights := make([]DocumentHighlight, 0, len(locs))
		for _, loc := range locs {
			highlights = append(highlights, DocumentHighlight{
				Range: loc.Range,
				Kind:  classifyHighlightKind(tokens, loc.Range, lineStarts),
			})
		}
		return highlights
	}
	switch cursorTok := around[tokIdx]; cursorTok.Type {
	case lexer.TokenIdentifier:
		// Reject member names after ':' (oObj:Prop).
		if cursorOnMember(text, line, column) {
			return nil
		}
	case lexer.TokenString, lexer.TokenRegionBody:
		// The uses a string holds highlight, as references list them: a
		// 1-part DoProc/ExecFunction target and the variable of a
		// `?name?` placeholder. Any other word there is prose.
		if use, _ := useInText(tokens, text, line, column); use == nil {
			return nil
		}
	default:
		// Comments, keywords, operators, numbers, punctuation, etc.
		return nil
	}

	locs := FindReferencesWithScope(text, line, wordStart+1, uri, true, procedures, variables)
	if len(locs) == 0 {
		return nil
	}
	highlights := make([]DocumentHighlight, 0, len(locs))
	for _, loc := range locs {
		highlights = append(highlights, DocumentHighlight{
			Range: loc.Range,
			Kind:  classifyHighlightKind(tokens, loc.Range, lineStarts),
		})
	}
	return highlights
}

// wordSpanAtPosition returns the 0-based rune start and rune length of the
// identifier word touching 1-based column in lineText, matching
// lexer.GetWordAtPosition boundary rules.
func wordSpanAtPosition(lineText string, column int) (start, length int, ok bool) {
	runes := []rune(lineText)
	if column < 1 || column > len(runes)+1 {
		return 0, 0, false
	}
	s := column - 1
	e := column - 1
	for s > 0 && isIdentifierRune(runes[s-1]) {
		s--
	}
	for e < len(runes) && isIdentifierRune(runes[e]) {
		e++
	}
	if s == e {
		return 0, 0, false
	}
	return s, e - s, true
}

// tokenIndexAtOffset returns the index of the token covering a rune offset,
// or -1 over whitespace and past the end. Tokens are in offset order.
func tokenIndexAtOffset(tokens []lexer.Token, offset int) int {
	i := sort.Search(len(tokens), func(i int) bool { return tokens[i].Offset > offset }) - 1
	for i >= 0 && tokens[i].Type == lexer.TokenEOF {
		i--
	}
	if i < 0 || tokens[i].Type == lexer.TokenWhitespace || offset >= tokens[i].Offset+tokens[i].RuneLen() {
		return -1
	}
	return i
}

// classifyHighlightKind determines whether the occurrence at r is a Write
// (declaration, assignment target, :FOR loop variable, ++/--) or Read.
func classifyHighlightKind(tokens []lexer.Token, r Range, lineStarts []int) DocumentHighlightKind {
	if r.Start.Line < 0 || r.Start.Line >= len(lineStarts) {
		return DocumentHighlightRead
	}
	targetOffset := lineStarts[r.Start.Line] + r.Start.Character

	tokIdx := tokenIndexAtOffset(tokens, targetOffset)
	if tokIdx < 0 {
		return DocumentHighlightRead
	}
	tok := tokens[tokIdx]
	// Dispatch target strings (DoProc("Name")) are call sites -> Read.
	if tok.Type == lexer.TokenString {
		return DocumentHighlightRead
	}
	if tok.Type == lexer.TokenCodeBlock {
		block := CodeBlockAt([]lexer.Token{tok}, r.Start.Line+1, r.Start.Character+1)
		if block == nil {
			return DocumentHighlightRead
		}
		tokens = block.Tokens
		tokIdx = tokenIndexAtPosition(tokens, r.Start.Line+1, r.Start.Character+1)
		if tokIdx < 0 {
			return DocumentHighlightRead
		}
		if tokIdx < block.header {
			return DocumentHighlightWrite // a parameter's declaration
		}
		tok = tokens[tokIdx]
	}
	if tok.Type != lexer.TokenIdentifier {
		return DocumentHighlightRead
	}

	endTokIdx := tokIdx
	if r.End.Line == r.Start.Line && r.End.Character > r.Start.Character {
		if endIdx := tokenIndexAtPosition(tokens, r.End.Line+1, r.End.Character); endIdx > endTokIdx {
			endTokIdx = endIdx
		}
	}

	// Check immediately following operator for assignments or postfix ++/--.
	if next := nextSignificantToken(tokens, endTokIdx+1); next >= 0 {
		if tokens[next].Type == lexer.TokenOperator {
			switch tokens[next].Text {
			case ":=", "+=", "-=", "*=", "/=", "^=", "%=", "++", "--":
				return DocumentHighlightWrite
			}
		}
	}
	// Check immediately preceding token for prefix ++/-- or :FOR loop variable.
	prev := previousSignificantTokenIndex(tokens, tokIdx-1)
	if prev >= 0 {
		if tokens[prev].Type == lexer.TokenOperator && (tokens[prev].Text == "++" || tokens[prev].Text == "--") {
			return DocumentHighlightWrite
		}
		if tokens[prev].Type == lexer.TokenKeyword && strings.EqualFold(tokens[prev].Text, ":FOR") {
			return DocumentHighlightWrite
		}
	}

	// Check leading keyword of the current statement for declarations
	// (:PROCEDURE, :PARAMETERS, :DECLARE, :PUBLIC, :DEFAULT target).
	stmtStart := statementLeadKeyword(tokens, tokIdx)
	if stmtStart >= 0 {
		kw := strings.ToUpper(tokens[stmtStart].Text)
		switch kw {
		case ":PROCEDURE", ":CLASS":
			if nextSignificantToken(tokens, stmtStart+1) == tokIdx {
				return DocumentHighlightWrite
			}
		case ":PARAMETERS", ":DECLARE", ":PUBLIC":
			// Only top-level declaration names (not values inside `:=` default
			// expressions or nested call/array arguments) are Write declarations.
			if isDeclaredNameInHeader(tokens, stmtStart, tokIdx) {
				return DocumentHighlightWrite
			}
		case ":DEFAULT":
			// Only the first identifier after :DEFAULT is the parameter being defaulted.
			if nextSignificantToken(tokens, stmtStart+1) == tokIdx {
				return DocumentHighlightWrite
			}
		}
	}

	return DocumentHighlightRead
}

// isDeclaredNameInHeader reports whether tokens[tokIdx] is a declared identifier
// directly listed in a :PARAMETERS / :DECLARE / :PUBLIC statement header, rather
// than a value expression after `:=` or inside nested delimiters `()`, `{}`, `[]`.
func isDeclaredNameInHeader(tokens []lexer.Token, stmtStart, tokIdx int) bool {
	depth := 0
	inDefault := false
	expectName := true
	for i := stmtStart + 1; i <= tokIdx; i++ {
		t := tokens[i]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if i == tokIdx {
			return depth == 0 && !inDefault && expectName
		}
		switch t.Type {
		case lexer.TokenPunctuation:
			switch t.Text {
			case "(", "{", "[":
				depth++
				expectName = false
			case ")", "}", "]":
				if depth > 0 {
					depth--
				}
				expectName = false
			case ",":
				if depth == 0 {
					inDefault = false
					expectName = true
				}
			default:
				expectName = false
			}
		case lexer.TokenOperator:
			if depth == 0 && t.Text == ":=" {
				inDefault = true
			}
			expectName = false
		default:
			expectName = false
		}
	}
	return false
}

func statementLeadKeyword(tokens []lexer.Token, idx int) int {
	for i := idx - 1; i >= 0; i-- {
		t := tokens[i]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if t.Type == lexer.TokenPunctuation && t.Text == ";" {
			return -1
		}
		// Only colon-prefixed SSL statement keywords (:DECLARE, :PARAMETERS, etc.),
		// never value keywords like NIL, .T., or .F.
		if t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":") {
			return i
		}
	}
	return -1
}
