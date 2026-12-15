package providers

import (
	"strings"
	"unicode/utf8"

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
		tokens = lexer.NewLexer(text).Tokenize()
	}

	lines := strings.Split(text, "\n")
	if line < 1 || line > len(lines) {
		return nil
	}
	lineStarts := computeLineRuneStarts(lines)

	// Locate the exact word span under the cursor and verify its token kind
	// before resolving references so comments, non-dispatch strings, dotted
	// cross-file dispatch targets, keywords, operators, numbers, and member
	// names after ':' stay silent (feature.document_highlight A5).
	wordStart, wordLen, ok := wordSpanAtPosition(lines[line-1], column)
	if !ok {
		return nil
	}
	wordOffset := lineStarts[line-1] + wordStart

	tokIdx := tokenIndexAtOffset(tokens, wordOffset)
	if tokIdx < 0 {
		return nil
	}
	cursorTok := tokens[tokIdx]
	cursorInDispatchString := false
	var cursorRole parser.IdentifierRole
	var roles []parser.IdentifierRole
	switch cursorTok.Type {
	case lexer.TokenIdentifier:
		// Reject member names after ':' (oObj:Prop).
		roles = parser.IdentifierRoles(tokens)
		cursorRole = roleAtOffset(tokens, roles, wordOffset)
		if cursorRole == parser.RoleMember {
			return nil
		}
	case lexer.TokenString:
		// Only single-part DoProc/ExecFunction dispatch targets highlight.
		if !isDispatchTargetMatch(tokens, tokIdx, wordOffset, wordLen) {
			return nil
		}
		cursorInDispatchString = true
	default:
		// Comments, keywords, operators, numbers, punctuation, etc.
		return nil
	}

	// Pass wordStart+1 so FindReferencesWithScope always inspects the resolved
	// token itself (even when cursor sits at the end-of-word boundary). When the
	// cursor names a procedure (dispatch string, :PROCEDURE declaration, or direct
	// call), pass nil variables so a like-named local variable cannot trap the
	// search to a single procedure's scope (feature.document_highlight A4).
	isProcedureCursor := cursorInDispatchString || cursorRole == parser.RoleProcedureName || cursorRole == parser.RoleCall
	refVars := variables
	if isProcedureCursor {
		refVars = nil
	}
	locs := FindReferencesWithScope(text, line, wordStart+1, uri, true, procedures, refVars)
	if len(locs) == 0 {
		return nil
	}

	if isProcedureCursor && roles == nil {
		roles = parser.IdentifierRoles(tokens)
	}

	highlights := make([]DocumentHighlight, 0, len(locs))
	for _, loc := range locs {
		if isProcedureCursor {
			// A procedure cursor (:PROCEDURE, direct call, or dispatch string) must
			// never highlight same-named variables, members, class/region headers,
			// or class instantiations (feature.document_highlight A4).
			occOffset := posToRuneOffset(loc.Range.Start, lineStarts, lines)
			if !offsetInString(tokens, occOffset) {
				r := roleAtOffset(tokens, roles, occOffset)
				if r != parser.RoleProcedureName && r != parser.RoleCall {
					continue
				}
			}
		}
		kind := classifyHighlightKind(tokens, loc.Range, lineStarts)
		highlights = append(highlights, DocumentHighlight{
			Range: loc.Range,
			Kind:  kind,
		})
	}
	if len(highlights) == 0 {
		return nil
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
	isWordChar := func(r rune) bool {
		return (r >= 'a' && r <= 'z') || (r >= 'A' && r <= 'Z') || (r >= '0' && r <= '9') || r == '_'
	}
	s := column - 1
	e := column - 1
	for s > 0 && isWordChar(runes[s-1]) {
		s--
	}
	for e < len(runes) && isWordChar(runes[e]) {
		e++
	}
	if s == e {
		return 0, 0, false
	}
	return s, e - s, true
}

func tokenIndexAtOffset(tokens []lexer.Token, offset int) int {
	for i, t := range tokens {
		if t.Type == lexer.TokenEOF {
			break
		}
		if t.Type == lexer.TokenWhitespace {
			continue
		}
		if t.Offset > offset {
			break
		}
		if offset < t.Offset+utf8.RuneCountInString(t.Text) {
			return i
		}
	}
	return -1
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
	if tok.Type != lexer.TokenIdentifier {
		return DocumentHighlightRead
	}

	// Check immediately following operator for assignments or postfix ++/--.
	if next := nextSignificantToken(tokens, tokIdx+1); next >= 0 {
		if tokens[next].Type == lexer.TokenOperator {
			switch tokens[next].Text {
			case ":=", "+=", "-=", "*=", "/=", "^=", "%=", "++", "--":
				return DocumentHighlightWrite
			}
		}
	}
	// Check immediately preceding token for prefix ++/-- or :FOR loop variable.
	prev := prevSignificantToken(tokens, tokIdx-1)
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
		case ":PROCEDURE":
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
