package providers

import (
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// SelectionRange is a nested range chain from innermost to outermost (provider
// coordinates: 0-based line, 0-based rune column).
type SelectionRange struct {
	Range  Range
	Parent *SelectionRange
}

// GetSelectionRanges returns one strictly monotonically enclosing SelectionRange
// chain per requested 0-based (Line, Character) position (feature.selection_range).
func GetSelectionRanges(
	text string,
	tokens []lexer.Token,
	ast *parser.Node,
	positions []Position,
) []SelectionRange {
	if len(positions) == 0 {
		return []SelectionRange{}
	}
	if tokens == nil {
		tokens = lexShared(text)
	}
	if ast == nil {
		ast = parser.NewParser(tokens).Parse()
	}
	tree := BuildSyntaxTree(text, tokens, ast)
	docRange := fullDocumentRange(text)

	out := make([]SelectionRange, len(positions))
	for i, pos := range positions {
		out[i] = buildSelectionChain(tokens, tree, docRange, pos)
	}
	return out
}

func buildSelectionChain(tokens []lexer.Token, tree []*SyntaxNode, docRange Range, pos Position) SelectionRange {
	var chain []Range
	appendEnclosing := func(r Range) {
		if comparePositions(r.Start, r.End) > 0 {
			return
		}
		if len(chain) == 0 {
			chain = append(chain, r)
			return
		}
		last := chain[len(chain)-1]
		if last == r {
			return
		}
		// Keep strictly monotonically enclosing ranges only.
		if comparePositions(r.Start, last.Start) <= 0 && comparePositions(last.End, r.End) <= 0 {
			chain = append(chain, r)
		}
	}

	// 1. Token at cursor (and inner string content when inside a closed non-empty quoted string).
	if tok, ok := tokenAtPosition(tokens, pos); ok {
		tr := tokenToRange(tok)
		if tok.Type == lexer.TokenString && !tok.Unterminated && isClosedNonEmptyString(tok.Text) && tr.End.Character > 0 {
			inner := Range{
				Start: Position{Line: tr.Start.Line, Character: tr.Start.Character + 1},
				End:   Position{Line: tr.End.Line, Character: tr.End.Character - 1},
			}
			if comparePositions(inner.Start, inner.End) < 0 && rangeContainsPosition(inner, pos) {
				appendEnclosing(inner)
			}
		}
		appendEnclosing(tr)
	}

	// 2. Deepest-to-shallowest syntax tree nodes enclosing pos.
	var ancestors []*SyntaxNode
	collectEnclosingSyntaxNodes(tree, pos, &ancestors)
	for i := len(ancestors) - 1; i >= 0; i-- {
		node := ancestors[i]
		// If cursor sits on a block's header or closer, include that header/closer before the full block.
		if node.Header != nil && rangeContainsPosition(*node.Header, pos) {
			appendEnclosing(*node.Header)
		} else if node.Closer != nil && rangeContainsPosition(*node.Closer, pos) {
			appendEnclosing(*node.Closer)
		}
		appendEnclosing(node.Range)
	}

	// 3. Full document fallback (always outermost).
	appendEnclosing(docRange)

	if len(chain) == 0 {
		return SelectionRange{Range: Range{Start: pos, End: pos}}
	}

	// Link innermost -> outermost.
	var cur *SelectionRange
	for i := len(chain) - 1; i >= 0; i-- {
		node := SelectionRange{Range: chain[i], Parent: cur}
		cur = &node
	}
	return *cur
}

func tokenAtPosition(tokens []lexer.Token, pos Position) (lexer.Token, bool) {
	// Prefer a non-whitespace token whose range strictly contains pos, or touches pos at its end.
	var boundary lexer.Token
	hasBoundary := false
	for _, t := range tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenEOF {
			continue
		}
		tr := tokenToRange(t)
		if comparePositions(tr.Start, pos) <= 0 && comparePositions(pos, tr.End) < 0 {
			return t, true
		}
		if comparePositions(tr.End, pos) == 0 && !hasBoundary {
			boundary = t
			hasBoundary = true
		}
	}
	if hasBoundary {
		return boundary, true
	}
	return lexer.Token{}, false
}

func collectEnclosingSyntaxNodes(nodes []*SyntaxNode, pos Position, out *[]*SyntaxNode) {
	// Match tokenAtPosition: prefer a sibling whose range strictly contains pos
	// (Start <= pos < End) over one that only touches pos at its end boundary,
	// so adjacent statements/comments/branches (`x := 1;y := 2;`) descend into
	// the node starting at pos rather than the preceding sibling.
	var boundary *SyntaxNode
	for _, n := range nodes {
		if comparePositions(n.Range.Start, pos) <= 0 && comparePositions(pos, n.Range.End) < 0 {
			*out = append(*out, n)
			collectEnclosingSyntaxNodes(n.Children, pos, out)
			return
		}
		if boundary == nil && rangeContainsPosition(n.Range, pos) {
			boundary = n
		}
	}
	if boundary != nil {
		*out = append(*out, boundary)
		collectEnclosingSyntaxNodes(boundary.Children, pos, out)
	}
}

func fullDocumentRange(text string) Range {
	if text == "" {
		return Range{}
	}
	lines := strings.Split(text, "\n")
	lastLine := len(lines) - 1
	lastCol := utf8.RuneCountInString(strings.TrimSuffix(lines[lastLine], "\r"))
	return Range{
		Start: Position{Line: 0, Character: 0},
		End:   Position{Line: lastLine, Character: lastCol},
	}
}

func isClosedNonEmptyString(raw string) bool {
	runes := []rune(raw)
	if len(runes) <= 2 {
		return false
	}
	first, last := runes[0], runes[len(runes)-1]
	return (first == '"' && last == '"') ||
		(first == '\'' && last == '\'') ||
		(first == '[' && last == ']')
}
