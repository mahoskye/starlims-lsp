package providers

// Text-input forms of what the server reaches through cached tokens and
// scoped lookups; only tests call them.

import (
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// GetDocumentSymbols returns all document symbols.
func GetDocumentSymbols(text string) []DocumentSymbol {
	lex := lexer.NewLexer(text)
	tokens := lex.Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	return buildDocumentSymbols(tokens, ast, p)
}

// GetFoldingRanges returns folding ranges for the document.
func GetFoldingRanges(text string) []FoldingRange {
	lex := lexer.NewLexer(text)
	tokens := lex.Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	return buildFoldingRanges(tokens, ast, p)
}

// FindReferences finds all references to a symbol.
// This is a simple text-based search without scope awareness.
func FindReferences(text string, line, column int, uri string, includeDeclaration bool) []Location {
	return FindReferencesWithScope(text, line, column, uri, includeDeclaration, nil, nil)
}

// GetUDObjectShapeCompletions returns property completions for a variable
// whose UDObject shape was inferred. Returns nil when the variable has no
// known shape.
func GetUDObjectShapeCompletions(varName string, shapes map[string]UDObjectShape) []CompletionItem {
	shape, ok := shapes[strings.ToLower(varName)]
	if !ok {
		return nil
	}
	return ShapeCompletions(shape)
}

// FormatSQLInString formats SQL within an SSL string literal.
// It handles the quote characters and maintains proper indentation.
func (f *SQLFormatter) FormatSQLInString(content string, quoteChar byte, baseIndent string) string {
	return f.formatSQLInString(content, quoteChar, baseIndent, false)
}
