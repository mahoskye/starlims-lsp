package providers

import (
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// scopeCodeBlock marks the parameters of a `{|params| body}` literal.
const scopeCodeBlock parser.VariableScope = "code block parameter"

// CodeBlockPosition is a cursor position inside a code block, which the
// lexer keeps as a single token.
type CodeBlockPosition struct {
	// Tokens are the block's content, with line and column counted in the
	// document. Their Offset is relative to the piece they were read from.
	Tokens []lexer.Token
	// Parameters are the block's parameters, then those of the blocks
	// around it, so that the first of a name is the one in force.
	Parameters []parser.VariableInfo
}

// CodeBlockAt returns the innermost code block that holds a 1-based line and
// column, or nil.
func CodeBlockAt(tokens []lexer.Token, line, column int) *CodeBlockPosition {
	var found *CodeBlockPosition
	for {
		inner := codeBlockHolding(tokens, line, column)
		if inner == nil {
			return found
		}
		if found != nil {
			inner.Parameters = append(inner.Parameters, found.Parameters...)
		}
		found, tokens = inner, inner.Tokens
	}
}

func codeBlockHolding(tokens []lexer.Token, line, column int) *CodeBlockPosition {
	before := func(l1, c1, l2, c2 int) bool { return l1 < l2 || l1 == l2 && c1 < c2 }
	for _, tok := range tokens {
		if before(line, column, tok.Line, tok.Column+1) {
			return nil // at or before the `{`, and so before every later token
		}
		if tok.Type != lexer.TokenCodeBlock {
			continue
		}
		text := strings.TrimSuffix(tok.Text, "}")
		if l, c := positionAfter(tok.Line, tok.Column, text); before(l, c, line, column) {
			continue
		}

		open := strings.IndexByte(text, '|')
		if open < 0 {
			return nil
		}
		length := strings.IndexByte(text[open+1:], '|')
		if length < 0 {
			return nil
		}
		bodyStart := open + length + 2
		header := tokensAt(text[open+1:bodyStart-1], tok, text[:open+1])
		block := &CodeBlockPosition{Tokens: append(header, tokensAt(text[bodyStart:], tok, text[:bodyStart])...)}
		for _, t := range header {
			if t.Type == lexer.TokenIdentifier {
				block.Parameters = append(block.Parameters, parser.VariableInfo{
					Name: t.Text, Line: t.Line, Column: t.Column, Scope: scopeCodeBlock,
				})
			}
		}
		return block
	}
	return nil
}

// tokensAt reads text that follows prefix in the token tok.
func tokensAt(text string, tok lexer.Token, prefix string) []lexer.Token {
	line, column := positionAfter(tok.Line, tok.Column, prefix)
	var out []lexer.Token
	for _, t := range lexer.NewLexer(text).Tokenize() {
		if t.Type == lexer.TokenEOF {
			break
		}
		if t.Line == 1 {
			t.Column += column - 1
		}
		t.Line += line - 1
		out = append(out, t)
	}
	return out
}

// positionAfter returns the 1-based position just after text that starts at
// a line and column.
func positionAfter(line, column int, text string) (int, int) {
	for _, r := range text {
		if r == '\n' {
			line++
			column = 1
		} else {
			column++
		}
	}
	return line, column
}

// HasParameter reports whether name is a parameter in force in the block.
// A nil block has none.
func (b *CodeBlockPosition) HasParameter(name string) bool {
	if b == nil {
		return false
	}
	for _, p := range b.Parameters {
		if strings.EqualFold(p.Name, name) {
			return true
		}
	}
	return false
}

// Symbols narrows the file's procedures and variables to those the word at a
// position can mean: none after a `:`, where it is a member of the receiver,
// and only the parameter where it names one.
func (b *CodeBlockPosition) Symbols(line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) ([]parser.ProcedureInfo, []parser.VariableInfo) {
	for i, t := range b.Tokens {
		if t.Type != lexer.TokenIdentifier || t.Line != line || column < t.Column || column > t.Column+t.RuneLen() {
			continue
		}
		if followsMemberColon(b.Tokens, i) {
			return nil, nil
		}
		if b.HasParameter(t.Text) {
			return nil, b.Parameters
		}
		break
	}
	return procedures, variables
}
