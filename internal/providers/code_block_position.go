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
	// header is how many of Tokens are the parameter list.
	header int
}

// CodeBlockAt returns the innermost code block that holds a 1-based line and
// column, or nil.
func CodeBlockAt(tokens []lexer.Token, line, column int) *CodeBlockPosition {
	blocks := codeBlocksAt(tokens, line, column)
	if len(blocks) == 0 {
		return nil
	}
	return blocks[len(blocks)-1]
}

// codeBlocksAt returns every code block that holds a 1-based line and
// column, the outermost first. Each block's tokens hold the block inside it
// as the one token the lexer makes of it.
func codeBlocksAt(tokens []lexer.Token, line, column int) []*CodeBlockPosition {
	var blocks []*CodeBlockPosition
	for {
		inner := codeBlockHolding(tokens, line, column)
		if inner == nil {
			return blocks
		}
		if len(blocks) > 0 {
			inner.Parameters = append(inner.Parameters, blocks[len(blocks)-1].Parameters...)
		}
		blocks, tokens = append(blocks, inner), inner.Tokens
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

		return readCodeBlock(tok)
	}
	return nil
}

// readCodeBlock reads the content of one code-block token, or returns nil
// when it has no parameter list.
func readCodeBlock(tok lexer.Token) *CodeBlockPosition {
	text := strings.TrimSuffix(tok.Text, "}")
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
	block := &CodeBlockPosition{
		Tokens: append(header, tokensAt(text[bodyStart:], tok, text[:bodyStart])...),
		header: len(header),
	}
	for i := 0; i < len(header); i++ {
		t := header[i]
		if t.Type != lexer.TokenIdentifier {
			continue
		}
		name := t.Text
		if dotted, end := dottedNameFromOpt(header, i, false); dotted != "" {
			var sb strings.Builder
			for j := i; j < end; j++ {
				sb.WriteString(header[j].Text)
			}
			name = sb.String()
			i = end - 1
		}
		block.Parameters = append(block.Parameters, parser.VariableInfo{
			Name: name, Line: t.Line, Column: t.Column, Scope: scopeCodeBlock,
		})
	}
	return block
}

// body returns the tokens after the parameter list.
func (b *CodeBlockPosition) body() []lexer.Token {
	return b.Tokens[b.header:]
}

// Role classifies the identifier at index i of the block's tokens.
func (b *CodeBlockPosition) Role(i int) parser.IdentifierRole {
	if b == nil {
		return parser.RoleUnclassified
	}
	return b.role(i)
}

// role classifies the identifier at index i of the block's tokens.
func (b *CodeBlockPosition) role(i int) parser.IdentifierRole {
	if i < b.header {
		if b.Tokens[i].Type == lexer.TokenIdentifier {
			return parser.RoleDeclaredName
		}
		return parser.RoleUnclassified
	}
	return nestedRole(b.body(), i-b.header)
}

// parameter returns the parameter in force named name, or nil. A nil block
// has none.
func (b *CodeBlockPosition) parameter(name string) *parser.VariableInfo {
	if b == nil {
		return nil
	}
	for i := range b.Parameters {
		if strings.EqualFold(b.Parameters[i].Name, name) {
			return &b.Parameters[i]
		}
	}
	return nil
}

// tokensAround returns the tokens the code at a 1-based line and column is
// made of: those of the innermost code block that holds it, else tokens.
func tokensAround(tokens []lexer.Token, line, column int) ([]lexer.Token, *CodeBlockPosition) {
	if block := CodeBlockAt(tokens, line, column); block != nil {
		return block.Tokens, block
	}
	return tokens, nil
}

// cursorInText reports whether a 1-based line and column is in a string or a
// comment. The lexer's own answer counts a code block as a string.
func cursorInText(tokens []lexer.Token, line, column int) bool {
	around, _ := tokensAround(tokens, line, column)
	return lexer.IsInsideStringOrComment(around, line, column)
}

// useInText returns the use of a symbol under a cursor that stands in a
// string, a comment or a :REGION body, at a 1-based line and column of
// text. Most words there are prose. The ones that are uses are the
// occurrences reference search lists: a 1-part DoProc or ExecFunction
// target, and a variable of a `?name?` placeholder. inText is false when
// the cursor is in code; use is nil when it is in text and on no use.
func useInText(tokens []lexer.Token, text string, line, column int) (use *occurrence, inText bool) {
	if !cursorInText(tokens, line, column) {
		return nil, false
	}
	startCol, ok := wordStartColumn(text, line, column)
	if !ok {
		return nil, true
	}
	// The token the cursor is in holds the use, if any: it alone is read
	// (a string reads the chain it stands in).
	var s occurrenceScanner
	s.declaredDotted = declaredDottedOf(tokens)
	if i := tokenCovering(tokens, line, column); i >= 0 {
		s.token(tokens, i, parser.RoleUnclassified, Position{}, nil)
	}
	use = occurrenceAt(s.out, Position{Line: line - 1, Character: startCol - 1})
	if use == nil || use.lower != strings.ToLower(lexer.GetWordAtPosition(text, line, column)) {
		return nil, true
	}
	return use, true
}

// tokenCovering returns the index of the token whose text, over lines
// too, covers a 1-based line and column, or -1.
func tokenCovering(tokens []lexer.Token, line, column int) int {
	for i, t := range tokens {
		if t.Line > line || t.Line == line && t.Column > column {
			break
		}
		if endLine, endColumn := positionAfter(t.Line, t.Column, t.Text); endLine > line || endLine == line && endColumn > column {
			return i
		}
	}
	return -1
}

// tokenIndexAtPosition returns the index of the token that covers a 1-based
// line and column, or -1.
func tokenIndexAtPosition(tokens []lexer.Token, line, column int) int {
	for i, t := range tokens {
		if t.Line == line && t.Column <= column && column < t.Column+t.RuneLen() {
			return i
		}
	}
	return -1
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
	return b.parameter(name) != nil
}

// Symbols narrows the file's procedures and variables to those the word at a
// position can mean: none after a `:`, where it is a member of the receiver,
// and only the parameter where it names one.
func (b *CodeBlockPosition) Symbols(line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) ([]parser.ProcedureInfo, []parser.VariableInfo) {
	return b.SymbolsIn(nil, line, column, procedures, variables)
}

// SymbolsIn is Symbols with the enclosing file's tokens supplied so logical-suffix
// dotted variables declared in the file (`a.AND`, `a.OR`, `a.NOT`) are recognized
// inside the code block without wiping `procedures`.
func (b *CodeBlockPosition) SymbolsIn(fileTokens []lexer.Token, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) ([]parser.ProcedureInfo, []parser.VariableInfo) {
	if dotted, _, _, ok := dottedIdentifierIn(b.Tokens, fileTokens, b, line, column); ok {
		if b.HasParameter(dotted) {
			return nil, b.Parameters
		}
		return procedures, nil
	}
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

// dottedIdentifierAt reports whether the 1-based (line, column) cursor sits on
// any segment of a dotted identifier (`a.b`, `a.v2_3`, `a.AND`), looking inside
// the innermost code block if any. Returns the source-cased dotted name, its
// 0-based Range, the innermost CodeBlockPosition (or nil at top level), and true.
func dottedIdentifierAt(tokens []lexer.Token, line, column int) (string, Range, *CodeBlockPosition, bool) {
	around, block := tokensAround(tokens, line, column)
	return dottedIdentifierIn(around, tokens, block, line, column)
}

func dottedIdentifierIn(around, fileTokens []lexer.Token, block *CodeBlockPosition, line, column int) (string, Range, *CodeBlockPosition, bool) {
	var declared map[string]bool
	declaredLoaded := false
	isDeclared := func(lower string) bool {
		if block != nil && block.HasParameter(lower) {
			return true
		}
		if fileTokens == nil {
			return false
		}
		if !declaredLoaded {
			declared = declaredDottedOf(fileTokens)
			declaredLoaded = true
		}
		return declared[lower]
	}
	for i := 0; i < len(around); i++ {
		if around[i].Type != lexer.TokenIdentifier {
			continue
		}
		if around[i].Line != line {
			if around[i].Line > line {
				break
			}
			continue
		}
		if followsMemberColon(around, i) {
			continue
		}
		if dotGluedIdent(around, i) {
			if _, rawEnd := dottedNameFromOpt(around, i, false); rawEnd > i {
				i = rawEnd - 1
			}
			continue
		}
		if p := previousSignificantTokenIndex(around, i-1); p >= 0 && around[p].Type == lexer.TokenKeyword {
			switch strings.ToUpper(around[p].Text) {
			case ":INCLUDE", ":INHERIT", ":PROCEDURE", ":CLASS", ":LABEL", ":REGION", ":BEGININLINECODE", ":ENDREGION", ":ENDINLINECODE":
				continue
			}
		}
		raw, rawEnd := dottedNameFromOpt(around, i, false)
		if raw == "" {
			continue
		}
		stopped, sEnd := dottedNameFrom(around, i)
		useEnd := sEnd
		if stopped == "" {
			if isDeclared(raw) {
				useEnd = rawEnd
			} else {
				continue
			}
		} else if rawEnd > sEnd && isDeclared(raw) {
			useEnd = rawEnd
		}
		if gluedLogicalOperator(around, useEnd) {
			i = useEnd - 1
			continue
		}
		if isUnclosedLogicalOpAt(around, useEnd) {
			i = useEnd - 1
			continue
		}
		first, last := around[i], around[useEnd-1]
		startCol := first.Column
		endCol := last.Column + last.RuneLen()
		if column >= startCol && column <= endCol {
			var sb strings.Builder
			for j := i; j < useEnd; j++ {
				sb.WriteString(around[j].Text)
			}
			rng := Range{
				Start: Position{Line: first.Line - 1, Character: startCol - 1},
				End:   Position{Line: last.Line - 1, Character: endCol - 1},
			}
			return sb.String(), rng, block, true
		}
		i = useEnd - 1
	}
	return "", Range{}, nil, false
}

// IsDottedOrDotGluedAt reports whether the 1-based (line, column) position
// stands inside a dotted identifier (`Request.b`, `Request.t.a`) or a
// dot-glued tail (`o.b.Request`, `o.t.Response`), including inside a code block.
func IsDottedOrDotGluedAt(tokens []lexer.Token, line, column int) bool {
	if _, _, _, ok := dottedIdentifierAt(tokens, line, column); ok {
		return true
	}
	around, _ := tokensAround(tokens, line, column)
	for i, t := range around {
		if t.Line != line {
			continue
		}
		if column >= t.Column && column <= t.Column+t.RuneLen() &&
			(dotGluedIdent(around, i) || dottedNameAround(around, i) != "" || isParityShiftedDotKeyword(around, i+1)) {
			return true
		}
		if column >= t.Column && column <= t.Column+t.RuneLen() && hasAdjacentDotNumber(around, i) {
			return true
		}
		if column >= t.Column && column <= t.Column+t.RuneLen() && hasGluedLogicalOrBareDotAfter(around, i) {
			return true
		}
		if column >= t.Column && column <= t.Column+t.RuneLen() && hasUnclosedLogicalOpAfter(around, i) {
			return true
		}
	}
	return false
}

// dottedVariableDeclInfo finds the :DECLARE / :PARAMETERS / :PUBLIC
// declaration of a dotted variable name (`a.b`, `a.v2_3`) outside inline
// bodies, preferring a declaration in the same procedure as (line, column)
// before falling back to top-level declarations.
func dottedVariableDeclInfo(tokens []lexer.Token, dotted string, procedures []parser.ProcedureInfo, line, column int) *parser.VariableInfo {
	lower := strings.ToLower(dotted)
	inline := InlineBodyAt(tokens)
	spans := buildProcSpans(tokens, procedures)
	cursorSpan := findProcSpan(spans, line, column)
	var fallback *parser.VariableInfo
	for _, decl := range parser.CollectDeclarations(tokens) {
		for _, idx := range decl.Indices {
			if inline(Position{Line: tokens[idx].Line - 1, Character: tokens[idx].Column - 1}) {
				continue
			}
			raw, end := dottedNameFromOpt(tokens, idx, false)
			if raw != lower {
				continue
			}
			var sb strings.Builder
			for j := idx; j < end; j++ {
				sb.WriteString(tokens[j].Text)
			}
			info := &parser.VariableInfo{
				Name:   sb.String(),
				Line:   tokens[idx].Line,
				Column: tokens[idx].Column,
				Scope:  decl.Scope,
			}
			declSpan := findProcSpan(spans, info.Line, info.Column)
			if cursorSpan != nil && procSpanContains(*cursorSpan, info.Line, info.Column) {
				return info
			}
			if (declSpan == nil || decl.Scope == parser.ScopePublic) && fallback == nil {
				fallback = info
			}
		}
	}
	return fallback
}
