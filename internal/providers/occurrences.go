package providers

import (
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// occurrence is one place a source text spells an identifier as a name:
// in code, in a code block, as a DoProc/ExecFunction dispatch target, or in
// a `?name?` SQL placeholder. It is what reference search, rename and
// document highlight match on. A name mentioned anywhere else (a comment,
// other string content, the payload of a :REGION, the letters of `.T.`) is
// not an occurrence.
type occurrence struct {
	Range Range
	// lower is the name in lower case: SSL identifiers ignore case.
	lower string
	role  parser.IdentifierRole
	// binding identifies the code-block parameter this occurrence belongs
	// to, 0 when it is none: in `{|nV| nV * 2}` both `nV` are the block's
	// own, whatever the enclosing script calls `nV`.
	binding int
	// blockParams are the parameter names in force here, from every
	// enclosing code block. A name changed to one of them would be captured.
	blockParams map[string]int
}

type occurrenceScanner struct {
	out          []occurrence
	nextBindings int
}

// scanOccurrences lists every occurrence in source order.
func scanOccurrences(tokens []lexer.Token) []occurrence {
	var s occurrenceScanner
	roles := parser.IdentifierRoles(tokens)
	for i := range tokens {
		s.token(tokens, i, roles[i], Position{}, nil)
	}
	return s.out
}

// token records the occurrences one token holds. origin is the position of
// the text the tokens were read from: the document's start, or the start of
// a nested piece of text.
func (s *occurrenceScanner) token(tokens []lexer.Token, i int, role parser.IdentifierRole, origin Position, params map[string]int) {
	tok := tokens[i]
	start := offsetPosition(origin, Position{Line: tok.Line - 1, Character: tok.Column - 1})
	switch tok.Type {
	case lexer.TokenIdentifier:
		s.add(tok.Text, start, role, params)
	case lexer.TokenString:
		runes := []rune(tok.Text)
		if n := len(runes) - 2; n > 0 && isDispatchTargetMatch(tokens, i, tok.Offset+1, n) {
			if name := string(runes[1 : 1+n]); isUserDefinedIdentifier(name) {
				s.add(name, Position{Line: start.Line, Character: start.Character + 1}, parser.RoleCall, nil)
			}
			return
		}
		s.placeholders(tok.Text, 1, start, params)
	case lexer.TokenRegionBody:
		s.placeholders(tok.Text, 0, start, params)
	case lexer.TokenCodeBlock:
		s.codeBlock(tok.Text, start, params)
	}
}

func (s *occurrenceScanner) add(name string, start Position, role parser.IdentifierRole, params map[string]int) {
	o := occurrence{
		Range:       Range{Start: start, End: Position{Line: start.Line, Character: start.Character + len([]rune(name))}},
		lower:       strings.ToLower(name),
		role:        role,
		blockParams: params,
	}
	if symbolFamily(role) == familyVariable {
		o.binding = params[o.lower]
	}
	s.out = append(s.out, o)
}

// placeholders records the variables read by the `?...?` placeholders of a
// string or a :REGION payload: SQLExecute resolves them by name when the
// statement runs, so they are uses of the variable. Both `?sId?` and the
// receiver, subscript and operands of `?oUser:ID?`, `?aIds[i]?` and
// `?sA + sB?` count; a member name does not.
func (s *occurrenceScanner) placeholders(text string, skip int, start Position, params map[string]int) {
	if strings.Count(text, "?") < 2 {
		return
	}
	at, pos := 0, start
	advance := func(to int) {
		pos = advancePosition(pos, text[at:to])
		at = to
	}
	advance(skip)
	for _, p := range ParseSQLPlaceholders(text[skip:]) {
		if !p.IsNamed {
			continue
		}
		advance(skip + p.Start + 1)
		inner := lexer.NewLexer(p.Name).Tokenize()
		for i := range inner {
			if inner[i].Type == lexer.TokenIdentifier && nestedRole(inner, i) == parser.RoleVariable {
				s.token(inner, i, parser.RoleVariable, pos, params)
			}
		}
	}
}

// codeBlock records the occurrences of a `{|params| body}` literal, which
// the lexer keeps as one token. Its parameters hide the enclosing names of
// the same spelling inside the body.
func (s *occurrenceScanner) codeBlock(text string, start Position, outer map[string]int) {
	open := strings.IndexByte(text, '|')
	if open < 0 {
		return
	}
	length := strings.IndexByte(text[open+1:], '|')
	if length < 0 {
		return
	}
	header, body := text[open+1:open+1+length], text[open+length+2:]
	body = strings.TrimSuffix(body, "}")

	params := make(map[string]int, len(outer)+2)
	for name, id := range outer {
		params[name] = id
	}
	headerTokens := lexer.NewLexer(header).Tokenize()
	for _, t := range headerTokens {
		if t.Type == lexer.TokenIdentifier {
			s.nextBindings++
			params[strings.ToLower(t.Text)] = s.nextBindings
		}
	}
	headerStart := advancePosition(start, text[:open+1])
	for i := range headerTokens {
		s.token(headerTokens, i, parser.RoleDeclaredName, headerStart, params)
	}

	bodyTokens := lexer.NewLexer(body).Tokenize()
	bodyStart := advancePosition(start, text[:open+length+2])
	for i := range bodyTokens {
		s.token(bodyTokens, i, nestedRole(bodyTokens, i), bodyStart, params)
	}
}

// nestedRole classifies an identifier inside a code block or placeholder
// from its neighbours: those hold a plain expression, with no declarations.
func nestedRole(tokens []lexer.Token, i int) parser.IdentifierRole {
	if tokens[i].Type != lexer.TokenIdentifier {
		return parser.RoleUnclassified
	}
	if p := prevSignificantToken(tokens, i-1); p >= 0 && tokens[p].Type == lexer.TokenPunctuation && tokens[p].Text == ":" {
		return parser.RoleMember
	}
	if n := nextSignificantToken(tokens, i+1); n >= 0 && tokens[n].Type == lexer.TokenPunctuation {
		switch tokens[n].Text {
		case "(":
			return parser.RoleCall
		case "{":
			return parser.RoleInstantiation
		}
	}
	return parser.RoleVariable
}

// offsetPosition moves a position counted from origin into origin's own
// coordinates. Only the first line shares a line with what precedes it.
func offsetPosition(origin, p Position) Position {
	if p.Line == 0 {
		return Position{Line: origin.Line, Character: origin.Character + p.Character}
	}
	return Position{Line: origin.Line + p.Line, Character: p.Character}
}

// advancePosition returns the position just after text starting at pos.
func advancePosition(pos Position, text string) Position {
	for _, r := range text {
		if r == '\n' {
			pos.Line++
			pos.Character = 0
		} else {
			pos.Character++
		}
	}
	return pos
}

// occurrenceAt returns the occurrence that starts at a position, or nil.
func occurrenceAt(occurrences []occurrence, p Position) *occurrence {
	for i := range occurrences {
		if occurrences[i].Range.Start == p {
			return &occurrences[i]
		}
	}
	return nil
}
