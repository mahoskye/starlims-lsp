package providers

import (
	"slices"
	"strings"
	"sync"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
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
	// deferred marks a name read where its text runs, not where it
	// stands: a `?name?` placeholder of a string or a :REGION payload,
	// run by SQLExecute or GetRegion, or a name in a code block, run by
	// Eval wherever the block is passed.
	deferred bool
	// marker marks a name that is all of a `?...?` marker of SQL text, or
	// all of it but a sign (`?nA?`, `?-nA?`; not `?aR[nA]?`); sign is the
	// text before it, spaces trimmed (`-`).
	marker bool
	sign   string
	// kept marks a deferred name whose string or block is an argument of
	// a built-in function, which runs it there: `SQLExecute("…?sId?…")`,
	// `AScan(a, {|x| x == n})`. It is passed nowhere else.
	kept bool
	// stored marks a deferred name whose string or block is neither run
	// there nor passed or returned: kept in a variable, a field or an
	// array, it may run under any procedure.
	stored bool
	// quoted marks a `?name?` that stands in a single-quoted SQL value of
	// text that is not all of a built-in's argument, or of a :REGION
	// payload: text where the quotes pair as they do in what is written
	// (sqlMarkers), a use where text joined to it later pairs them
	// otherwise.
	quoted bool
	// split marks a name of a `?name?` marker that runs across two of the
	// strings joined into SQL (`"?n" + "A?"`), which no edit of one string
	// renames.
	split bool
}

type occurrenceScanner struct {
	out          []occurrence
	nextBindings int
	deferred     bool
	kept         bool
	stored       bool
	// chain is the `+` chain of the last string scanned, with its markers.
	chain       *sqlChain
	chainTokens *lexer.Token
	chainMarks  []sqlMarker
}

// VariableLines returns the 1-based lines on which name is used or
// declared as a variable in text: placeholders (`?sKey?`) of strings and
// :REGION payloads and code-block bodies count, a code block's own
// parameter of that name does not.
func VariableLines(text, name string) []int {
	var lines []int
	lower := strings.ToLower(name)
	for _, o := range scanOccurrences(lexer.NewLexer(text).Tokenize()) {
		if o.lower == lower && o.binding == 0 && symbolFamily(o.role) == familyVariable {
			lines = append(lines, o.Range.Start.Line+1)
		}
	}
	return lines
}

// UnboundNames returns, in lower case, the names the file reads where no
// variable of its own has them yet: in a procedure that neither takes the
// name as a parameter nor has run a :DECLARE or :PUBLIC of it by then (one
// inside a block binds only its own branch), or outside every procedure
// where no :DECLARE or :PUBLIC there has run by then; a :PUBLIC in a
// procedure binds no read outside it (the SSL runner: 6 before, "Variable
// [zQ] is undefined!" after renaming a read before one). A name the file
// declares :PUBLIC is marked UnboundPublic: what runs the file may read
// it once it has run (the runner: 6, a caller's read of one). Placeholders and
// code-block bodies count. Such a read takes the name from whatever runs
// the code, which may be another script. One of them that a built-in does
// not run where it stands is marked UnboundPassed, bound here or not: it
// is read where it is passed to, which finds its own variable of the name
// first (the SSL runner: 54, a callee's, where the writer's is 29)
// (feature.rename). top lists, in lower case, the variables the file
// names outside every procedure, from the same reading.
func UnboundNames(tokens []lexer.Token, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) (out map[string]Unbound, top map[string]bool) {
	nested := nestedDeclareLines(tokens)
	out, top = map[string]Unbound{}, map[string]bool{}
	type decl struct{ proc, from, to int }
	own := map[string][]decl{}
	for _, v := range variables {
		lower := strings.ToLower(v.Name)
		p := parser.FindProcedureAtLine(procedures, v.Line)
		at, to := -1, 1<<30 // outside every procedure
		if p != nil {
			at, to = p.StartLine, p.EndLine
		}
		if v.Scope == parser.ScopePublic {
			out[lower] |= UnboundPublic
		}
		switch end, inBlock := nested[v.Line]; {
		case v.Scope != parser.ScopeParameter && inBlock:
			own[lower] = append(own[lower], decl{at, v.Line, end})
		default:
			own[lower] = append(own[lower], decl{at, v.Line, to})
		}
	}
	// Text a built-in runs or looks up as it is built may read any word
	// of the file's strings and bodies.
	for w := range BuiltTextWords(tokens) {
		out[w] |= UnboundRead
	}
	for _, o := range scanOccurrences(tokens) {
		if o.binding != 0 || symbolFamily(o.role) != familyVariable {
			continue
		}
		line := o.Range.Start.Line + 1
		at := -1
		if p := parser.FindProcedureAtLine(procedures, line); p != nil {
			at = p.StartLine
		} else {
			top[o.lower] = true
		}
		if o.role == parser.RoleDeclaredName || out[o.lower]&(UnboundRead|UnboundPassed) == UnboundRead|UnboundPassed {
			continue
		}
		if o.deferred && !o.kept {
			out[o.lower] |= UnboundPassed
		}
		bound := false
		for _, d := range own[o.lower] {
			if d.proc == at && d.from <= line && line <= d.to {
				bound = true
				break
			}
		}
		if !bound {
			out[o.lower] |= UnboundRead
		}
	}
	return out, top
}

// BlockParameter reports whether a code block of tokens, nested ones
// among them, has a parameter named word (`{|k| Eval(b, k)}`).
func BlockParameter(tokens []lexer.Token, word string) bool {
	lower := strings.ToLower(word)
	for _, o := range scanOccurrences(tokens) {
		if o.binding != 0 && o.role == parser.RoleDeclaredName && o.lower == lower {
			return true
		}
	}
	return false
}

// Unbound is how a file reads a name no variable of its own has.
type Unbound uint8

const (
	// UnboundRead: read there.
	UnboundRead Unbound = 1 << iota
	// UnboundPassed: in a `?name?` string or a code block that may be
	// passed on and read where it runs, bound where it is written or not.
	UnboundPassed
	// UnboundPublic: declared :PUBLIC, which what runs the file may read.
	UnboundPublic
)

// scanOccurrences lists every occurrence in source order.
func scanOccurrences(tokens []lexer.Token) []occurrence {
	return scanOccurrencesWith(tokens, parser.IdentifierRoles(tokens))
}

// scanOccurrencesWith is scanOccurrences with the tokens' roles known.
func scanOccurrencesWith(tokens []lexer.Token, roles []parser.IdentifierRole) []occurrence {
	var s occurrenceScanner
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
		if n := len(runes) - 2; n > 0 && !tok.Unterminated {
			switch textArgument(tokens, i) {
			case textName:
				// IsDefined("nK") looks the variable up by its name.
				if name := string(runes[1 : 1+n]); isUserDefinedIdentifier(name) {
					s.add(name, Position{Line: start.Line, Character: start.Character + 1}, parser.RoleVariable, params)
				}
				return
			case textCode:
				// ExecUdf("nK * 2") runs the text here, as code.
				inner := lexer.NewLexer(string(runes[1 : 1+n])).Tokenize()
				at := Position{Line: start.Line, Character: start.Character + 1}
				for k := range inner {
					s.token(inner, k, nestedRole(inner, k), at, params)
				}
				return
			}
		}
		// A string joined by `+` runs as part of the joined text, which is
		// passed, kept or returned as a whole (SQLExecute("…" + "…")).
		chain := s.chainOf(tokens, i)
		s.deferred, s.kept = true, s.kept || chain.whole
		// Only a string with a `?name?` placeholder holds a name to keep.
		s.stored = !s.kept && strings.Contains(tok.Text, "?") && storedValue(tokens, chain.first)
		s.markers(tok.Text, 1, len(literalContent(tok)), chain, i, start, params)
		s.deferred, s.kept, s.stored = false, false, false
	case lexer.TokenRegionBody:
		s.deferred = true
		s.markers(tok.Text, 0, len(tok.Text), sqlChain{first: -1, text: tok.Text, at: map[int]int{i: 0}}, i, start, params)
		s.deferred = false
	case lexer.TokenCodeBlock:
		outer, outerStored := s.kept, s.stored
		s.deferred, s.kept = true, outer || builtinArgument(tokens, i)
		s.stored = !s.kept && (outerStored || storedValue(tokens, i))
		s.codeBlock(tok.Text, start, params)
		s.deferred, s.kept, s.stored = false, outer, outerStored
	}
}

func (s *occurrenceScanner) add(name string, start Position, role parser.IdentifierRole, params map[string]int) {
	o := occurrence{
		Range:       Range{Start: start, End: Position{Line: start.Line, Character: start.Character + len([]rune(name))}},
		lower:       strings.ToLower(name),
		role:        role,
		blockParams: params,
		deferred:    s.deferred,
		kept:        s.kept,
		stored:      s.stored,
	}
	if symbolFamily(role) == familyVariable {
		o.binding = params[o.lower]
	}
	s.out = append(s.out, o)
}

// markers records the variables read by the `?...?` markers of a string
// or a :REGION payload (sqlMarkers): SQLExecute resolves them by name when
// the statement runs, so they are uses of the variable. Both `?sId?` and
// the receiver, subscript and operands of `?oUser:ID?`, `?aIds[i]?` and
// `?sA + sB?` count; a member name does not. text is the token's text, skip
// the width of its opening delimiter, and
// chain the text it is joined into, where token i's content starts at
// chain.at[i]. A marker in a quoted value is text where the chain is the
// whole SQL that runs, and is left; elsewhere what is joined to the chain
// may pair the quotes otherwise, and it is marked quoted.
func (s *occurrenceScanner) markers(text string, skip, n int, chain sqlChain, i int, start Position, params map[string]int) {
	from := chain.at[i]
	if size, ok := chain.size[i]; ok {
		n = min(n, size)
	}
	if strings.Count(chain.text, "?") < 2 {
		return
	}
	at, pos := 0, start
	advance := func(to int) {
		pos = advancePosition(pos, text[at:to])
		at = to
	}
	for _, m := range s.chainMarkers(chain) {
		if m.end <= from || m.start >= from+n {
			continue // not in this literal
		}
		if m.quoted && chain.call != "" && !m.unsure {
			continue // text of the SQL that runs, no use
		}
		if m.built {
			continue // its name is built where it runs (BuildsText)
		}
		innerText := chain.text[m.start+1 : m.end-1]
		runeAt, byteAt := 0, 0 // a name's rune offset, kept with its byte offset
		for _, name := range markerNames(innerText) {
			for ; runeAt < name.Offset && byteAt < len(innerText); runeAt++ {
				_, w := utf8.DecodeRuneInString(innerText[byteAt:])
				byteAt += w
			}
			p := m.start + 1 + byteAt
			q := p + len(name.Text)
			if (p > 0 && chain.text[p-1] == opaqueText[0]) || (q < len(chain.text) && chain.text[q] == opaqueText[0]) {
				continue // a name built where it runs (BuildsText)
			}
			if p < from || p >= from+n {
				continue // another literal's
			}
			advance(skip + p - from)
			s.add(name.Text, pos, parser.RoleVariable, params)
			o := &s.out[len(s.out)-1]
			o.quoted = m.quoted || m.unsure
			if whole := strings.TrimSpace(innerText); strings.TrimSpace(strings.TrimLeft(whole, "+-")) == name.Text {
				o.marker, o.sign = true, whole[:len(whole)-len(name.Text)]
			}
			if o.split = q > from+n; o.split {
				o.Range.End = advancePosition(pos, text[skip+p-from:skip+n])
			}
		}
	}
}

// markerNames lists the variables a marker's text reads, each with its
// rune offset in the text: its names, and the names in its strings that a
// built-in reads by name or runs as code (`?IIf(IsDefined('nA'), 1, 0)?`,
// `?ExecUdf('nA * 2')?`), for SQLExecute runs a span that is a call.
func markerNames(text string) []lexer.Token {
	return namesIn(markerTokens(text), 0)
}

// namesIn lists the variables code read from text reads, with their
// offsets in the text past base, the names in strings of strings too
// (`?ExecUdf('GetByName([nA])')?`).
func namesIn(inner []lexer.Token, base int) []lexer.Token {
	var out []lexer.Token
	for k, t := range inner {
		switch {
		case t.Type == lexer.TokenIdentifier && nestedRole(inner, k) == parser.RoleVariable:
			t.Offset += base
			out = append(out, t)
		case t.Type == lexer.TokenString && !t.Unterminated && len(t.Text) > 2:
			content := t.Text[1 : len(t.Text)-1]
			switch textArgument(inner, k) {
			case textName:
				if isUserDefinedIdentifier(content) {
					out = append(out, lexer.Token{Type: lexer.TokenIdentifier, Text: content, Offset: base + t.Offset + 1})
				}
			case textCode:
				out = append(out, namesIn(lexer.NewLexer(content).Tokenize(), base+t.Offset+1)...)
			}
		}
	}
	return out
}

// spanBuildsText reports whether the code of a span, or code in its
// strings, gives one of textBuiltins text other than string literals
// (`?ExecUdf('n' + 'A')?`).
func spanBuildsText(inner []lexer.Token) bool {
	if builtinBuildsText(inner) {
		return true
	}
	for k, t := range inner {
		if t.Type == lexer.TokenString && !t.Unterminated && len(t.Text) > 2 && textArgument(inner, k) == textCode {
			if spanBuildsText(lexer.NewLexer(t.Text[1 : len(t.Text)-1]).Tokenize()) {
				return true
			}
		}
	}
	return false
}

// markerCache keeps the tokens of marker text: a rename scans the same
// files several times, and their markers' text is lexed once. The tokens
// are only read. It is emptied when it grows past markerCacheSize.
var (
	markerCacheMu sync.Mutex
	markerCache   = map[string][]lexer.Token{}
)

const markerCacheSize = 1 << 14

// markerTokens lexes the text of a marker, from markerCache when it can.
func markerTokens(text string) []lexer.Token {
	markerCacheMu.Lock()
	toks, ok := markerCache[text]
	markerCacheMu.Unlock()
	if ok {
		return toks
	}
	toks = lexer.NewLexer(text).Tokenize()
	markerCacheMu.Lock()
	if len(markerCache) >= markerCacheSize {
		clear(markerCache)
	}
	markerCache[text] = toks
	markerCacheMu.Unlock()
	return toks
}

// chainOf is sqlChainOf, kept while the scanner is in one chain.
func (s *occurrenceScanner) chainOf(tokens []lexer.Token, i int) sqlChain {
	if s.chain != nil && s.chainTokens == &tokens[0] {
		if _, ok := s.chain.at[i]; ok && s.chain.first <= i && i <= s.chain.last {
			return *s.chain
		}
	}
	c := sqlChainOf(tokens, i)
	s.chain, s.chainTokens, s.chainMarks = &c, &tokens[0], nil
	return c
}

// chainMarkers is sqlMarkers of the chain, kept with it.
func (s *occurrenceScanner) chainMarkers(c sqlChain) []sqlMarker {
	if s.chain != nil && c.first >= 0 && s.chain.first == c.first && s.chain.text == c.text {
		if s.chainMarks == nil {
			s.chainMarks = c.markers()
		}
		return s.chainMarks
	}
	return c.markers()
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
	if p := previousSignificantTokenIndex(tokens, i-1); p >= 0 && tokens[p].Type == lexer.TokenPunctuation && tokens[p].Text == ":" {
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

// builtinArgument reports whether the token at i stands alone as an
// argument of a built-in function: `SQLExecute("…", …)`, not a call of a
// procedure, of DoProc or ExecFunction, or of a method, which may pass it on.
func builtinArgument(tokens []lexer.Token, i int) bool {
	return builtinArgumentSpan(tokens, i, i)
}

// builtinArgumentSpan is builtinArgument for the expression from first to
// last, which parentheses of its own may enclose (`SQLExecute(("…"))`).
func builtinArgumentSpan(tokens []lexer.Token, first, last int) bool {
	before := previousSignificantTokenIndex(tokens, first-1)
	after := nextSignificantToken(tokens, last+1)
	for before >= 0 && after >= 0 && tokens[before].Text == "(" && tokens[after].Text == ")" {
		if p := previousSignificantTokenIndex(tokens, before-1); p >= 0 && (tokens[p].Text == "(" || tokens[p].Text == ",") {
			before, after = p, nextSignificantToken(tokens, after+1)
			continue
		}
		break
	}
	if before < 0 || after < 0 || (tokens[before].Text != "(" && tokens[before].Text != ",") || (tokens[after].Text != ")" && tokens[after].Text != ",") {
		return false
	}
	depth := 0
	for j := before; j >= 0; j-- {
		switch t := tokens[j]; {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment:
		case t.Text == ")" || t.Text == "]" || t.Text == "}":
			if o := bracketsOf(tokens).open[j]; o >= 0 {
				j = o // over the group
				continue
			}
			depth++
		case t.Text == "[" || t.Text == "{":
			if depth == 0 {
				return false
			}
			depth--
		case t.Text == "(":
			if depth > 0 {
				depth--
				continue
			}
			name := previousSignificantTokenIndex(tokens, j-1)
			if name < 0 || tokens[name].Type != lexer.TokenIdentifier {
				return false
			}
			if colon := previousSignificantTokenIndex(tokens, name-1); colon >= 0 && tokens[colon].Text == ":" {
				return false
			}
			switch strings.ToLower(tokens[name].Text) {
			case "aadd", "afill", "ains":
				return false // it keeps the value in the array
			case "eval":
				// Its first argument runs here; the rest go to that block,
				// which may pass them on.
				return j == before
			case "doproc", "execfunction", "execudf", "createudobject", "runds":
				return false
			}
			return constants.IsSSLFunction(tokens[name].Text)
		case t.Text == ";":
			return false
		}
	}
	return false
}

// storedValue reports whether the string or code block at i is kept
// rather than passed: not an argument of a call (a built-in that keeps
// its value in an array counts as keeping it) and not returned.
func storedValue(tokens []lexer.Token, i int) bool {
	before := previousSignificantTokenIndex(tokens, i-1)
	if before < 0 {
		return true
	}
	if t := tokens[before]; t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":RETURN") {
		return false
	}
	if tokens[before].Text != "(" && tokens[before].Text != "," {
		return true
	}
	depth := 0
	for j := before; j >= 0; j-- {
		switch t := tokens[j]; {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment:
		case t.Text == ")" || t.Text == "]" || t.Text == "}":
			if o := bracketsOf(tokens).open[j]; o >= 0 {
				j = o // over the group
				continue
			}
			depth++
		case t.Text == "(" || t.Text == "[" || t.Text == "{":
			if depth > 0 {
				depth--
				continue
			}
			name := previousSignificantTokenIndex(tokens, j-1)
			if t.Text != "(" || name < 0 || tokens[name].Type != lexer.TokenIdentifier {
				return true
			}
			switch strings.ToLower(tokens[name].Text) {
			case "aadd", "afill", "ains":
				return true
			}
			return false
		case t.Text == ";":
			return true
		}
	}
	return true
}

type textUse int

const (
	textNone textUse = iota
	textName         // a variable's name: IsDefined("nK")
	textCode         // code run there: ExecUdf("nK * 2")
)

// textArgument reports how the built-in call a string at i stands alone in
// reads it (the SSL runner): as the name of a variable of the caller's,
// for IsDefined, GetByName, SetByName, LKill, CreateLocal and CreatePublic
// and each name in GetInlineCode's list, or as code it runs there, for
// ExecUdf, LimsType and LCase's two branches.
func textArgument(tokens []lexer.Token, i int) textUse {
	before := previousSignificantTokenIndex(tokens, i-1)
	after := nextSignificantToken(tokens, i+1)
	if before < 0 || after < 0 || !strings.Contains("(,{", tokens[before].Text) || !strings.Contains("),}", tokens[after].Text) {
		return textNone
	}
	depth, arg, inList := 0, 0, false
	for j := before; j >= 0; j-- {
		switch t := tokens[j]; {
		case t.Type != lexer.TokenPunctuation:
		case t.Text == ")" || t.Text == "]" || t.Text == "}":
			if o := bracketsOf(tokens).open[j]; o >= 0 {
				j = o // over the group
				continue
			}
			depth++
		case t.Text == "[":
			if depth == 0 {
				return textNone
			}
			depth--
		case t.Text == "{":
			if depth == 0 {
				if inList {
					return textNone
				}
				inList, arg = true, 0
				continue
			}
			depth--
		case t.Text == "," && depth == 0:
			arg++
		case t.Text == ";":
			return textNone
		case t.Text == "(":
			if depth > 0 {
				depth--
				continue
			}
			name := previousSignificantTokenIndex(tokens, j-1)
			if name < 0 || tokens[name].Type != lexer.TokenIdentifier {
				return textNone
			}
			if colon := previousSignificantTokenIndex(tokens, name-1); colon >= 0 && tokens[colon].Text == ":" {
				return textNone
			}
			switch strings.ToLower(tokens[name].Text) {
			case "isdefined", "getbyname", "setbyname", "lkill", "createlocal", "createpublic":
				if arg == 0 && !inList {
					return textName
				}
			case "getinlinecode":
				if arg == 1 && inList {
					return textName
				}
			case "execudf", "limstype":
				if arg == 0 && !inList {
					return textCode
				}
			case "lcase":
				// LCase(cond, "a", "b") runs one of its strings as code.
				if (arg == 1 || arg == 2) && !inList {
					return textCode
				}
			}
			return textNone
		}
	}
	return textNone
}

// textBuiltins are the built-ins that run text as code or look a variable
// up by the name in it, and the arguments that text is (textArgument).
var textBuiltins = map[string][]int{
	"execudf": {0}, "limstype": {0}, "isdefined": {0}, "getbyname": {0}, "setbyname": {0},
	"lkill": {0}, "createlocal": {0}, "createpublic": {0}, "lcase": {1, 2}, "getinlinecode": {1},
}

// BuiltTextWords returns, in lower case, the words of the file's strings,
// :REGION bodies and inline-code bodies when one of textBuiltins gets text
// other than string literals (`ExecUdf(sCode)`, `GetByName(IIf(b, "nA",
// "nB"))`, `ExecUdf(GetRegion("R1"))`): that text is built where it runs
// and may be any of them. Strings textArgument reads are uses already, and
// left out. nil when no such call is in the file.
func BuiltTextWords(tokens []lexer.Token) map[string]bool {
	if !BuildsText(tokens) {
		return nil
	}
	words := map[string]bool{}
	add := func(text string) {
		for _, u := range lexer.NewLexer(text).Tokenize() {
			if u.Type == lexer.TokenIdentifier {
				words[strings.ToLower(u.Text)] = true
			}
		}
	}
	inline := InlineCodeLines(tokens)
	for i, t := range tokens {
		switch {
		case t.Type == lexer.TokenString && textArgument(tokens, i) == textNone:
			if s, ok := stringContent(t); ok {
				add(s)
			}
		case t.Type == lexer.TokenRegionBody:
			add(t.Text)
		case t.Type == lexer.TokenIdentifier && inline(t.Line):
			words[strings.ToLower(t.Text)] = true
		}
	}
	return words
}

// BuildsText reports whether one of textBuiltins in tokens gets text other
// than string literals, which it builds where it runs (BuiltTextWords), or
// a `?name?` marker of SQL holds text that is not a literal (`"?" + s +
// "?"`), whose name SQLExecute builds where it runs.
func BuildsText(tokens []lexer.Token) bool {
	return builtinBuildsText(tokens) || markerBuildsName(tokens)
}

// markerBuildsName reports whether a `?name?` marker of SQL SQLExecute
// runs (sqlTextArgument) holds text that is not a literal, or is code
// that builds text (spanBuildsText). Other SQL built-ins read no marker.
func markerBuildsName(tokens []lexer.Token) bool {
	read := -1 // the last token of the chain read last: each chain is read once
	for i, t := range tokens {
		if i <= read || t.Type != lexer.TokenString || !strings.Contains(t.Text, "?") {
			continue
		}
		// A built-in may make a marker of a whole one in its text
		// (`StrTran("select ?nZ? as x", "Z", "A")`, the SSL runner: nA).
		if fn, _ := cutCall(tokens, i); fn != "" {
			return true
		}
		c := sqlChainOf(tokens, i)
		read = c.last
		if c.call != "sqlexecute" {
			continue
		}
		for _, m := range c.markers() {
			if m.built && (!m.quoted || m.unsure) || !m.built && spanBuildsText(markerTokens(c.text[m.start+1:m.end-1])) {
				return true
			}
		}
	}
	return false
}

// markerMayBuild reports whether a `?name?` marker of SQL text whose use
// is not seen here may be lower where the text runs: one begun or ended
// at an end of the text, or at a piece that is not a literal, which what
// it is joined to there finishes (`x := "select ?nA"`, run as `x + "? as
// y"`; the SSL runner: nA). The name begins or ends with what is shown.
func markerMayBuild(tokens []lexer.Token, lower string) bool {
	read := -1
	for i, t := range tokens {
		if i <= read || t.Type != lexer.TokenString || !strings.Contains(t.Text, "?") {
			continue
		}
		c := sqlChainOf(tokens, i)
		read = c.last
		if c.call != "" {
			continue
		}
		for _, m := range c.markers() {
			if !m.built {
				continue
			}
			for _, run := range strings.FieldsFunc(c.text[max(m.start, 0):min(m.end, len(c.text))], func(r rune) bool { return r >= 0x80 || !isIdentifierChar(byte(r)) }) {
				if run = strings.ToLower(run); strings.HasPrefix(lower, run) || strings.HasSuffix(lower, run) {
					return true
				}
			}
		}
	}
	return false
}

func builtinBuildsText(tokens []lexer.Token) bool {
	for i, t := range tokens {
		args, ok := textBuiltins[strings.ToLower(t.Text)]
		if !ok || t.Type != lexer.TokenIdentifier {
			continue
		}
		open := nextSignificantToken(tokens, i+1)
		if open < 0 || tokens[open].Text != "(" {
			continue
		}
		parts := callArguments(tokens, open)
		list := strings.EqualFold(t.Text, "GetInlineCode") // a list of names
		for _, a := range args {
			if a >= len(parts) {
				continue
			}
			for _, u := range parts[a] {
				if u.Type != lexer.TokenString && !(list && (u.Text == "{" || u.Text == "}" || u.Text == ",")) {
					return true
				}
			}
			if !list && len(parts[a]) != 1 {
				return true
			}
		}
	}
	return false
}

// codeBuiltins are the built-ins that run a code block or SQL text they
// are given, whose `?name?` placeholders read variables where it runs,
// with the argument it is: those whose parameter the reference gives as a
// block, or as SQL command text. ArrayCalc's SORT takes a comparison
// block (the SSL runner: 3 before, "Variable [nK] is undefined!" after
// renaming the variable a block passed in reads), and so does SortArray
// as its second argument, which the reference does not list (the runner
// sorts with it: 1, then "Variable [nK] is undefined!").
var codeBuiltins = map[string]int{
	"eval": 0, "aeval": 1, "aevala": 1, "ascan": 1, "ascanexact": 1, "arraycalc": 2, "sortarray": 1,
	"sqlexecute": 0, "getdataset": 0, "getdatasetex": 0, "getdatasetwithschemafromselect": 0,
	"getdatasetxmlfromselect": 0, "getnetdataset": 0, "getssldataset": 0, "lsearch": 0,
	"lselect": 0, "lselect1": 0, "lselectc": 0, "runsql": 0, "xmlexportsql": 0,
}

// RunsPassedCode reports whether one of codeBuiltins in tokens, a code
// block's body among them, runs a block or SQL text not written in its
// call: one held in a variable, passed in or returned, which may come
// from another script and read a variable of the code it runs under.
func RunsPassedCode(tokens []lexer.Token) bool {
	for i, t := range tokens {
		if t.Type == lexer.TokenCodeBlock {
			if b := readCodeBlock(t); b != nil && RunsPassedCode(b.body()) {
				return true
			}
			continue
		}
		at, ok := codeBuiltins[strings.ToLower(t.Text)]
		if !ok || t.Type != lexer.TokenIdentifier {
			continue
		}
		open := nextSignificantToken(tokens, i+1)
		if open < 0 || tokens[open].Text != "(" {
			continue
		}
		parts := callArguments(tokens, open)
		// Only a name (a variable, a call, a member) may hold code from
		// elsewhere: literals written in the call, `NIL`, `("a")`, `{1}`,
		// `"a" + ""` or none at all, are no code from elsewhere (the SSL
		// runner gives the same before a hand rename and after).
		if at < len(parts) && holdsName(parts[at]) {
			return true
		}
	}
	return false
}

// holdsName reports whether tokens hold an identifier.
func holdsName(tokens []lexer.Token) bool {
	for _, t := range tokens {
		if t.Type == lexer.TokenIdentifier {
			return true
		}
	}
	return false
}

// StringsMayName reports whether text built from the strings of tokens may
// be lower, a name in lower case: a word of one, or a name that the last
// word of one joined to what follows begins (`"nK" + LTrim(Str(n))` builds
// nK1) or the first word of one joined to what precedes ends (`s + "K"`).
func StringsMayName(tokens []lexer.Token, lower string) bool {
	return StringNamesOf(tokens).MayName(lower)
}

// StringNames is what StringsMayName asks of a file's strings, read once:
// the words in them, and the ends of the ones joined to other text.
type StringNames struct {
	words    map[string]bool
	endsOf   []string // a string's first word, joined to what precedes
	startsOf []string // a string's last word, joined to what follows
	cuts     []string // a string a built-in takes part of (`Left("nAx", 2)`)
}

// StringNamesOf reads the strings of tokens for StringsMayName.
func StringNamesOf(tokens []lexer.Token) StringNames {
	var n StringNames
	n.read(tokens, false)
	return n
}

// read adds the strings of tokens, and those of the code of a `?...?`
// span in them (`"?ExecUdf('n' + 'A')?"`); deep, those of every string
// in them, as in a span's code.
func (n *StringNames) read(tokens []lexer.Token, deep bool) {
	for i, t := range tokens {
		if t.Type != lexer.TokenString {
			continue
		}
		s, ok := stringContent(t)
		if !ok || s == "" {
			continue
		}
		s = strings.ToLower(s)
		head := len(s) - len(strings.TrimLeftFunc(s, func(r rune) bool { return r < 0x80 && isIdentifierChar(byte(r)) }))
		tail := len(strings.TrimRightFunc(s, func(r rune) bool { return r < 0x80 && isIdentifierChar(byte(r)) }))
		before, after := previousSignificantTokenIndex(tokens, i-1), nextSignificantTokenIndex(tokens, i+1)
		if before >= 0 && tokens[before].Text == "+" && head > 0 {
			n.endsOf = append(n.endsOf, s[:head])
		}
		if after >= 0 && tokens[after].Text == "+" && tail < len(s) {
			n.startsOf = append(n.startsOf, s[tail:])
		}
		n.cut(tokens, i, s)
		inner := lexer.NewLexer(s).Tokenize()
		for _, u := range inner {
			if u.Type == lexer.TokenIdentifier {
				if n.words == nil {
					n.words = map[string]bool{}
				}
				n.words[u.Text] = true
			}
		}
		switch {
		case deep:
			n.read(inner, true)
		case strings.Contains(s, "?"):
			for _, m := range scanMarkers(s, true, false) {
				if !m.built {
					n.read(markerTokens(s[m.start+1:m.end-1]), true)
				}
			}
		}
	}
}

// cut reads a string, s in lower case, that a built-in gives part of or
// changes as its first argument: any part of it may be a name (the SSL
// runner: `GetByName(Left("nAx", 2))` reads nA), and StrTran or Replace
// with literal text puts its words in (`StrTran("nZ", "Z", "A")`, nA).
func (n *StringNames) cut(tokens []lexer.Token, i int, s string) {
	fn, parts := cutCall(tokens, i)
	switch fn {
	case "left", "right", "substr":
		n.cuts = append(n.cuts, s)
	case "strtran", "replace":
		literal := func(k int) (string, bool) {
			if k >= len(parts) {
				return "", k == 2 // StrTran(s, a) takes a out
			}
			if len(parts[k]) != 1 || parts[k][0].Type != lexer.TokenString {
				return "", false
			}
			v, ok := stringContent(parts[k][0])
			return strings.ToLower(v), ok
		}
		from, okFrom := literal(1)
		to, okTo := literal(2)
		if !okFrom || !okTo || from == "" {
			n.cuts = append(n.cuts, s)
			return
		}
		for _, u := range lexer.NewLexer(strings.ReplaceAll(s, from, to)).Tokenize() {
			if u.Type == lexer.TokenIdentifier {
				if n.words == nil {
					n.words = map[string]bool{}
				}
				n.words[u.Text] = true
			}
		}
	}
}

// cutCall gives, in lower case, the built-in that cuts or changes the
// string at i, its first argument alone (`Left("nAx", 2)`), with its
// arguments; "" when none does.
func cutCall(tokens []lexer.Token, i int) (string, [][]lexer.Token) {
	open := previousSignificantTokenIndex(tokens, i-1)
	if open < 1 || tokens[open].Text != "(" {
		return "", nil
	}
	call := previousSignificantTokenIndex(tokens, open-1)
	if call < 0 || tokens[call].Type != lexer.TokenIdentifier || memberAt(tokens, call) {
		return "", nil
	}
	parts := callArguments(tokens, open)
	if len(parts) == 0 || len(parts[0]) != 1 {
		return "", nil
	}
	switch fn := strings.ToLower(tokens[call].Text); fn {
	case "left", "right", "substr", "strtran", "replace":
		return fn, parts
	}
	return "", nil
}

// MayName reports whether text built from the strings may be lower.
func (n StringNames) MayName(lower string) bool {
	return n.words[lower] ||
		slices.ContainsFunc(n.cuts, func(c string) bool { return strings.Contains(c, lower) }) ||
		slices.ContainsFunc(n.endsOf, func(e string) bool { return strings.HasSuffix(lower, e) }) ||
		slices.ContainsFunc(n.startsOf, func(s string) bool { return strings.HasPrefix(lower, s) })
}

// callArguments returns the significant tokens of each argument of the
// call whose '(' is at open.
func callArguments(tokens []lexer.Token, open int) [][]lexer.Token {
	var inner []lexer.Token
	depth := 0
	for _, t := range tokens[open+1:] {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		switch t.Text {
		case "(", "[", "{":
			depth++
		case ")", "]", "}":
			if depth == 0 {
				return splitTopLevel(inner, ",")
			}
			depth--
		case ";":
			return nil
		}
		inner = append(inner, t)
	}
	return nil
}
