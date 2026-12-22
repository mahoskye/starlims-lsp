package providers

import (
	"regexp"
	"slices"
	"strconv"
	"strings"
	"unicode"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// sqlChain is the text a string literal is part of when it runs as SQL:
// the literals joined to it by `+`, each other operand standing for text
// with no quote and no `?` in it. SQLExecute pairs quotes and finds
// `?name?` markers in the joined text, not in each literal, so a quote in
// one piece may close a value another opened (`"… = '" + s + "' AND ID =
// ?nId?"`).
type sqlChain struct {
	first, last int         // the chain's first and last token
	text        string      // the joined text
	at          map[int]int // a literal's token index → its content's offset in text
	// size: a literal's length in text, where it is less than its
	// content's: `-` drops the spaces that end the text before it.
	size map[int]int
	// whole: the chain is all of an argument of a built-in function, the
	// SQL that runs as it stands.
	whole bool
	// call: the SQL built-in (codeBuiltins) whose SQL text the chain is,
	// in lower case, "" when none: a quoted value in it is text of the
	// SQL, no marker.
	call string
	// heldOdd: the chain is held by a variable whose text a quote may
	// stand before (quoteFlow): every marker of it may be in a quoted
	// value where it runs.
	heldOdd bool
	// unknown, unknownAt: an operand's text may hold a quote not seen
	// here (quoteFlow), the first such at offset unknownAt of text; a
	// marker after it may be in a quoted value.
	unknown   bool
	unknownAt int
}

// markers lists the chain's markers. SQLExecute reads every span as the
// compiler does; the other SQL built-ins take positional `?` and read no
// marker (the SSL runner: only SQLExecute calls SqlParamsSsl); text whose
// use is not seen here is read with care (sqlMarkers).
func (c sqlChain) markers() []sqlMarker {
	var out []sqlMarker
	switch c.call {
	case "":
		out = sqlMarkers(c.text, false)
		for i := range out {
			out[i].unsure = out[i].unsure || c.heldOdd
		}
	case "sqlexecute":
		out = sqlMarkers(c.text, true)
	}
	for i := range out {
		out[i].unsure = out[i].unsure || c.unknown && out[i].end > c.unknownAt
	}
	return out
}

// opaqueText stands for an operand that is not a literal.
const opaqueText = "\x01"

// sqlChainOf reads the chain the string literal at i stands in. An
// expression with any operator but `+` beside its literals (`"a" + x ==
// "b"`) is no text to join: the literal is its own chain then.
func sqlChainOf(tokens []lexer.Token, i int) sqlChain {
	alone := sqlChain{first: i, last: i, text: literalContent(tokens[i]), at: map[int]int{i: 0}}
	first, okL := chainEnd(tokens, i, -1)
	last, okR := chainEnd(tokens, i, +1)
	// A piece in grouping parentheses joins the text around them
	// (`("select ?nA") + ("? as x")`).
	for okL && okR {
		open, closing := previousSignificantTokenIndex(tokens, first-1), nextSignificantToken(tokens, last+1)
		if open < 0 || closing < 0 || tokens[open].Text != "(" || tokens[closing].Text != ")" {
			break
		}
		before, after := previousSignificantTokenIndex(tokens, open-1), nextSignificantToken(tokens, closing+1)
		if !(before >= 0 && joinOperator(tokens[before])) && !(after >= 0 && joinOperator(tokens[after])) {
			break
		}
		// A call's brackets are not a group (`Upper("'y'") + "?nA?"`).
		if before >= 0 && (tokens[before].Type == lexer.TokenIdentifier || tokens[before].Text == ")" || tokens[before].Text == "]") {
			break
		}
		first, okL = chainEnd(tokens, open, -1)
		last, okR = chainEnd(tokens, closing, +1)
	}
	flow := quoteFlowOf(tokens)
	if !okL || !okR {
		alone.whole = builtinArgument(tokens, i)
		alone.call = sqlTextArgument(tokens, i, i)
		alone.held(tokens, flow)
		return alone
	}
	c := sqlChain{first: first, last: last, at: map[int]int{}, size: map[int]int{}}
	var text strings.Builder
	var lits []int    // the literals written, in order
	var segment []int // the significant tokens of the segment so far
	flush := func() {
		if len(segment) == 0 {
			return
		}
		if len(segment) == 3 && tokens[segment[0]].Text == "(" && tokens[segment[2]].Text == ")" {
			segment = segment[1:2] // `("…")`
		}
		switch {
		case len(segment) == 1 && tokens[segment[0]].Type == lexer.TokenString:
			c.at[segment[0]] = text.Len()
			text.WriteString(literalContent(tokens[segment[0]]))
			lits = append(lits, segment[0])
		default:
			var vars []string
			quotes, unknown, _ := flow.operand(tokens, segment[0], segment[len(segment)-1]+1, &vars)
			if unknown && !c.unknown {
				c.unknown, c.unknownAt = true, text.Len()
			}
			text.WriteString(opaqueText)
			if !unknown && quotes%2 == 1 {
				text.WriteByte('\'') // `IIf(b, "'", "x'")`
			}
			// A piece may give a `?` of the text it holds, which another
			// piece closes (`StrTran("select ?nZ", "Z", "A") + "? as x"`,
			// the SSL runner: ?nA?): its name is built.
			if mayOpenMark(tokens, segment) {
				text.WriteString("?" + opaqueText)
			}
		}
		segment = segment[:0]
	}
	depth := 0
	// A group of joined pieces in brackets is read as its pieces
	// (`"select " + ("?nA" + "?")`); groups holds where the text of each
	// open one begins, past which its `-` trims nothing.
	var groups []int
	closes := map[int]bool{}
	for j := first; j <= last; j++ {
		t := tokens[j]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if depth == 0 && len(segment) == 0 && t.Text == "(" {
			if end, ok := joinGroupEnd(tokens, j, last, closes); ok {
				closes[end] = true
				groups = append(groups, text.Len())
				continue
			}
		}
		if depth == 0 && closes[j] {
			flush()
			groups = groups[:len(groups)-1]
			continue
		}
		if depth == 0 && joinOperator(t) {
			flush()
			// `-` joins the text before it, its ending spaces dropped
			// (the SSL runner: `"?n   " - "A?"` reads nA).
			if t.Text == "-" {
				floor := 0
				if len(groups) > 0 {
					floor = groups[len(groups)-1]
				}
				kept := text.String()[:floor] + strings.TrimRight(text.String()[floor:], " ")
				text.Reset()
				text.WriteString(kept)
				for k := len(lits) - 1; k >= 0 && c.at[lits[k]]+len(literalContent(tokens[lits[k]])) > len(kept); k-- {
					c.size[lits[k]] = max(0, len(kept)-c.at[lits[k]])
				}
			}
			continue
		}
		switch t.Text {
		case "(", "[", "{":
			depth++
		case ")", "]", "}":
			depth--
		}
		segment = append(segment, j)
	}
	flush()
	c.text = text.String()
	c.held(tokens, flow)
	c.whole = builtinArgumentSpan(tokens, c.first, c.last)
	c.call = sqlTextArgument(tokens, c.first, c.last)
	return c
}

// held reads where the chain's text goes (quoteFlow): assigned or added
// to a variable, as an element of an array assigned whole, or as an
// argument beside one whose text may hold a quote (`StrTran("…?nA?…",
// "#", "'")`), which a built-in may put anywhere in it.
func (c *sqlChain) held(tokens []lexer.Token, flow *quoteFlow) {
	before := previousSignificantTokenIndex(tokens, c.first-1)
	if before < 0 {
		return
	}
	switch tokens[before].Text {
	case ":=", "+=", "-=":
		if target := assignTarget(tokens, before); target >= 0 {
			name := flow.key(target, tokens[target].Text)
			c.heldOdd = flow.h[name] || tokens[before].Text != ":=" && flow.q[name]
		}
	case "{", ",", "(":
		open, closing := bracketsOf(tokens).around[c.first], -1
		if open < 0 {
			return
		}
		if closing = flow.closeAt(tokens, open); closing < 0 {
			return
		}
		if tokens[open].Text == "{" {
			// An element of an array assigned whole.
			if op := previousSignificantTokenIndex(tokens, open-1); op >= 0 && (tokens[op].Text == ":=" || tokens[op].Text == "+=" || tokens[op].Text == "-=") {
				if target := assignTarget(tokens, op); target >= 0 {
					name := flow.key(target, tokens[target].Text)
					c.heldOdd = flow.h[name] || flow.q[name]
				}
			}
			return
		}
		name := previousSignificantTokenIndex(tokens, open-1)
		if tokens[open].Text != "(" || name < 0 || tokens[name].Type != lexer.TokenIdentifier || sqlTextArgument(tokens, c.first, c.last) != "" {
			return
		}
		// The other arguments of the call.
		from := open + 1
		for _, end := range flow.argEnds(tokens, open, closing) {
			if end < c.first || from > c.last {
				if q, unknown := flow.level(tokens, from, end, "", false); unknown || q%2 == 1 {
					c.unknown, c.unknownAt = true, 0
				}
			}
			from = end + 1
		}
	}
}

// argumentEnds returns the indexes of the `,` between the arguments of
// the call whose brackets are at open and closing, then closing.
func argumentEnds(tokens []lexer.Token, open, closing int) []int {
	var ends []int
	depth := 0
	for j := open + 1; j < closing; j++ {
		switch t := tokens[j]; {
		case t.Type != lexer.TokenPunctuation && t.Type != lexer.TokenOperator:
		case t.Text == "(" || t.Text == "[" || t.Text == "{":
			depth++
		case t.Text == ")" || t.Text == "]" || t.Text == "}":
			depth--
		case t.Text == "," && depth == 0:
			ends = append(ends, j)
		}
	}
	return append(ends, closing)
}

// sqlTextArgument names, in lower case, the one of codeBuiltins that runs
// SQL whose SQL text tokens first to last are, in grouping parentheses or
// not, which a quoted value in reaches as it stands; "" when none. Text a
// built-in such as StrTran changes first is not.
func sqlTextArgument(tokens []lexer.Token, first, last int) string {
	before := previousSignificantTokenIndex(tokens, first-1)
	after := nextSignificantToken(tokens, last+1)
	for before >= 0 && after >= 0 && tokens[before].Text == "(" {
		name := previousSignificantTokenIndex(tokens, before-1)
		if name >= 0 && tokens[name].Type == lexer.TokenIdentifier {
			if IsDotGluedName(tokens, name) {
				return ""
			}
			lower := strings.ToLower(tokens[name].Text)
			at, ok := codeBuiltins[lower]
			colon := previousSignificantTokenIndex(tokens, name-1)
			if ok && at == 0 && lower != "eval" &&
				(tokens[after].Text == ")" || tokens[after].Text == ",") && (colon < 0 || tokens[colon].Text != ":") {
				return lower
			}
			return ""
		}
		if tokens[after].Text != ")" {
			return ""
		}
		before, after = previousSignificantTokenIndex(tokens, before-1), nextSignificantToken(tokens, after+1)
	}
	return ""
}

// chainEnd walks from the literal at i in direction dir (-1 or +1) to the
// last token of its `+` chain. ok is false when an operator other than `+`
// stands at the chain's own level.
func chainEnd(tokens []lexer.Token, i, dir int) (end int, ok bool) {
	end = i
	depth := 0
	for j := i + dir; j >= 0 && j < len(tokens); j += dir {
		t := tokens[j]
		switch {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment:
			continue
		case t.Type == lexer.TokenEOF:
			return end, true
		}
		opens, closes := "([{", ")]}"
		if dir < 0 {
			opens, closes = closes, opens
		}
		switch {
		case len(t.Text) == 1 && strings.Contains(opens, t.Text):
			depth++
		case len(t.Text) == 1 && strings.Contains(closes, t.Text):
			if depth == 0 {
				return end, true
			}
			depth--
		case depth > 0:
		case t.Text == "," || t.Text == ";",
			t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":"),
			t.Type == lexer.TokenOperator && strings.HasSuffix(t.Text, "=") && t.Text != "==" && t.Text != "!=" && t.Text != "<=" && t.Text != ">=" && t.Text != "=":
			return end, true // the statement or argument begins or ends here
		case t.Type == lexer.TokenOperator && !joinOperator(t):
			return end, false
		}
		end = j
	}
	return end, true
}

// mayOpenMark reports whether a segment that is not a literal may give
// text with a `?` unpaired: one of its literals holds a `?`, which a call
// may give alone or cut (`IIf(b, "?nA", "?nB")`, `Left("?a?b", 2)`) and a
// subscript take (`"?x"[1]`, `{"?nA"}[1]`; the SSL runner: "?").
func mayOpenMark(tokens []lexer.Token, segment []int) bool {
	return slices.ContainsFunc(segment, func(k int) bool {
		return tokens[k].Type == lexer.TokenString && strings.Contains(literalContent(tokens[k]), "?")
	})
}

// joinGroupEnd gives the `)` that closes the bracket at open when the
// group holds only pieces joined by `+` or `-` and is itself a piece of
// the chain that ends at last, or of a group closes holds the end of.
func joinGroupEnd(tokens []lexer.Token, open, last int, closes map[int]bool) (int, bool) {
	depth, pieces := 0, 0
	for j := open + 1; j <= last; j++ {
		t := tokens[j]
		switch {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment:
			continue
		case t.Text == "(" || t.Text == "[" || t.Text == "{":
			depth++
		case t.Text == ")" && depth == 0:
			next := nextSignificantToken(tokens, j+1)
			return j, pieces > 0 && (next < 0 || next > last || joinOperator(tokens[next]) || closes[next])
		case t.Text == ")" || t.Text == "]" || t.Text == "}":
			depth--
		case depth > 0:
		case t.Text == "," || t.Text == ";", t.Type == lexer.TokenOperator && !joinOperator(t):
			return 0, false
		}
		pieces++
	}
	return 0, false
}

// quoteCode reports whether t is the number 39, a quote's code (`39`,
// `39.0`).
func quoteCode(t lexer.Token) bool {
	n, err := strconv.ParseFloat(t.Text, 64)
	return t.Type == lexer.TokenNumber && err == nil && n == 39
}

// joinOperator reports whether t joins text: `+`, or `-`, which drops the
// trailing spaces of the text before it (`"ab  " - "cd"` is "abcd", the
// SSL runner), as sqlChainOf does: a name may be joined across them.
func joinOperator(t lexer.Token) bool {
	return t.Type == lexer.TokenOperator && (t.Text == "+" || t.Text == "-")
}

// literalContent is a string literal's text without its delimiters.
// A string over several lines or one never closed counts too, as SQL
// often is.
func literalContent(t lexer.Token) string {
	switch {
	case t.Type != lexer.TokenString || len(t.Text) == 0:
		return ""
	case t.Unterminated || len(t.Text) < 2:
		return t.Text[1:]
	}
	return t.Text[1 : len(t.Text)-1]
}

// sqlMarker is a `?name?` marker of SQL text, as byte offsets of the text:
// start at its first `?`, end past its last.
type sqlMarker struct {
	start, end int
	// quoted: it stands in a single-quoted value, which SQLExecute keeps
	// as text.
	quoted bool
	// unsure: text that is not a literal may hold the quote that pairs
	// the literals' quotes, so whether it is quoted is known only where
	// it runs (`s + "?nA?' as x"`).
	unsure bool
	// built: it holds text that is not a literal, so the name it reads is
	// built where it runs (`"?" + s + "?"`).
	built bool
}

// sqlMarkers finds the markers of text as the compiler's SqlParamsSsl does:
// it matches `('[^']*')|(\?[^\?]+\?)` from the left, so a quoted value is
// passed over whole, `?` and all, and a marker runs to the next `?`, a
// quote in it included (`?IIf(n > 1, 'a', 'b')?`). The span is trimmed
// and read, as SQLExecute reads it (`? aR[nI, 1] ?`). Not exact, for text
// whose use is not seen here, a span is listed only when it reads as an
// expression, not beginning or ending with SQL's punctuation (`? AND B =
// ?`, `?,STATUS=?`), which are positional `?` of SQL another built-in
// runs; one that is not a plain name, element or member as written
// (`?nA?`, `?aR[1]?`, `?oR:Id?`) is unsure. A span SqlParamsSsl takes for
// a constant (`?'a' + nA?`, `?NaN?`) reads no name. The `?name?` shapes
// inside quoted values are listed too, marked quoted. Where text that is
// not a literal stands among the literals and their quotes do not pair,
// every marker after its first such text is unsure, and so is one after a
// quote that no later literal quote closes (`"'?nA?" + s`).
func sqlMarkers(text string, exact bool) []sqlMarker {
	out := scanMarkers(text, exact, !exact)
	// Where the use is not seen, a quote the text leaves unpaired may be
	// paired by text joined before or after it where it runs.
	if !exact && strings.Count(text, "'")%2 == 1 {
		for i := range out {
			out[i].unsure = out[i].unsure || !out[i].quoted
		}
	}
	if first := strings.Index(text, opaqueText); first >= 0 && strings.Count(text, "'")%2 == 1 {
		for i := range out {
			out[i].unsure = out[i].unsure || out[i].end > first || !out[i].quoted && strings.Count(text[:max(out[i].start, 0)], "'")%2 == 1
		}
	}
	return out
}

// sqlConstant reports whether SqlParamsSsl takes the trimmed text of a
// span for a constant, not an expression: quoted at both ends, or a
// number Double.TryParse reads where a name could stand.
func sqlConstant(s string) bool {
	return len(s) >= 2 && s[0] == '\'' && s[len(s)-1] == '\'' || s == "NaN" || s == "Infinity" || s == "-Infinity"
}

// plainMarker reports whether a span, as written, is a name, an element
// or a member, the shapes SQL kept for SQLExecute holds (`nA`, `aR[1]`,
// `aR[nI, 2]`, `oR:Id`, `oR:Get()`, `Now()`).
func plainMarker(s string) bool {
	return plainMarkerShape.MatchString(s)
}

var plainMarkerShape = regexp.MustCompile(`^[\pL_][\pL\pN_]*(?:(?:\[[\pL\pN_, ]*\])+|(?::[\pL_][\pL\pN_]*(?:\(\))?)+|\(\))?$`)

// readsAsExpression reports whether the trimmed text of a span may be an
// SSL expression: it parses as one, whole. SQL between two positional `?`
// does not (`? and b in (select c from t where d = ?`, `?,STATUS=?`), nor
// do words of text (a message in a :REGION body). Text that is not a
// literal stands in it: it begins and ends as one may.
func readsAsExpression(s string) bool {
	if strings.Contains(s, opaqueText) {
		first, _ := utf8.DecodeRuneInString(s)
		last, _ := utf8.DecodeLastRuneInString(s)
		word := func(r rune) bool {
			return unicode.IsLetter(r) || unicode.IsDigit(r) || r == '_' || r == '.' || r == '\'' || r == '"' || r == rune(opaqueText[0])
		}
		return (word(first) || strings.ContainsRune("([{-!", first)) && (word(last) || strings.ContainsRune(")]}", last))
	}
	toks := lexer.NewLexer(":RETURN " + s + ";").Tokenize()
	if joined := joinAnyDottedNames(toks); joined != nil {
		toks = joined
	}
	stmts := parser.ExtractStatementExpressions(toks)
	return len(stmts) == 1 && stmts[0].Unexpected < 0
}

// joinAnyDottedNames collapses valid dotted identifiers (`a.b`, `a.v2_3`,
// `a.b.AND`) in tokens into single TokenIdentifiers so readsAsExpression can
// parse `?...?` placeholder expressions containing dotted variables.
func joinAnyDottedNames(tokens []lexer.Token) []lexer.Token {
	if !slices.ContainsFunc(tokens, func(t lexer.Token) bool { return t.Type == lexer.TokenUnknown && strings.HasPrefix(t.Text, ".") }) {
		return nil
	}
	var out []lexer.Token
	for i := 0; i < len(tokens); i++ {
		t := tokens[i]
		if t.Type == lexer.TokenIdentifier {
			if raw, rawEnd := dottedNameFromOpt(tokens, i, false); raw != "" {
				var text strings.Builder
				for _, part := range tokens[i:rawEnd] {
					text.WriteString(part.Text)
				}
				if strings.EqualFold(text.String(), raw) {
					if out == nil {
						out = append(make([]lexer.Token, 0, len(tokens)), tokens[:i]...)
					}
					t.Text = text.String()
					out = append(out, t)
					i = rawEnd - 1
					continue
				}
			}
		}
		if out != nil {
			out = append(out, t)
		}
	}
	return out
}

// scanMarkers reads the markers of text. Where it is open, text joined
// before or after it where it runs may hold a `?`.
func scanMarkers(text string, exact, open bool) []sqlMarker {
	var out []sqlMarker
	for i := 0; i < len(text); i++ {
		switch text[i] {
		case '\'':
			end := strings.IndexByte(text[i+1:], '\'')
			if end < 0 {
				continue
			}
			for _, m := range scanMarkers(strings.ReplaceAll(text[i+1:i+1+end], "'", " "), exact, false) {
				out = append(out, sqlMarker{start: i + 1 + m.start, end: i + 1 + m.end, quoted: true, built: m.built})
			}
			i += end + 1
		case '?':
			// Text that is not a literal, or the start of open text, with
			// only a name between it and this `?`, may open a marker the
			// `?` closes (`s + "nA? as x"`, s "select ?"; the SSL runner:
			// nA): its name is built, and how the `?` after it pair is not
			// known.
			if k := strings.LastIndex(text[:i], opaqueText); (k >= 0 || open) && nameRun(text[k+1:i]) {
				out = append(out, sqlMarker{start: k, end: i + 1, built: true})
				// The `?` may open a marker instead (`"Overwrite? (y/n)?"`).
				for _, m := range scanMarkers(text[i:], exact, open) {
					m.start, m.end, m.unsure = m.start+i, m.end+i, true
					out = append(out, m)
				}
				return out
			}
			end := strings.IndexByte(text[i+1:], '?')
			if end < 0 {
				// A name begun before text that is not a literal, or the
				// end of open text, may be finished, and the marker
				// closed, by it (`"?n" + s`). A `?` right before such text
				// is mostly a positional one with the SQL going on in a
				// variable, and is left.
				if k := strings.Index(text[i+1:], opaqueText); k > 0 && nameRun(text[i+1:i+1+k]) || k < 0 && open && nameRun(text[i+1:]) {
					return append(out, sqlMarker{start: i, end: len(text) + 1, built: true})
				}
				continue
			}
			if end <= 0 {
				continue
			}
			raw := text[i+1 : i+1+end]
			if inner := strings.TrimSpace(raw); inner != "" && !sqlConstant(inner) && (exact || readsAsExpression(inner)) {
				// Where the use is not seen, a span that is no plain name
				// may be SQL's own words or a message's (`? nCount?`,
				// `(y/n)`): a name in it is neither edited nor left.
				built := strings.Contains(inner, opaqueText)
				unsure := !exact && (!built && !plainMarker(raw) ||
					built && inner != raw && strings.ContainsFunc(inner, unicode.IsSpace))
				out = append(out, sqlMarker{start: i, end: i + end + 2, built: built, unsure: unsure})
			}
			i += end + 1
		}
	}
	return out
}

// nameRun reports whether s is letters, digits and `_`, at least one.
func nameRun(s string) bool {
	return s != "" && !strings.ContainsFunc(s, func(r rune) bool { return !unicode.IsLetter(r) && !unicode.IsDigit(r) && r != '_' })
}
