// Package lexer provides tokenization for STARLIMS Scripting Language (SSL).
package lexer

import (
	"strings"
	"unicode"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
)

// TokenType represents the type of a token.
type TokenType int

const (
	TokenWhitespace TokenType = iota
	TokenComment
	TokenString
	TokenNumber
	TokenKeyword
	TokenIdentifier
	TokenOperator
	TokenPunctuation
	TokenCodeBlock
	TokenUnknown
	TokenEOF
	TokenRegionBody
)

// String returns the string representation of a TokenType.
func (t TokenType) String() string {
	switch t {
	case TokenWhitespace:
		return "Whitespace"
	case TokenComment:
		return "Comment"
	case TokenString:
		return "String"
	case TokenNumber:
		return "Number"
	case TokenKeyword:
		return "Keyword"
	case TokenIdentifier:
		return "Identifier"
	case TokenOperator:
		return "Operator"
	case TokenPunctuation:
		return "Punctuation"
	case TokenCodeBlock:
		return "CodeBlock"
	case TokenUnknown:
		return "Unknown"
	case TokenEOF:
		return "EOF"
	case TokenRegionBody:
		return "RegionBody"
	default:
		return "Unknown"
	}
}

// Token represents a lexical token.
type Token struct {
	Type   TokenType
	Text   string
	Line   int
	Column int
	Offset int
	// Unterminated is set on a TokenString the lexer never saw close: the
	// literal ran to end of input (diag.unterminated_string). The lexer
	// is the authority here — a bracket string's text can end in `]`
	// without being closed (`[[a]`), so consumers must read this flag,
	// not the token's last character. It is set on a TokenCodeBlock too
	// when its braces never balance: the block then holds the rest of
	// the input (diag.unclosed_delimiter).
	Unterminated bool
}

// RuneLen returns the length of the token's text in runes, the unit Line,
// Column and Offset count in. len(t.Text) counts UTF-8 bytes: for a string
// or a comment holding non-ASCII text it is larger, and adding it to a
// column puts the token's end past its real one (issue #379).
func (t Token) RuneLen() int {
	return utf8.RuneCountInString(t.Text)
}

// Lexer tokenizes SSL source code.
type Lexer struct {
	input  []rune
	pos    int
	line   int
	column int
}

// NewLexer creates a new Lexer for the given input.
func NewLexer(input string) *Lexer {
	return &Lexer{
		input:  []rune(input),
		pos:    0,
		line:   1,
		column: 1,
	}
}

// Tokenize returns all tokens from the input.
func (l *Lexer) Tokenize() []Token {
	var tokens []Token
	l.pos = 0
	l.line = 1
	l.column = 1

	// inRegionHeader is true between a `:REGION` keyword and the `;` that
	// ends its header statement; that `;` switches the lexer into raw-text
	// mode for the region body (issue #164).
	inRegionHeader := false

	// A UTF-8 byte-order mark is an encoding marker, not source text.
	// Editors strip it before the server sees the document, but a file read
	// from disk (--validate, --format) still carries it. Keep it as a
	// zero-width whitespace token so the formatter writes it back and no
	// rule reads it as an unknown character (issue #255).
	if len(l.input) > 0 && l.input[0] == '\uFEFF' {
		tokens = append(tokens, Token{Type: TokenWhitespace, Text: "\uFEFF", Line: 1, Column: 1, Offset: 0})
		l.pos = 1
	}

	// More marks may follow the first, and white space may stand before
	// them (the place a server holds for the client's own mark): every
	// mark with nothing but white space before it is an encoding marker.
	leading := true

	for l.pos < len(l.input) {
		char := l.input[l.pos]

		switch {
		case char == '\uFEFF' && leading:
			tokens = append(tokens, Token{Type: TokenWhitespace, Text: "\uFEFF", Line: l.line, Column: l.column, Offset: l.pos})
			l.advance()
			continue

		case l.isWhitespace(char):
			tokens = append(tokens, l.readWhitespace())
			continue
		}
		leading = false

		switch {

		case char == '/' && l.peek(1) == '*':
			tokens = append(tokens, l.readBlockComment())

		case char == ';':
			tokens = append(tokens, l.readPunctuation())

		case char == '.':
			if l.isDigit(l.peek(1)) {
				tokens = append(tokens, l.readNumber())
			} else {
				tokens = append(tokens, l.readDotOperatorOrBoolean())
			}

		case char == ':' && l.isKeywordStart(tokens):
			tokens = append(tokens, l.readKeyword())

		case char == ':' && l.peek(1) == '=':
			tokens = append(tokens, l.readAssignmentOperator())

		case char == ':':
			tokens = append(tokens, l.readPunctuation())

		case char == '"' || char == '\'':
			tokens = append(tokens, l.readString())

		case char == '[':
			if l.isArrayAccessContext(tokens) {
				tokens = append(tokens, l.readPunctuation())
			} else {
				tokens = append(tokens, l.readString())
			}

		case l.isDigit(char):
			tokens = append(tokens, l.readNumber())

		case l.isIdentifierStart(char):
			tokens = append(tokens, l.readIdentifier())

		case char == '{' && l.leadsCodeBlock():
			tokens = append(tokens, l.readCodeBlock())

		case l.isOperatorChar(char):
			tokens = append(tokens, l.readOperator())

		case l.isPunctuation(char):
			tokens = append(tokens, l.readPunctuation())

		default:
			tokens = append(tokens, l.readUnknown())
		}

		// Region bodies are opaque payload retrieved via GetRegion() — they
		// must not lex as SSL (issue #164). After the header's terminating
		// `;`, consume raw text until a line-leading `:ENDREGION`.
		last := tokens[len(tokens)-1]
		switch {
		case last.Type == TokenKeyword && strings.EqualFold(last.Text, ":REGION"):
			inRegionHeader = true
		case inRegionHeader && last.Type == TokenWhitespace && strings.Contains(last.Text, "\n"):
			// Header never got its `;` on this line — bail out of region
			// handling rather than guess where the body starts.
			inRegionHeader = false
		case inRegionHeader && last.Type == TokenPunctuation && last.Text == ";":
			inRegionHeader = false
			if body, ok := l.readRegionBody(); ok {
				tokens = append(tokens, body)
			}
		}
	}

	tokens = append(tokens, Token{
		Type:   TokenEOF,
		Text:   "",
		Line:   l.line,
		Column: l.column,
		Offset: l.pos,
	})

	return tokens
}

// leadsCodeBlock reports whether the `{` at the current position opens a
// code-block literal. The canonical form is `{|params| body}`, but stock
// code also writes the bar with interior spacing — `{ |X| ... }` — which
// the runtime accepts (issue #206). Only same-line spaces/tabs may sit
// between the brace and the bar; anything else is an array literal or
// class instantiation.
func (l *Lexer) leadsCodeBlock() bool {
	i := 1
	for l.peek(i) == ' ' || l.peek(i) == '\t' {
		i++
	}
	return l.peek(i) == '|'
}

func (l *Lexer) peek(offset int) rune {
	if l.pos+offset >= len(l.input) {
		return 0
	}
	return l.input[l.pos+offset]
}

func (l *Lexer) isArrayAccessContext(tokens []Token) bool {
	for i := len(tokens) - 1; i >= 0; i-- {
		t := tokens[i]
		if t.Type == TokenWhitespace || t.Type == TokenComment {
			continue
		}
		// Array access follows identifiers, numbers, strings, or closing delimiters
		// Keywords are NOT included - [bracket] after :IF should be a string, not array access
		if t.Type == TokenIdentifier || t.Type == TokenNumber || t.Type == TokenString {
			return true
		}
		if t.Type == TokenPunctuation && (t.Text == ")" || t.Text == "]") {
			return true
		}
		return false
	}
	return false
}

func (l *Lexer) isWhitespace(char rune) bool {
	return unicode.IsSpace(char)
}

func (l *Lexer) isDigit(char rune) bool {
	return char >= '0' && char <= '9'
}

func (l *Lexer) isAlpha(char rune) bool {
	return (char >= 'a' && char <= 'z') || (char >= 'A' && char <= 'Z') || char == '_'
}

func (l *Lexer) isIdentifierStart(char rune) bool {
	return l.isAlpha(char)
}

func (l *Lexer) isIdentifierPart(char rune) bool {
	return l.isAlpha(char) || l.isDigit(char)
}

func (l *Lexer) isOperatorChar(char rune) bool {
	return strings.ContainsRune("+-*/^%=!<>#$&|", char)
}

func (l *Lexer) isPunctuation(char rune) bool {
	return strings.ContainsRune("(),{};]", char)
}

func (l *Lexer) readWhitespace() Token {
	start := l.pos
	line := l.line
	col := l.column
	var text strings.Builder

	for l.pos < len(l.input) && l.isWhitespace(l.input[l.pos]) {
		text.WriteRune(l.input[l.pos])
		l.advance()
	}

	return Token{Type: TokenWhitespace, Text: text.String(), Line: line, Column: col, Offset: start}
}

func (l *Lexer) readBlockComment() Token {
	// SSL comments: /* ... ;
	start := l.pos
	line := l.line
	col := l.column
	var text strings.Builder

	// Consume /*
	text.WriteRune(l.input[l.pos])
	l.advance()
	text.WriteRune(l.input[l.pos])
	l.advance()

	for l.pos < len(l.input) {
		char := l.input[l.pos]
		text.WriteRune(char)
		l.advance()

		if char == ';' {
			break
		}
	}

	return Token{Type: TokenComment, Text: text.String(), Line: line, Column: col, Offset: start}
}

func (l *Lexer) readString() Token {
	start := l.pos
	line := l.line
	col := l.column
	quote := l.input[l.pos]
	var text strings.Builder

	text.WriteRune(quote)
	l.advance()

	closeQuote := quote
	if quote == '[' {
		closeQuote = ']'
	}
	bracketDepth := 0
	closed := false
	for l.pos < len(l.input) {
		char := l.input[l.pos]
		text.WriteRune(char)
		l.advance()

		if quote == '[' && char == '[' && bracketDepth == 0 {
			// SSL supports exactly one level of bracket nesting: [[a]b] yields [a]b.
			// Only the first nested [ increments depth; further ['s are literal content.
			bracketDepth = 1
		} else if char == closeQuote {
			if quote == '[' && bracketDepth > 0 {
				bracketDepth--
			} else {
				closed = true
				break
			}
		}
	}

	return Token{Type: TokenString, Text: text.String(), Line: line, Column: col, Offset: start, Unterminated: !closed}
}

func (l *Lexer) readNumber() Token {
	start := l.pos
	line := l.line
	col := l.column
	var text strings.Builder
	seenDecimal := false
	digitsBeforeDecimal := 0

	for l.pos < len(l.input) {
		char := l.input[l.pos]
		if l.isDigit(char) {
			text.WriteRune(char)
			if !seenDecimal {
				digitsBeforeDecimal++
			}
			l.advance()
		} else if char == '.' && l.isDigit(l.peek(1)) {
			// Only consume '.' as a decimal point when a digit follows.
			// `10.AND.x` must lex as Number(10) + Operator(.AND.) — an
			// unconditional consume turned the dot-operator into garbage
			// that corrupted later tokens on the line (issue #83).
			text.WriteRune(char)
			seenDecimal = true
			l.advance()
		} else if (char == 'e' || char == 'E') && exponentFollows(l.peek(1), l.peek(2)) {
			// Exponent ::= ("e" | "E") ["+" | "-"] Digit {Digit}. Either sign
			// is valid (issue #246); the sign must be followed by a digit or
			// the `e` is not an exponent at all. An exponent needs a digit,
			// a decimal point, and a fraction before it: `7e2` and `.5e1`
			// are not numbers (diag.scientific_notation).
			if !seenDecimal || digitsBeforeDecimal == 0 {
				break
			}
			text.WriteRune(char)
			l.advance()
			if l.pos < len(l.input) && (l.input[l.pos] == '-' || l.input[l.pos] == '+') {
				text.WriteRune(l.input[l.pos])
				l.advance()
			}
		} else {
			break
		}
	}

	return Token{Type: TokenNumber, Text: text.String(), Line: line, Column: col, Offset: start}
}

// exponentFollows reports whether the two runes after an `e`/`E` begin an
// exponent: a digit, or a sign followed by a digit.
func exponentFollows(next, after rune) bool {
	if next >= '0' && next <= '9' {
		return true
	}
	return (next == '-' || next == '+') && after >= '0' && after <= '9'
}

// isKeywordStart decides whether a `:` opens a keyword token (`:IF`) or is
// the member-access operator (`oObj:Method()`). Directly after a receiver
// — an identifier, `)`, or `]` — it is member access. A receiver may also
// end the previous line with the member call continuing on the next
// (`txt:ToString()` then `:Replace(...)` on its own line; issue #240
// follow-up), so the look-back skips whitespace and comments. That
// continuation reading is taken only when the word after the colon is not
// an SSL keyword, so a statement that lost its `;` before a line-leading
// `:IF` still lexes the keyword and is reported, never silently absorbed.
func (l *Lexer) isKeywordStart(tokens []Token) bool {
	if !l.isAlpha(l.peek(1)) {
		return false
	}
	for i := len(tokens) - 1; i >= 0; i-- {
		t := tokens[i]
		if t.Type == TokenWhitespace || t.Type == TokenComment {
			continue
		}
		if !endsReceiver(t) {
			return true
		}
		if i == len(tokens)-1 {
			return false
		}
		return isKeywordWord(l.peekWord(1))
	}
	return true
}

// endsReceiver reports whether a token can end a member-access receiver.
// NIL is a value too: `NIL:ToString()` is a (failing) member call that
// nil_method_call reports, not an unknown `:ToString` keyword (issue #328).
func endsReceiver(t Token) bool {
	return t.Type == TokenIdentifier || (t.Type == TokenPunctuation && (t.Text == ")" || t.Text == "]")) ||
		(t.Type == TokenKeyword && strings.EqualFold(t.Text, "NIL"))
}

// peekWord returns the identifier characters starting `offset` runes
// ahead, without consuming them.
func (l *Lexer) peekWord(offset int) string {
	var b strings.Builder
	for i := l.pos + offset; i < len(l.input) && l.isIdentifierPart(l.input[i]); i++ {
		b.WriteRune(l.input[i])
	}
	return b.String()
}

// isKeywordWord reports whether a colon-prefixed word is one the keyword
// checks own: a recognized keyword, the recognized-but-invalid :ENDFOR,
// or a legacy :LABEL form.
func isKeywordWord(word string) bool {
	u := strings.ToUpper(word)
	return constants.IsKeyword(u) || u == "ENDFOR" || strings.HasPrefix(u, "LABEL")
}

func (l *Lexer) readKeyword() Token {
	start := l.pos
	line := l.line
	col := l.column
	var text strings.Builder

	// Consume :
	text.WriteRune(l.input[l.pos])
	l.advance()

	for l.pos < len(l.input) && l.isIdentifierPart(l.input[l.pos]) {
		text.WriteRune(l.input[l.pos])
		l.advance()
	}

	return Token{Type: TokenKeyword, Text: text.String(), Line: line, Column: col, Offset: start}
}

func (l *Lexer) readIdentifier() Token {
	start := l.pos
	line := l.line
	col := l.column
	var text strings.Builder

	for l.pos < len(l.input) && l.isIdentifierPart(l.input[l.pos]) {
		text.WriteRune(l.input[l.pos])
		l.advance()
	}

	str := text.String()

	// NIL is a language literal (like null), not a control-flow keyword.
	// Recognize it so the formatter can normalize casing.
	if constants.IsSSLLiteral(strings.ToUpper(str)) {
		return Token{Type: TokenKeyword, Text: str, Line: line, Column: col, Offset: start}
	}

	return Token{Type: TokenIdentifier, Text: str, Line: line, Column: col, Offset: start}
}

func (l *Lexer) readDotOperatorOrBoolean() Token {
	start := l.pos
	line := l.line
	col := l.column
	var text strings.Builder

	// Consume first dot
	text.WriteRune(l.input[l.pos])
	l.advance()

	for l.pos < len(l.input) {
		char := l.input[l.pos]
		if char == '.' {
			text.WriteRune(char)
			l.advance()
			break
		}
		// Stop BEFORE a non-alpha char: consuming it swallowed operator
		// characters into the Unknown token (`.nB<` ate the '<' of '<=',
		// corrupting the rest of the line — issue #83).
		if !l.isAlpha(char) {
			break
		}
		text.WriteRune(char)
		l.advance()
	}

	str := text.String()
	upper := strings.ToUpper(str)
	if constants.IsSSLLiteral(upper) {
		return Token{Type: TokenKeyword, Text: str, Line: line, Column: col, Offset: start}
	}
	if constants.IsSSLOperator(upper) {
		return Token{Type: TokenOperator, Text: str, Line: line, Column: col, Offset: start}
	}

	return Token{Type: TokenUnknown, Text: str, Line: line, Column: col, Offset: start}
}

func (l *Lexer) readOperator() Token {
	start := l.pos
	line := l.line
	col := l.column
	var text strings.Builder

	char := l.input[l.pos]
	text.WriteRune(char)
	l.advance()

	if l.pos < len(l.input) {
		next := l.input[l.pos]
		twoChar := string(char) + string(next)
		if constants.IsSSLMultiCharOperator(twoChar) {
			text.WriteRune(next)
			l.advance()
		}
	}

	return Token{Type: TokenOperator, Text: text.String(), Line: line, Column: col, Offset: start}
}

func (l *Lexer) readAssignmentOperator() Token {
	start := l.pos
	line := l.line
	col := l.column
	var text strings.Builder

	// Consume : and =
	text.WriteRune(l.input[l.pos])
	l.advance()
	text.WriteRune(l.input[l.pos])
	l.advance()

	return Token{Type: TokenOperator, Text: text.String(), Line: line, Column: col, Offset: start}
}

func (l *Lexer) readPunctuation() Token {
	start := l.pos
	line := l.line
	col := l.column
	text := string(l.input[l.pos])
	l.advance()
	return Token{Type: TokenPunctuation, Text: text, Line: line, Column: col, Offset: start}
}

func (l *Lexer) readCodeBlock() Token {
	start := l.pos
	line := l.line
	col := l.column
	var text strings.Builder
	depth := 0
	var prevSig rune // last non-whitespace character consumed

	for l.pos < len(l.input) {
		// String literals in the body are opaque: a brace inside one must
		// neither open nor close the literal (issue #255). `"{"` used to
		// swallow the rest of the file and `"}"` ended the block early.
		if depth > 0 {
			if end := l.codeBlockStringEnd(prevSig); end > 0 {
				for l.pos < end {
					text.WriteRune(l.input[l.pos])
					l.advance()
				}
				prevSig = '"'
				continue
			}
			// A comment in the body is opaque too, from `/*` through the
			// `;` that ends it: a brace in it is text. A `/*` with no `;`
			// after it is not a comment, and the brace scan goes on as it
			// would without it.
			if end := l.codeBlockCommentEnd(); end > 0 {
				for l.pos < end {
					text.WriteRune(l.input[l.pos])
					l.advance()
				}
				continue
			}
		}

		char := l.input[l.pos]
		text.WriteRune(char)
		l.advance()
		if !unicode.IsSpace(char) {
			prevSig = char
		}

		if char == '{' {
			depth++
		} else if char == '}' {
			depth--
			if depth == 0 {
				break
			}
		}
	}

	return Token{Type: TokenCodeBlock, Text: text.String(), Line: line, Column: col, Offset: start, Unterminated: depth != 0}
}

// codeBlockCommentEnd reports whether a comment starts at the current
// position inside a code-block body and, if so, returns the input position
// just past the `;` that ends it (0 otherwise).
func (l *Lexer) codeBlockCommentEnd() int {
	if l.input[l.pos] != '/' || l.pos+1 >= len(l.input) || l.input[l.pos+1] != '*' {
		return 0
	}
	for i := l.pos + 2; i < len(l.input); i++ {
		if l.input[i] == ';' {
			return i + 1
		}
	}
	return 0
}

// codeBlockStringEnd reports whether a string literal starts at the current
// position inside a code-block body and, if so, returns the input position
// just past its closing delimiter (0 otherwise). Quoted strings run to the
// next matching quote. A `[` opens a bracket string only where it could not
// be a subscript — mirroring isArrayAccessContext, a `[` after an
// identifier, number, string, `)` or `]` indexes. An unterminated literal is
// not treated as a string, so the brace scan degrades to its old behavior
// instead of consuming the file.
func (l *Lexer) codeBlockStringEnd(prevSig rune) int {
	quote := l.input[l.pos]
	switch quote {
	case '"', '\'':
		for i := l.pos + 1; i < len(l.input); i++ {
			if l.input[i] == quote {
				return i + 1
			}
		}
		return 0
	case '[':
		if l.isIdentifierPart(prevSig) || prevSig == ')' || prevSig == ']' ||
			prevSig == '"' || prevSig == '\'' {
			return 0
		}
		// One level of bracket nesting, as in readString.
		nested := false
		for i := l.pos + 1; i < len(l.input); i++ {
			switch {
			case l.input[i] == '[' && !nested:
				nested = true
			case l.input[i] == ']' && nested:
				nested = false
			case l.input[i] == ']':
				return i + 1
			}
		}
		return 0
	}
	return 0
}

// readRegionBody consumes the raw text of a :REGION body: everything from
// the current position up to (but not including) the closing :ENDREGION.
// A line-leading :ENDREGION (only whitespace before it) closes the body at
// the start of its line. Mid-line, the complete `:ENDREGION;` closes it at
// the colon, so `}:ENDREGION;` ends a template whose last line carries the
// closer (issue #304); a mid-line :ENDREGION without its `;` is body text.
// With no terminator the body runs to EOF (the unclosed-block
// check still fires on the missing :ENDREGION). Returns ok=false when the
// body is empty (e.g. `:REGION X; :ENDREGION;` on one line).
func (l *Lexer) readRegionBody() (Token, bool) {
	start := l.pos
	line := l.line
	col := l.column

	end := -1
	// runStart marks where the current run of leading whitespace began — the
	// line start, or the body start for text on the header line itself. The
	// body is cut there so the terminator line's indentation lexes normally.
	runStart := l.pos
	atLineLead := true
	for i := l.pos; i < len(l.input); i++ {
		c := l.input[i]
		if c == '\n' {
			atLineLead = true
			runStart = i + 1
			continue
		}
		if !atLineLead {
			// Mid-line, only the complete `:ENDREGION;` closes the body,
			// cut at the colon so the text before it stays payload
			// (`}:ENDREGION;` after a JSON template, issue #304). A
			// mid-line `:ENDREGION` without its `;` stays body text.
			if c == ':' && l.matchesEndRegion(i) && l.endRegionTerminated(i) {
				end = i
				break
			}
			continue
		}
		if c == ' ' || c == '\t' || c == '\r' {
			continue
		}
		if l.matchesEndRegion(i) {
			end = runStart
			break
		}
		atLineLead = false
	}
	if end < 0 {
		end = len(l.input)
	}
	if end <= start {
		return Token{}, false
	}

	var text strings.Builder
	for l.pos < end {
		text.WriteRune(l.input[l.pos])
		l.advance()
	}
	return Token{Type: TokenRegionBody, Text: text.String(), Line: line, Column: col, Offset: start}, true
}

// matchesEndRegion reports whether the input at i starts a `:ENDREGION`
// keyword (case-insensitive, not a prefix of a longer identifier).
func (l *Lexer) matchesEndRegion(i int) bool {
	const kw = ":ENDREGION"
	if i+len(kw) > len(l.input) {
		return false
	}
	for j := 0; j < len(kw); j++ {
		if unicode.ToUpper(l.input[i+j]) != rune(kw[j]) {
			return false
		}
	}
	if i+len(kw) < len(l.input) && l.isIdentifierPart(l.input[i+len(kw)]) {
		return false
	}
	return true
}

// endRegionTerminated reports whether the `:ENDREGION` keyword at i is
// followed, on the same line, by its terminating `;` (spaces and tabs
// allowed in between).
func (l *Lexer) endRegionTerminated(i int) bool {
	for j := i + len(":ENDREGION"); j < len(l.input); j++ {
		switch l.input[j] {
		case ' ', '\t':
			continue
		case ';':
			return true
		default:
			return false
		}
	}
	return false
}

func (l *Lexer) readUnknown() Token {
	start := l.pos
	line := l.line
	col := l.column
	text := string(l.input[l.pos])
	l.advance()
	return Token{Type: TokenUnknown, Text: text, Line: line, Column: col, Offset: start}
}

func (l *Lexer) advance() {
	if l.pos < len(l.input) && l.input[l.pos] == '\n' {
		l.line++
		l.column = 1
	} else {
		l.column++
	}
	l.pos++
}

// ContextType represents the type of context at a position.
type ContextType int

const (
	ContextCode ContextType = iota
	ContextString
	ContextComment
)

// GetContextAtPosition returns the context type at a specific position.
// This is useful for determining if completions/hover should be suppressed.
func GetContextAtPosition(tokens []Token, line, column int) ContextType {
	for i := range tokens {
		token := &tokens[i]

		// For multi-line tokens (strings, comments), we need to check if position
		// falls within the token's range
		tokenStartLine := token.Line
		tokenStartCol := token.Column

		// Calculate the end position by walking the token text: columns
		// count runes, matching the lexer's Column.
		tokenEndLine := tokenStartLine
		currentCol := tokenStartCol
		for _, r := range token.Text {
			if r == '\n' {
				tokenEndLine++
				currentCol = 1
			} else {
				currentCol++
			}
		}
		tokenEndCol := currentCol

		// Check if position is within this token
		inToken := false
		if line == tokenStartLine && line == tokenEndLine {
			// Token is on a single line
			inToken = column >= tokenStartCol && column <= tokenEndCol
		} else if line == tokenStartLine {
			// Position is on the start line of a multi-line token
			inToken = column >= tokenStartCol
		} else if line == tokenEndLine {
			// Position is on the end line of a multi-line token
			inToken = column <= tokenEndCol
		} else if line > tokenStartLine && line < tokenEndLine {
			// Position is in the middle of a multi-line token
			inToken = true
		}

		if inToken {
			switch token.Type {
			case TokenString, TokenCodeBlock, TokenRegionBody:
				return ContextString
			case TokenComment:
				return ContextComment
			default:
				return ContextCode
			}
		}
	}

	return ContextCode
}

// IsInsideStringOrComment returns true if the position is inside a string or comment.
func IsInsideStringOrComment(tokens []Token, line, column int) bool {
	ctx := GetContextAtPosition(tokens, line, column)
	return ctx == ContextString || ctx == ContextComment
}

// GetWordAtPosition returns the word at a specific position.
func GetWordAtPosition(text string, line, column int) string {
	lines := strings.Split(text, "\n")
	if line < 1 || line > len(lines) {
		return ""
	}

	runes := []rune(lines[line-1])
	if column < 1 || column > len(runes)+1 {
		return ""
	}

	// Find word boundaries
	start := column - 1
	end := column - 1

	isWordChar := func(r rune) bool {
		return (r >= 'a' && r <= 'z') || (r >= 'A' && r <= 'Z') || (r >= '0' && r <= '9') || r == '_'
	}

	for start > 0 && isWordChar(runes[start-1]) {
		start--
	}
	for end < len(runes) && isWordChar(runes[end]) {
		end++
	}

	if start == end {
		return ""
	}
	return string(runes[start:end])
}
