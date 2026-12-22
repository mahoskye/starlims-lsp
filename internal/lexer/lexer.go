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
	input        []rune
	pos          int
	line         int
	column       int
	inInlineBody bool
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
	// About three runes make a token in SSL as it is written: room for
	// that up front, where growing from nothing copied the tokens over
	// and over (70 MB allocated for 12 MB kept at 20,000 lines).
	tokens := make([]Token, 0, len(l.input)/3+16)
	l.pos = 0
	l.line = 1
	l.column = 1

	// closer is the keyword that ends the body of a :REGION or
	// :BEGININLINECODE block whose header is being read, "" outside one:
	// the header's `;` switches the lexer into raw-text mode for the body
	// (issue #164).
	closer := ""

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
			word := l.readIdentifier()
			// A member's name is a name, and so are a procedure's and a
			// label's: NIL too (the SSL runner sets and reads `o:NIL`, runs
			// `:PROCEDURE NIL;` with DoProc("NIL") and Me:NIL(), and
			// branches to `:LABEL NIL;`).
			if n := len(tokens); n > 0 && tokens[n-1].Type == TokenPunctuation && tokens[n-1].Text == ":" {
				word.Type = TokenIdentifier
			} else if k := lastSignificant(tokens); k >= 0 && tokens[k].Type == TokenKeyword && (strings.EqualFold(tokens[k].Text, ":PROCEDURE") || tokens[k].Text == ":LABEL" ||
				strings.EqualFold(tokens[k].Text, ":REGION") || strings.EqualFold(tokens[k].Text, ":BEGININLINECODE")) && !KeywordMember(tokens, k) {
				word.Type = TokenIdentifier
			}
			tokens = append(tokens, word)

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
		// `;`, consume raw text until the `:ENDREGION` that closes it. An
		// inline-code body ends as the compiler ends it, which reads
		// `:BEGININLINECODE name;(.*?):ENDINLINECODE\s*;` as one statement
		// (the SSL runner), its name on the next line too: no comment or
		// quote in the body runs past that closer. The body is lexed as
		// code, which ExecUdf may run, but on its own.
		// `o :Region` is a member, its name a name, as in `o:Region`: no
		// region begins.
		if n := len(tokens) - 1; keywordMember(tokens, n, l.memberFollows()) {
			word := tokens[n]
			tokens[n] = Token{Type: TokenPunctuation, Text: ":", Line: word.Line, Column: word.Column, Offset: word.Offset}
			tokens = append(tokens, Token{Type: TokenIdentifier, Text: word.Text[1:], Line: word.Line, Column: word.Column + 1, Offset: word.Offset + 1})
			continue
		}
		last := tokens[len(tokens)-1]
		switch {
		case last.Type == TokenKeyword && strings.EqualFold(last.Text, ":REGION"):
			closer = ":ENDREGION"
		case !l.inInlineBody && last.Type == TokenKeyword && strings.EqualFold(last.Text, ":BEGININLINECODE"):
			closer = ":ENDINLINECODE"
		case closer == ":ENDREGION" && last.Type == TokenWhitespace && strings.Contains(last.Text, "\n"),
			closer != "" && last.Type == TokenKeyword && strings.HasPrefix(last.Text, ":"):
			// Header never got its `;` — bail out of block handling
			// rather than guess where the body starts.
			closer = ""
		case closer == ":ENDINLINECODE" && last.Type == TokenPunctuation && last.Text == ";":
			tokens = l.lexInlineBody(tokens)
			closer = ""
		case closer != "" && last.Type == TokenPunctuation && last.Text == ";",
			// A comment takes the head's `;` (`:REGION R1 /* c */ ;`): the
			// compiler reads no region then, and runs none of the text
			// before :ENDREGION (the SSL runner: GetRegion gives ""), so
			// it is no code either.
			closer == ":ENDREGION" && last.Type == TokenComment && strings.HasSuffix(last.Text, ";"):
			if body, ok := l.readBlockBody(closer); ok {
				tokens = append(tokens, body)
			}
			closer = ""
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
// the runtime accepts (issue #206), and a line break or a comment may sit
// there too: the SSL runner runs `AScan(a, {` with `|n| n == 1})` on the
// next line. No item of an array starts with a bar, so a bar after the
// brace and whatever whitespace and comments follow it opens a block.
func (l *Lexer) leadsCodeBlock() bool {
	i := 1
	for {
		switch r := l.peek(i); {
		case r == '|':
			return true
		case r != 0 && unicode.IsSpace(r):
			i++
		case r == '/' && l.peek(i+1) == '*':
			j := i + 2
			for l.peek(j) != ';' && l.peek(j) != 0 {
				j++
			}
			if l.peek(j) == 0 {
				return false
			}
			i = j + 1
		default:
			return false
		}
	}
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
		// A bare AND or OR after an operand, or a bare NOT spaced from the
		// `[`, is the operator misspelt (diag.bare_logical_operator), and
		// what follows is a bracket string: `a AND [x AND y]`. A variable
		// may be named so (`and[1]` indexes in the SSL runner), which the
		// other places keep.
		if t.Type == TokenIdentifier && bareLogicalWord(tokens, i) {
			return false
		}
		// Array access follows identifiers, numbers, strings, or closing
		// delimiters, an array literal's `}` included (`{"a", "b"}[n]`).
		// Keywords are NOT included - [bracket] after :IF should be a string, not array access
		if t.Type == TokenIdentifier || t.Type == TokenNumber || t.Type == TokenString {
			return true
		}
		if t.Type == TokenPunctuation && (t.Text == ")" || t.Text == "]" || t.Text == "}") {
			return true
		}
		// So does a member written with a dot, or a name with a dot in
		// it: `a.b[0]` indexes (the SSL runner: "Index was out of range").
		return dottedMember(t)
	}
	return false
}

// bareLogicalWord reports whether tokens[i], an identifier, is a bare AND
// or OR written after an operand, or a bare NOT with white space after it.
func bareLogicalWord(tokens []Token, i int) bool {
	switch strings.ToUpper(tokens[i].Text) {
	case "AND", "OR":
		for j := i - 1; j >= 0; j-- {
			p := tokens[j]
			if p.Type == TokenWhitespace || p.Type == TokenComment {
				continue
			}
			// .T., .F. and NIL are values, and `n++` ends one too.
			return p.Type == TokenIdentifier || p.Type == TokenNumber || p.Type == TokenString ||
				(p.Type == TokenPunctuation && (p.Text == ")" || p.Text == "]" || p.Text == "}")) ||
				(p.Type == TokenKeyword && (strings.HasPrefix(p.Text, ".") || strings.EqualFold(p.Text, "NIL"))) ||
				(p.Type == TokenOperator && (p.Text == "++" || p.Text == "--")) ||
				dottedMember(p)
		}
	case "NOT":
		return i+1 < len(tokens) && tokens[i+1].Type == TokenWhitespace
	}
	return false
}

// dottedMember reports whether t is a member written with a dot (`.p` of
// `o.p`), which ends an operand as `o:p` does.
func dottedMember(t Token) bool {
	if t.Type != TokenUnknown || len(t.Text) < 2 || t.Text[0] != '.' {
		return false
	}
	for _, r := range t.Text[1:] {
		if !(r == '_' || r >= 'a' && r <= 'z' || r >= 'A' && r <= 'Z' || r >= '0' && r <= '9') {
			return false
		}
	}
	return true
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
		if !endsReceiverAt(tokens, i) {
			return true
		}
		// `:LABEL` in capitals is the label keyword even written against
		// a value (`o:LABELID`, the SSL runner: "Expected ;, found
		// LABELID").
		if i == len(tokens)-1 {
			return strings.HasPrefix(l.peekWord(1), "LABEL") || forKeywordDue(tokens, i, ":"+l.peekWord(1))
		}
		return isKeywordWord(l.peekWord(1))
	}
	return true
}

// lastSignificant returns the index of the last token that is not white
// space or a comment, -1 for none.
func lastSignificant(tokens []Token) int {
	for k := len(tokens) - 1; k >= 0; k-- {
		if tokens[k].Type != TokenWhitespace && tokens[k].Type != TokenComment {
			return k
		}
	}
	return -1
}

// KeywordMember reports whether the keyword at tokens[i] is a member
// name: after a value, the SSL runner reads `:Word` as a member for
// every keyword in any case, on its line or the next, but a word that
// begins `LABEL` in capitals (5 for `o :Default`, `o :Error + 1`,
// `o⏎:LabelText`). A word that begins `Label` otherwise is one on the
// next line too. Other keywords are taken for members only on the
// value's line, where a lost `;` before a statement is likelier than such
// a member; and only in a statement whose head reads an expression (`x :=
// o :Default`, `:RETURN o :Error`, `:FOR i := o :Region`): a header's own
// words stay keywords (`:FOR i := n :TO m`, `:DECLARE a :DEFAULT`). :BEGININLINECODE is none: the compiler takes it for a block
// wherever it stands ("Unterminated inline code block").
func KeywordMember(tokens []Token, i int) bool {
	follow := followNone
	if j := i + 1; j < len(tokens) {
		for j < len(tokens) && (tokens[j].Type == TokenWhitespace || tokens[j].Type == TokenComment) {
			j++
		}
		if j < len(tokens) {
			follow = followOf(tokens[j].Text, j == i+1)
		}
	}
	return keywordMember(tokens, i, follow)
}

// What may follow a keyword on the line after a value, as the compiler
// reads it: a member reading goes on with `;`, an operator, a call or
// subscript bracket, a closing one, a `,` or another `:`; any other text
// (a name, a literal) is the keyword's own operand.
const (
	followNone      = iota // a name, a literal, nothing
	followEnd              // `;`
	followMore             // what only a member takes (`:=`, `*`, `)`)
	followOperand          // `(`, `[`, `-` or `+` after a space: an operand may start so
	followOperandOn        // the same against the keyword: a call, a subscript
)

// followOf reads text, which starts where the token after a keyword does,
// against it when glued.
func followOf(text string, glued bool) int {
	if text == "" {
		return followNone
	}
	switch c := text[0]; {
	case c == ';':
		return followEnd
	case (c == '+' || c == '-') && len(text) >= 2 && text[1] == c:
		rest := strings.TrimLeft(text[2:], " \t")
		if rest == "" || strings.IndexByte(";)],}*/%^=<>#$:", rest[0]) >= 0 {
			return followMore
		}
		if glued {
			return followOperandOn
		}
		return followOperand
	case (c == '+' || c == '-') && len(text) > 1 && (text[1] == '=' || text[1] == ' ' || text[1] == '\t' || text[1] == '\r' || text[1] == '\n'):
		return followMore
	case strings.IndexByte("([+-", c) >= 0 && glued:
		return followOperandOn
	case strings.IndexByte("([+-", c) >= 0:
		return followOperand
	case strings.IndexByte(")]},*/%^=<>#$", c) >= 0:
		return followMore
	case c == ':':
		return followMore // `:=`, or a member of the member
	case c == '!':
		return boolFollow(len(text) > 1 && text[1] == '=')
	case c == '.':
		u := strings.ToUpper(text)
		return boolFollow(strings.HasPrefix(u, ".AND.") || strings.HasPrefix(u, ".OR."))
	}
	return followNone
}

func boolFollow(more bool) int {
	if more {
		return followMore
	}
	return followNone
}

// memberFollows reads what follows the keyword just read, past white
// space and comments (followOf).
func (l *Lexer) memberFollows() int {
	i := l.pos
	for i < len(l.input) {
		switch c := l.input[i]; {
		case c == ' ' || c == '\t' || c == '\r' || c == '\n':
			i++
			continue
		case c == '/' && i+1 < len(l.input) && l.input[i+1] == '*':
			for i < len(l.input) && l.input[i] != ';' {
				i++
			}
			i++
			continue
		}
		break
	}
	if i >= len(l.input) {
		return followNone
	}
	return followOf(string(l.input[i:min(i+16, len(l.input))]), i == l.pos)
}

// blockKeywords shape blocks: on the line after a value, `:ENDIF;` is far
// likelier a statement that lost its `;` than a member, so only text no
// statement could hold after it (`:Next(10)`) makes one a member.
var blockKeywords = map[string]bool{
	":IF": true, ":ELSE": true, ":ENDIF": true, ":WHILE": true, ":ENDWHILE": true, ":LOOP": true, ":EXITWHILE": true,
	":FOR": true, ":NEXT": true, ":EXITFOR": true, ":BEGINCASE": true, ":CASE": true, ":OTHERWISE": true,
	":ENDCASE": true, ":EXITCASE": true, ":TRY": true, ":CATCH": true, ":FINALLY": true, ":ENDTRY": true,
	":ERROR": true, ":RESUME": true, ":PROCEDURE": true, ":ENDPROC": true, ":CLASS": true, ":REGION": true,
	":ENDREGION": true, ":ENDINLINECODE": true, ":ENDFOR": true,
}

// operandFirst: a keyword whose statement goes on with an expression,
// which a `(`, `[` (a string) or sign may begin (`:RETURN (n);`, `:IF -n
// < 0;`). After any other a `(` can only be a member's call (the SSL
// runner: 42 for `o` then `:Default (21)`, and `:NEXT (10)` is no
// statement).
func operandFirst(kw string) bool {
	switch kw {
	case ":RETURN", ":IF", ":WHILE", ":CASE", ":TO", ":STEP":
		return true
	}
	return false
}

// keywordMember is KeywordMember, told what follows the keyword.
func keywordMember(tokens []Token, i int, follow int) bool {
	t := tokens[i]
	if t.Type != TokenKeyword || !strings.HasPrefix(t.Text, ":") || strings.HasPrefix(t.Text[1:], "LABEL") || strings.EqualFold(t.Text, ":BEGININLINECODE") {
		return false
	}
	// On the line after a value, the compiler reads any `:Word` as a member
	// (the SSL runner: `x := o⏎:Default;` gives o:Default, `x := o⏎:Else;`
	// inside an :IF too); one that what follows shows cannot be (`:RETURN
	// nA;`) is a statement that lost its `;`.
	kw := strings.ToUpper(t.Text)
	nextLine := follow == followMore || follow == followOperandOn ||
		follow == followOperand && !operandFirst(kw) ||
		follow == followEnd && !blockKeywords[kw]
	for k := i - 1; k >= 0; k-- {
		switch u := tokens[k]; {
		case u.Type == TokenWhitespace && strings.Contains(u.Text, "\n") && !nextLine:
			return false
		case u.Type == TokenWhitespace || u.Type == TokenComment:
		case !endsReceiverAt(tokens, k):
			return false
		default:
			return readsExpression(tokens, k, t.Text)
		}
	}
	return false
}

// readsExpression reports whether the statement that holds tokens[k]
// begins with no keyword, or with one followed by an expression, where
// the keyword kw that follows tokens[k] is none of the statement's own.
func readsExpression(tokens []Token, k int, kw string) bool {
	head := -1
	for j := k; j >= 0 && tokens[j].Text != ";"; j-- {
		if tokens[j].Type != TokenWhitespace && tokens[j].Type != TokenComment {
			head = j
		}
	}
	if head < 0 || tokens[head].Type != TokenKeyword || !strings.HasPrefix(tokens[head].Text, ":") {
		return true
	}
	switch strings.ToUpper(tokens[head].Text) {
	case ":RETURN", ":IF", ":WHILE", ":CASE", ":DEFAULT":
		return true
	case ":FOR":
		return !forKeywordDue(tokens, k, kw)
	}
	return false
}

// forKeywordDue reports whether kw, after tokens[k], is the :FOR head's
// own: `:TO` until the head has one, then `:STEP` until it has one.
// Elsewhere in the head a `:Word` after a value is a member, in any case,
// written against it or not (the SSL runner: `:FOR i := 1 :TO n:STEP 2`
// and `:FOR i := o :Step :TO 6` run).
func forKeywordDue(tokens []Token, k int, kw string) bool {
	kwUpper := strings.ToUpper(kw)
	if kwUpper != ":TO" && kwUpper != ":STEP" {
		return false
	}
	to, step := false, false
	for ; k >= 0 && tokens[k].Text != ";"; k-- {
		t := tokens[k]
		if t.Type != TokenKeyword {
			continue
		}
		switch strings.ToUpper(t.Text) {
		case ":TO":
			if kwUpper == ":TO" {
				return false
			}
			to = true
		case ":STEP":
			if kwUpper == ":STEP" {
				return false
			}
			step = true
		case ":FOR":
			switch kwUpper {
			case ":TO":
				return !to
			case ":STEP":
				return to && !step
			}
			return false
		}
	}
	return false
}

// endsReceiver reports whether a token can end a member-access receiver.
// NIL is a value too: `NIL:ToString()` is a (failing) member call that
// nil_method_call reports, not an unknown `:ToString` keyword (issue #328).
// So does a member written with a dot, or a name with a dot in it:
// `V.W:Foo` (the SSL runner sets and reads Foo).
func endsReceiver(t Token) bool {
	return t.Type == TokenIdentifier || (t.Type == TokenPunctuation && (t.Text == ")" || t.Text == "]")) ||
		(t.Type == TokenKeyword && strings.EqualFold(t.Text, "NIL")) || dottedMember(t)
}

// endsReceiverAt reports whether tokens[i] can end a member-access receiver,
// including digit-bearing dotted names like `a.v2` (`.v` + `2`) and `a.sub_1`
// (`.sub_` + `1`) whose final token is an adjacent integer TokenNumber glued
// to a dottedMember.
func endsReceiverAt(tokens []Token, i int) bool {
	if i < 0 || i >= len(tokens) {
		return false
	}
	t := tokens[i]
	if endsReceiver(t) {
		return true
	}
	return i > 0 && t.Type == TokenNumber && !strings.ContainsAny(t.Text, ".eE") &&
		tokens[i-1].Offset+tokens[i-1].RuneLen() == t.Offset && dottedMember(tokens[i-1])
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

// readBlockBody consumes the raw text of a :REGION or :BEGININLINECODE
// body: everything from the current position up to (but not including)
// closer, its closing :ENDREGION or :ENDINLINECODE, which is found as the
// :ENDREGION of a region is.
// As the compiler reads it (the SSL runner), the first `:ENDREGION` that
// whitespace, line ends included, and then `;` follow closes the body at
// its colon, wherever it stands: at the start of a line, after the text
// of the last (`}:ENDREGION;`, issue #304) or on the header's line. The
// text before it is the body, indentation and the spaces of
// `:REGION X; :ENDREGION;` included: GetRegion returns them. A
// `:ENDREGION` with no `;` after it is body text, at the start of a line
// too. With no terminator the body runs to EOF (the unclosed-block check
// still fires on the missing :ENDREGION). Returns ok=false when the body
// is empty (`:REGION X;:ENDREGION;`).
func (l *Lexer) readBlockBody(closer string) (Token, bool) {
	start := l.pos
	line := l.line
	col := l.column

	end := l.closerAt(closer)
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

// closerAt is where the body that starts at the current position ends: at
// the first closer, `:ENDREGION` or `:ENDINLINECODE`, that only white
// space parts from its `;`, or at the end of the input.
func (l *Lexer) closerAt(closer string) int {
	for i := l.pos; i < len(l.input); i++ {
		if l.input[i] == ':' && l.matchesCloser(i, closer) && l.closerTerminated(i, closer) {
			return i
		}
	}
	return len(l.input)
}

// lexInlineBody lexes an inline-code body, from the current position up
// to its closing `:ENDINLINECODE` (found as readBlockBody finds it), on its
// own, so that nothing in it reaches past the closer, and appends its
// tokens, placed where they stand, to tokens.
func (l *Lexer) lexInlineBody(tokens []Token) []Token {
	start, line, col := l.pos, l.line, l.column
	end := l.closerAt(":ENDINLINECODE")
	var body []Token
	if end > start {
		child := &Lexer{
			input:        l.input[start:end],
			pos:          0,
			line:         1,
			column:       1,
			inInlineBody: true,
		}
		body = child.Tokenize()
		body = body[:len(body)-1] // the body's EOF is none
	}
	for _, t := range body {
		// A closer the compiler did not take (`:EndInlineCode x`, no `;`
		// after it) is body text, which no rule may read as the end.
		if t.Type == TokenKeyword && strings.EqualFold(t.Text, ":ENDINLINECODE") {
			t.Type = TokenUnknown
		}
		if t.Line == 1 {
			t.Column += col - 1
		}
		t.Line += line - 1
		t.Offset += start
		tokens = append(tokens, t)
	}
	for l.pos < end {
		l.advance()
	}
	// The closer is the keyword, also where a name ends right before it
	// (`FROM t:ENDINLINECODE;`), which would read as a member of `t`.
	if end < len(l.input) {
		line, col := l.line, l.column
		for range len(":ENDINLINECODE") {
			l.advance()
		}
		tokens = append(tokens, Token{Type: TokenKeyword, Text: string(l.input[end:l.pos]), Line: line, Column: col, Offset: end})
	}
	return tokens
}

// matchesCloser reports whether the input at i starts the keyword kw,
// `:ENDREGION` or `:ENDINLINECODE` (case-insensitive, not a prefix of a
// longer identifier).
func (l *Lexer) matchesCloser(i int, kw string) bool {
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

// closerTerminated reports whether the closer kw at i is
// followed by its terminating `;`, with only white space, line ends and
// a no-break space included, between (the SSL runner closes the region
// at `:ENDREGION` and a no-break space or NEL before the `;`).
func (l *Lexer) closerTerminated(i int, kw string) bool {
	for j := i + len(kw); j < len(l.input); j++ {
		switch r := l.input[j]; {
		case l.isWhitespace(r):
			continue
		case r == ';':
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

		// Right after a closed comment or string the caret is out of it:
		// `/* set;nTotal` puts the caret at the start of the name, where
		// hover and rename answer as the other requests do. Right after
		// one still open, it is still in it.
		if inToken && line == tokenEndLine && column == tokenEndCol && closedText(token) {
			inToken = false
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

// closedText reports whether a comment or string token ends with its
// closing character: a comment's `;`, a string's quote or `]`.
func closedText(t *Token) bool {
	r := []rune(t.Text)
	switch {
	case t.Type == TokenComment:
		return len(r) > 2 && r[len(r)-1] == ';'
	case t.Type == TokenString && len(r) >= 2:
		open, end := r[0], r[len(r)-1]
		return (open == '"' || open == '\'') && end == open || open == '[' && end == ']'
	}
	return false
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
