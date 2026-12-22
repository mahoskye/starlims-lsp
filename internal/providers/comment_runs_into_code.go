package providers

import (
	"fmt"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// checkCommentRunsIntoCode reports a comment that was given no `;` of its
// own and so runs on to the `;` of the statement below it
// (diag.comment_runs_into_code). The statement is comment text then: it
// reads as code and never runs.
//
//	/* reset the count
//	nCount := 0;
//
// A comment over several lines is ordinary, and most of them are prose,
// headers, lists and code switched off on purpose. The rule speaks only
// when all of this holds:
//
//   - the comment's own text does not begin with code (that is code
//     commented out, also over several lines);
//   - a later line begins like a statement, a colon keyword or an
//     assignment;
//   - from that line to the comment's `;` the text is exactly one
//     well-formed statement, and the `;` stands on the statement's last
//     line: it is the statement's own terminator, not the comment's.
//
// A comment closed with `*/` is comment_swallows_code's, and one that
// never ends is comment_termination's.
func checkCommentRunsIntoCode(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	for _, token := range tokens {
		if token.Type != lexer.TokenComment || !strings.HasPrefix(token.Text, "/*") ||
			!strings.HasSuffix(token.Text, ";") || !strings.Contains(token.Text, "\n") {
			continue
		}
		if _, reported := codeAfterCStyleCloser(token.Text); reported {
			continue
		}
		lines := strings.Split(token.Text, "\n")

		// The first line that holds text. Openers written again (`/*/*`,
		// `/*/`) comment code out a second time and are no text.
		first := -1
		for k, line := range lines {
			if k == 0 {
				line = line[2:]
			}
			if text := afterCommentOpeners(line); text != "" {
				if beginsWithCode(text) {
					first = len(lines) // commented-out code: nothing to look for
				} else {
					first = k
				}
				break
			}
		}
		if first < 0 {
			continue
		}

		for k := first + 1; k < len(lines); k++ {
			if !beginsLikeStatement(lines[k]) {
				continue
			}
			// The first such line decides. When the text from here on is
			// not one statement, the comment holds an example followed by
			// prose, a list, or several statements with their `;` taken
			// out: written on purpose.
			if fragment, ok := oneWholeStatement(strings.Join(lines[k:], "\n")); ok {
				firstLine := strings.TrimRight(lines[0], "\r")
				start := Position{Line: token.Line - 1, Character: token.Column - 1}
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityWarning,
					Range:    Range{Start: start, End: Position{Line: start.Line, Character: start.Character + utf8.RuneCountInString(firstLine)}},
					Message: fmt.Sprintf(
						"This comment has no ';' of its own, so it runs on to the ';' of %s on line %d: that statement is part of the comment and does not run. End the comment text with ';' to let it run, or give the statement its own '/*' to keep it switched off",
						fragment, token.Line+k),
					Code: CodeCommentRunsIntoCode,
				})
			}
			break
		}
	}
	return diagnostics
}

// afterCommentOpeners returns a comment line's text without the white
// space and the repeated openers (`/*`, and the `/` of `/*/`) before it.
func afterCommentOpeners(line string) string {
	for {
		line = strings.TrimSpace(line)
		switch {
		case strings.HasPrefix(line, "/*"):
			line = line[2:]
		case strings.HasPrefix(line, "/"):
			line = line[1:]
		default:
			return line
		}
	}
}

var assignmentOperators = map[string]bool{":=": true, "+=": true, "-=": true, "*=": true, "/=": true, "^=": true, "%=": true}

// lineStart lexes one line and returns its significant tokens.
func lineStart(line string) []lexer.Token {
	var out []lexer.Token
	for _, t := range lexer.NewLexer(line).Tokenize() {
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenEOF {
			out = append(out, t)
		}
	}
	return out
}

// beginsLikeStatement reports whether a line begins as a statement does:
// with a colon keyword, or with a name, a property or an element that is
// assigned to (`nCount := 0`, `oRow:Name := sName`, `aRows[1] += 2`).
func beginsLikeStatement(line string) bool {
	// Both begin with a ':' or hold an '=': most lines of prose hold
	// neither, and are not lexed.
	if !strings.ContainsAny(line, ":=") {
		return false
	}
	toks := lineStart(line)
	if len(toks) == 0 {
		return false
	}
	if toks[0].Type == lexer.TokenKeyword {
		return constants.IsKeyword(strings.ToUpper(strings.TrimPrefix(toks[0].Text, ":")))
	}
	if toks[0].Type != lexer.TokenIdentifier {
		return false
	}
	depth := 0
	for i, t := range toks[1:] {
		prev := toks[i]
		glued := prev.Offset+len(prev.Text) == t.Offset
		switch {
		case t.Type == lexer.TokenOperator && assignmentOperators[t.Text]:
			return depth == 0
		case t.Type == lexer.TokenPunctuation && t.Text == "[":
			depth++
		case t.Type == lexer.TokenPunctuation && t.Text == "]":
			depth--
		case depth > 0:
			// an index
		case glued && (t.Type == lexer.TokenIdentifier || t.Text == ":"):
			// A property of the name before it, written with no space.
			// `Result: nCount := 0` is a line of a header, not a
			// property being assigned.
		default:
			return false
		}
	}
	return false
}

// beginsWithCode reports whether a comment's text begins with code: a
// statement as above, or a call.
func beginsWithCode(text string) bool {
	line, _, _ := strings.Cut(text, "\n")
	if beginsLikeStatement(line) {
		return true
	}
	toks := lineStart(line)
	for i, t := range toks {
		switch {
		case t.Type == lexer.TokenPunctuation && t.Text == "(":
			return i > 0
		case t.Type == lexer.TokenIdentifier, t.Text == ":":
		default:
			return false
		}
	}
	return false
}

// oneWholeStatement reports whether text, which ends with the comment's
// `;`, is exactly one statement the statement grammar accepts, with the `;`
// on the statement's last line. It returns the statement for the message.
func oneWholeStatement(text string) (string, bool) {
	toks := lexer.NewLexer(text).Tokenize()
	var sig []lexer.Token
	for _, t := range toks {
		switch t.Type {
		case lexer.TokenWhitespace, lexer.TokenEOF:
			continue
		case lexer.TokenComment, lexer.TokenUnknown:
			return "", false
		}
		sig = append(sig, t)
	}
	if len(sig) < 2 {
		return "", false
	}
	end, last := sig[len(sig)-1], sig[len(sig)-2]
	if end.Type != lexer.TokenPunctuation || end.Text != ";" {
		return "", false
	}
	// A `;` on a line of its own ends the comment on purpose: that is how
	// a comment over several lines is laid out.
	if last.Line+strings.Count(last.Text, "\n") != end.Line {
		return "", false
	}
	stmts := parser.ExtractStatementExpressions(toks)
	for i := range stmts {
		if !stmts[i].Complete {
			return "", false
		}
	}
	if len(checkUnexpectedTokens(toks, stmts)) != 0 {
		return "", false
	}
	if sig[0].Type != lexer.TokenKeyword && (len(stmts) != 1 || stmts[0].Kind != parser.StmtAssign) {
		return "", false
	}

	fragment := strings.Join(strings.Fields(strings.TrimSuffix(strings.TrimSpace(text), ";")), " ")
	if utf8.RuneCountInString(fragment) > 48 {
		fragment = string([]rune(fragment)[:45]) + "..."
	}
	return "'" + fragment + "'", true
}
