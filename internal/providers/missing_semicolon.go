package providers

import (
	"strings"

	"starlims-lsp/internal/lexer"
)

// checkMissingSemicolon reports a file whose last statement has no `;`
// (diag.missing_semicolon). Every statement ends with one; the compiler
// refuses the file ("Expected ;, found end of input"), and nothing said
// so, because no token follows the statement for unexpected_token to
// name. The range is the statement's last token: the `;` goes after it.
//
// Text that runs to the end of the file for a cause of its own is that
// cause's to report: a string, a comment, a code block or a region that
// never closes, and an opener with no closer. So is a last statement the
// parser could not read (found): where it ends is not known, and what is
// wrong with it is already said.
// missingLastSemicolon is the message for the file's last statement.
const missingLastSemicolon = "Missing ';' - the last statement of the file is not ended"

func checkMissingSemicolon(tokens []lexer.Token, found []Diagnostic) []Diagnostic {
	last := -1
	for i := len(tokens) - 1; i >= 0 && last < 0; i-- {
		switch tokens[i].Type {
		case lexer.TokenEOF, lexer.TokenWhitespace:
		case lexer.TokenComment:
			// A comment with no `;` holds the rest of the file.
			if !strings.HasSuffix(tokens[i].Text, ";") {
				return nil
			}
		default:
			last = i
		}
	}
	if last < 0 {
		return nil
	}
	tok := tokens[last]
	if tok.Type == lexer.TokenPunctuation && tok.Text == ";" {
		return nil
	}
	start := 0
	for i := last; i >= 0; i-- {
		if tokens[i].Type == lexer.TokenPunctuation && tokens[i].Text == ";" {
			start = i + 1
			break
		}
	}
	// The dotted part of an `:INCLUDE` or `:INHERIT` path is a token the
	// lexer does not know (`Chk` then `.Lib`), and is the path all the same.
	// (A SQL data source's directive ending so is openLastDirective's.)
	if tok.Type == lexer.TokenUnknown && strings.HasPrefix(tok.Text, ".") && pathDirectiveAt(tokens, start) {
		tok.Type = lexer.TokenIdentifier
	}
	if tok.Unterminated || tok.Type == lexer.TokenUnknown || tok.Type == lexer.TokenRegionBody {
		return nil
	}
	if unclosedOpenerIn(tokens, start, last) {
		return nil
	}
	for start < last && (tokens[start].Type == lexer.TokenWhitespace || tokens[start].Type == lexer.TokenComment) {
		start++
	}
	from := Position{Line: tokens[start].Line - 1, Character: tokens[start].Column - 1}
	for _, d := range found {
		switch d.Code {
		case CodeUnexpectedToken, CodeUnknownToken, CodeUnclosedDelimiter, CodeUnterminatedString:
			if d.Range.Start.Line > from.Line || (d.Range.Start.Line == from.Line && d.Range.Start.Character >= from.Character) {
				return nil
			}
		}
	}
	return []Diagnostic{{
		Severity: SeverityError,
		Range:    tokenToRange(tok),
		Message:  missingLastSemicolon,
		Code:     CodeMissingSemicolon,
	}}
}

// pathDirectiveAt reports whether the statement that starts at start is an
// `:INCLUDE` or an `:INHERIT`, whose path is a dotted name.
func pathDirectiveAt(tokens []lexer.Token, start int) bool {
	i := nextSignificantTokenIndex(tokens, start)
	if i < 0 || tokens[i].Type != lexer.TokenKeyword {
		return false
	}
	word := strings.ToUpper(strings.TrimPrefix(tokens[i].Text, ":"))
	return word == "INCLUDE" || word == "INHERIT"
}

// checkDataSourceHeaderStatementEnds reports a statement of a SQL data
// source's header with no `;` before the next header statement
// (diag.missing_semicolon): the data source builder of the sibling project
// refuses `:PARAMETERS nLab := 1` above `:DSN := LIMS;` ("Incorrect syntax
// in :PARAMETERS"), and drops a directive written so. The last statement
// of the header is the file-end rule's (checkMissingSemicolon). header is
// the header as SplitDataSourceHeader returns it, positions kept.
func checkDataSourceHeaderStatementEnds(header string) []Diagnostic {
	tokens := lexer.NewLexer(header).Tokenize()
	var out []Diagnostic
	open := false // a header statement has started and has no `;` yet
	for i, tok := range tokens {
		switch {
		case tok.Type == lexer.TokenPunctuation && tok.Text == ";":
			open = false
		case headerKeywordAt(tokens, i):
			if open {
				if prev := previousSignificantTokenIndex(tokens, i-1); prev >= 0 {
					out = append(out, Diagnostic{
						Severity: SeverityError,
						Range:    tokenToRange(tokens[prev]),
						Message:  "Missing ';' - the header statement is not ended before the next one",
						Code:     CodeMissingSemicolon,
					})
				}
			}
			open = true
		}
	}
	return out
}

// openLastDirective returns the index of the keyword of a header's last
// statement when that statement is a builder directive other than
// `:PARAMETERS` and no `;` ends it; -1 otherwise. The builder reads its
// value as text, a dotted name (`dbo.T`) too, and with no `;` sends the
// directive to the database (the SSL runner: "near ":TABLENAME": syntax
// error").
func openLastDirective(tokens []lexer.Token) int {
	last := -1
	for i, tok := range tokens {
		switch {
		case tok.Type == lexer.TokenPunctuation && tok.Text == ";":
			last = -1
		case headerKeywordAt(tokens, i):
			last = i
		}
	}
	if last < 0 {
		return -1
	}
	word := tokens[last].Text
	if word == ":" {
		word = tokens[last+1].Text
	}
	if strings.EqualFold(strings.TrimPrefix(word, ":"), "PARAMETERS") {
		return -1
	}
	return last
}

// headerKeywordAt reports whether a header statement's keyword starts at
// i: one token, or, after a value that ends the line above, a colon and a
// name, which the lexer reads as a member on a continuation line.
func headerKeywordAt(tokens []lexer.Token, i int) bool {
	tok := tokens[i]
	if tok.Type == lexer.TokenKeyword {
		return dataSourceHeaderKeywords[strings.ToUpper(strings.TrimPrefix(tok.Text, ":"))]
	}
	if tok.Type != lexer.TokenPunctuation || tok.Text != ":" || i+1 >= len(tokens) {
		return false
	}
	name := tokens[i+1]
	return name.Type == lexer.TokenIdentifier && dataSourceHeaderKeywords[strings.ToUpper(name.Text)]
}
