package providers

import (
	"slices"
	"strings"
	"sync"

	"starlims-lsp/internal/lexer"
)

// lastFormatLex holds the text formatLex read last and its tokens. A format
// runs its passes one after another, and most passes are given the text the
// pass before them read, unchanged; three in four of the lexer's runs were
// of that text again.
var lastFormatLex struct {
	sync.Mutex
	text   string
	tokens []lexer.Token
	runs   int // times the lexer ran, for the test that keeps this so
}

// formatLex lexes text for the formatter: the lexer's tokens, with each
// inline-code body one token, and a comment one with a stranded closer.
// Each caller gets its own copy of the tokens.
func formatLex(text string) []lexer.Token {
	lastFormatLex.Lock()
	if lastFormatLex.tokens != nil && lastFormatLex.text == text {
		tokens := slices.Clone(lastFormatLex.tokens)
		lastFormatLex.Unlock()
		return tokens
	}
	lastFormatLex.runs++
	lastFormatLex.Unlock()

	tokens := readInlineBodies(joinStrandedClosers(lexer.NewLexer(text).Tokenize()))
	lastFormatLex.Lock()
	lastFormatLex.text, lastFormatLex.tokens = text, tokens
	lastFormatLex.Unlock()
	return slices.Clone(tokens)
}

// readInlineBodies makes each :BEGININLINECODE body one token, read as a
// :REGION body is: the text from after the `;` that ends the
// :BEGININLINECODE statement up to `:ENDINLINECODE`, which GetInlineCode
// returns as it stands, the indentation before `:ENDINLINECODE` included
// (the SSL runner: "[  tail\n  note\n    ]"). Formatting it as code
// indented its lines and gave them `;`, which changed what GetInlineCode
// returns and what ExecUdf of it runs. A body the lexer did not see end
// (a quote in it ran on past `:ENDINLINECODE`) stays as it was lexed.
func readInlineBodies(tokens []lexer.Token) []lexer.Token {
	out := tokens[:0:0]
	for i := 0; i < len(tokens); i++ {
		out = append(out, tokens[i])
		if tokens[i].Type != lexer.TokenKeyword || !strings.EqualFold(tokens[i].Text, ":BEGININLINECODE") {
			continue
		}
		// A comment in the head takes its `;` (`:BEGININLINECODE I1 /* c
		// */;`, before the name too): no inline code is made, and the runner neither
		// runs the text nor gives it to GetInlineCode, so it stays as it
		// stands, as a body does.
		semi := i + 1
		for semi < len(tokens) && tokens[semi].Text != ";" && !commentTakesSemicolon(tokens[semi]) && !(tokens[semi].Type == lexer.TokenKeyword && strings.HasPrefix(tokens[semi].Text, ":")) && tokens[semi].Type != lexer.TokenEOF {
			semi++
		}
		if semi >= len(tokens) || tokens[semi].Text != ";" && !commentTakesSemicolon(tokens[semi]) {
			continue
		}
		// The closer is the first `:ENDINLINECODE` keyword: one the
		// compiler takes for body text (no `;` after it) the lexer gives
		// as no keyword.
		end := semi + 1
		for end < len(tokens) && !(tokens[end].Type == lexer.TokenKeyword && strings.EqualFold(tokens[end].Text, ":ENDINLINECODE")) {
			end++
		}
		if end >= len(tokens) {
			continue
		}
		out = append(out, tokens[i+1:semi+1]...)
		if end > semi+1 {
			var body strings.Builder
			for _, t := range tokens[semi+1 : end] {
				body.WriteString(t.Text)
			}
			first := tokens[semi+1]
			out = append(out, lexer.Token{Type: lexer.TokenRegionBody, Text: body.String(), Line: first.Line, Column: first.Column, Offset: first.Offset})
		}
		i = end - 1
	}
	return out
}

// commentTakesSemicolon reports whether t is a comment that ends at a `;`,
// which it takes from the statement it stands in.
func commentTakesSemicolon(t lexer.Token) bool {
	return t.Type == lexer.TokenComment && strings.HasSuffix(t.Text, ";")
}
