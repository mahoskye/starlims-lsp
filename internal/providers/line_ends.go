package providers

import (
	"strings"

	"starlims-lsp/internal/lexer"
)

// A line ends with LF, with CR LF, or with CR alone: the LSP names all
// three, and an editor shows a file of the third kind as lines. The lexer
// and every rule count lines by LF. A text with a bare CR is therefore
// read with LF in its place (LineEndsAsLF): the same count of bytes and
// characters, so every offset stays, and every line is the one the client
// counts.

// HasBareCR reports whether text holds a CR that no LF follows.
func HasBareCR(text string) bool {
	for i := 0; i < len(text); i++ {
		if text[i] == '\r' && (i+1 == len(text) || text[i+1] != '\n') {
			return true
		}
	}
	return false
}

// LineEndsAsLF returns text with LF for every CR that no LF follows. CR LF
// stays as it is.
func LineEndsAsLF(text string) string {
	if !HasBareCR(text) {
		return text
	}
	b := []byte(text)
	for i := range b {
		if b[i] == '\r' && (i+1 == len(b) || b[i+1] != '\n') {
			b[i] = '\n'
		}
	}
	return string(b)
}

// KeepValueLineEnds returns the text to format for raw: LF for every bare
// CR between statements and in comments, and the CR as written inside a
// string, a `:REGION` body and a code block. A line break there is part
// of a value, which formatting leaves as written (feature.formatting
// A10). The result is raw itself when raw has no bare CR.
func KeepValueLineEnds(raw string) string {
	if !HasBareCR(raw) {
		return raw
	}
	read := []rune(LineEndsAsLF(raw))
	written := []rune(raw)
	for _, t := range readInlineBodies(lexer.NewLexer(string(read)).Tokenize()) {
		switch t.Type {
		case lexer.TokenString, lexer.TokenRegionBody, lexer.TokenCodeBlock:
			end := t.Offset + len([]rune(t.Text))
			if t.Offset >= 0 && end <= len(read) && strings.ContainsRune(t.Text, '\n') {
				copy(read[t.Offset:end], written[t.Offset:end])
			}
		}
	}
	return string(read)
}
