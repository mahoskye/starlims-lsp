package providers

import (
	"testing"

	"starlims-lsp/internal/lexer"
)

func formatLexRuns() int {
	lastFormatLex.Lock()
	defer lastFormatLex.Unlock()
	return lastFormatLex.runs
}

// A format runs some twenty passes, and most are given the text the pass
// before them read. The lexer runs once for each text that is new, not
// once for each pass: three times for this document, where it ran sixteen.
func TestFormatLex_EachTextIsLexedOnce(t *testing.T) {
	src := ":PROCEDURE Demo;\n:PARAMETERS nA;\n:DECLARE sSql, aRows;\n" +
		"sSql := \"select a from t where b = ?nA?\";\naRows := SQLExecute(sSql);\n" +
		":IF nA > 0;\n    nA := nA + 1;\n:ENDIF;\n:RETURN aRows;\n:ENDPROC;\n"
	before := formatLexRuns()
	FormatDocument(src, DefaultFormattingOptions())
	if runs := formatLexRuns() - before; runs > 4 {
		t.Errorf("one format ran the lexer %d times, want at most 4", runs)
	}
}

// Each caller gets tokens of its own: a pass that changed the tokens it
// was given would otherwise change what the next pass reads.
func TestFormatLex_CallersGetTheirOwnTokens(t *testing.T) {
	// The first read lexes the text, the later ones are given the kept
	// tokens; each is changed by its caller.
	text := "nTokensOfTheirOwn := 1;\n"
	for read := 1; read <= 3; read++ {
		tokens := formatLex(text)
		if tokens[0].Text != "nTokensOfTheirOwn" {
			t.Errorf("read %d of the same text starts with %q, want nTokensOfTheirOwn", read, tokens[0].Text)
		}
		tokens[0] = lexer.Token{Type: lexer.TokenComment, Text: "changed"}
	}
}

// A formatted text is its own fixed point after one pass: formatting it
// again, as on every save, makes no second pass to find that out.
func TestFormatDocument_FormattedTextTakesOnePass(t *testing.T) {
	text := ":PROCEDURE Pad;\n\t:PARAMETERS sText;\n\n\t:RETURN sText + \"0\";\n:ENDPROC;\n"
	opts := DefaultFormattingOptions()
	if edits := FormatDocument(text, opts); len(edits) != 1 || edits[0].NewText != text {
		t.Fatalf("the sample is not formatted: %+v", edits)
	}
	before := wholeFormatPasses.Load()
	FormatDocument(text, opts)
	if n := wholeFormatPasses.Load() - before; n != 1 {
		t.Errorf("formatting a formatted text took %d passes, want 1", n)
	}
}
