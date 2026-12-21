package providers

import (
	"testing"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// A rename reads the text through several readers; the text is lexed once,
// its identifiers are classified once (seven times before: 166 ms of a
// 20,000-line rename went to it), and each reader that may change the
// tokens gets tokens of its own.
func TestLexText_ARenameLexesOnce(t *testing.T) {
	text := ":PROCEDURE Demo;\n:DECLARE nTotal;\nnTotal := 1;\nnTotal := nTotal + 1;\n:RETURN nTotal;\n:ENDPROC;\n"
	p := parser.NewParser(lexer.NewLexer(text).Tokenize())
	ast := p.Parse()
	procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

	lastLex.Lock()
	lastLex.tokens, lastLex.runs, lastLex.ruled = nil, 0, 0
	lastLex.Unlock()
	if r := Rename(text, 3, 2, "nSum", "file:///d.srvscr", procs, vars); r == nil || len(r.Changes["file:///d.srvscr"]) != 5 {
		t.Fatalf("rename: %+v", r)
	}
	if lastLex.runs != 1 {
		t.Errorf("the text was lexed %d times for one rename, want 1", lastLex.runs)
	}
	if lastLex.ruled != 1 {
		t.Errorf("the identifiers were classified %d times for one rename, want 1", lastLex.ruled)
	}

	a := lexText(text)
	a[0].Text = "changed"
	if b := lexText(text); b[0].Text == "changed" {
		t.Error("a caller's change to its tokens reached the next caller")
	}
}
