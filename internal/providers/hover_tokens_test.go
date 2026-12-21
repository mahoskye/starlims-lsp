package providers

import (
	"strings"
	"testing"
)

// [spec feature.hover/A24] The literals and operators are tokens, not
// words: hover answers them on every character, and a variable spelled
// like a dotted token's letters is not what hover or definition answer
// there. An identifier the cursor also touches (`.NOT.b`) still answers.
func TestHover_LiteralAndOperatorTokens(t *testing.T) {
	text := ":DECLARE t, f, and, or, not, b;\nb := .T. .AND. .F. .OR. .NOT. b;\n:IF t = 1 .OR. f != 2 .OR. .NOT.b;\n:ENDIF;\n:RETURN NIL;\n"
	procs, vars := parsedSymbols(text)
	lines := strings.Split(text, "\n")
	for _, at := range []struct {
		line int
		find string
		k    int
		want string
	}{
		{2, ".T.", 1, "**.T.** *(literal)*"},
		{2, ".AND.", 2, "**.AND.**"},
		{2, ".F.", 0, "**.F.** *(literal)*"},
		{2, ".OR.", 3, "**.OR.**"},
		{2, ".NOT.", 3, "**.NOT.**"},
		{2, ":=", 1, "**:=**"},
		{3, "=", 0, "**=**"},
		{3, "!=", 1, "**!=**"},
		{5, "NIL", 1, "**NIL** *(literal)*"},
		{3, ".NOT.b", 5, "**b**"},
	} {
		col := strings.Index(lines[at.line-1], at.find) + at.k + 1
		h := GetHover(text, at.line, col, procs, vars)
		if h == nil || !strings.HasPrefix(h.Contents, at.want) {
			t.Errorf("hover on %q+%d: want %q first, got %+v", at.find, at.k, at.want, h)
		}
		if at.find != ".NOT.b" && FindDefinition(text, at.line, col, "file:///x.srvscr", procs, vars) != nil {
			t.Errorf("definition on %q+%d: want none", at.find, at.k)
		}
	}
}
