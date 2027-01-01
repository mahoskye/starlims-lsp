package providers

import (
	"fmt"
	"strings"
	"testing"

	"starlims-lsp/internal/lexer"
)

// labelled returns each hint as `label@text`, text being what follows the
// hint up to the next separator.
func labelled(t *testing.T, code string) string {
	t.Helper()
	procedures, _ := symbolInfo(t, code)
	lines := strings.Split(code, "\n")
	var out []string
	for _, h := range GetInlayHints(lexer.NewLexer(code).Tokenize(), HintTargets{Procedures: procedures}, 1, len(lines), DefaultInlayHintOptions()) {
		rest := lines[h.Line-1][h.Character-1:]
		if end := strings.IndexAny(rest[1:], ",)}; "); end >= 0 {
			rest = rest[:end+1]
		}
		out = append(out, fmt.Sprintf("%s@%s", h.Label, rest))
	}
	return strings.Join(out, " ")
}

// A skipped argument keeps its slot, so the hints after it name the
// parameter the runtime binds.
// [spec feature.inlay_hints/A12]
func TestInlayHints_SkippedArguments(t *testing.T) {
	for code, want := range map[string]string{
		`RunSQL(s,, a);`:              "sCommandString@s aValues@a",
		`RunSQL(s, , a);`:             "sCommandString@s aValues@a",
		`LSearch(s, "x",, a);`:        "sCommandString@s vDefaultValue@\"x\" aArrayOfValues@a",
		`DoProc(, {1});`:              "aArguments@{1",
		`CreateUdObject("Cat.Cls",);`: "sClassName@\"Cat.Cls\"",
		`Today();`:                    "",
	} {
		if got := labelled(t, code); got != want {
			t.Errorf("%s\n got %s\nwant %s", code, got, want)
		}
	}
}

// [spec feature.inlay_hints/A13]
func TestInlayHints_ArrayElements(t *testing.T) {
	procedure := ":PROCEDURE P;\n:PARAMETERS nA, nB, nC;\n:ENDPROC;\n"
	for array, want := range map[string]string{
		`{aX[1,2], 5, 6}`:    "nA@aX[1 nB@5 nC@6",
		`{x, {1,2}, y}`:      "nA@x nB@{1 nC@y",
		`{{1}, {{2},3}, {}}`: "nA@{1 nB@{{2 nC@{",
		`{x,, y}`:            "nA@x nC@y",
		`{(a), -b, {|z| z}}`: "nA@(a nB@-b nC@{|z|",
		`{f(1, {2, 3}), b}`:  "nA@f(1 nB@b",
		`{1, 2, 3, 4}`:       "nA@1 nB@2 nC@3",
		`{/* note; 1, 2}`:    "nA@1 nB@2",
	} {
		got := labelled(t, procedure+`DoProc("P", `+array+`);`)
		got = strings.TrimPrefix(got, `sProcedureName@"P" `)
		_, inner, _ := strings.Cut(got, " ")
		if inner != want {
			t.Errorf("%s\n got %s\nwant %s", array, inner, want)
		}
	}
}

// Code directly after a comment is code.
func TestInlayHints_CallAfterComment(t *testing.T) {
	if got := labelled(t, `/* note;Left(s, 2);`); !strings.HasPrefix(got, "sSource@s") {
		t.Errorf("no hints: %q", got)
	}
}
