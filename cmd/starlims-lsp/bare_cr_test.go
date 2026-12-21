package main

import (
	"fmt"
	"strings"
	"testing"

	"starlims-lsp/internal/providers"
)

// A file whose lines end with CR alone is a file of lines. `--validate`
// named every problem on line 1, and `--format` wrote the file out as one
// line, with a comment joined to the statement before it.
// [spec feature.cli_contract/A21]
func TestBareCR_AFileOfCRLinesIsReadAsLines(t *testing.T) {
	lf := ":declare n;\nn:=1;\n/* a note\nover lines;\n:return n and 1;\n"
	cr := strings.ReplaceAll(lf, "\n", "\r")
	places := func(text string, flags validateFlags) (out []string) {
		for _, d := range validateContent("a.ssl", text, flags).Diagnostics {
			out = append(out, fmt.Sprintf("%s %d:%d", d.Code, d.Line, d.Column))
		}
		return out
	}
	if got, want := places(cr, validateFlags{}), places(lf, validateFlags{}); len(want) < 2 || fmt.Sprint(got) != fmt.Sprint(want) {
		t.Errorf("problems of the file with CR line ends %v, with LF %v", got, want)
	}

	opts := providers.DefaultFormattingOptions()
	if got, want := formatContent(cr, opts, false), formatContent(lf, opts, false); got != want || strings.Contains(got, "\r") {
		t.Errorf("formatted with CR line ends %q, with LF %q", got, want)
	}
	// The CR inside a string is part of its value and stays; so does a
	// :REGION body. The region, a block after code, takes the blank line
	// before it that it takes in a file of LF lines.
	text := ":DECLARE s;\r\rs := \"a\rb\";\r:REGION Notes;\rfree\rtext\r:ENDREGION;\r"
	if got, want := formatContent(text, opts, false), ":DECLARE s;\n\ns := \"a\rb\";\n\n:REGION Notes;\rfree\rtext\r:ENDREGION;\n"; got != want {
		t.Errorf("formatted %q, want %q", got, want)
	}
	// A SQL data source passes through as written.
	ds := ":PARAMETERS sDay := \"\";\rSELECT A FROM T\rWHERE D = @sDay\r"
	if got := formatContent(ds, opts, true); got != ds {
		t.Errorf("a SQL data source with CR line ends is written as %q", got)
	}
	if got := places(ds, validateFlags{dataSource: true}); len(got) != 0 {
		t.Errorf("a SQL data source with CR line ends has problems %v", got)
	}
}
