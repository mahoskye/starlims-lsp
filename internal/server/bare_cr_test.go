package server

import (
	"reflect"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// A line may end with CR alone: the LSP names it a line end, and a client
// that reads it as one counts its lines so. The server counted LF only:
// everything in a file of such lines stood on line 0, and a change the
// client sent was written at the wrong place.
// [spec feature.diagnostics_pipeline/A48]
func TestBareCR_LinesAreTheClients(t *testing.T) {
	for name, doc := range map[string]struct{ uri, text string }{
		"a script":          {"file:///ws/Lab/Calc.ssl", ":parameters sDay, nLab;\nnLab:=nLab+1;\n/* a note\nover lines;\n:return nLab and sDay;\n"},
		"a class":           {"file:///ws/Lab/Rule.ssl", ":CLASS Rule;\n:PROCEDURE Check;\n:parameters sDay, nLab;\nnLab:=nLab+1;\n:RETURN nLab;\n:ENDPROC;\n"},
		"a SQL data source": {"file:///ws/DataSources/Lab/Orders.ds", ":parameters sDay, nLab := 1;\nSELECT A FROM T\nWHERE D = @sDay AND L = @nLab AND Z = @zzz\n"},
	} {
		lf := answersFor(t, doc.uri, doc.text)
		cr := answersFor(t, doc.uri, strings.ReplaceAll(doc.text, "\n", "\r"))
		if len(lf.diagnostics) == 0 || len(lf.references) < 2 {
			t.Fatalf("%s: the text has %d problems and %d references; the test needs some", name, len(lf.diagnostics), len(lf.references))
		}
		if !reflect.DeepEqual(cr.diagnostics, lf.diagnostics) {
			t.Errorf("%s: problems with CR line ends %v, with LF %v", name, cr.diagnostics, lf.diagnostics)
		}
		if !reflect.DeepEqual(cr.references, lf.references) || !reflect.DeepEqual(cr.highlights, lf.highlights) ||
			cr.definition != lf.definition || cr.prepare != lf.prepare {
			t.Errorf("%s: with CR line ends references %v, highlights %v, definition %v, prepare %s; with LF %v, %v, %v, %s", name,
				cr.references, cr.highlights, cr.definition, cr.prepare, lf.references, lf.highlights, lf.definition, lf.prepare)
		}
		// An edit changes what it names and leaves the line ends.
		if want := strings.ReplaceAll(lf.renamed, "\n", "\r"); cr.renamed != want {
			t.Errorf("%s: renamed with CR line ends %q, want %q", name, cr.renamed, want)
		}
		for i, fix := range cr.fixed {
			if i < len(lf.fixed) && fix != strings.ReplaceAll(lf.fixed[i], "\n", "\r") {
				t.Errorf("%s: fix %q with CR line ends, want %q", name, fix, strings.ReplaceAll(lf.fixed[i], "\n", "\r"))
			}
		}
		// Formatting writes LF line endings.
		if want := lf.formatted; want != "" && cr.formatted != want {
			t.Errorf("%s: formatted with CR line ends %q, with LF %q", name, cr.formatted, want)
		}
	}
}

// Formatting a file of CR lines writes LF, also when nothing else changes,
// and leaves the CR inside a string: that one is part of a value.
// [spec feature.diagnostics_pipeline/A48]
func TestBareCR_FormattingWritesLFAndKeepsAStringsOwn(t *testing.T) {
	const mark = "\uFEFF"
	for _, c := range []struct{ text, want string }{
		{":DECLARE n;\r\rn := 1;\r", ":DECLARE n;\n\nn := 1;\n"},
		{":DECLARE s, n;\r\rs := \"a\rb\";\rn:=1;\r", ":DECLARE s, n;\n\ns := \"a\rb\";\nn := 1;\n"},
		{mark + ":DECLARE n;\r\rn:=1;\r", mark + ":DECLARE n;\n\nn := 1;\n"},
		{mark + mark + "/* ü 😀;\r:DECLARE n;\r\rn:=1;\r", mark + mark + "/* ü 😀;\n:DECLARE n;\n\nn := 1;\n"},
		{":DECLARE n;\r\n\r\nn := 1;\r\n", ":DECLARE n;\n\nn := 1;\n"},
	} {
		_, formatted := problemsAndFormat(t, "file:///cr.ssl", c.text)
		if formatted != c.want {
			t.Errorf("%q formatted is %q, want %q", c.text, formatted, c.want)
		}
	}
	// Format Selection lays out the lines it is given, and answers
	// nothing when a string holds a CR: its edit would write LF into the
	// value.
	selection := func(text string) string {
		c := newTestClient(t)
		c.start("", nil)
		c.open("file:///sel.ssl", text)
		r, err := c.send("textDocument/rangeFormatting", map[string]any{
			"textDocument": map[string]any{"uri": "file:///sel.ssl"},
			"range":        map[string]any{"start": map[string]any{"line": 1, "character": 0}, "end": map[string]any{"line": 3, "character": 0}},
			"options":      map[string]any{"tabSize": 4, "insertSpaces": false},
		})
		if err != nil {
			t.Fatal(err)
		}
		edits, _ := r.([]protocol.TextEdit)
		return applyProtocolEdits(text, edits)
	}
	if got, want := selection(":DECLARE s, n;\rn:=1;\rs:=2;\rn:=3;\r"), ":DECLARE s, n;\rn := 1;\ns := 2;\rn:=3;\r"; got != want {
		t.Errorf("a selection of CR lines formatted is %q, want %q", got, want)
	}
	if text := ":DECLARE s, n;\rn:=1;\rs:=\"a\rb\";\rn:=3;\r"; selection(text) != text {
		t.Errorf("a selection in a document whose string holds a CR is changed to %q", selection(text))
	}

	// A problem below a string that holds a CR is on the line the client
	// counts.
	problems, _ := problemsAndFormat(t, "file:///cr.ssl", ":DECLARE s, n;\rs := \"a\rb\";\rn := 1 2;\r")
	if want := []string{"unexpected_token 3:7"}; !reflect.DeepEqual(problems, want) {
		t.Errorf("problems below a string that holds a CR: %v, want %v", problems, want)
	}
}

// A change the client sends names its own lines, and is written where the
// client has it.
// [spec feature.diagnostics_pipeline/A48]
func TestBareCR_AChangeIsWrittenWhereTheClientHasIt(t *testing.T) {
	c := newTestClient(t)
	c.start("", nil)
	const uri = "file:///change.ssl"
	c.open(uri, ":DECLARE n;\rn := 1;\r:RETURN n;\r")
	change := func(startLine, startChar, endLine, endChar int, text string) {
		t.Helper()
		if _, err := c.send("textDocument/didChange", map[string]any{
			"textDocument": map[string]any{"uri": uri, "version": 2},
			"contentChanges": []any{map[string]any{
				"range": map[string]any{"start": map[string]any{"line": startLine, "character": startChar}, "end": map[string]any{"line": endLine, "character": endChar}},
				"text":  text,
			}},
		}); err != nil {
			t.Fatal(err)
		}
	}
	change(1, 5, 1, 6, "2")       // the 1 of line 1
	change(2, 8, 2, 9, "n + 1")   // the n of line 2
	change(1, 99, 2, 0, "\r\n")   // the line end of line 1, past its last column
	change(0, 0, 0, 0, "/* a;\r") // a line in front
	got, _ := c.s.documents.ClientText(uri)
	if want := "/* a;\r:DECLARE n;\rn := 2;\r\n:RETURN n + 1;\r"; got != want {
		t.Errorf("the client's text after four changes is %q, want %q", got, want)
	}
	if stored, _ := c.s.documents.GetDocument(uri); stored != strings.ReplaceAll(strings.ReplaceAll(got, "\r\n", "\n"), "\r", "\n") && stored != "/* a;\n:DECLARE n;\nn := 2;\r\n:RETURN n + 1;\n" {
		t.Errorf("the stored text is %q", stored)
	}
	// With its last CR gone the text is kept as the client has it.
	c.send("textDocument/didChange", map[string]any{
		"textDocument":   map[string]any{"uri": uri, "version": 3},
		"contentChanges": []any{map[string]any{"text": ":DECLARE n;\r\nn := 1;\r\n"}},
	})
	if c.s.documents.HasBareCR(uri) {
		t.Errorf("a text of CR LF lines is held as one with a bare CR")
	}
}
