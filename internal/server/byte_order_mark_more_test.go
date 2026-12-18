package server

import (
	"fmt"
	"path/filepath"
	"sort"
	"strings"
	"testing"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// problemsAndFormat opens text and returns its problems, as "code
// line:character", and the text after Format Document.
func problemsAndFormat(t *testing.T, uri, text string) (problems []string, formatted string) {
	t.Helper()
	s := NewSSLServer()
	var published []protocol.Diagnostic
	ctx := &glsp.Context{Notify: func(method string, params any) {
		if p, ok := params.(protocol.PublishDiagnosticsParams); ok {
			published = p.Diagnostics
		}
	}}
	if err := s.handleDidOpen(ctx, &protocol.DidOpenTextDocumentParams{TextDocument: protocol.TextDocumentItem{URI: uri, Version: 1, Text: text}}); err != nil {
		t.Fatal(err)
	}
	for _, d := range published {
		problems = append(problems, fmt.Sprintf("%v %d:%d", d.Code.Value, d.Range.Start.Line, d.Range.Start.Character))
	}
	sort.Strings(problems)
	edits, err := s.handleFormatting(nopContext, &protocol.DocumentFormattingParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}})
	if err != nil {
		t.Fatal(err)
	}
	return problems, applyProtocolEdits(text, edits)
}

// A file may start with more than one byte-order mark: a client that
// keeps the mark it read and writes one of its own makes such a file.
// Every mark of the run at the start is an encoding marker and no code.
// The second was an unknown token, Format Document put two blank lines
// after the marks, and a SQL data source was read as SSL.
// [spec feature.diagnostics_pipeline/A46]
func TestByteOrderMark_MoreThanOneAtTheStart(t *testing.T) {
	const mark = "\uFEFF"
	cases := []struct{ uri, text, formatted string }{
		{"file:///two.ssl", ":DECLARE n;\nn := 1;\n", ":DECLARE n;\n\nn := 1;\n"},
		{"file:///proc.ssl", ":PROCEDURE P;\n:RETURN 1;\n:ENDPROC;\n", ":PROCEDURE P;\n\t:RETURN 1;\n:ENDPROC;\n"},
		{"file:///note.ssl", "/* note;\n:DECLARE n;\nn := 1;\n", "/* note;\n:DECLARE n;\n\nn := 1;\n"},
		{"file:///head.ds", ":PARAMETERS sDay := \"\";\nSELECT A FROM T WHERE D = @sDay\n", ":PARAMETERS sDay := \"\";\nSELECT A FROM T WHERE D = @sDay\n"},
		{"file:///banner.ds", "/* orders */\n:PARAMETERS sDay := \"\";\nSELECT A FROM T WHERE D = @sDay\n", "/* orders */\n:PARAMETERS sDay := \"\";\nSELECT A FROM T WHERE D = @sDay\n"},
		{"file:///plain.ds", "SELECT A FROM T WHERE D = 1\n", "SELECT A FROM T WHERE D = 1\n"},
	}
	for _, c := range cases {
		for _, marks := range []string{mark + mark, mark + mark + mark} {
			problems, formatted := problemsAndFormat(t, c.uri, marks+c.text)
			if len(problems) != 0 {
				t.Errorf("%s with %d marks: problems %v, want none", c.uri, len(marks)/len(mark), problems)
			}
			if formatted != marks+c.formatted {
				t.Errorf("%s with %d marks: formatted %q, want %q", c.uri, len(marks)/len(mark), formatted, marks+c.formatted)
			}
		}
	}
	// Every answer is the one for a single mark, one place further right
	// on the first line, and every edit leaves both marks first: rename,
	// formatting and each fix, the Suppress comment included.
	for _, doc := range []struct{ uri, text string }{
		{"file:///ws/Lab/Calc.ssl", ":parameters sDay, nLab;\nnLab:=nLab+1;\n:return nLab and sDay;\n"},
		{"file:///ws/DataSources/Lab/Orders.ds", ":parameters sDay, nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab AND Z = @zzz\n"},
	} {
		one, two := answersFor(t, doc.uri, mark+doc.text), answersFor(t, doc.uri, mark+mark+doc.text)
		if len(two.diagnostics) != len(one.diagnostics) || len(two.references) != len(one.references) || len(two.fixed) != len(one.fixed) || len(one.fixed) == 0 {
			t.Errorf("%s: with two marks %d problems, %d references, %d fixes; with one %d, %d, %d", doc.uri,
				len(two.diagnostics), len(two.references), len(two.fixed), len(one.diagnostics), len(one.references), len(one.fixed))
			continue
		}
		for i, r := range two.references {
			want := one.references[i]
			if want.Start.Line == 0 {
				want.Start.Character++
				want.End.Character++
			}
			if r != want {
				t.Errorf("%s: reference %d at %+v with two marks, want %+v", doc.uri, i, r, want)
			}
		}
		for i, text := range append([]string{two.renamed, two.formatted}, two.fixed...) {
			if text == "" {
				continue // no edit: a SQL data source is not formatted
			}
			if at := strings.Index(text, mark); at < 0 || !strings.HasPrefix(text[at:], mark+mark) || strings.Count(text, mark) != 2 {
				t.Errorf("%s: edit %d leaves %q, want both marks first", doc.uri, i, text)
			}
		}
		for i, text := range two.fixed {
			if want := strings.Replace(one.fixed[i], mark, mark+mark, 1); text != want {
				t.Errorf("%s: fix %q with two marks, want %q", doc.uri, text, want)
			}
		}
	}
	// What is wrong in the file is reported where the client counts it:
	// after two marks, two places to the right on the first line.
	problems, _ := problemsAndFormat(t, "file:///wrong.ssl", mark+mark+"n := 1 2;\n:DECLARE n;\nn = 1 and 2;\n")
	if want := []string{"bare_logical_operator 2:6", "unexpected_token 0:9"}; fmt.Sprint(problems) != fmt.Sprint(want) {
		t.Errorf("problems after two marks %v, want %v", problems, want)
	}
}

// A mark anywhere else is a character the lexer cannot read. It does not
// show, so the problem names it.
// [spec diag.unknown_token]
func TestByteOrderMark_AStrayOneIsNamed(t *testing.T) {
	s := NewSSLServer()
	var published []protocol.Diagnostic
	ctx := &glsp.Context{Notify: func(method string, params any) {
		if p, ok := params.(protocol.PublishDiagnosticsParams); ok {
			published = p.Diagnostics
		}
	}}
	text := ":DECLARE n;\nn := 1;\uFEFF\nn := 2;\u200B\n"
	if err := s.handleDidOpen(ctx, &protocol.DidOpenTextDocumentParams{TextDocument: protocol.TextDocumentItem{URI: "file:///stray.ssl", Version: 1, Text: text}}); err != nil {
		t.Fatal(err)
	}
	var messages []string
	for _, d := range published {
		messages = append(messages, fmt.Sprintf("%d:%d %s", d.Range.Start.Line, d.Range.Start.Character, d.Message))
	}
	sort.Strings(messages)
	want := []string{
		"1:7 Unknown token: U+FEFF, a byte-order mark that is not at the start of the file",
		"2:7 Unknown token: U+200B, a character that does not show",
	}
	if fmt.Sprint(messages) != fmt.Sprint(want) {
		t.Errorf("messages %q, want %q", messages, want)
	}
}

// A client that keeps the mark counts it in every file it opens, so a
// place on the first line of a closed file that has a mark on disk is one
// further right for it. The server knows such a client by a document it
// sent with the mark. The same files for a client that sends none:
// TestRename_ClosedFileWithByteOrderMark.
// [spec feature.diagnostics_pipeline/A47]
func TestByteOrderMark_ClosedFileOfAClientThatKeepsIt(t *testing.T) {
	root := t.TempDir()
	dir := scriptDir(t, root)
	writeTestFile(t, dir, "Lib.srvscr", "\uFEFF:PROCEDURE Calc;\n:RETURN 1;\n:ENDPROC;\n")
	writeTestFile(t, dir, "Second.srvscr", "\uFEFFvX := ExecFunction(\"Cat.Lib.Calc\", {1});\n")
	writeTestFile(t, dir, "Plain.srvscr", "vX := ExecFunction(\"Cat.Lib.Calc\", {1});\n")
	lib, second := pathToURI(filepath.Join(dir, "Lib.srvscr")), pathToURI(filepath.Join(dir, "Second.srvscr"))
	plain, main := pathToURI(filepath.Join(dir, "Plain.srvscr")), pathToURI(filepath.Join(dir, "Main.srvscr"))

	c := newTestClient(t)
	c.start(root, nil)
	c.open(main, "\uFEFFvX := ExecFunction(\"Cat.Lib.Calc\", {1});\n")
	at := map[string]any{"textDocument": map[string]any{"uri": main}, "position": map[string]any{"line": 0, "character": 31}}

	r, err := c.send("textDocument/definition", at)
	if err != nil {
		t.Fatal(err)
	}
	if text := fmt.Sprint(r); !strings.Contains(text, lib) || strings.Contains(text, "{{0 0}") {
		t.Errorf("definition %v names the place before the mark of %s", r, lib)
	}

	at["newName"] = "CalcTax"
	r, err = c.send("textDocument/rename", at)
	if err != nil {
		t.Fatal(err)
	}
	edit := r.(*protocol.WorkspaceEdit)
	want := map[string][2]uint32{lib: {12, 16}, second: {29, 33}, main: {29, 33}, plain: {28, 32}}
	for uri, span := range want {
		edits := edit.Changes[uri]
		if len(edits) != 1 || edits[0].Range.Start.Character != span[0] || edits[0].Range.End.Character != span[1] {
			t.Errorf("%s: edits %+v, want one at %v", uri, edits, span)
		}
	}

	at["context"] = map[string]any{"includeDeclaration": true}
	r, err = c.send("textDocument/references", at)
	if err != nil {
		t.Fatal(err)
	}
	starts := map[string]uint32{lib: 12, second: 21, main: 21, plain: 20}
	locations := r.([]protocol.Location)
	if len(locations) != len(starts) {
		t.Errorf("%d references, want %d: %+v", len(locations), len(starts), locations)
	}
	for _, loc := range locations {
		if loc.Range.Start.Character != starts[loc.URI] {
			t.Errorf("reference in %s at %d, want %d", loc.URI, loc.Range.Start.Character, starts[loc.URI])
		}
	}

	// The call graph names the call in each file where the client has it.
	graph, err := c.s.handleCallGraph(&CallGraphParams{})
	if err != nil {
		t.Fatal(err)
	}
	calls := map[string]uint32{}
	for _, edge := range graph.Edges {
		calls[edge.Location.URI] = edge.Location.Range.Start.Character
	}
	if len(calls) != 3 || calls[second] != calls[plain]+1 || calls[main] != calls[plain]+1 {
		t.Errorf("the call graph has the call at %d in the closed file with a mark, %d in the open one, %d in the file without: want one further right with a mark",
			calls[second], calls[main], calls[plain])
	}
}
