package server

import (
	"encoding/json"
	"fmt"
	"reflect"
	"sort"
	"strings"
	"testing"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// markedAnswers is what a client sees for one document: the positions the
// server names and the text each edit leaves.
type markedAnswers struct {
	diagnostics []string
	references  []protocol.Range
	highlights  []protocol.Range
	definition  protocol.Range
	prepare     string
	renamed     string
	formatted   string
	fixed       []string
}

// answersFor opens text and asks for what a developer asks for on the
// declaration of nLab.
func answersFor(t *testing.T, uri, text string) markedAnswers {
	t.Helper()
	var a markedAnswers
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
		code := ""
		if d.Code != nil {
			code = fmt.Sprint(d.Code.Value)
		}
		a.diagnostics = append(a.diagnostics, fmt.Sprintf("%s %d:%d-%d:%d", code, d.Range.Start.Line, d.Range.Start.Character, d.Range.End.Line, d.Range.End.Character))
	}
	sort.Strings(a.diagnostics)

	at := protocol.TextDocumentPositionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: uri},
		Position:     positionAt(text, strings.Index(text, "nLab")+1),
	}
	refs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{TextDocumentPositionParams: at, Context: protocol.ReferenceContext{IncludeDeclaration: true}})
	for _, r := range refs {
		a.references = append(a.references, r.Range)
	}
	marks, _ := s.handleDocumentHighlight(nopContext, &protocol.DocumentHighlightParams{TextDocumentPositionParams: at})
	for _, m := range marks {
		a.highlights = append(a.highlights, m.Range)
	}
	if def, _ := s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: at}); def != nil {
		a.definition = def.(protocol.Location).Range
	}
	prepared, _ := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: at})
	a.prepare = fmt.Sprintf("%+v", prepared)
	if edit, _ := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: at, NewName: "zNew"}); edit != nil {
		a.renamed = applyProtocolEdits(text, edit.Changes[uri])
	}
	if edits, _ := s.handleFormatting(nopContext, &protocol.DocumentFormattingParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}}); edits != nil {
		a.formatted = applyProtocolEdits(text, edits)
	}
	// Every fix offered for every problem, each applied to the text.
	for _, d := range published {
		raw, _ := s.handleCodeAction(nopContext, &protocol.CodeActionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: uri},
			Range:        d.Range,
			Context:      protocol.CodeActionContext{Diagnostics: []protocol.Diagnostic{d}},
		})
		actions, _ := raw.([]protocol.CodeAction)
		for _, action := range actions {
			if action.Edit != nil {
				a.fixed = append(a.fixed, action.Title+" => "+applyProtocolEdits(text, action.Edit.Changes[uri]))
			}
		}
	}
	sort.Strings(a.fixed)
	return a
}

// [spec feature.diagnostics_pipeline/A40] [spec feature.rename/A37]
// A client that keeps the byte-order mark in the text it sends counts it
// as the first character of the first line. Every position the server
// names is then the position without the mark, one place to the right on
// that line, and no edit moves or removes the mark. The server answered
// as if the mark took no place: rename wrote over the character before
// the name.
func TestByteOrderMark_KeptInAnOpenDocument(t *testing.T) {
	const mark = "\uFEFF"
	shift := func(r protocol.Range) protocol.Range {
		if r.Start.Line == 0 {
			r.Start.Character++
		}
		if r.End.Line == 0 {
			r.End.Character++
		}
		return r
	}
	shiftAll := func(in []protocol.Range) (out []protocol.Range) {
		for _, r := range in {
			out = append(out, shift(r))
		}
		return out
	}
	for name, doc := range map[string]struct{ uri, text string }{
		"a script":                            {"file:///ws/Lab/Calc.ssl", ":PARAMETERS sDay, nLab;\nnLab := nLab + 1;\n:RETURN nLab;\n"},
		"a script with problems":              {"file:///ws/Lab/Calc.ssl", ":parameters sDay, nLab;\nnLab:=nLab+1;\n:return nLab and sDay;\n"},
		"a script that starts in a comment":   {"file:///ws/Lab/Calc.ssl", "/* Größe 😀;\n:PARAMETERS sDay, nLab;\n:RETURN nLab;\n"},
		"a SQL data source":                   {"file:///ws/DataSources/Lab/Orders.ds", ":PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n"},
		"one with a comment under the mark":   {"file:///ws/DataSources/Lab/Orders.ds", "/* b */\n:PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n"},
		"one with problems on its first line": {"file:///ws/DataSources/Lab/Orders.ds", ":parameters sDay, nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab AND Z = @zzz\n"},
		"one that is SQL alone":               {"file:///ws/DataSources/Lab/Orders.ds", "SELECT A FROM T WHERE L = @nLab\n"},
	} {
		plain := answersFor(t, doc.uri, doc.text)
		marked := answersFor(t, doc.uri, mark+doc.text)

		var wantDiagnostics []string
		for _, d := range plain.diagnostics {
			var code string
			var r protocol.Range
			fmt.Sscanf(d[strings.LastIndex(d, " ")+1:], "%d:%d-%d:%d", &r.Start.Line, &r.Start.Character, &r.End.Line, &r.End.Character)
			code = d[:strings.LastIndex(d, " ")]
			r = shift(r)
			wantDiagnostics = append(wantDiagnostics, fmt.Sprintf("%s %d:%d-%d:%d", code, r.Start.Line, r.Start.Character, r.End.Line, r.End.Character))
		}
		sort.Strings(wantDiagnostics)
		if !reflect.DeepEqual(marked.diagnostics, wantDiagnostics) {
			t.Errorf("%s, problems:\n got %v\nwant %v", name, marked.diagnostics, wantDiagnostics)
		}
		if want := shiftAll(plain.references); !reflect.DeepEqual(marked.references, want) {
			t.Errorf("%s, references:\n got %v\nwant %v", name, marked.references, want)
		}
		if want := shiftAll(plain.highlights); !reflect.DeepEqual(marked.highlights, want) {
			t.Errorf("%s, highlights:\n got %v\nwant %v", name, marked.highlights, want)
		}
		if want := shift(plain.definition); plain.definition != (protocol.Range{}) && marked.definition != want {
			t.Errorf("%s, definition: got %v, want %v", name, marked.definition, want)
		}
		if (plain.prepare == "<nil>") != (marked.prepare == "<nil>") {
			t.Errorf("%s, prepare rename: got %s, without the mark %s", name, marked.prepare, plain.prepare)
		}
		if plain.renamed != "" && marked.renamed != mark+plain.renamed {
			t.Errorf("%s, rename:\n got %q\nwant %q", name, marked.renamed, mark+plain.renamed)
		}
		if plain.formatted != "" && marked.formatted != mark+plain.formatted {
			t.Errorf("%s, formatting:\n got %q\nwant %q", name, marked.formatted, mark+plain.formatted)
		}
		var wantFixed []string
		for _, f := range plain.fixed {
			wantFixed = append(wantFixed, strings.Replace(f, " => ", " => "+mark, 1))
		}
		if !reflect.DeepEqual(marked.fixed, wantFixed) {
			t.Errorf("%s, fixes:\n got %q\nwant %q", name, marked.fixed, wantFixed)
		}
		if len(plain.references) == 0 && !strings.HasPrefix(doc.text, "SELECT") {
			t.Errorf("%s: the document without the mark has no references to compare", name)
		}
	}
}

// Typing in a document that keeps its mark: the client counts the mark, so
// an edit after it lands where the client put it, and taking the mark
// away makes the document one without a mark.
// [spec feature.rename/A37]
func TestByteOrderMark_EditsAfterItAndWithoutIt(t *testing.T) {
	const mark = "\uFEFF"
	const uri = "file:///ws/Lab/Calc.ssl"
	s := NewSSLServer()
	openClientDoc(t, s, uri, mark+":PARAMETERS sDay, nLab;\n:RETURN  nLab;\n")
	change := func(sl, sc, el, ec uint32, text string) {
		t.Helper()
		r := protocol.Range{Start: protocol.Position{Line: sl, Character: sc}, End: protocol.Position{Line: el, Character: ec}}
		err := s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
			TextDocument:   protocol.VersionedTextDocumentIdentifier{TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: uri}, Version: 2},
			ContentChanges: []any{protocol.TextDocumentContentChangeEvent{Range: &r, Text: text}},
		})
		if err != nil {
			t.Fatal(err)
		}
	}
	refs := func(line, char uint32) (out []string) {
		locs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: protocol.Position{Line: line, Character: char}},
			Context:                    protocol.ReferenceContext{IncludeDeclaration: true},
		})
		for _, l := range locs {
			out = append(out, fmt.Sprintf("%d:%d", l.Range.Start.Line, l.Range.Start.Character))
		}
		return out
	}
	// `sDay` stands at 0:13 to the client; it becomes `sWeek`.
	change(0, 13, 0, 17, "sWeek")
	if got := refs(0, 21); !reflect.DeepEqual(got, []string{"0:20", "1:9"}) {
		t.Errorf("after typing behind the mark: references of nLab at %v, want [0:20 1:9]", got)
	}
	if got := refs(0, 14); !reflect.DeepEqual(got, []string{"0:13"}) {
		t.Errorf("after typing behind the mark: references of sWeek at %v, want [0:13]", got)
	}
	// The document still has its mark after the change: formatting
	// leaves it first.
	edits, _ := s.handleFormatting(nopContext, &protocol.DocumentFormattingParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}})
	if got, want := applyProtocolEdits(mark+":PARAMETERS sWeek, nLab;\n:RETURN  nLab;\n", edits), mark+":PARAMETERS sWeek, nLab;\n\n:RETURN nLab;\n"; got != want {
		t.Errorf("after typing behind the mark, formatting leaves %q, want %q", got, want)
	}
	// The client takes the mark away: the first character of the file.
	change(0, 0, 0, 1, "")
	if got := refs(0, 20); !reflect.DeepEqual(got, []string{"0:19", "1:9"}) {
		t.Errorf("with the mark taken away: references of nLab at %v, want [0:19 1:9]", got)
	}
	edits, _ = s.handleFormatting(nopContext, &protocol.DocumentFormattingParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}})
	if got, want := applyProtocolEdits(":PARAMETERS sWeek, nLab;\n:RETURN  nLab;\n", edits), ":PARAMETERS sWeek, nLab;\n\n:RETURN nLab;\n"; got != want {
		t.Errorf("with the mark taken away, formatting leaves %q, want %q", got, want)
	}
}

// The place before the mark, 0:0, is no place in the code. The server
// names the place after the mark wherever the same text without the mark
// has 0:0, so no jump lands before the mark, where text typed would push
// the mark into the file. Asked at 0:0, where a client that keeps the
// mark puts the caret at the start of the file, it answers as at 0:1.
// [spec feature.diagnostics_pipeline/A40]
func TestByteOrderMark_ThePlaceBeforeIt(t *testing.T) {
	const mark = "\uFEFF"
	const uri = "file:///ws/Lab/Calc.ssl"
	text := mark + ":PROCEDURE Calc;\n:PARAMETERS nLab;\n:RETURN nLab;\n:ENDPROC;\n"
	s := NewSSLServer()
	openClientDoc(t, s, uri, text)
	doc := protocol.TextDocumentIdentifier{URI: uri}
	answers := map[string]any{}
	answers["symbols"], _ = s.handleDocumentSymbol(nopContext, &protocol.DocumentSymbolParams{TextDocument: doc})
	answers["selection"], _ = s.handleSelectionRange(nopContext, &protocol.SelectionRangeParams{TextDocument: doc, Positions: []protocol.Position{{Line: 0, Character: 3}}})
	answers["syntax tree"], _ = s.handleSyntaxTree(&SyntaxTreeParams{TextDocument: TextDocumentIdentifier{URI: uri}})
	answers["call graph"], _ = s.handleCallGraph(&CallGraphParams{TextDocument: &TextDocumentIdentifier{URI: uri}})
	answers["lexical tokens"], _ = s.handleLexicalTokens(&LexicalTokensParams{TextDocument: TextDocumentIdentifier{URI: uri}})
	for what, answer := range answers {
		raw, err := json.Marshal(answer)
		if err != nil || len(raw) < 10 {
			t.Fatalf("%s: no answer to read (%v): %s", what, err, raw)
		}
		if strings.Contains(string(raw), `{"line":0,"character":0}`) {
			t.Errorf("%s names the place before the mark:\n%s", what, raw)
		}
	}

	// Asked at 0:0.
	text = mark + "nLab := 1;\n:RETURN nLab;\n"
	openClientDoc(t, s, uri, text)
	at := protocol.TextDocumentPositionParams{TextDocument: doc, Position: protocol.Position{}}
	refs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{TextDocumentPositionParams: at, Context: protocol.ReferenceContext{IncludeDeclaration: true}})
	if len(refs) != 2 || refs[0].Range.Start != (protocol.Position{Line: 0, Character: 1}) {
		t.Errorf("references at 0:0: want nLab at 0:1 and 1:8, got %+v", refs)
	}
	edit, _ := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: at, NewName: "zNew"})
	if want := mark + "zNew := 1;\n:RETURN zNew;\n"; edit == nil || applyProtocolEdits(text, edit.Changes[uri]) != want {
		t.Errorf("rename at 0:0: want %q, got %+v", want, edit)
	}
	// Each step of a growing selection selects more than the one before:
	// the whole of a one-line file is its one statement, mark or no mark.
	openClientDoc(t, s, uri, mark+"nLab := 1;")
	steps, _ := s.handleSelectionRange(nopContext, &protocol.SelectionRangeParams{TextDocument: doc, Positions: []protocol.Position{{Line: 0, Character: 2}}})
	for step := &steps[0]; step.Parent != nil; step = step.Parent {
		if step.Parent.Range == step.Range {
			t.Errorf("growing the selection repeats %+v", step.Range)
		}
	}

	// The fixes offered with the caret at the start of the file are those
	// of the same text without the mark.
	fixes := func(text string) int {
		openClientDoc(t, s, uri, text)
		actions, _ := s.handleCodeAction(nopContext, &protocol.CodeActionParams{TextDocument: doc, Context: protocol.CodeActionContext{}})
		list, _ := actions.([]protocol.CodeAction)
		return len(list)
	}
	if plain, marked := fixes(":declare nLab;\n"), fixes(mark+":declare nLab;\n"); plain == 0 || marked != plain {
		t.Errorf("fixes at 0:0: %d with the mark, %d without (want the same, and some)", marked, plain)
	}
	openClientDoc(t, s, uri, mark+"Len(\"a\");\n")
	if hover, _ := s.handleHover(nopContext, &protocol.HoverParams{TextDocumentPositionParams: at}); hover == nil {
		t.Errorf("hover at 0:0: want Len, got nothing")
	}
}

// The indentation of the first line is the selection's own when a range
// that starts there is formatted, with the mark as without it.
// [spec feature.diagnostics_pipeline/A40]
func TestByteOrderMark_RangeFormatKeepsTheFirstLinesIndentation(t *testing.T) {
	const mark = "\uFEFF"
	const uri = "file:///ws/Lab/Indent.ssl"
	for _, body := range []string{" :DECLARE nX;\nnX := 1;\n", "\t:DECLARE nX;\n\tnX:=1;\n", "  nA := nB <> 1;\n"} {
		for _, endLine := range []protocol.UInteger{1, 2} {
			format := func(text string) string {
				s := NewSSLServer()
				openClientDoc(t, s, uri, text)
				edits, err := s.handleRangeFormatting(nopContext, &protocol.DocumentRangeFormattingParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: uri},
					Range:        protocol.Range{End: protocol.Position{Line: endLine}},
				})
				if err != nil {
					t.Fatal(err)
				}
				return applyProtocolEdits(text, edits)
			}
			if got, want := format(mark+body), mark+format(body); got != want {
				t.Errorf("%q, lines 0 to %d: with the mark %q, want %q", body, endLine, got, want)
			}
		}
	}
}

// Completion with the caret before the mark. The request is read as one
// at the place after the mark, and its items carried the text to insert
// and no range: a client writes such an item at the caret, in front of
// the mark, which pushes the mark into the file. Every item of such a
// request names the place after the mark.
// [spec feature.completion/A27]
func TestByteOrderMark_CompletionBeforeIt(t *testing.T) {
	const mark = "\uFEFF"
	complete := func(uri, text string, at protocol.Position, typed bool) []protocol.CompletionItem {
		t.Helper()
		s := NewSSLServer()
		openClientDoc(t, s, uri, text)
		params := &protocol.CompletionParams{TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: at,
		}}
		if typed {
			colon := ":"
			params.Context = &protocol.CompletionContext{TriggerKind: protocol.CompletionTriggerKindTriggerCharacter, TriggerCharacter: &colon}
		}
		result, err := s.handleCompletion(nopContext, params)
		if err != nil {
			t.Fatal(err)
		}
		items, _ := result.([]protocol.CompletionItem)
		return items
	}
	before, after := protocol.Position{}, protocol.Position{Character: 1}
	for name, doc := range map[string]struct{ uri, text string }{
		"a script":                        {"file:///ws/Lab/Calc.ssl", ":DECLARE nLab;\nnLab := 1;\n"},
		"a script that starts in comment": {"file:///ws/Lab/Calc.ssl", "/* Größe 😀;\n:DECLARE nLab;\n"},
		"an empty script":                 {"file:///ws/Lab/Calc.ssl", ""},
		"a class":                         {"file:///ws/Lab/Counter.ssl", ":CLASS Counter;\n:DECLARE nCount;\n"},
		"a data source header":            {"file:///ws/Lab/Orders.ds", ":PARAMETERS nLab := 1;\nSELECT 1 FROM ORDERS WHERE LAB = @nLab\n"},
		"an empty data source":            {"file:///ws/Lab/Orders.ds", ""},
	} {
		atMark := complete(doc.uri, mark+doc.text, before, false)
		behind := complete(doc.uri, mark+doc.text, after, false)
		plain := complete(doc.uri, doc.text, before, false)
		if len(atMark) < 100 || len(atMark) != len(behind) || len(atMark) != len(plain) {
			t.Errorf("%s: %d items before the mark, %d after it, %d without it (want the same list)", name, len(atMark), len(behind), len(plain))
			continue
		}
		for i, item := range atMark {
			edit, ok := item.TextEdit.(protocol.TextEdit)
			if !ok || edit.Range.Start != after || edit.Range.End != after {
				t.Errorf("%s: %s before the mark: want an edit at 0:1, got %+v", name, item.Label, item.TextEdit)
				break
			}
			// The text is the one the same item inserts elsewhere.
			if behind[i].Label != item.Label || behind[i].InsertText == nil || edit.NewText != *behind[i].InsertText {
				t.Errorf("%s: %s before the mark writes %q, after it %v", name, item.Label, edit.NewText, behind[i].InsertText)
				break
			}
			if got, want := applyProtocolEdits(mark+doc.text, []protocol.TextEdit{edit}), mark+edit.NewText+doc.text; got != want {
				t.Errorf("%s: accepting %s gives %q, want %q", name, item.Label, got, want)
				break
			}
		}
		// After the mark the caret is where the text goes: no range, as
		// in the same file without the mark.
		for _, item := range behind {
			if item.TextEdit != nil {
				t.Errorf("%s: %s after the mark carries an edit %+v", name, item.Label, item.TextEdit)
				break
			}
		}
	}

	// In the SQL of a data source that has no header nothing is offered,
	// before the mark as after it.
	for _, at := range []protocol.Position{before, after} {
		if items := complete("file:///ws/Lab/Orders.ds", mark+"SELECT 1 FROM ORDERS\n", at, false); len(items) != 0 {
			t.Errorf("SQL at %+v: want no items, got %d", at, len(items))
		}
	}

	// A colon typed as the first character after the mark begins a
	// keyword, and the keyword is written over that colon, not the mark.
	text := mark + ":\nnLab := 1;\n"
	typed := complete("file:///ws/Lab/Calc.ssl", text, protocol.Position{Character: 2}, true)
	if len(typed) == 0 {
		t.Fatalf("a colon typed after the mark: want the keywords, got nothing")
	}
	for _, item := range typed {
		edit, ok := item.TextEdit.(protocol.TextEdit)
		if !ok {
			t.Fatalf("%s: no text edit", item.Label)
		}
		if got, want := applyProtocolEdits(text, []protocol.TextEdit{edit}), mark+item.Label+"\nnLab := 1;\n"; got != want {
			t.Errorf("accepting %s gives %q, want %q", item.Label, got, want)
			break
		}
	}
	// Asked as typed at the mark itself, where no colon can stand: no
	// item, and so none that is written over the mark.
	for _, at := range []protocol.Position{before, after} {
		if items := complete("file:///ws/Lab/Calc.ssl", text, at, true); len(items) != 0 {
			t.Errorf("typed at %+v: want no items, got %d (%+v)", at, len(items), items[0].TextEdit)
		}
	}
}
