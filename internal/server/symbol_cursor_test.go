package server

import (
	"fmt"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// placeOf is the request position of a byte offset in the document uri.
func placeOf(uri, text string, offset int) protocol.TextDocumentPositionParams {
	return protocol.TextDocumentPositionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: positionAt(text, offset)}
}

// [spec feature.hover/A31] The column hover names is the one the editor
// shows and go to definition lands on: counted in UTF-16 code units, from 1.
func TestHover_DeclaredAtNamesTheEditorsColumn(t *testing.T) {
	docs := map[string]string{
		"file:///ws/DataSources/Lab/Orders.ds": ":PARAMETERS sDay := \"\", /* 😀😀 */ nLab := 1;\nSELECT A FROM T WHERE L = @nLab\n",
		"file:///ws/Orders/Count.ssl":          ":PROCEDURE Count;\n/* 😀; :DECLARE nLab;\nnLab := 1;\n:RETURN nLab;\n:ENDPROC;\n",
		"file:///ws/Orders/Plain.ssl":          ":PROCEDURE Count;\n/* ü; :DECLARE nLab;\n:RETURN nLab;\n:ENDPROC;\n",
		"file:///ws/Orders/Block.ssl":          ":DECLARE fnA;\n/* 😀; fnA := {|nLab| nLab + 1};\n",
	}
	for uri, lf := range docs {
		for _, eol := range []string{"\n", "\r\n"} {
			text := strings.ReplaceAll(lf, "\n", eol)
			s := NewSSLServer()
			openDocument(s, uri, text)
			use := placeOf(uri, text, strings.LastIndex(text, "nLab")+1)

			def, _ := s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: use})
			loc, ok := def.(protocol.Location)
			if !ok {
				t.Fatalf("%s: no definition for the use: %+v", uri, def)
			}
			hover, _ := s.handleHover(nopContext, &protocol.HoverParams{TextDocumentPositionParams: use})
			if hover == nil {
				t.Fatalf("%s: no hover for the use", uri)
			}
			want := fmt.Sprintf("**Declared at:** Line %d, Column %d", loc.Range.Start.Line+1, loc.Range.Start.Character+1)
			if got := hover.Contents.(protocol.MarkupContent).Value; !strings.Contains(got, want) {
				t.Errorf("%s (%q line ends): hover says %q, definition lands at %+v: want %q", uri, eol, got, loc.Range.Start, want)
			}
		}
	}
}

// asked is what the features that follow a symbol answer at one place.
type asked struct {
	hover, definition, references, highlight, prepare, renamed string
}

// nothing is what every feature answers where no symbol is.
var nothing = asked{definition: "<nil>", prepare: "<nil>"}

// askAt asks hover, definition, references, highlight, prepare rename and a
// rename to zNew at a byte offset of the open document uri. renamed is the
// document after the edits to it, "" when there are none or the rename is
// refused.
func askAt(t *testing.T, s *SSLServer, uri, text string, offset int) asked {
	t.Helper()
	pos := placeOf(uri, text, offset)
	var a asked
	if hover, _ := s.handleHover(nopContext, &protocol.HoverParams{TextDocumentPositionParams: pos}); hover != nil {
		a.hover = hover.Contents.(protocol.MarkupContent).Value
	}
	def, _ := s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: pos})
	a.definition = fmt.Sprintf("%+v", def)
	refs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{TextDocumentPositionParams: pos, Context: protocol.ReferenceContext{IncludeDeclaration: true}})
	for _, r := range refs {
		a.references += fmt.Sprintf("%s %d:%d-%d ", strings.TrimPrefix(r.URI, "file:///ws/"), r.Range.Start.Line, r.Range.Start.Character, r.Range.End.Character)
	}
	marks, _ := s.handleDocumentHighlight(nopContext, &protocol.DocumentHighlightParams{TextDocumentPositionParams: pos})
	for _, m := range marks {
		a.highlight += fmt.Sprintf("%d:%d-%d/%d ", m.Range.Start.Line, m.Range.Start.Character, m.Range.End.Character, *m.Kind)
	}
	prepared, _ := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: pos})
	a.prepare = fmt.Sprintf("%+v", prepared)
	if edit, _ := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: pos, NewName: "zNew"}); edit != nil {
		if len(edit.Changes) > 0 {
			a.renamed = applyProtocolEdits(text, edit.Changes[uri])
			if len(edit.Changes[uri]) == 0 {
				a.renamed = fmt.Sprintf("edits elsewhere: %+v", edit.Changes)
			}
		}
	}
	return a
}

// [spec feature.references/A29] [spec feature.hover/A32]
// [spec feature.definition/A24] [spec feature.document_highlight/A10]
// [spec feature.rename/A38] The `@` of a placeholder belongs to its name:
// every feature answers on it what it answers on the name's first letter,
// and the range renamed is still the name alone.
func TestDataSourcePlaceholder_TheAtSignBelongsToItsName(t *testing.T) {
	const uri = "file:///ws/DataSources/Lab/Orders.ds"
	for name, lf := range map[string]string{
		"plain":                    ":PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n",
		"at the start of a line":   ":PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L =\n@nLab\n",
		"longer characters before": ":PARAMETERS sDay := \"\", /* 😀 */ nLab := 1;\nSELECT A FROM T WHERE N = 'Größe 😀' AND D = @sDay AND L = @nLab\n",
		"in brackets":              ":PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L IN (@nLab)\n",
		"another case":             ":PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @NLAB\n",
	} {
		for _, eol := range []string{"\n", "\r\n"} {
			text := strings.ReplaceAll(lf, "\n", eol)
			s := NewSSLServer()
			openDocument(s, uri, text)
			sign := strings.LastIndex(text, "@")
			onName, onSign := askAt(t, s, uri, text, sign+1), askAt(t, s, uri, text, sign)
			if onName.hover == "" || onName.references == "" || onName.highlight == "" || onName.renamed == "" || onName.definition == "<nil>" || onName.prepare == "<nil>" {
				t.Fatalf("%s: the name itself is not answered: %+v", name, onName)
			}
			if onSign != onName {
				t.Errorf("%s (%q line ends): on the @\n got %+v\nwant %+v", name, eol, onSign, onName)
			}
			// The edit is the name: the @ stays in the SQL.
			if want := strings.Replace(strings.Replace(text, "nLab := 1", "zNew := 1", 1), text[sign:sign+5], "@zNew", 1); onSign.renamed != want {
				t.Errorf("%s: renamed from the @\n got %q\nwant %q", name, onSign.renamed, want)
			}
		}
	}

	// An @ that starts no placeholder has no name to belong to.
	for name, c := range map[string]struct{ text, on string }{
		"a system function":          {":PARAMETERS nLab := 1;\nSELECT @@nLab, A FROM T WHERE L = @nLab\n", "@@nLab"},
		"its second @":               {":PARAMETERS nLab := 1;\nSELECT @@nLab, A FROM T WHERE L = @nLab\n", "@nLab, A"},
		"in a string":                {":PARAMETERS nLab := 1;\nSELECT A FROM T WHERE N = '@nLab' AND L = @nLab\n", "@nLab'"},
		"in a comment":               {":PARAMETERS nLab := 1;\nSELECT A FROM T /* @nLab */ WHERE L = @nLab\n", "@nLab */"},
		"alone":                      {":PARAMETERS nLab := 1;\nSELECT A FROM T WHERE M = @ AND L = @nLab\n", "@ AND"},
		"in the header":              {":PARAMETERS nLab := @nLab;\nSELECT A FROM T WHERE L = 1\n", "@nLab;"},
		"in the header, in a string": {":PARAMETERS sDay := \"@sDay\";\nSELECT A FROM T WHERE D = @sDay\n", "@sDay\";"},
	} {
		s := NewSSLServer()
		openDocument(s, uri, c.text)
		if got := askAt(t, s, uri, c.text, strings.Index(c.text, c.on)); got != nothing {
			t.Errorf("%s: on the @ of %q: want nothing, got %+v", name, c.on, got)
		}
	}

	// In a script @ is no part of a name.
	const script = "file:///ws/Orders/Count.ssl"
	text := ":PROCEDURE Count;\n:DECLARE nLab;\nnLab := 1;\n:RETURN @nLab;\n:ENDPROC;\n"
	s := NewSSLServer()
	openDocument(s, script, text)
	if got := askAt(t, s, script, text, strings.Index(text, "@")); got != nothing {
		t.Errorf("on an @ in a script: want nothing, got %+v", got)
	}
}

// proseScript mentions its procedure, a local and a parameter in a comment
// and in strings, beside the strings that are uses: a DoProc target and a
// `?name?` placeholder.
const proseScript = `:PROCEDURE Calc;
:PARAMETERS sId;
:DECLARE sName, aRows;
/* Calc uses sName and sId here;
sName := "Calc and sName";
DoProc("Calc", {sId});
aRows := SQLExecute("select a from t where b = ?sId? and c = 'sId'");
aRows := RunDS("Lab.Calc", {{"sName", 2}});
ExecFunction("Lab.Nowhere.sName", {sName});
:RETURN sName;
:ENDPROC;
`

// [spec feature.references/A30] [spec feature.rename/A23]
// [spec feature.definition/A19] [spec feature.document_highlight/A5]
// [spec feature.hover/A7] A word in a comment or in the text of a string
// is not a use of the symbol it spells: no feature answers there, with a
// workspace index or without, when the client skips prepare rename too.
func TestProse_AWordInACommentOrAStringIsNoSymbol(t *testing.T) {
	classFile := ":CLASS Calculator;\n" + proseScript
	sources := map[string]string{
		"file:///ws/Orders/Calc.ssl":       proseScript,
		"file:///ws/Orders/Calculator.ssl": classFile,
	}
	prose := []string{
		"Calc uses", "sName and sId here", "sId here", // the comment
		"Calc and sName", "sName\";", // a string
		"sId'",                                 // SQL text beside the placeholder
		"Lab.Calc", "Calc\", {{", "sName\", 2", // a RunDS target and the name it passes
		"Lab.Nowhere", "Nowhere.sName", "sName\", {sName", // a dotted target that resolves nowhere
	}
	for name, lf := range sources {
		for _, eol := range []string{"\n", "\r\n"} {
			for _, indexed := range []bool{false, true} {
				text := strings.ReplaceAll(lf, "\n", eol)
				// The address for this pass: the name as given, or where
				// the indexed copy was written.
				uri := name
				s := NewSSLServer()
				if indexed {
					wi, dir := newResolverIndex(t)
					s.workspaceIndex = wi
					// A second caller, so a rename that got through would
					// reach another file.
					writeAndIndex(t, wi, dir, "Orders/Caller.ssl", "ExecFunction(\"Orders.Calc.Calc\", {1});\n")
					uri = writeAndIndex(t, wi, dir, strings.TrimPrefix(name, "file:///ws/"), text)
				}
				openDocument(s, uri, text)
				for _, word := range prose {
					offset := strings.Index(text, word)
					if offset < 0 {
						t.Fatalf("%q is not in the text", word)
					}
					// Inside the word and at its start.
					for _, into := range []int{0, 1} {
						got := askAt(t, s, uri, text, offset+into)
						if strings.HasPrefix(word, "sName\", {sName") {
							// The last part of a dotted target may be renamed
							// from (A9); this one names nothing, so nothing is.
							got.prepare = "<nil>"
						}
						if got != nothing {
							t.Errorf("%s (indexed %v, %q line ends), %d into %q: want nothing, got %+v", uri, indexed, eol, into, word, got)
						}
					}
				}
			}
		}
	}
}

// [spec feature.references/A31] [spec feature.definition/A25]
// [spec feature.document_highlight/A11] The strings that are uses answer as
// uses: the variable of a `?name?` placeholder, in a string or a :REGION,
// and a DoProc target.
func TestProse_AStringThatIsAUseAnswers(t *testing.T) {
	const uri = "file:///ws/Orders/Calc.ssl"
	text := strings.Replace(proseScript, ":RETURN sName;", ":REGION Sql;\nselect a from t where b = ?sId?\n:ENDREGION;\n:RETURN sName;", 1)
	s := NewSSLServer()
	openDocument(s, uri, text)
	inCode := askAt(t, s, uri, text, strings.Index(text, "{sId}")+2)
	if inCode.references == "" || inCode.highlight == "" || inCode.definition == "<nil>" {
		t.Fatalf("the parameter in code is not answered: %+v", inCode)
	}
	if n := strings.Count(inCode.references, "Orders/Calc.ssl"); n != 4 {
		t.Errorf("references of sId: want its declaration, its use and the two placeholders, got %q", inCode.references)
	}
	for _, placeholder := range []string{"?sId? and", "?sId?\n"} {
		// On each letter of the name and at its end.
		for into := 1; into <= 4; into++ {
			got := askAt(t, s, uri, text, strings.Index(text, placeholder)+into)
			if got.references != inCode.references || got.highlight != inCode.highlight || got.definition != inCode.definition {
				t.Errorf("%d into %q: want the references, highlights and definition of the parameter\n got %+v\nwant %+v", into, placeholder, got, inCode)
			}
			// A string is not renamed from, whatever it holds.
			if got.prepare != "<nil>" || got.renamed != "" {
				t.Errorf("%d into %q: want no rename from a string, got %+v", into, placeholder, got)
			}
		}
	}
	if got := askAt(t, s, uri, text, strings.Index(text, "?sId? and")+1); !strings.Contains(got.hover, "SQL parameter `?sId?`") {
		t.Errorf("hover in the placeholder: want the placeholder's own, got %q", got.hover)
	}

	header := askAt(t, s, uri, text, strings.Index(text, "Calc;")+1)
	target := askAt(t, s, uri, text, strings.Index(text, "DoProc(\"Calc")+9)
	if header.references == "" || target.references != header.references || target.highlight != header.highlight || target.definition != header.definition {
		t.Errorf("in a DoProc target: want what the procedure's header answers\n got %+v\nwant %+v", target, header)
	}
}

// [spec feature.rename/A39] Rename refuses where prepare rename refuses: a
// client that skips prepare gets no edits from a place prepare would have
// turned down, in this file or in any other.
func TestRename_RefusesWherePrepareRenameRefuses(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	helpers := ":PROCEDURE Total;\n:PARAMETERS nA;\n/* Total adds up;\n:RETURN nA + Len(\"Total\");\n:ENDPROC;\n:PROCEDURE Twice;\n:RETURN DoProc(\"Total\", {2});\n:ENDPROC;\n"
	caller := ":PROCEDURE Run;\n:RETURN ExecFunction(\"Orders.Helpers.Total\", {1});\n:ENDPROC;\n"
	helpersURI := writeAndIndex(t, wi, dir, "Server Scripts/Orders/Helpers.srvscr", helpers)
	callerURI := writeAndIndex(t, wi, dir, "Server Scripts/Orders/Caller.srvscr", caller)
	openDocument(s, helpersURI, helpers)
	openDocument(s, callerURI, caller)

	for _, c := range []struct{ what, uri, text, on string }{
		{"a comment", helpersURI, helpers, "Total adds"},
		{"a string", helpersURI, helpers, "Total\");"},
		{"a 1-part DoProc target", helpersURI, helpers, "Total\", {2}"},
		{"the folder of a dotted target", callerURI, caller, "Orders.Helpers"},
		{"the script of a dotted target", callerURI, caller, "Helpers.Total"},
		{"a keyword", helpersURI, helpers, "PROCEDURE Total"},
		{"a built-in function", helpersURI, helpers, "Len("},
	} {
		pos := placeOf(c.uri, c.text, strings.Index(c.text, c.on)+1)
		if prepared, _ := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: pos}); prepared != nil {
			t.Fatalf("%s: prepare rename answers %+v; the case tests nothing", c.what, prepared)
		}
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: pos, NewName: "Sum"})
		if edit != nil || err != nil {
			t.Errorf("rename from %s: want no edits and no error, got %+v, err %v", c.what, edit, err)
		}
	}

	// Where prepare answers, rename still edits both files.
	for _, c := range []struct{ what, uri, text, on string }{
		{"the header", helpersURI, helpers, "Total;"},
		{"the last part of a dotted target", callerURI, caller, "Total\", {1}"},
	} {
		pos := placeOf(c.uri, c.text, strings.Index(c.text, c.on)+1)
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: pos, NewName: "Sum"})
		if err != nil || edit == nil || len(edit.Changes[helpersURI]) != 2 || len(edit.Changes[callerURI]) != 1 {
			t.Errorf("rename from %s: want the header, the DoProc target and the caller, got %+v, err %v", c.what, edit, err)
		}
	}
}
