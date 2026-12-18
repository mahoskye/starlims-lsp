package server

import (
	"strings"
	"testing"
	"unicode/utf16"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// [spec feature.rename/A35] [spec feature.references/A28]
// [spec feature.document_highlight/A9] In a SQL data
// source a parameter is its declaration in :PARAMETERS and every `@name`
// in the SQL. Rename changes all of them or nothing, whatever comments the
// header or the SQL holds, and leaves a column of the same name, the text
// of a string and a `?name?` alone.
func TestDataSourceParameter_RenamedWithItsPlaceholders(t *testing.T) {
	const params = `:PARAMETERS sDay := "", nLab := 1;`
	const sql = "SELECT A FROM T WHERE D = @sDay AND L = @nLab"
	shapes := map[string]string{
		"no comment":                          params + "\n" + sql + "\n",
		"a banner above":                      "/* Orders by day */\n" + params + "\n" + sql + "\n",
		"a comment before the parameters":     "/* note */ " + params + "\n" + sql + "\n",
		"a comment after the parameters":      params + " /* note */\n" + sql + "\n",
		"a comment in the list":               `:PARAMETERS sDay := "", /* the lab */ nLab := 1;` + "\n" + sql + "\n",
		"a comment between the statements":    ":DSN := LIMS;\n/* note */\n" + params + "\n" + sql + "\n",
		"a comment over lines":                ":DSN := LIMS;\n/* one\n   two */\n" + params + "\n" + sql + "\n",
		"a comment in the SQL":                params + "\nSELECT A FROM T /* the day */ WHERE D = @sDay AND L = @nLab\n",
		"a line comment in the SQL":           params + "\nSELECT A FROM T -- don't ask\nWHERE D = @sDay AND L = @nLab\n",
		"a column of the same name":           params + "\nSELECT nLab, sDay FROM T WHERE D = @sDay AND L = @nLab\n",
		"the name in a SQL string":            params + "\nSELECT A FROM T WHERE N = '@nLab' AND D = @sDay AND L = @nLab\n",
		"the name in a commented placeholder": params + "\nSELECT A FROM T /* @nLab */ WHERE D = @sDay AND L = @nLab\n",
		"a ?name? beside it":                  params + "\nSELECT A FROM T WHERE M = ?nLab? AND D = @sDay AND L = @nLab\n",
		"used twice":                          params + "\nSELECT A FROM T WHERE D = @sDay AND L = @nLab OR K = @nLab\n",
		"longer characters before it":         params + "\nSELECT A FROM T WHERE N = 'Größe 😀 日本' AND D = @sDay AND L = @nLab\n",
		"longer characters in a comment":      "/* Größe 😀 日本 */ " + params + "\n" + sql + "\n",
		"directives naming the same words":    ":INVARIANTDATECOLUMNS := nLab, sDay;\n:TABLENAME := nLab;\n" + params + "\n" + sql + "\n",
		"another case in the SQL":             params + "\nSELECT A FROM T WHERE D = @SDAY AND L = @NLAB\n",
	}
	for name, lf := range shapes {
		for _, eol := range []string{"\n", "\r\n"} {
			text := strings.ReplaceAll(lf, "\n", eol)
			// What a whole rename leaves: the declaration and each
			// placeholder outside a string and a comment.
			want := text
			for _, pair := range [][2]string{
				{"nLab := 1", "nNew := 1"}, {"L = @nLab", "L = @nNew"}, {"K = @nLab", "K = @nNew"}, {"L = @NLAB", "L = @nNew"},
			} {
				want = strings.ReplaceAll(want, pair[0], pair[1])
			}
			label := name
			if eol != "\n" {
				label += " (CR LF)"
			}
			// From the declaration and from the last placeholder.
			decl := strings.Index(text, "nLab := 1")
			use := strings.LastIndex(strings.ToLower(text), "@nlab") + 1
			for at, offset := range map[string]int{"the declaration": decl, "a placeholder": use} {
				const uri = "file:///ws/DataSources/Lab/Orders.ds"
				s := NewSSLServer()
				openDocument(s, uri, text)
				pos := positionAt(text, offset+1)

				edit, err := s.handleRename(nopContext, &protocol.RenameParams{
					TextDocumentPositionParams: protocol.TextDocumentPositionParams{
						TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: pos},
					NewName: "nNew",
				})
				if err != nil || edit == nil {
					t.Errorf("%s, rename on %s: want the edits, got %+v, err %v", label, at, edit, err)
					continue
				}
				if got := applyProtocolEdits(text, edit.Changes[uri]); got != want {
					t.Errorf("%s, rename on %s:\n got %q\nwant %q", label, at, got, want)
				}

				refs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{
					TextDocumentPositionParams: protocol.TextDocumentPositionParams{
						TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: pos},
					Context: protocol.ReferenceContext{IncludeDeclaration: true},
				})
				if wantRefs := strings.Count(want, "nNew"); len(refs) != wantRefs {
					t.Errorf("%s, references on %s: want %d, got %d: %+v", label, at, wantRefs, len(refs), refs)
				}

				def, _ := s.handleDefinition(nopContext, &protocol.DefinitionParams{
					TextDocumentPositionParams: protocol.TextDocumentPositionParams{
						TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: pos},
				})
				loc, _ := def.(protocol.Location)
				if loc.URI != uri || loc.Range.Start != positionAt(text, decl) {
					t.Errorf("%s, definition on %s: want the declaration at %+v, got %+v", label, at, positionAt(text, decl), def)
				}

				// Highlight marks what references list.
				marks, _ := s.handleDocumentHighlight(nopContext, &protocol.DocumentHighlightParams{
					TextDocumentPositionParams: protocol.TextDocumentPositionParams{
						TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: pos},
				})
				marked := map[protocol.Range]bool{}
				for _, m := range marks {
					marked[m.Range] = true
				}
				for _, r := range refs {
					if !marked[r.Range] || len(marks) != len(refs) {
						t.Errorf("%s, highlight on %s: want the %d references %+v, got %+v", label, at, len(refs), refs, marks)
						break
					}
				}

				hover, _ := s.handleHover(nopContext, &protocol.HoverParams{
					TextDocumentPositionParams: protocol.TextDocumentPositionParams{
						TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: pos},
				})
				if hover == nil {
					t.Errorf("%s, hover on %s: want the parameter, got nothing", label, at)
				}
			}
		}
	}
}

// What is not a parameter in a SQL data source is not renamed: a column, a
// word of the SQL, the name inside a string.
// [spec feature.rename/A35]
func TestDataSourceBody_SQLWordsAreNotSymbols(t *testing.T) {
	text := ":DSN := LIMS;\n:TABLENAME := nLab;\n:PARAMETERS sDay := \"\", nLab := 1;\nSELECT nLab, Total FROM T WHERE N = '@nLab' AND D = @sDay AND L = @nLab\n"
	const uri = "file:///ws/DataSources/Lab/Orders.ds"
	// The value of a builder directive is a word of the header, not a
	// symbol: `:TABLENAME := nLab;` names a table.
	for _, word := range []string{"nLab, Total", "Total", "@nLab' AND", "SELECT", "LIMS", "nLab;\n:PARAMETERS"} {
		s := NewSSLServer()
		openDocument(s, uri, text)
		pos := positionAt(text, strings.Index(text, word)+1)
		at := protocol.TextDocumentPositionParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: pos}
		if edit, _ := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: at, NewName: "zNew"}); edit != nil {
			t.Errorf("rename on %q in the SQL: want none, got %+v", word, edit.Changes)
		}
		if got, _ := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: at}); got != nil {
			t.Errorf("prepare rename on %q in the SQL: want none, got %+v", word, got)
		}
		refs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{TextDocumentPositionParams: at,
			Context: protocol.ReferenceContext{IncludeDeclaration: true}})
		if len(refs) != 0 {
			t.Errorf("references on %q in the SQL: want none, got %+v", word, refs)
		}
	}
}

// [spec feature.rename/A36] A new name that is already a parameter or an
// `@name` of the SQL is refused, with the reason, wherever the cursor is
// and wherever the other name stands: the two would become one.
func TestDataSourceParameter_RenameToANameInUseIsRefused(t *testing.T) {
	const uri = "file:///ws/DataSources/Lab/Orders.ds"
	for name, c := range map[string]struct{ text, on, to string }{
		"an undeclared @name after it":   {":PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab AND Z = @zzz\n", "sDay", "zzz"},
		"the same, the second one":       {":PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab AND Z = @zzz\n", "nLab", "ZZZ"},
		"an undeclared @name before it":  {":PARAMETERS sDay := \"\";\nSELECT @zzz FROM T WHERE D = @sDay\n", "sDay", "zzz"},
		"a variable of the SQL":          {":PARAMETERS sDay := \"\";\nSELECT A FROM T WHERE D = @sDay\nDECLARE @x INT\nSET @x = 1\nSELECT @x\n", "sDay", "x"},
		"another parameter":              {":PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n", "sDay", "NLAB"},
		"a parameter the SQL never uses": {":PARAMETERS sDay := \"\", nLab := 1;\nSELECT A FROM T WHERE D = @sDay\n", "sDay", "nLab"},
	} {
		for at, offset := range map[string]int{
			"the declaration": strings.Index(c.text, c.on),
			"a placeholder":   strings.Index(c.text, "@"+c.on) + 1,
		} {
			s := NewSSLServer()
			openDocument(s, uri, c.text)
			edit, err := s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: positionAt(c.text, offset+1)},
				NewName: c.to,
			})
			if edit != nil || err == nil || !strings.Contains(err.Error(), c.to) {
				t.Errorf("%s, %s to %s on %s: want an error naming it, got edit %+v, err %v", name, c.on, c.to, at, edit, err)
			}
		}
	}

	// The subject's own name in other letters is not taken, and neither
	// is a column's name: neither would make two symbols one.
	text := ":PARAMETERS sDay := \"\", nLab := 1;\nSELECT Total FROM T WHERE D = @sDay AND L = @nlab\n"
	for _, to := range []string{"NLAB", "Total"} {
		s := NewSSLServer()
		openDocument(s, uri, text)
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: positionAt(text, strings.Index(text, "nLab")+1)},
			NewName: to,
		})
		want := strings.NewReplacer("nLab := 1", to+" := 1", "@nlab", "@"+to).Replace(text)
		if err != nil || edit == nil || applyProtocolEdits(text, edit.Changes[uri]) != want {
			t.Errorf("nLab to %s: want %q, got %+v, err %v", to, want, edit, err)
		}
	}
}

// positionAt is the LSP position of a byte offset in text. A line ends
// with LF, with CR LF, or with CR alone.
func positionAt(text string, offset int) protocol.Position {
	before := strings.ReplaceAll(strings.ReplaceAll(text[:offset], "\r\n", "\n"), "\r", "\n")
	line := strings.Count(before, "\n")
	col := before[strings.LastIndex(before, "\n")+1:]
	return protocol.Position{Line: uint32(line), Character: uint32(len(utf16.Encode([]rune(col))))}
}
