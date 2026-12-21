package providers

import (
	"strings"
	"testing"
)

// endOf returns the provider position just after the first occurrence of
// marker in text.
func endOf(t *testing.T, text, marker string) Position {
	t.Helper()
	i := strings.Index(text, marker)
	if i < 0 {
		t.Fatalf("%q is not in the text", marker)
	}
	before := text[:i+len(marker)]
	line := strings.Count(before, "\n")
	return Position{Line: line, Character: len([]rune(before[strings.LastIndexByte(before, '\n')+1:]))}
}

func symbolNamed(symbols []DocumentSymbol, name string) *DocumentSymbol {
	for i := range symbols {
		if symbols[i].Name == name {
			return &symbols[i]
		}
		if found := symbolNamed(symbols[i].Children, name); found != nil {
			return found
		}
	}
	return nil
}

// [spec feature.document_symbols/A11] A symbol's range takes in the
// statement that ends it: a procedure's runs through the `;` of its
// :ENDPROC, a region's through its closing marker. One that is not ended
// yet runs to the end of the text. Folding still counts lines.
func TestGetDocumentSymbols_RangeTakesInTheEndingStatement(t *testing.T) {
	for name, c := range map[string]struct {
		text string
		// ends maps a symbol to the text its range ends just after; ""
		// is the end of the text.
		ends map[string]string
	}{
		"two procedures": {
			":PROCEDURE First;\n:RETURN 1;\n:ENDPROC;\n\n:PROCEDURE Second;\n:RETURN 2;\n:ENDPROC; /* the second;\n",
			map[string]string{"First": ":RETURN 1;\n:ENDPROC;", "Second": ":RETURN 2;\n:ENDPROC;"},
		},
		"on one line": {
			":PROCEDURE First; :RETURN 1; :ENDPROC;\n:PROCEDURE Second; :ENDPROC; /* done;\n:PROCEDURE Third; :ENDPROC; :PROCEDURE Fourth; :ENDPROC;\n",
			map[string]string{"First": ":RETURN 1; :ENDPROC;", "Second": "Second; :ENDPROC;", "Third": "Third; :ENDPROC;", "Fourth": "Fourth; :ENDPROC;"},
		},
		"the name on the next line": {
			":PROCEDURE\nFirst;\n:RETURN 1;\n:ENDPROC;\n",
			map[string]string{"First": ":RETURN 1;\n:ENDPROC;"},
		},
		"indented": {
			"\t:PROCEDURE First;\n\t\t:RETURN 1;\n\t:ENDPROC;\n",
			map[string]string{"First": "\t:ENDPROC;"},
		},
		"a class file's methods": {
			":CLASS Counter;\n:DECLARE nCount;\n:PROCEDURE Bump;\nMe:nCount += 1;\n:ENDPROC;\n:PROCEDURE Current;\n:RETURN Me:nCount;\n:ENDPROC;\n",
			map[string]string{"Bump": "+= 1;\n:ENDPROC;", "Current": "Me:nCount;\n:ENDPROC;"},
		},
		"a region": {
			"/* region Helpers;\n:PROCEDURE First;\n:RETURN 1;\n:ENDPROC;\n/* endregion;\n:PROCEDURE Second;\n:ENDPROC;\n",
			map[string]string{"Helpers": "/* endregion;", "First": ":RETURN 1;\n:ENDPROC;", "Second": "Second;\n:ENDPROC;"},
		},
		"a procedure with no :ENDPROC yet": {
			":PROCEDURE First;\n:RETURN 1;\n:ENDPROC;\n\n:PROCEDURE Second;\n:DECLARE nA;\nnA := 1;\n",
			map[string]string{"First": ":RETURN 1;\n:ENDPROC;", "Second": ""},
		},
		"an :ENDPROC with no ; yet": {
			":PROCEDURE First;\n:RETURN 1;\n:ENDPROC",
			map[string]string{"First": ":ENDPROC"},
		},
		"a region not closed yet": {
			"/* region Helpers;\n:PROCEDURE First;\n:RETURN 1;\n:ENDPROC;\n",
			map[string]string{"Helpers": "", "First": ":ENDPROC;"},
		},
		"longer characters before the end": {
			":PROCEDURE First;\n:RETURN \"😀\"; :ENDPROC;\n/* region Größe;\n/* 😀; /* endregion;\n",
			map[string]string{"First": ":ENDPROC;", "Größe": "/* endregion;"},
		},
	} {
		for _, eol := range []string{"\n", "\r\n"} {
			text := strings.ReplaceAll(c.text, "\n", eol)
			symbols := GetDocumentSymbols(text)
			for symbol, marker := range c.ends {
				sym := symbolNamed(symbols, symbol)
				if sym == nil {
					t.Errorf("%s: no symbol %s in %+v", name, symbol, symbols)
					continue
				}
				marker = strings.ReplaceAll(marker, "\n", eol)
				want := endOf(t, text, marker)
				if marker == "" {
					want = endOf(t, text, text)
				}
				if sym.Range.End != want {
					t.Errorf("%s (%q line ends): the range of %s ends at %+v, want %+v, just after %q", name, eol, symbol, sym.Range.End, want, marker)
				}
			}

			// A region still holds the procedures between its markers, and
			// folding still ends on the line of the ending statement.
			if region := symbolNamed(symbols, "Helpers"); region != nil {
				if len(region.Children) != 1 || region.Children[0].Name != "First" {
					t.Errorf("%s: region Helpers holds %+v, want First alone", name, region.Children)
				}
			}
			for _, fold := range GetFoldingRanges(text) {
				if fold.Kind == "comment" {
					continue
				}
				found := false
				for symbol := range c.ends {
					sym := symbolNamed(symbols, symbol)
					found = found || sym != nil && sym.Range.Start.Line == fold.StartLine
				}
				if !found {
					t.Errorf("%s: a fold from line %d to %d starts at no symbol", name, fold.StartLine, fold.EndLine)
				}
			}
		}
	}

	// The lines folding answers are the ones it answered before.
	folds := GetFoldingRanges(":PROCEDURE First;\n:RETURN 1;\n:ENDPROC;\n\n/* region Helpers;\n:PROCEDURE Second;\n:ENDPROC;\n/* endregion;\n")
	want := []FoldingRange{{StartLine: 0, EndLine: 2, Kind: "region"}, {StartLine: 5, EndLine: 6, Kind: "region"}, {StartLine: 4, EndLine: 7, Kind: "region"}}
	if len(folds) != len(want) {
		t.Fatalf("folding: got %+v, want %+v", folds, want)
	}
	for i := range want {
		if folds[i] != want[i] {
			t.Errorf("folding range %d: got %+v, want %+v", i, folds[i], want[i])
		}
	}
}

// [spec feature.document_symbols] — a dotted procedure name is written
// whole (`:PROCEDURE A.B`, which the SSL runner compiles): the outline
// selects it all and the syntax tree names it so.
func TestDocumentSymbols_ADottedProcedureName(t *testing.T) {
	for _, c := range []struct {
		src, name string
		at        int
	}{{":PROCEDURE A.B;\n:ENDPROC;\n", "A.B", 11}, {"  :PROCEDURE A.B.C;\n:ENDPROC;\n", "A.B.C", 13}, {":PROCEDURE Ab;\n:ENDPROC;\n", "Ab", 11}} {
		symbols := GetDocumentSymbols(c.src)
		want := Range{Start: Position{0, c.at}, End: Position{0, c.at + len(c.name)}}
		if len(symbols) != 1 || symbols[0].Name != c.name || symbols[0].SelectionRange != want {
			t.Errorf("%q: outline %+v, want %s at %+v", c.src, symbols, c.name, want)
		}
		tree := syntaxTree(c.src)
		if len(tree) == 0 || tree[0].Name != c.name || tree[0].NameRange == nil || *tree[0].NameRange != want {
			t.Errorf("%q: tree names %+v", c.src, tree[0])
		}
	}
}
