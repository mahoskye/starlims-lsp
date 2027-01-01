package providers

import (
	"strings"
	"testing"

	"starlims-lsp/internal/lexer"
)

// definitionAt returns the `line:column` (0-based) a definition request at
// the cursor mark answers, and the text it covers; "" when there is none.
func definitionAt(t *testing.T, marked string) (Position, string) {
	t.Helper()
	text, line, column := cursorText(t, marked)
	procs, vars := parsedSymbols(text)
	locs := FindDefinitionCrossFile(text, lexer.NewLexer(text).Tokenize(), line, column, "file:///t.ssl", procs, vars, nil)
	if len(locs) == 0 {
		return Position{}, ""
	}
	r := locs[0].Range
	covered := []rune(strings.Split(text, "\n")[r.Start.Line])
	return r.Start, string(covered[r.Start.Character:min(r.End.Character, len(covered))])
}

// [spec feature.definition/A23]
func TestFindDefinition_InsideCodeBlock(t *testing.T) {
	cases := []struct {
		name, marked string
		at           Position
		covers       string
	}{
		{"block parameter", "/* x;\n:DECLARE nV, fnA;\nfnA := {|nV| n|@V * 2};\n", Position{2, 9}, "nV"},
		{"its own declaration", ":DECLARE nV, fnA;\nfnA := {|n|@V| nV * 2};\n", Position{1, 9}, "nV"},
		{"parameter of the outer block", ":DECLARE fnA;\nfnA := {|aX| AEval(aX, {|y| y + a|@X})};\n", Position{1, 9}, "aX"},
		{"parameter on an earlier line", ":DECLARE fnA;\nfnA := {|nX|\n\tn|@X};\n", Position{1, 9}, "nX"},
		{"variable outside the block", ":DECLARE fnA, nRate;\nfnA := {|x| x * nR|@ate};\n", Position{0, 14}, "nRate"},
		{"parameter of another block", ":DECLARE fnA, nX;\nfnA := {|y| Eval({|nX| nX}, n|@X)};\n", Position{0, 14}, "nX"},
		{"dispatch target", ":PROCEDURE Calc;\n:ENDPROC;\nfnA := {|x| DoProc(\"Ca|@lc\", {x})};\n", Position{0, 11}, "Calc"},
		{"property", ":DECLARE oA, fnA;\noA := CreateUdObject({{\"Id\", 1}});\nfnA := {|x| x + oA:I|@d};\n", Position{1, 24}, "Id"},
		{"property of a parameter", ":DECLARE oA, fnA;\noA := CreateUdObject({{\"Id\", 1}});\nfnA := {|oA| oA:I|@d};\n", Position{}, ""},
		{"member spelled like a parameter", ":DECLARE fnA;\nfnA := {|o, nX| o:n|@X};\n", Position{}, ""},
		{"string", ":DECLARE nV, fnA;\nfnA := {|x| Len(\"n|@V\")};\n", Position{}, ""},
		{"built-in function", ":DECLARE Len, fnA;\nfnA := {|x| All|@Trim(x)};\n", Position{}, ""},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			if at, covers := definitionAt(t, tc.marked); at != tc.at || covers != tc.covers {
				t.Errorf("got %v %q, want %v %q", at, covers, tc.at, tc.covers)
			}
		})
	}
}

// [spec feature.rename/A33]
func TestRename_FromInsideACodeBlock(t *testing.T) {
	cases := []struct{ name, marked, newName, want string }{
		{"outer variable", ":DECLARE nV, fnA;\nfnA := {|x| x * n|@V};\n", "zNew", ":DECLARE zNew, fnA;\nfnA := {|x| x * zNew};\n"},
		{"block parameter", ":DECLARE nV, fnA;\nfnA := {|nV| n|@V * 2};\nnV := 1;\n", "zNew", ":DECLARE nV, fnA;\nfnA := {|zNew| zNew * 2};\nnV := 1;\n"},
		{"block parameter, its declaration", ":DECLARE fnA;\nfnA := {|n|@V| nV * 2};\n", "zNew", ":DECLARE fnA;\nfnA := {|zNew| zNew * 2};\n"},
		{"to a name the block uses", ":DECLARE nA, fnA;\nfnA := {|x|@| x * nA};\n", "nA", ""},
		{"to another parameter", ":DECLARE fnA;\nfnA := {|x|@, y| x * y};\n", "Y", ""},
		{"to a parameter that would capture it", ":DECLARE fnA;\nfnA := {|x|@| Eval({|z| z * x}, 1)};\n", "z", ""},
		{"to a parameter of another block", ":DECLARE fnA;\nfnA := {|x|@| x};\nfnA := {|w| w};\n", "w", ":DECLARE fnA;\nfnA := {|w| w};\nfnA := {|w| w};\n"},
		{"member", ":DECLARE nV, fnA;\nfnA := {|o| o:n|@V};\n", "zNew", ""},
		{"string", ":DECLARE nV, fnA;\nfnA := {|o| Len(\"n|@V\")};\n", "zNew", ""},
		{"comment", ":DECLARE nV, fnA;\nfnA := {|o| /* n|@V; o};\n", "zNew", ""},
		{"letters of a literal", ":DECLARE t, fnA;\nfnA := {|o| o == .T|@.};\n", "zNew", ""},
		{"built-in function", ":DECLARE fnA;\nfnA := {|o| Le|@n(o)};\n", "zNew", ""},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			if got := renamed(t, tc.marked, tc.newName); got != tc.want {
				t.Errorf("got\n%s\nwant\n%s", got, tc.want)
			}
			text, line, column := cursorText(t, tc.marked)
			procs, vars := parsedSymbols(text)
			prepared := PrepareRename(text, line, column, "file:///t.ssl", procs, vars)
			// A name that is taken is refused once it is entered.
			if renameable := tc.want != "" || tc.newName != "zNew"; (prepared != nil) != renameable {
				t.Errorf("prepare-rename = %+v, want renameable %v", prepared, renameable)
			}
		})
	}
}

// [spec feature.document_highlight/A8]
func TestDocumentHighlight_FromInsideACodeBlock(t *testing.T) {
	const w, r = DocumentHighlightWrite, DocumentHighlightRead
	cases := []struct {
		name, marked string
		kinds        []DocumentHighlightKind
	}{
		{"block parameter", ":DECLARE nV, fnA;\nfnA := {|nV| n|@V * nV};\nnV := 1;\n", []DocumentHighlightKind{w, r, r}},
		{"outer variable", ":DECLARE nV, fnA;\nfnA := {|x| x * n|@V};\nnV := 1;\n", []DocumentHighlightKind{w, r, w}},
		{"assignment in a nested block", ":DECLARE nV, fnA;\nfnA := {|x| Eval({|y| n|@V := y}, x)};\n", []DocumentHighlightKind{w, w}},
		{"dispatch target", ":PROCEDURE Calc;\n:ENDPROC;\nfnA := {|x| DoProc(\"Ca|@lc\", {x})};\n", []DocumentHighlightKind{w, r}},
		{"member", ":DECLARE nV, fnA;\nfnA := {|o| o:n|@V};\n", nil},
		{"string", ":DECLARE nV, fnA;\nfnA := {|o| Len(\"n|@V\")};\n", nil},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			text, line, column := cursorText(t, tc.marked)
			procs, vars := parsedSymbols(text)
			got := GetDocumentHighlights(text, line, column, "file:///t.ssl", nil, procs, vars)
			if len(got) != len(tc.kinds) {
				t.Fatalf("got %+v, want kinds %v", got, tc.kinds)
			}
			for i := range got {
				if got[i].Kind != tc.kinds[i] {
					t.Errorf("highlight %d: got %+v, want kind %v", i, got[i], tc.kinds[i])
				}
			}
		})
	}
}

// [spec feature.references/A26]
func TestReferences_BlockParameterWithoutDeclaration(t *testing.T) {
	text, line, column := cursorText(t, ":DECLARE nV, fnA;\nfnA := {|nV| n|@V * nV};\n")
	procs, vars := parsedSymbols(text)
	locs := FindReferencesWithScope(text, line, column, "file:///t.ssl", false, procs, vars)
	if len(locs) != 2 || locs[0].Range.Start != (Position{1, 13}) || locs[1].Range.Start != (Position{1, 18}) {
		t.Errorf("expected the two uses without the parameter list, got %+v", locs)
	}
}

// [spec feature.references/A27]
func TestExtractCallSites_InsideCodeBlocks(t *testing.T) {
	text := "fnA := {|x| ExecFunction(\"Cat.Script.Go\", {x}) +\n\tEval({|y| RunDS(\"Cat.Rows\")}, x)};\nfnB := {|x| \"DoProc('Gone')\"};\n"
	sites := ExtractCallSites(lexer.NewLexer(text).Tokenize())
	if len(sites) != 2 ||
		sites[0].Raw != "Cat.Script.Go" || sites[0].Range.Start != (Position{0, 26}) ||
		sites[1].Raw != "Cat.Rows" || sites[1].Kind != CallDataSource || sites[1].Range.Start != (Position{1, 18}) {
		t.Errorf("unexpected sites %+v", sites)
	}
}

// [spec feature.inlay_hints/A14]
func TestInlayHints_InsideCodeBlocks(t *testing.T) {
	procedure := ":PROCEDURE P;\n:PARAMETERS nA, nB;\n:ENDPROC;\n"
	for code, want := range map[string]string{
		`{|x| Left(x, 2)};`:                "sSource@x nLength@2",
		"{|x|\n\tLeft(x, 2)};":             "sSource@x nLength@2",
		`{|x| Eval({|y| Left(y, 3)}, x)};`: "fnCode@{|y| vArg1@x sSource@y nLength@3",
		`{|x| DoProc("P", {x, 1})};`:       `sProcedureName@"P" aArguments@{x nA@x nB@1`,
		`{|x| x:Left(x, 2)};`:              "",
		`{|x| "Left(x, 2)"};`:              "",
		`AEval(a, {|x| Left(x, 2)});`:      "aTarget@a fnBlock@{|x| sSource@x nLength@2",
	} {
		if got := labelled(t, procedure+code); got != want {
			t.Errorf("%s\n got %s\nwant %s", code, got, want)
		}
	}

	text := "fnA := {|x| Left(x, 1) +\n\tLeft(x, 2) +\n\tLeft(x, 3)};\n"
	hints := GetInlayHints(lexer.NewLexer(text).Tokenize(), HintTargets{}, 2, 2, DefaultInlayHintOptions())
	if len(hints) != 2 || hints[0].Line != 2 || hints[1].Line != 2 {
		t.Errorf("expected only the requested line's hints, got %+v", hints)
	}
}

// [spec diag.unused_variable]
func TestUnusedVariable_CodeBlocks(t *testing.T) {
	text := ":PROCEDURE P;\n:DECLARE fnA, nRead, nNested, sMarker, nHidden, nText;\n" +
		"fnA := {|x, nHidden| x + nRead + nHidden + Eval({|y| y + nNested}, 1) +\n" +
		"\tLen(SQLExecute(\"select a from t where b = ?sMarker?\")) + Len(\"nText\")};\n:RETURN fnA;\n:ENDPROC;\n"
	var names []string
	for _, d := range checkUnusedVariablesFor(text) {
		names = append(names, strings.Split(d.Message, "'")[1])
	}
	if got := strings.Join(names, " "); got != "nHidden nText" {
		t.Errorf("reported %q, want the hidden and the quoted name only", got)
	}
}

func checkUnusedVariablesFor(text string) []Diagnostic {
	var out []Diagnostic
	for _, d := range GetDiagnostics(text, DiagnosticOptions{CheckUnusedVars: true}) {
		if d.Code == CodeUnusedVariable {
			out = append(out, d)
		}
	}
	return out
}
