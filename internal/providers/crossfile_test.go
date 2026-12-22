package providers

import (
	"strings"
	"testing"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// fakeResolver implements WorkspaceResolver for provider-level tests.
type fakeResolver struct {
	dispatch   map[string][]ResolvedTarget
	include    map[string][]ResolvedTarget
	dataSource map[string][]ResolvedTarget
}

// startOfLine is the start of the 0-based line, where a script's entry is.
func startOfLine(line int) Range {
	return Range{Start: Position{Line: line}, End: Position{Line: line}}
}

func (f fakeResolver) ResolveDispatch(target string) []ResolvedTarget {
	return f.dispatch[strings.ToLower(target)]
}
func (f fakeResolver) ResolveInclude(target string) []ResolvedTarget {
	return f.include[strings.ToLower(target)]
}
func (f fakeResolver) ResolveDataSource(target string) []ResolvedTarget {
	return f.dataSource[strings.ToLower(target)]
}

func TestDispatchTargetAt(t *testing.T) {
	text := `result := ExecFunction("Cat.Script.Proc", {1});`
	// Cursor inside the target string (column of "Cat...").
	dt := DispatchTargetAt(lexer.NewLexer(text).Tokenize(), 1, 26)
	if dt == nil {
		t.Fatal("expected dispatch target")
	}
	if dt.Raw != "Cat.Script.Proc" || len(dt.Parts) != 3 || dt.IsDoProc {
		t.Errorf("unexpected target: %+v", dt)
	}

	// Cursor outside the string: nil.
	if dt := DispatchTargetAt(lexer.NewLexer(text).Tokenize(), 1, 3); dt != nil {
		t.Errorf("expected nil outside the string, got %+v", dt)
	}
}

func TestIncludeTargetAt(t *testing.T) {
	cases := []struct {
		name   string
		text   string
		column int
		want   string
	}{
		{"bare", ":INCLUDE SharedLib;", 12, "SharedLib"},
		{"dotted", ":INCLUDE File_Helpers.FileWork;", 15, "File_Helpers.FileWork"},
		{"deep dotted", ":INCLUDE A.B.C.D;", 12, "A.B.C.D"},
		{"quoted", `:INCLUDE "MyLibrary";`, 14, "MyLibrary"},
		{"cursor on keyword", ":INCLUDE SharedLib;", 3, "SharedLib"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			tokens := lexer.NewLexer(tc.text).Tokenize()
			it := IncludeTargetAt(tokens, 1, tc.column)
			if it == nil {
				t.Fatalf("expected include target for %q", tc.text)
			}
			if it.Raw != tc.want {
				t.Errorf("Raw = %q, want %q", it.Raw, tc.want)
			}
		})
	}

	// Cursor on an unrelated line: nil.
	tokens := lexer.NewLexer(":INCLUDE SharedLib;\nnCount := 1;").Tokenize()
	if it := IncludeTargetAt(tokens, 2, 3); it != nil {
		t.Errorf("expected nil off the include line, got %+v", it)
	}
}

// [spec feature.definition/A8]
func TestFindDefinitionCrossFile_ThreePartDispatch(t *testing.T) {
	text := `result := ExecFunction("Cat.Script.Proc", {});`
	tokens := lexer.NewLexer(text).Tokenize()
	resolver := fakeResolver{dispatch: map[string][]ResolvedTarget{
		"cat.script.proc": {{URI: "file:///other.ssl", Range: startOfLine(7), Kind: ResolvedProcedure}},
	}}

	locs := FindDefinitionCrossFile(text, tokens, 1, 26, "file:///self.ssl", nil, nil, resolver)
	if len(locs) != 1 || locs[0].URI != "file:///other.ssl" || locs[0].Range.Start.Line != 7 {
		t.Errorf("expected cross-file procedure location, got %+v", locs)
	}
}

// [spec feature.definition/A9]
func TestFindDefinitionCrossFile_TwoPartEntryPoint(t *testing.T) {
	text := `result := ExecFunction("Cat.Script", {});`
	tokens := lexer.NewLexer(text).Tokenize()
	resolver := fakeResolver{dispatch: map[string][]ResolvedTarget{
		"cat.script": {{URI: "file:///other.ssl", Range: startOfLine(1), Kind: ResolvedScriptEntry}},
	}}

	locs := FindDefinitionCrossFile(text, tokens, 1, 26, "file:///self.ssl", nil, nil, resolver)
	if len(locs) != 1 || locs[0].URI != "file:///other.ssl" || locs[0].Range.Start.Line != 1 {
		t.Errorf("expected entry-point location, got %+v", locs)
	}
}

// [spec feature.definition/A10]
func TestFindDefinitionCrossFile_IncludeTargets(t *testing.T) {
	resolver := fakeResolver{include: map[string][]ResolvedTarget{
		"sharedlib":     {{URI: "file:///lib.ssl", Range: startOfLine(0), Kind: ResolvedScriptEntry}},
		"cat.sharedlib": {{URI: "file:///lib.ssl", Range: startOfLine(0), Kind: ResolvedScriptEntry}},
	}}

	for _, text := range []string{
		`:INCLUDE SharedLib;`,
		`:INCLUDE Cat.SharedLib;`,
		`:INCLUDE "SharedLib";`,
	} {
		tokens := lexer.NewLexer(text).Tokenize()
		locs := FindDefinitionCrossFile(text, tokens, 1, 12, "file:///self.ssl", nil, nil, resolver)
		if len(locs) != 1 || locs[0].URI != "file:///lib.ssl" || locs[0].Range.Start.Line != 0 {
			t.Errorf("text %q: expected include location at line 0, got %+v", text, locs)
		}
	}
}

// [spec feature.definition/A11]
func TestFindDefinitionCrossFile_AmbiguousMultipleLocations(t *testing.T) {
	text := `result := DoProc("Helpers.CalculateTotal", {});`
	tokens := lexer.NewLexer(text).Tokenize()
	resolver := fakeResolver{dispatch: map[string][]ResolvedTarget{
		"helpers.calculatetotal": {
			{URI: "file:///anchored.srvscr", Range: startOfLine(4), Kind: ResolvedProcedure},
			{URI: "file:///flat.ssl", Range: startOfLine(4), Kind: ResolvedProcedure},
		},
	}}

	locs := FindDefinitionCrossFile(text, tokens, 1, 20, "file:///self.ssl", nil, nil, resolver)
	if len(locs) != 2 {
		t.Fatalf("expected both candidates, got %+v", locs)
	}
	if locs[0].URI != "file:///anchored.srvscr" {
		t.Errorf("expected anchored candidate first (resolver order preserved), got %+v", locs)
	}
}

// [spec feature.definition/A12]
func TestFindDefinitionCrossFile_CaseInsensitiveTarget(t *testing.T) {
	text := `result := ExecFunction("cat.script.proc", {});`
	tokens := lexer.NewLexer(text).Tokenize()
	// The fake resolver keys lowercase, mirroring the real index's
	// case-insensitive lookups.
	resolver := fakeResolver{dispatch: map[string][]ResolvedTarget{
		"cat.script.proc": {{URI: "file:///other.ssl", Range: startOfLine(7), Kind: ResolvedProcedure}},
	}}

	locs := FindDefinitionCrossFile(text, tokens, 1, 26, "file:///self.ssl", nil, nil, resolver)
	if len(locs) != 1 || locs[0].URI != "file:///other.ssl" {
		t.Errorf("expected case-insensitive resolution, got %+v", locs)
	}
}

// [spec feature.definition/A6] — dotted target resolving nowhere is null;
// 1-part unknown target is null and never consults the resolver.
func TestFindDefinitionCrossFile_TruthfulNull(t *testing.T) {
	resolver := fakeResolver{dispatch: map[string][]ResolvedTarget{
		// Deliberately non-empty for a 1-part name: must NOT be consulted.
		"someproc": {{URI: "file:///other.ssl", Range: startOfLine(1), Kind: ResolvedProcedure}},
	}}

	text := `result := DoProc("SomeProc", {});`
	tokens := lexer.NewLexer(text).Tokenize()
	if locs := FindDefinitionCrossFile(text, tokens, 1, 20, "file:///self.ssl", nil, nil, resolver); locs != nil {
		t.Errorf("1-part unknown target must be null, got %+v", locs)
	}

	text = `result := ExecFunction("No.Such.Target", {});`
	tokens = lexer.NewLexer(text).Tokenize()
	if locs := FindDefinitionCrossFile(text, tokens, 1, 26, "file:///self.ssl", nil, nil, resolver); locs != nil {
		t.Errorf("unresolvable dotted target must be null, got %+v", locs)
	}
}

// Nil resolver disables cross-file paths without breaking same-file flow.
func TestFindDefinitionCrossFile_NilResolver(t *testing.T) {
	text := `result := ExecFunction("Cat.Script.Proc", {});`
	tokens := lexer.NewLexer(text).Tokenize()
	if locs := FindDefinitionCrossFile(text, tokens, 1, 26, "file:///self.ssl", nil, nil, nil); locs != nil {
		t.Errorf("expected nil with nil resolver, got %+v", locs)
	}
}

func TestDataSourceTargetAt(t *testing.T) {
	text := `aRows := RunDS("QUERIES.ORDERS", {1});`
	dst := DataSourceTargetAt(lexer.NewLexer(text).Tokenize(), 1, 20)
	if dst == nil {
		t.Fatal("expected RunDS target")
	}
	if dst.Raw != "QUERIES.ORDERS" || len(dst.Parts) != 2 {
		t.Errorf("unexpected target: %+v", dst)
	}

	// Cursor outside the string: nil.
	if dst := DataSourceTargetAt(lexer.NewLexer(text).Tokenize(), 1, 3); dst != nil {
		t.Errorf("expected nil outside the string, got %+v", dst)
	}
}

// [spec feature.definition/A13]
func TestFindDefinitionCrossFile_RunDSTarget(t *testing.T) {
	resolver := fakeResolver{dataSource: map[string][]ResolvedTarget{
		"queries.orders": {{URI: "file:///Orders.ds", Range: startOfLine(1), Kind: ResolvedScriptEntry}},
		"inventory":      {{URI: "file:///Inventory.ds", Range: startOfLine(0), Kind: ResolvedScriptEntry}},
	}}

	text := `aRows := RunDS("QUERIES.ORDERS", {});`
	tokens := lexer.NewLexer(text).Tokenize()
	locs := FindDefinitionCrossFile(text, tokens, 1, 20, "file:///main.ssl", nil, nil, resolver)
	if len(locs) != 1 || locs[0].URI != "file:///Orders.ds" || locs[0].Range.Start.Line != 1 {
		t.Fatalf("expected Orders.ds line 1, got %+v", locs)
	}

	// 1-part RunDS targets resolve too (unlike dispatch targets).
	text = `aRows := RunDS("Inventory", {});`
	tokens = lexer.NewLexer(text).Tokenize()
	locs = FindDefinitionCrossFile(text, tokens, 1, 20, "file:///main.ssl", nil, nil, resolver)
	if len(locs) != 1 || locs[0].URI != "file:///Inventory.ds" {
		t.Fatalf("expected Inventory.ds, got %+v", locs)
	}

	// Unresolvable RunDS target: null, no fallthrough to word lookup.
	text = `aRows := RunDS("NO.SUCHDS", {});`
	tokens = lexer.NewLexer(text).Tokenize()
	if locs := FindDefinitionCrossFile(text, tokens, 1, 20, "file:///main.ssl", nil, nil, resolver); locs != nil {
		t.Fatalf("expected nil for unresolvable RunDS target, got %+v", locs)
	}
}

func TestExtractIncludeTargets(t *testing.T) {
	text := ":PARAMETERS sMode;\n:INCLUDE SharedLib;\n:INCLUDE Cat.Helpers;\n:INCLUDE \"Quoted.Lib\";\nnCount := 1;"
	tokens := lexer.NewLexer(text).Tokenize()
	got := ExtractIncludeTargets(tokens)
	want := []string{"SharedLib", "Cat.Helpers", "Quoted.Lib"}
	if len(got) != len(want) {
		t.Fatalf("ExtractIncludeTargets = %v, want %v", got, want)
	}
	for i := range want {
		if got[i] != want[i] {
			t.Errorf("target[%d] = %q, want %q", i, got[i], want[i])
		}
	}

	// No includes: nil.
	tokens = lexer.NewLexer("nCount := 1;").Tokenize()
	if got := ExtractIncludeTargets(tokens); got != nil {
		t.Errorf("expected nil for no includes, got %v", got)
	}
}

// [spec feature.definition/A14]
// [spec feature.definition/A15]
func TestFindDefinitionCrossFile_UDObjectMember(t *testing.T) {
	text := `:PROCEDURE Main;
:DECLARE oObj, Unknown;
oObj := CreateUDObject({{"Name", "x"}});
oObj:Total := 5;
nVal := oObj:Total;
sName := oObj:Name;
x := oObj:Unknown;
:ENDPROC;`
	tokens := lexer.NewLexer(text).Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	procedures := p.ExtractProcedures(ast)
	variables := p.ExtractVariables()

	// Augmented property: use on line 5 -> assignment on line 4 (0-based 3).
	locs := FindDefinitionCrossFile(text, tokens, 5, 15, "file:///self.ssl", procedures, variables, nil)
	if len(locs) != 1 || locs[0].Range.Start.Line != 3 || locs[0].Range.Start.Character != 5 {
		t.Errorf("expected Total definition at line 3 char 5, got %+v", locs)
	}

	// Initializer property: use on line 6 -> literal key on line 3 (0-based 2).
	locs = FindDefinitionCrossFile(text, tokens, 6, 16, "file:///self.ssl", procedures, variables, nil)
	if len(locs) != 1 || locs[0].Range.Start.Line != 2 {
		t.Errorf("expected Name definition at line 2, got %+v", locs)
	}

	// Shaped receiver + unknown member: null, even though a variable named
	// Unknown is declared in the file (no word fallback).
	if locs := FindDefinitionCrossFile(text, tokens, 7, 12, "file:///self.ssl", procedures, variables, nil); locs != nil {
		t.Errorf("expected null for unknown member on shaped receiver, got %+v", locs)
	}
}

// [spec feature.definition/A21] — a property declared by an initializer key
// ranges over the name inside the quotes. The range started at the opening
// quote, one character left of the name.
func TestFindDefinitionCrossFile_UDObjectInitializerKeyRange(t *testing.T) {
	for _, init := range []string{
		`{{"Name", 1}}`,
		`{{'Name', 1}}`,
		`{{[Name], 1}}`,
		`{{"Unit", "µg/L"}, {"Name", 1}}`,
	} {
		decl := "oObj := CreateUDObject(" + init + ");"
		text := ":PROCEDURE Main;\n:DECLARE oObj;\n" + decl + "\noObj:Name := 2;\n:ENDPROC;"
		tokens := lexer.NewLexer(text).Tokenize()
		p := parser.NewParser(tokens)
		ast := p.Parse()
		procedures := p.ExtractProcedures(ast)
		variables := p.ExtractVariables()

		locs := FindDefinitionCrossFile(text, tokens, 4, len("oObj:")+2, "file:///self.ssl", procedures, variables, nil)
		if len(locs) != 1 {
			t.Errorf("%s: expected one location, got %+v", init, locs)
			continue
		}
		key := strings.LastIndex(decl, "Name")
		want := Range{
			Start: Position{Line: 2, Character: utf8.RuneCountInString(decl[:key])},
			End:   Position{Line: 2, Character: utf8.RuneCountInString(decl[:key]) + len("Name")},
		}
		if locs[0].Range != want {
			t.Errorf("%s: range = %+v, want %+v (exactly the name inside the quotes)", init, locs[0].Range, want)
		}
	}
}

// [spec feature.definition/A17] — a 1-part dispatch target whose string sits
// on the line after `DoProc(` resolves same-file, landing on exactly the
// procedure name; a call-shaped comment navigates nowhere (issue #255).
func TestFindDefinitionCrossFile_MultiLineOnePartDispatch(t *testing.T) {
	text := ":PROCEDURE   Helper;\n:ENDPROC;\n:PROCEDURE Main;\nDoProc(\n  \"Helper\");\n/* see DoProc(\"Helper\") ;\n:ENDPROC;"
	tokens := lexer.NewLexer(text).Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	procedures := p.ExtractProcedures(ast)
	variables := p.ExtractVariables()

	locs := FindDefinitionCrossFile(text, tokens, 5, 5, "file:///self.ssl", procedures, variables, nil)
	if len(locs) != 1 {
		t.Fatalf("expected the same-file procedure, got %+v", locs)
	}
	r := locs[0].Range
	if r.Start.Line != 0 || r.Start.Character != 13 || r.End.Character != 13+len("Helper") {
		t.Errorf("expected the range to cover exactly the name (0:13-19), got %+v", r)
	}

	if locs := FindDefinitionCrossFile(text, tokens, 6, 17, "file:///self.ssl", procedures, variables, nil); locs != nil {
		t.Errorf("a DoProc-shaped comment must not navigate, got %+v", locs)
	}
}

// [spec feature.definition/A18] — a receiver holding a built-in class
// instance is never shaped: its member has no definition in this file, even
// after `oMail:Subject := ...`.
func TestFindDefinitionCrossFile_BuiltinInstanceReceiverNotShaped(t *testing.T) {
	text := `:PROCEDURE Main;
:DECLARE oMail, sSubject;
oMail := Email{};
oMail:Subject := "x";
sSubject := oMail:Subject;
:ENDPROC;`
	tokens := lexer.NewLexer(text).Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	procedures := p.ExtractProcedures(ast)
	variables := p.ExtractVariables()

	if locs := FindDefinitionCrossFile(text, tokens, 5, 20, "file:///self.ssl", procedures, variables, nil); locs != nil {
		t.Errorf("expected null for a built-in instance member, got %+v", locs)
	}
}

// --- ExtractCallSites (issue #125) ---

func extractSites(t *testing.T, src string) []CallSite {
	t.Helper()
	return ExtractCallSites(lexer.NewLexer(src).Tokenize())
}

func TestExtractCallSites_DispatchKindsAndRanges(t *testing.T) {
	src := `:INCLUDE SharedLib;
:PROCEDURE Run;
:RETURN ExecFunction("Cat.Script.Proc", {1});
result := DoProc('Other.Thing');
aData := RunDS("DS_CAT.Orders");
:ENDPROC;`
	sites := extractSites(t, src)
	if len(sites) != 4 {
		t.Fatalf("expected 4 sites, got %d: %+v", len(sites), sites)
	}

	if sites[0].Kind != CallInclude || sites[0].Raw != "SharedLib" {
		t.Errorf("site 0 (include): %+v", sites[0])
	}
	if sites[1].Kind != CallDispatch || sites[1].Raw != "Cat.Script.Proc" || sites[1].IsDoProc {
		t.Errorf("site 1: %+v", sites[1])
	}
	if sites[1].Range.Start.Line != 2 {
		t.Errorf("site 1 line = %d, want 2", sites[1].Range.Start.Line)
	}
	wantStart := len(`:RETURN ExecFunction("`)
	if sites[1].Range.Start.Character != wantStart {
		t.Errorf("site 1 start = %d, want %d (content, quotes excluded)", sites[1].Range.Start.Character, wantStart)
	}
	if got := sites[1].Range.End.Character - sites[1].Range.Start.Character; got != len("Cat.Script.Proc") {
		t.Errorf("site 1 span = %d, want %d", got, len("Cat.Script.Proc"))
	}

	if sites[2].Kind != CallDispatch || sites[2].Raw != "Other.Thing" || !sites[2].IsDoProc {
		t.Errorf("site 2 (single quotes): %+v", sites[2])
	}
	if sites[3].Kind != CallDataSource || sites[3].Raw != "DS_CAT.Orders" {
		t.Errorf("site 3 (RunDS): %+v", sites[3])
	}
}

func TestExtractCallSites_MultiLineCall(t *testing.T) {
	src := ":RETURN ExecFunction(\n    \"Cat.Script.Proc\",\n    {1});"
	sites := extractSites(t, src)
	if len(sites) != 1 || sites[0].Raw != "Cat.Script.Proc" {
		t.Fatalf("expected the multi-line call site, got %+v", sites)
	}
	if sites[0].Range.Start.Line != 1 {
		t.Errorf("site line = %d, want 1 (the string's line)", sites[0].Range.Start.Line)
	}
}

func TestExtractCallSites_CommentBetweenNameAndParen(t *testing.T) {
	src := `:RETURN DoProc /* choose the anchored target;("Real.Target");`
	sites := extractSites(t, src)
	if len(sites) != 1 || sites[0].Raw != "Real.Target" {
		t.Fatalf("expected the real target only, got %+v", sites)
	}
}

func TestExtractCallSites_NoFalsePositives(t *testing.T) {
	src := `/* DoProc("InComment.Not.A.Site") ;
sNote := "mentions ExecFunction('X.Y') in prose";
sName := "Cat.Script.Proc";
:RETURN DoProc(sName);`
	if sites := extractSites(t, src); len(sites) != 0 {
		t.Fatalf("expected no sites from comments/strings/variable args, got %+v", sites)
	}
}

// A first argument built by concatenation is no call the server can
// follow: the leading literal is a piece of the name, and a piece can be the
// whole name of another procedure (`"Add" + sSuffix` beside a procedure Add).
// [spec feature.cross_file_resolution/A30]
func TestExtractCallSites_ConcatenatedTarget(t *testing.T) {
	for _, src := range []string{
		`:RETURN DoProc("CAT." + sName);`,
		`:RETURN DoProc("Add" + sSuffix, {1});`,
		`:RETURN ExecFunction("Cat.Script" + ".Proc", {1});`,
		`:RETURN ExecFunction([Cat.Script.] + sName);`,
		`:RETURN RunDS("Cat." + sName);`,
		`:RETURN DoProc("Add" /* then;+ sSuffix);`,
		`:RETURN DoProc("Add":Trim());`,
		`aRows := AEval(aIn, {|x| DoProc("Add" + x)});`,
	} {
		if sites := extractSites(t, src); len(sites) != 0 {
			t.Errorf("%s: got %+v, want no site", src, sites)
		}
	}
	// The literal alone is the target, whatever follows the argument.
	for _, src := range []string{
		`:RETURN DoProc("Add");`,
		`:RETURN DoProc("Add" , {1});`,
		`:RETURN DoProc("Add" /* one;, {1 + 2});`,
		"x := DoProc(\"Add\"\n\t, {sA + sB});",
	} {
		if sites := extractSites(t, src); len(sites) != 1 || sites[0].Raw != "Add" {
			t.Errorf("%s: got %+v, want the one site Add", src, sites)
		}
	}
}

// A bracket string is a string like the quoted ones, and the runner calls
// what it names. [spec feature.cross_file_resolution/A30]
func TestExtractCallSites_BracketStringIsATarget(t *testing.T) {
	src := `x := DoProc([AddUp], {1});
y := ExecFunction( [Cat.Script.Proc] );
z := RunDS([Cat.Été], {9});`
	sites := extractSites(t, src)
	if len(sites) != 3 {
		t.Fatalf("want 3 sites, got %+v", sites)
	}
	want := []CallSite{
		{Kind: CallDispatch, Raw: "AddUp", IsDoProc: true, Range: Range{Start: Position{Line: 0, Character: 13}, End: Position{Line: 0, Character: 18}}},
		{Kind: CallDispatch, Raw: "Cat.Script.Proc", Range: Range{Start: Position{Line: 1, Character: 20}, End: Position{Line: 1, Character: 35}}},
		{Kind: CallDataSource, Raw: "Cat.Été", Range: Range{Start: Position{Line: 2, Character: 12}, End: Position{Line: 2, Character: 19}}},
	}
	for i := range want {
		if sites[i] != want[i] {
			t.Errorf("site %d = %+v, want %+v", i, sites[i], want[i])
		}
	}
	if dt := DispatchTargetAt(lexer.NewLexer(src).Tokenize(), 1, 15); dt == nil || dt.Raw != "AddUp" {
		t.Errorf("cursor inside [AddUp]: %+v", dt)
	}
}

// A string with no content, one that is never closed and one that runs over
// a line name nothing. [spec feature.cross_file_resolution/A30]
func TestExtractCallSites_EmptyAndOpenStringsSkipped(t *testing.T) {
	for _, src := range []string{
		`x := ExecFunction("");`,
		`x := DoProc([]);`,
		`x := DoProc([AddUp`,
		`x := DoProc([[AddUp]`,
		`x := DoProc("AddUp`,
		"x := DoProc([Add\nUp]);",
	} {
		if sites := extractSites(t, src); len(sites) != 0 {
			t.Errorf("%q: got %+v, want no site", src, sites)
		}
	}
}

func TestDispatchTargetAt_MultiLineCall(t *testing.T) {
	src := ":RETURN ExecFunction(\n    \"Cat.Script.Proc\",\n    {1});"
	tokens := lexer.NewLexer(src).Tokenize()
	dt := DispatchTargetAt(tokens, 2, 8) // cursor inside the string on line 2
	if dt == nil || dt.Raw != "Cat.Script.Proc" {
		t.Fatalf("expected multi-line dispatch target, got %+v", dt)
	}
}

// A member's receiver is the procedure's own variable.
// [spec feature.definition/A22]
func TestFindDefinitionCrossFile_MemberReceiverScope(t *testing.T) {
	text := `:PROCEDURE First;
:DECLARE oRow;
oRow := CreateUdObject({{"Id", 1}});
x := oRow:Id;
:ENDPROC;
:PROCEDURE Second;
:DECLARE oRow;
oRow := CreateUdObject({{"Id", 2}});
x := oRow:Id;
:ENDPROC;`
	procedures, variables := symbolInfo(t, text)
	tokens := lexer.NewLexer(text).Tokenize()
	for line, want := range map[int]int{4: 2, 9: 7} {
		locs := FindDefinitionCrossFile(text, tokens, line, 11, "file:///self.ssl", procedures, variables, nil)
		if len(locs) != 1 || locs[0].Range.Start.Line != want {
			t.Errorf("line %d: want the key on line index %d, got %+v", line, want, locs)
		}
	}
}
