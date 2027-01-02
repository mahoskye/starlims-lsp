package providers

import (
	"testing"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// [spec feature.inlay_hints/A1]
func TestGetInlayHints_BuiltinFunction(t *testing.T) {
	// Test built-in function with 3 parameters (above threshold)
	code := `x := Substr("Hello", 1, 5);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	// SubStr has 3 parameters: sSource, nStartPos, nLength (reference names)
	if len(hints) != 3 {
		t.Errorf("Expected 3 hints, got %d", len(hints))
		return
	}

	// Check first hint
	if hints[0].Label != "sSource" {
		t.Errorf("Expected first hint label 'sSource', got '%s'", hints[0].Label)
	}
	if hints[1].Label != "nStartPos" {
		t.Errorf("Expected second hint label 'nStartPos', got '%s'", hints[1].Label)
	}
	if hints[2].Label != "nLength" {
		t.Errorf("Expected third hint label 'nLength', got '%s'", hints[2].Label)
	}
}

// [spec feature.inlay_hints/A2]
func TestGetInlayHints_SingleParameter_BelowThreshold(t *testing.T) {
	// Test single parameter function - should not show hints with default threshold
	code := `x := Len(sValue);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions() // MinParameterCount = 2

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	if len(hints) != 0 {
		t.Errorf("Expected 0 hints for single param function, got %d", len(hints))
	}
}

// [spec feature.inlay_hints/A2] — with minParameterCount 1 the hint appears.
func TestGetInlayHints_SingleParameter_ThresholdOne(t *testing.T) {
	// Test single parameter function with threshold = 1
	code := `x := Len(sValue);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := InlayHintOptions{
		Enabled:           true,
		MinParameterCount: 1,
	}

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	if len(hints) != 1 {
		t.Errorf("Expected 1 hint with threshold=1, got %d", len(hints))
		return
	}
	if hints[0].Label != "vSource" {
		t.Errorf("Expected hint label 'vSource', got '%s'", hints[0].Label)
	}
}

// [spec feature.inlay_hints/A6]
func TestGetInlayHints_Disabled(t *testing.T) {
	code := `x := Substr("Hello", 1, 5);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := InlayHintOptions{
		Enabled:           false,
		MinParameterCount: 2,
	}

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	if len(hints) != 0 {
		t.Errorf("Expected 0 hints when disabled, got %d", len(hints))
	}
}

// [spec feature.inlay_hints/A7]
func TestGetInlayHints_RangeFiltering(t *testing.T) {
	code := `x := Substr("a", 1, 2);
y := Substr("b", 3, 4);
z := Substr("c", 5, 6);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	// Only request hints for line 2
	hints := GetInlayHints(tokens, HintTargets{}, 2, 2, opts)

	// Should only get 3 hints for the second line
	if len(hints) != 3 {
		t.Errorf("Expected 3 hints for line 2, got %d", len(hints))
		return
	}

	// All hints should be on line 2
	for _, h := range hints {
		if h.Line != 2 {
			t.Errorf("Expected all hints on line 2, got line %d", h.Line)
		}
	}
}

// [spec feature.inlay_hints/A3]
func TestGetInlayHints_DoProc(t *testing.T) {
	code := `DoProc("MyProc", {100, 200});`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	// DoProc's published parameters: sProcedureName, aArguments
	if len(hints) != 2 {
		t.Errorf("Expected 2 hints for DoProc, got %d", len(hints))
		return
	}

	if hints[0].Label != "sProcedureName" {
		t.Errorf("Expected first hint 'sProcedureName', got '%s'", hints[0].Label)
	}
	if hints[1].Label != "aArguments" {
		t.Errorf("Expected second hint 'aArguments', got '%s'", hints[1].Label)
	}
}

// [spec feature.inlay_hints/A4] — DoProc argument-array elements are hinted
// with the resolved procedure's parameter names (issue #46).
func TestGetInlayHints_DoProcArrayParamHints(t *testing.T) {
	code := `DoProc("Calc", {100, 25.50});`
	tokens := lexer.NewLexer(code).Tokenize()
	procs := []parser.ProcedureInfo{
		{Name: "Calc", Parameters: []string{"nQty", "nPrice"}, StartLine: 10, EndLine: 15},
	}
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{Procedures: procs}, 1, 1, opts)

	// Outer DoProc hints (sProcedureName, aArguments) plus the two inner
	// array-element hints (nQty, nPrice).
	var labels []string
	for _, h := range hints {
		labels = append(labels, h.Label)
	}
	want := map[string]bool{"sProcedureName": false, "aArguments": false, "nQty": false, "nPrice": false}
	for _, l := range labels {
		if _, ok := want[l]; ok {
			want[l] = true
		}
	}
	for label, found := range want {
		if !found {
			t.Errorf("expected hint %q, got labels %v", label, labels)
		}
	}
}

// Dynamic first arguments stay unhinted: the target cannot be resolved
// statically, so no inner-array hints appear (issue #46).
func TestGetInlayHints_DoProcDynamicTargetNoArrayHints(t *testing.T) {
	code := `DoProc(sName, {100, 25.50});`
	tokens := lexer.NewLexer(code).Tokenize()
	procs := []parser.ProcedureInfo{
		{Name: "Calc", Parameters: []string{"nQty", "nPrice"}, StartLine: 10, EndLine: 15},
	}

	hints := GetInlayHints(tokens, HintTargets{Procedures: procs}, 1, 1, DefaultInlayHintOptions())

	for _, h := range hints {
		if h.Label == "nQty" || h.Label == "nPrice" {
			t.Errorf("dynamic DoProc target must not produce array hints, got %q", h.Label)
		}
	}
}

// [spec feature.inlay_hints/A3] — ExecFunction behaves like DoProc.
func TestGetInlayHints_ExecFunction(t *testing.T) {
	code := `ExecFunction("MyProc", {arg1});`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	// ExecFunction's published parameters: sName, aParameters
	if len(hints) != 2 {
		t.Errorf("Expected 2 hints for ExecFunction, got %d", len(hints))
		return
	}

	if hints[0].Label != "sName" || hints[1].Label != "aParameters" {
		t.Errorf("Expected hints 'sName', 'aParameters', got '%s', '%s'", hints[0].Label, hints[1].Label)
	}
}

func TestGetInlayHints_NestedCalls(t *testing.T) {
	code := `x := Upper(Substr(s, 1, 5));`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	// Upper has 1 param (below threshold), Substr has 3
	// Should only get hints for Substr
	if len(hints) != 3 {
		t.Errorf("Expected 3 hints (only Substr), got %d", len(hints))
	}

	// Verify they are Substr hints
	expectedLabels := []string{"sSource", "nStartPos", "nLength"}
	for i, h := range hints {
		if h.Label != expectedLabels[i] {
			t.Errorf("Expected hint %d to be '%s', got '%s'", i, expectedLabels[i], h.Label)
		}
	}
}

// [spec feature.inlay_hints/A8]
func TestGetInlayHints_UnknownFunction(t *testing.T) {
	code := `x := UnknownFunc(a, b, c);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	if len(hints) != 0 {
		t.Errorf("Expected 0 hints for unknown function, got %d", len(hints))
	}
}

func TestGetInlayHints_EmptyTokens(t *testing.T) {
	var tokens []lexer.Token
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 10, opts)

	if hints != nil {
		t.Errorf("Expected nil for empty tokens, got %v", hints)
	}
}

func TestGetInlayHints_HintPositions(t *testing.T) {
	code := `x := Substr("Hello", 1, 5);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	if len(hints) != 3 {
		t.Errorf("Expected 3 hints, got %d", len(hints))
		return
	}

	// All hints should be on line 1
	for _, h := range hints {
		if h.Line != 1 {
			t.Errorf("Expected hint on line 1, got line %d", h.Line)
		}
	}

	// Hints should have valid character positions
	for i, h := range hints {
		if h.Character < 1 {
			t.Errorf("Hint %d has invalid character position: %d", i, h.Character)
		}
	}
}

// [spec feature.inlay_hints/A1] — hints carry kind Parameter.
func TestGetInlayHints_HintKind(t *testing.T) {
	code := `x := Substr("Hello", 1, 5);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	for i, h := range hints {
		if h.Kind != InlayHintKindParameter {
			t.Errorf("Hint %d has wrong kind: expected %d, got %d",
				i, InlayHintKindParameter, h.Kind)
		}
	}
}

func TestGetInlayHints_TwoParameterFunction(t *testing.T) {
	// Test a function with exactly 2 parameters (at threshold)
	code := `x := Left("Hello", 3);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	// Left has 2 parameters, should show hints
	if len(hints) != 2 {
		t.Errorf("Expected 2 hints for 2-param function, got %d", len(hints))
	}
}

func TestGetInlayHints_MultipleCallsSameLine(t *testing.T) {
	code := `x := Left(s, 3); y := Right(s, 2);`
	tokens := lexer.NewLexer(code).Tokenize()
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

	// Both Left and Right have 2 parameters
	if len(hints) != 4 {
		t.Errorf("Expected 4 hints (2 per function), got %d", len(hints))
	}
}

func TestFindFunctionCalls(t *testing.T) {
	code := `x := Substr(s, 1, 5);`
	tokens := lexer.NewLexer(code).Tokenize()

	calls := findFunctionCalls(tokens, parser.IdentifierRoles(tokens), 1, 1)

	if len(calls) != 1 {
		t.Errorf("Expected 1 function call, got %d", len(calls))
		return
	}

	if calls[0].Name != "Substr" {
		t.Errorf("Expected function name 'Substr', got '%s'", calls[0].Name)
	}

	if len(calls[0].Arguments) != 3 {
		t.Errorf("Expected 3 arguments, got %d", len(calls[0].Arguments))
	}
}

func TestFindFunctionCalls_NestedParens(t *testing.T) {
	code := `x := Outer(Inner(a, b), c);`
	tokens := lexer.NewLexer(code).Tokenize()

	calls := findFunctionCalls(tokens, parser.IdentifierRoles(tokens), 1, 1)

	if len(calls) != 2 {
		t.Errorf("Expected 2 function calls, got %d", len(calls))
		return
	}

	// Both Outer and Inner should be found
	names := make(map[string]bool)
	for _, c := range calls {
		names[c.Name] = true
	}

	if !names["Outer"] {
		t.Error("Expected to find 'Outer' function call")
	}
	if !names["Inner"] {
		t.Error("Expected to find 'Inner' function call")
	}
}

func TestParseArguments(t *testing.T) {
	code := `Func(a, b, c)`
	tokens := lexer.NewLexer(code).Tokenize()

	// Find the opening paren
	startIdx := -1
	for i, token := range tokens {
		if token.Text == "(" {
			startIdx = i + 1
			break
		}
	}

	if startIdx < 0 {
		t.Fatal("Could not find opening paren")
	}

	args := parseArguments(tokens, startIdx)

	if len(args) != 3 {
		t.Errorf("Expected 3 arguments, got %d", len(args))
	}
}

func TestParseArguments_WithNestedBraces(t *testing.T) {
	code := `DoProc("name", {a, b})`
	tokens := lexer.NewLexer(code).Tokenize()

	// Find the opening paren
	startIdx := -1
	for i, token := range tokens {
		if token.Text == "(" {
			startIdx = i + 1
			break
		}
	}

	args := parseArguments(tokens, startIdx)

	// Should be 2 arguments: "name" and {a, b}
	if len(args) != 2 {
		t.Errorf("Expected 2 arguments, got %d", len(args))
	}
}

// [spec feature.inlay_hints/A5] — no hints for call-shaped text inside
// string literals or comments.
func TestGetInlayHints_InsideStringOrComment_NoHints(t *testing.T) {
	opts := DefaultInlayHintOptions()

	inString := `s := "Substr(a, 1, 2)";`
	tokens := lexer.NewLexer(inString).Tokenize()
	if hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts); len(hints) != 0 {
		t.Errorf("expected 0 hints for call inside string literal, got %d", len(hints))
	}

	inComment := `/* Substr(a, 1, 2) ;`
	tokens = lexer.NewLexer(inComment).Tokenize()
	if hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts); len(hints) != 0 {
		t.Errorf("expected 0 hints for call inside comment, got %d", len(hints))
	}
}

func TestDefaultInlayHintOptions(t *testing.T) {
	opts := DefaultInlayHintOptions()

	if !opts.Enabled {
		t.Error("Expected Enabled to be true by default")
	}

	if opts.MinParameterCount != 2 {
		t.Errorf("Expected MinParameterCount to be 2, got %d", opts.MinParameterCount)
	}
}

func TestGetInlayHints_WithProcedures(t *testing.T) {
	// Test that procedures are passed through (even if not fully utilized yet)
	code := `DoProc("Calculate", {100});`
	tokens := lexer.NewLexer(code).Tokenize()
	procedures := []parser.ProcedureInfo{
		{
			Name:       "Calculate",
			Parameters: []string{"nValue"},
			StartLine:  10,
			EndLine:    15,
		},
	}
	opts := DefaultInlayHintOptions()

	hints := GetInlayHints(tokens, HintTargets{Procedures: procedures}, 1, 1, opts)

	// Should at least get DoProc hints
	if len(hints) < 2 {
		t.Errorf("Expected at least 2 hints, got %d", len(hints))
	}
}

// [spec feature.inlay_hints/A3] — DoProc matching is case-insensitive.
func TestGetInlayHints_CaseInsensitiveDoProc(t *testing.T) {
	// Test that DoProc/doproc/DOPROC all work
	testCases := []string{
		`DoProc("test", {});`,
		`doproc("test", {});`,
		`DOPROC("test", {});`,
	}

	opts := DefaultInlayHintOptions()

	for _, code := range testCases {
		tokens := lexer.NewLexer(code).Tokenize()
		hints := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)

		if len(hints) != 2 {
			t.Errorf("Expected 2 hints for '%s', got %d", code, len(hints))
		}
	}
}

// A function with alternative call forms is hinted only when the argument
// count picks out exactly one form: CreateUdObject("Cat.Cls", {x}) can only
// be the class-name form, while a lone argument could be either the
// property-definition form or the class-name form, so it gets no hint.
func TestGetInlayHints_CallFormsHintOnlyWhenUnambiguous(t *testing.T) {
	// [spec feature.inlay_hints/A9]
	two := GetInlayHints(lexer.NewLexer(`o := CreateUdObject("Cat.Cls", {1});`).Tokenize(), HintTargets{}, 1, 1, DefaultInlayHintOptions())
	if len(two) != 2 || two[0].Label != "sClassName" || two[1].Label != "aArgs" {
		t.Errorf("expected sClassName/aArgs hints for the two-argument form, got %+v", two)
	}
	one := GetInlayHints(lexer.NewLexer(`o := CreateUdObject(vDefs);`).Tokenize(), HintTargets{}, 1, 1, InlayHintOptions{Enabled: true, MinParameterCount: 1})
	if len(one) != 0 {
		t.Errorf("a one-argument CreateUdObject call is ambiguous and must not be hinted, got %+v", one)
	}
}

// [spec feature.inlay_hints/A10] — a member call is not the like-named
// built-in: `sName:Replace(...)` (a .NET passthrough) and `Me:Left(...)`
// (a class method) get no built-in parameter-name hints (issue #255).
func TestGetInlayHints_MemberCallsGetNoBuiltinHints(t *testing.T) {
	text := "sOut := sName:Replace(\"a\", \"b\");\nx := Me:Left(\"abc\", 2);\ny := Left(\"abc\", 2);"
	tokens := lexer.NewLexer(text).Tokenize()
	hints := GetInlayHints(tokens, HintTargets{}, 1, 3, DefaultInlayHintOptions())
	for _, h := range hints {
		if h.Line != 3 {
			t.Errorf("member calls must get no hints, got %q on line %d", h.Label, h.Line)
		}
	}
	if len(hints) != 2 {
		t.Errorf("expected the plain Left(...) call on line 3 to keep its two hints, got %+v", hints)
	}
}
