package providers

import (
	"strings"
	"testing"
)

// False positives found by the v0.34.0 audit. Each test pins what went
// quiet beside the true positive it must keep.

// A method of an object that shares a built-in's name is not the built-in
// (DECISIONS.md D10). Each call flags as written and must not once it is
// called on an object.
func TestBuiltinCallRules_IgnoreLikeNamedMethods(t *testing.T) {
	cases := []struct {
		code, call string
	}{
		{CodeBranchTargetLabel, `Branch("SKIP")`},
		{CodeInvalidLimsTypeExComparison, `LimsTypeEx(sA) == "NUMBER"`},
		{CodeSqlInjection, `SQLExecute("SELECT A FROM T WHERE B = '" + sA + "'")`},
		{CodeExecFunctionMissingQuotes, `DoProc(Reports.Build)`},
		{CodeEmptyOptionalParamArray, `DoProc("Work", {})`},
		{CodeNestedIif, `IIF(.T., IIF(.F., 1, 2), 3)`},
		{CodeComplexSqlPlaceholder, `SQLExecute("SELECT A FROM T WHERE B = ?sA + sA?")`},
		{CodeSQLSelectStar, `SQLExecute("SELECT * FROM T")`},
	}
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	for _, tc := range cases {
		t.Run(tc.code, func(t *testing.T) {
			src := func(call string) string {
				return ":PROCEDURE P;\n:PARAMETERS sA, oX;\n:DECLARE vR;\nvR := " + call + ";\n:RETURN vR;\n:ENDPROC;\n"
			}
			if got := diagsWithCode(GetDiagnostics(src(tc.call), opts), tc.code); len(got) != 1 {
				t.Errorf("%s: want one finding, got %v", tc.call, got)
			}
			method := "oX:" + strings.ReplaceAll(tc.call, " IIF(", " oX:IIF(")
			if got := diagsWithCode(GetDiagnostics(src(method), opts), tc.code); len(got) != 0 {
				t.Errorf("%s: a method call must not flag: %v", method, got)
			}
		})
	}

	// Either IIF being a method is enough.
	for _, call := range []string{`oX:IIF(.T., IIF(.F., 1, 2), 3)`, `IIF(.T., oX:IIF(.F., 1, 2), 3)`} {
		if got := diagsWithCode(GetDiagnostics("vR := "+call+";\n", opts), CodeNestedIif); len(got) != 0 {
			t.Errorf("%s must not flag: %v", call, got)
		}
	}
}

func TestCommentCloser_OpenerIsNotACloser(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	cases := []struct {
		comment           string
		swallows, cCloser int
	}{
		{"/*/ nA := 1;", 0, 0},
		{"/*/* nA := 1;", 0, 0},
		{"/*/*/* nA := 1;", 0, 0},
		{"/*\n/*/*nA := 1;", 0, 0},
		{"/*/;", 0, 0},
		{"/* old */ nA := 1;", 1, 0},
		{"/**/ nA := 1;", 1, 0},
		{"/*/ old */ nA := 1;", 1, 0},
		{"/* note */;", 0, 1},
		{"/**/;", 0, 1},
		{"/* note */*/;", 0, 1},
	}
	for _, tc := range cases {
		got := GetDiagnostics(tc.comment+"\n", opts)
		if n := len(diagsWithCode(got, CodeCommentSwallowsCode)); n != tc.swallows {
			t.Errorf("%q: comment_swallows_code: want %d, got %d", tc.comment, tc.swallows, n)
		}
		if n := len(diagsWithCode(got, CodeCStyleCommentCloser)); n != tc.cCloser {
			t.Errorf("%q: c_style_comment_closer: want %d, got %d", tc.comment, tc.cCloser, n)
		}
	}
}

func TestNilMethodCall_ParenthesizedGuards(t *testing.T) {
	cases := []struct {
		cond string
		want int // findings, in the condition and in the guarded body
	}{
		{`(!Empty(oX))`, 0},
		{`.NOT. (Empty(oX))`, 0},
		{`((oX != NIL))`, 0},
		{`(NIL <> oX) .AND. bGo`, 0},
		{`(oX != NIL) .AND. (oX:Name == "a")`, 0},
		{`(bGo .AND. (!Empty(oX))) .AND. oX:Ok`, 0},
		{`bGo .OR. (!Empty(oX) .AND. oX:Ok)`, 1},         // the body
		{`(bGo .OR. !Empty(oX)) .AND. oX:Ok`, 2},         // both
		{`(oX:Ok) .AND. (!Empty(oX))`, 1},                // read before the test
		{`!(Empty(oX) .AND. bGo)`, 1},                    // true when bGo is false
		{`!(!Empty(oX))`, 1},                             // the opposite test
		{`!oList:Empty(oX)`, 1},                          // not the built-in
		{`(oX != NIL) == bGo`, 1},                        // compared, not required
		{`bGo .AND. fnTest(!Empty(oX))`, 1},              // an argument
		{`!Empty(oX:Name) .AND. (oX:Name == "")`, 2 + 1}, // tests the member
	}
	for _, tc := range cases {
		src := ":PROCEDURE P;\n:PARAMETERS bGo, oList, fnTest;\n:DECLARE oX;\noX := NIL;\n:IF " + tc.cond +
			";\n\tInfoMes(oX:Name);\n:ENDIF;\n:ENDPROC;\n"
		if got := diagsWithCode(GetDiagnostics(src, DefaultDiagnosticOptions()), CodeNilMethodCall); len(got) != tc.want {
			t.Errorf("%s: want %d findings, got %v", tc.cond, tc.want, got)
		}
	}
}

// [spec feature.document_symbols/A10]
func TestGetDocumentSymbols_ProcedureNameOnNextLine(t *testing.T) {
	src := ":PROCEDURE /* moved;\n\tSplit;\n:PARAMETERS nA;\n\t:RETURN nA;\n:ENDPROC;\n"
	got := GetDocumentSymbols(src)
	if len(got) != 1 || got[0].Name != "Split" || len(got[0].Children) != 1 || got[0].Children[0].Name != "nA" {
		t.Fatalf("want procedure Split with the parameter nA, got %+v", got)
	}
	if want := (Range{Start: Position{Line: 1, Character: 1}, End: Position{Line: 1, Character: 6}}); got[0].SelectionRange != want {
		t.Errorf("selectionRange: want %v, got %v", want, got[0].SelectionRange)
	}
	for _, next := range []string{"nA := 1;", "DoProc(\"X\");", ":RETURN;", ""} {
		if got := GetDocumentSymbols(":PROCEDURE\n" + next + "\n:ENDPROC;\n"); len(got) != 0 {
			t.Errorf("a header still being typed above %q made a symbol: %+v", next, got)
		}
	}
}
