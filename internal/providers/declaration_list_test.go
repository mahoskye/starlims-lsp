package providers

import (
	"strings"
	"testing"
)

// [spec diag.default_on_declare_line] A :DEFAULT inside an unterminated
// :DECLARE list is flagged on the keyword, once, and unexpected_token
// defers to it (issue #323).
func TestDefaultOnDeclareLine_UnterminatedDeclareList(t *testing.T) {
	script := ":DECLARE nCount :DEFAULT 0;\n:RETURN nCount;\n"
	diags := GetDiagnostics(script, DefaultDiagnosticOptions())
	got := diagsWithCode(diags, CodeDefaultOnDeclareLine)
	if len(got) != 1 {
		t.Fatalf("want 1 default_on_declare_line, got %d: %+v", len(got), diags)
	}
	if got[0].Range.Start.Line != 0 || got[0].Range.Start.Character != 16 || got[0].Range.End.Character != 24 {
		t.Errorf("range = %+v, want the ':DEFAULT' keyword", got[0].Range)
	}
	if n := len(diagsWithCode(diags, CodeUnexpectedToken)); n != 0 {
		t.Errorf("unexpected_token should defer, got %d", n)
	}

	// A terminated :DECLARE followed by :DEFAULT on a local is the target
	// check's finding, not this shape's — still exactly one.
	script = ":DECLARE nCount; :DEFAULT nCount, 0;\n"
	if n := len(diagsWithCode(GetDiagnostics(script, DefaultDiagnosticOptions()), CodeDefaultOnDeclareLine)); n != 1 {
		t.Errorf("terminated form: want 1, got %d", n)
	}
}

// [spec diag.unexpected_token] A keyword inside a declaration list is
// reported once, with the missing-';' hint; the next statement is judged
// on its own (issue #323).
func TestUnexpectedToken_DeclarationListKeyword(t *testing.T) {
	cases := []struct {
		script string
		col    int
		want   string
	}{
		{":PROCEDURE P;\n:PARAMETERS sIn :DEFAULT sIn, \"\";\n:ENDPROC;\n", 16,
			"Unexpected keyword ':DEFAULT' - expected ',' or ';' (is the ':PARAMETERS' list missing its ';'?)"},
		{":DECLARE a, b :IF a;\n:ENDIF;\n", 14,
			"Unexpected keyword ':IF' - expected ',' or ';' (is the ':DECLARE' list missing its ';'?)"},
		{":PUBLIC gA\n:DECLARE b;\n", 0,
			"Unexpected keyword ':DECLARE' - expected ',' or ';' (is the ':PUBLIC' list missing its ';'?)"},
	}
	for _, c := range cases {
		got := unexpectedTokens(t, c.script)
		if len(got) != 1 {
			t.Errorf("%q: want 1 unexpected_token, got %+v", c.script, got)
			continue
		}
		if got[0].Range.Start.Character != c.col || got[0].Message != c.want {
			t.Errorf("%q: got %q at col %d, want %q at col %d", c.script, got[0].Message, got[0].Range.Start.Character, c.want, c.col)
		}
	}

	for _, ok := range []string{
		":DECLARE a, b;\n:PARAMETERS c;\n:PUBLIC gD;\n",
		":DECLARE a,\n\tb;\n",
	} {
		if got := unexpectedTokens(t, ok); len(got) != 0 {
			t.Errorf("%q: want none, got %+v", ok, got)
		}
	}
}

// [spec diag.unexpected_token] A declaration list that is missing its `;`
// ends where the `;` was due. The statement after it is not read as more
// of the list: no `:=` in it is an initializer and no name in it is a
// second declaration. One finding per cause.
func TestDeclarationListMissingSemicolon_OneFinding(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	for _, script := range []string{
		":PROCEDURE P;\n:DECLARE a, b\na := 1;\nb := a;\n:RETURN b;\n:ENDPROC;\n",
		":PROCEDURE P;\n:PARAMETERS a, b\na := 1;\n:RETURN a + b;\n:ENDPROC;\n",
		":PROCEDURE P;\n:PARAMETERS a\n:DECLARE b, c;\nb := a;\nc := b;\n:RETURN c;\n:ENDPROC;\n",
	} {
		diags := GetDiagnostics(script, opts)
		if got := diagsWithCode(diags, CodeUnexpectedToken); len(got) != 1 || got[0].Range.Start.Line != 2 {
			t.Errorf("want one unexpected_token on line 3, got %+v in\n%s", got, script)
		}
		for _, code := range []string{CodeDeclareInitializer, CodeRedeclareIsNoop} {
			if got := diagsWithCode(diags, code); len(got) != 0 {
				t.Errorf("%s is reported for the statement after the list: %+v in\n%s", code, got, script)
			}
		}
	}

	// What the two rules do claim is still reported: an initializer in the
	// list, each one of two, and a name declared twice, also after a
	// default with a comma in its value.
	script := ":PROCEDURE P;\n:PARAMETERS a := Max(1, 2), a;\n:DECLARE b := 1, c := {1, 2}, b;\n:RETURN a;\n:ENDPROC;\n"
	diags := GetDiagnostics(script, opts)
	if got := diagsWithCode(diags, CodeDeclareInitializer); len(got) != 2 {
		t.Errorf("want two declare_initializer, got %+v", got)
	}
	if got := diagsWithCode(diags, CodeRedeclareIsNoop); len(got) != 2 {
		t.Errorf("want two redeclare_is_noop (a and b), got %+v", got)
	}
}

// [spec diag.declare_initializer] A `:=` in a :PUBLIC list is an
// initializer too: the list takes names only, and the statement does not
// compile. Each `:=` is reported once, on the operator, and names its
// keyword.
func TestDeclareInitializer_PublicList(t *testing.T) {
	const want = "':PUBLIC' accepts only a comma-separated list of variable names - assign the value in a separate statement"
	cases := []struct {
		script string
		cols   []int
	}{
		{":PUBLIC gCount := 1;\ngCount := 2;\n", []int{15}},
		{":PUBLIC gA, gB := 1, gC;\n", []int{15}},
		{":PUBLIC gA := 1, gB := {1, 2};\n", []int{11, 20}},
	}
	for _, c := range cases {
		diags := GetDiagnostics(c.script, DefaultDiagnosticOptions())
		got := diagsWithCode(diags, CodeDeclareInitializer)
		if len(got) != len(c.cols) {
			t.Errorf("%q: want %d declare_initializer, got %+v", c.script, len(c.cols), diags)
			continue
		}
		for i, d := range got {
			if d.Range.Start.Line != 0 || d.Range.Start.Character != c.cols[i] || d.Message != want {
				t.Errorf("%q: got %q at %+v, want %q at column %d", c.script, d.Message, d.Range.Start, want, c.cols[i])
			}
		}
		if n := len(diagsWithCode(diags, CodeUnexpectedToken)); n != 0 {
			t.Errorf("%q: unexpected_token should leave the `:=` to this rule, got %d", c.script, n)
		}
	}

	// A plain list, and the assignment after it, are not reported; a list
	// with no `;` ends where it breaks.
	for _, ok := range []string{":PUBLIC gA, gB;\ngA := 1;\n", ":PUBLIC gA\ngA := 1;\n"} {
		if got := diagsWithCode(GetDiagnostics(ok, DefaultDiagnosticOptions()), CodeDeclareInitializer); len(got) != 0 {
			t.Errorf("%q: want no declare_initializer, got %+v", ok, got)
		}
	}

	// :DECLARE keeps its own keyword in the message.
	got := diagsWithCode(GetDiagnostics(":DECLARE a := 1;\n", DefaultDiagnosticOptions()), CodeDeclareInitializer)
	if len(got) != 1 || !strings.HasPrefix(got[0].Message, "':DECLARE' accepts only") {
		t.Errorf(":DECLARE: got %+v", got)
	}
}
