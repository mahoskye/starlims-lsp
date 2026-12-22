package providers

import (
	"strings"
	"testing"

	"starlims-lsp/internal/parser"
)

// [spec feature.formatting/A3] — a comment moved to the end of its line
// still separates the code that stood on either side of it, as a space
// does: no two operators fuse into another one, and a logical operator is
// not glued to the operand before it. The SSL runner gives 4, 8, 7 and 7
// before the format and the same after it; glued, 3, 7, an error and an
// error.
func TestFormat_AMovedCommentStillSeparates(t *testing.T) {
	for _, c := range []struct{ in, want string }{
		{"x := a - /*c;-b;\n", "x := a - -b;  /*c;\n"},
		{"x := a - /*c;--b;\n", "x := a - --b;  /*c;\n"},
		{"x := a + /*c;++b;\n", "x := a + ++b;  /*c;\n"},
		{"x := a == -b /*c;.OR. a != -b;\n", "x := a == -b .OR. a != -b;  /*c;\n"},
		{"x := a !/*c;= -b;\n", "x := a ! = -b;  /*c;\n"},
		{"x := 1./*c;5;\n", "x := 1. 5;  /*c;\n"},
		{"x := A/*c;B;\n", "x := A B;  /*c;\n"},
	} {
		edits := FormatDocument(c.in, DefaultFormattingOptions())
		got := c.in
		if len(edits) == 1 {
			got = edits[0].NewText
		}
		if got != c.want {
			t.Errorf("format %q = %q, want %q", c.in, got, c.want)
		}
	}
}

// An SSL data source's own :PARAMETERS is the first; the rest of the file
// is plain SSL, where :DEFAULT is how a parameter is defaulted and where a
// misplaced :DEFAULT does not compile. The SSL runner's RunDS gives 3 for
// the first file, and refuses the other two ("a :DEFAULT must follow
// :PARAMETERS or another :DEFAULT"; "Symbol: x is not defined").
func TestDataSource_DefaultsOfItsPlainSSL(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	codes := func(text string) string {
		var out []string
		for _, d := range GetDiagnostics(text, opts) {
			out = append(out, d.Code)
		}
		return strings.Join(out, " ")
	}
	if got := codes(":PARAMETERS nA := 1;\n:PARAMETERS nB;\n:DEFAULT nB, 2;\n:RETURN nA + nB;\n"); got != "" {
		t.Errorf("a later :PARAMETERS defaulted by :DEFAULT, the form the server asks for: got %q, want none", got)
	}
	if got := codes(":PARAMETERS nA := 1;\n:RETURN DoProc(\"H\", {nA});\n:PROCEDURE H;\n:PARAMETERS n;\n:DECLARE x;\n:DEFAULT n, 3;\n:RETURN n;\n:ENDPROC;\n"); got != CodeDefaultAfterParameters {
		t.Errorf("a helper's :DEFAULT after :DECLARE: got %q, want %s", got, CodeDefaultAfterParameters)
	}
	if got := codes(":PARAMETERS nA := 1;\n:RETURN DoProc(\"H\", {nA});\n:PROCEDURE H;\n:PARAMETERS n;\n:DEFAULT n, 3;\n:DEFAULT x, 3;\n:RETURN n;\n:ENDPROC;\n"); got != CodeDefaultOnDeclareLine {
		t.Errorf("a helper's :DEFAULT naming no parameter: got %q, want %s", got, CodeDefaultOnDeclareLine)
	}
	if got := codes(":PARAMETERS nA := 1;\n:DEFAULT nA, 5;\n:RETURN nA;\n"); got != CodeNoDefaultStatementsInDatasource {
		t.Errorf("a :DEFAULT for the data source's own parameter: got %q, want only %s", got, CodeNoDefaultStatementsInDatasource)
	}
}

// A class method's DoProc with a name in a variable is resolved when it
// runs, as in a script, and `DoProc(sName,)` raises there too (the SSL
// runner: "Wrong parameters").
func TestDoProcArgsNotArrayLiteral_NameInAVariableInAClass(t *testing.T) {
	text := ":CLASS Probe;\n:PROCEDURE CallByName;\n:PARAMETERS sProcName;\n:RETURN DoProc(sProcName,);\n:ENDPROC;\n"
	if !hasCode(t, text, CodeDoProcArgsNotArrayLiteral) {
		t.Errorf("DoProc(sProcName,) in a class: want %s", CodeDoProcArgsNotArrayLiteral)
	}
	if hasCode(t, ":CLASS Probe;\n:PROCEDURE Call;\n:RETURN DoProc(\"Other\",);\n:ENDPROC;\n", CodeDoProcArgsNotArrayLiteral) {
		t.Error("a literal name in a class is doproc_in_class's: want no second finding")
	}
}

// An array or string written in place is 1-based like any other: the SSL
// runner fails `{1,2}[0]` ("Index should be between 1 and 2") and
// `"abc"[0]`.
func TestZeroBasedArrayIndex_LiteralReceivers(t *testing.T) {
	for _, text := range []string{"x := {1,2}[0];", "x := {{1,2}}[1][0];", "x := {{1,2}}[1, 0];", "x := \"abc\"[0];", "x := [abc][0];"} {
		var errs int
		for _, d := range GetDiagnostics(":DECLARE x;\n"+text+"\n", DefaultDiagnosticOptions()) {
			if d.Code == CodeZeroBasedArrayIndex && d.Severity == SeverityError {
				errs++
			}
		}
		if errs != 1 {
			t.Errorf("%s: %d errors for index 0, want 1", text, errs)
		}
	}
}

// [spec feature.hover] — a variable that shares a procedure's name is
// shown as the variable where it is used or declared as one; the call
// shows the procedure.
func TestHover_AVariableNamedLikeAProcedure(t *testing.T) {
	text := ":PROCEDURE Main;\n:DECLARE sName;\nsName := \"a\";\n:RETURN DoProc(\"sName\", {sName});\n:ENDPROC;\n:PROCEDURE sName;\n:PARAMETERS sIn;\n:RETURN sIn;\n:ENDPROC;\n"
	p := parser.NewParser(lexText(text))
	procs, vars := p.ExtractProcedures(p.Parse()), p.ExtractVariables()
	for _, at := range [][2]int{{2, 11}, {3, 2}, {4, 27}} {
		h := GetHover(text, at[0], at[1], procs, vars)
		if h == nil || strings.Contains(h.Contents, "Procedure defined") {
			t.Errorf("hover at %v on the variable: %+v, want the variable", at, h)
		}
	}
}

// [spec feature.references] — the requests at the caret read it the same
// way: right after a comment's closing ';', at the start of a name, the
// name answers for hover and rename as for definition. Right after a
// comment that is not closed yet, the caret is still in it.
func TestCaretRightAfterAClosedComment(t *testing.T) {
	text := ":PROCEDURE P;\n:DECLARE nTotal;\n/* set;nTotal := 1;\n:RETURN nTotal;\n:ENDPROC;\n"
	tokens := lexText(text)
	if cursorInText(tokens, 3, 8) {
		t.Error("at the start of the name after `/* set;`: want code, got comment")
	}
	if !cursorInText(lexText("/* still typing"), 1, 16) {
		t.Error("at the end of an open comment: want comment")
	}
	if !cursorInText(lexText("x := \"open"), 1, 11) {
		t.Error("at the end of an open string: want string")
	}
	if cursorInText(lexText("x := \"ab\"+y;"), 1, 10) {
		t.Error("right after a closed string: want code")
	}
}
