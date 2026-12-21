package providers

import (
	"slices"
	"testing"
)

// The SSL runner refuses each flagged shape and runs each one left alone.
func TestGluedLogicalOperator_Reported(t *testing.T) {
	code := `:PROCEDURE Demo;
:DECLARE nA, nB, b, f, o;
b := nA.AND.nB;
:IF nA>0.AND.nB>0;
	b := .F.;
:ENDIF;
b := o != NIL.and.Len(o) > 0;
b := nA_.OR.nB;
f := {|x| x>=10.AND.x<=20};
b := nA .AND.nB;
b := (nA > 0).AND.(nB > 0);
b := .T..AND.nB;
b := nA<2.5.AND.nB;
b := "nA.AND.nB";
:RETURN b;
:ENDPROC;`
	var lines []int
	for _, d := range GetDiagnostics(code, DefaultDiagnosticOptions()) {
		if d.Code == CodeGluedLogicalOperator {
			if d.Severity != SeverityError {
				t.Errorf("line %d: severity %v, want error", d.Range.Start.Line, d.Severity)
			}
			lines = append(lines, d.Range.Start.Line)
		}
	}
	if !slices.Equal(lines, []int{2, 3, 6, 7, 8}) { // not 2.5.AND.
		t.Fatalf("glued_logical_operator on lines %v (0-based), want [2 3 6 7 8]", lines)
	}
}

// Formatting keeps a glued operator as written, in a statement and in a
// code block, and spaces one with a space before it.
func TestGluedLogicalOperator_FormattingKeepsIt(t *testing.T) {
	in := "b := nA.AND.nB;\n:IF nA>0.AND.nB>0;\n\tb := .F.;\n:ENDIF;\nf := {|x|x>=10.AND.x<=20};\nb := nA .AND.nB;\n"
	want := "b := nA.AND.nB;\n\n:IF nA > 0.AND.nB > 0;\n\tb := .F.;\n:ENDIF;\n\nf := {|x| x >= 10.AND.x <= 20};\nb := nA .AND. nB;\n"
	if got := formatsStable(t, in, DefaultFormattingOptions()); got != want {
		t.Fatalf("format:\n%s\nwant:\n%s", got, want)
	}
}
