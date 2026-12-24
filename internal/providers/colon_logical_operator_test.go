package providers

import (
	"strings"
	"testing"
)

// [spec diag.bare_logical_operator] `:AND.` and `:OR.` are one finding on
// the whole operator, and the fix writes the full stop.
// [spec feature.code_actions/A17]
func TestColonLogicalOperator_OneFindingAndItsFix(t *testing.T) {
	const head = ":DECLARE bA, bB, nA;\nbA := .T.;\nbB := .F.;\nnA := 1;\n"
	for _, c := range []struct{ line, op, fixed string }{
		{"bA := bA :AND. bB;", ":AND.", "bA := bA .AND. bB;"},
		{"bA := bA :or. bB;", ":or.", "bA := bA .OR. bB;"},
		{"bA := bA:AND. bB;", ":AND.", "bA := bA .AND. bB;"},
		{"bA := .T. :AND. bB;", ":AND.", "bA := .T. .AND. bB;"},
		{"bA := (nA > 1) :OR. (nA < 0);", ":OR.", "bA := (nA > 1) .OR. (nA < 0);"},
		{"bA := nA == 1 :AND. .NOT. bB;", ":AND.", "bA := nA == 1 .AND. .NOT. bB;"},
	} {
		text := head + c.line + "\n"
		found := GetDiagnostics(text, DefaultDiagnosticOptions())
		at := strings.Index(c.line, c.op)
		if len(found) != 1 || found[0].Code != CodeBareLogicalOperator || found[0].Range.Start.Character != at || found[0].Range.End.Character != at+len(c.op) {
			t.Errorf("%s: want one finding on %s, got %+v", c.line, c.op, found)
			continue
		}
		if !strings.Contains(found[0].Message, "instead of '"+c.op+"'") {
			t.Errorf("%s: message %q", c.line, found[0].Message)
		}
		if got := applyFixAll(t, text); got != head+c.fixed+"\n" {
			t.Errorf("%s: Fix All gave %q", c.line, strings.TrimPrefix(got, head))
		}
	}
}

// [spec diag.bare_logical_operator] A member named And is none, and two on
// a line are two.
func TestColonLogicalOperator_MembersAndTwoOnALine(t *testing.T) {
	for _, line := range []string{"x := o:And;", "x := o:And.Name;", "x := o:Or:Name;", "x := bA .AND. bB;"} {
		for _, d := range findingsOf(t, ":DECLARE x, o, bA, bB;\n"+line+"\n", CodeBareLogicalOperator) {
			t.Errorf("%s: got %q", line, d.Message)
		}
	}
	if got := findingsOf(t, ":DECLARE a, b, c;\na := a :AND. b :OR. c;\n", CodeBareLogicalOperator); len(got) != 2 {
		t.Errorf("want two findings, got %+v", got)
	}
}
