package providers

import (
	"fmt"
	"strings"
	"testing"
)

func assignmentOptions() DiagnosticOptions {
	opts := DefaultDiagnosticOptions()
	opts.CheckUndeclaredAssignments = true
	return opts
}

// undeclaredAssignments lists the findings as name@line, in source order of
// the report.
func undeclaredAssignments(text string, opts DiagnosticOptions) string {
	lines := strings.Split(text, "\n")
	var found []string
	for _, d := range diagsWithCode(GetDiagnostics(text, opts), CodeUndeclaredAssignment) {
		name := []rune(lines[d.Range.Start.Line])[d.Range.Start.Character:d.Range.End.Character]
		found = append(found, fmt.Sprintf("%s@%d", string(name), d.Range.Start.Line+1))
	}
	return strings.Join(found, " ")
}

func TestUndeclaredAssignment(t *testing.T) {
	// [spec diag.undeclared_assignment]
	for name, tc := range map[string]struct{ text, want string }{
		"one name":                {":DECLARE nAt;\nnAt := 1;\naRow := nAt;\n", "aRow@3"},
		"once, in any case":       {"aRow := 1;\nAROW := 2;\naRow := 3;\n", "aRow@1"},
		"two names":               {"nA := 1;\nnB := nA;\n", "nA@1 nB@2"},
		"a loop":                  {":FOR i := 1 :TO 3;\n:NEXT;\n", "i@1"},
		"a chain":                 {":DECLARE nA;\nnA := nB := 1;\n", "nB@2"},
		"read first":              {":DECLARE nA;\nnA := nB;\nnB := 1;\n", "nB@3"},
		"in a code block":         {":DECLARE fnA;\nfnA := {|x| nSum := x};\n", "nSum@2"},
		"a block, then code":      {":DECLARE fnA;\nfnA := {|x| nSum := x};\nnSum := 1;\n", "nSum@2"},
		"code, then a block":      {":DECLARE fnA;\nnSum := 1;\nfnA := {|x| nSum := x};\n", "nSum@2"},
		"a block's parameter":     {":DECLARE fnA;\nfnA := {|x| x := 1};\n", ""},
		"declared below":          {"nA := 1;\n:DECLARE nA;\n", ""},
		"another procedure's":     {":PROCEDURE A;\n:DECLARE nA;\nnA := 1;\n:ENDPROC;\n:PROCEDURE B;\nnA := 2;\n:ENDPROC;\n", ""},
		"a parameter":             {":PARAMETERS nA;\nnA := 1;\n", ""},
		"a public":                {":PUBLIC nA;\nnA := 1;\n", ""},
		"a property":              {":DECLARE oA;\noA:nB := 1;\n", ""},
		"a dotted property":       {":DECLARE oA;\noA.nB := 1;\n", ""},
		"a name like an operator": {":DECLARE oA;\noA.AND.nB := 1;\n", ""},
		"an element":              {":DECLARE aA;\naA[1] := 1;\n", ""},
		"a predefined global":     {"MYUSERNAME := 1;\n", ""},
		"a compound assignment":   {"nA += 1;\n", ""},
		"an unread include":       {":INCLUDE Shared.Names;\nnA := 1;\n", ""},
		"stored text":             {":BEGININLINECODE Stored;\nnA := 1;\n:ENDINLINECODE;\n", ""},
		"text after a comment":    {"/* set; nA := 1 and go on;\n", ""},
		"a statement in pieces":   {"nA := check the totals;\n", ""},
		"suppressed":              {"/* @ssl-disable-next-line undeclared_assignment;\nnA := 1;\n", ""},
	} {
		if got := undeclaredAssignments(tc.text, assignmentOptions()); got != tc.want {
			t.Errorf("%s: got %q, want %q", name, got, tc.want)
		}
	}
}

func TestUndeclaredAssignment_WhatCountsAsDeclared(t *testing.T) {
	// [spec diag.undeclared_assignment]
	const text = "nA := 1;\n"
	if got := undeclaredAssignments(text, DefaultDiagnosticOptions()); got != "" {
		t.Errorf("by default: %q", got)
	}
	strict := DefaultDiagnosticOptions()
	strict.CheckUndeclaredVars, strict.CheckUnusedVars, strict.CheckSQLParams = true, true, true
	if got := undeclaredAssignments(text, strict); got != "" {
		t.Errorf("with the --strict checks: %q", got)
	}
	global := assignmentOptions()
	global.GlobalVariables = []string{"NA"}
	if got := undeclaredAssignments(text, global); got != "" {
		t.Errorf("a configured global: %q", got)
	}
	included := assignmentOptions()
	included.IncludesResolved, included.IncludeDeclaredVariables = true, []string{"na"}
	if got := undeclaredAssignments(":INCLUDE Shared.Names;\nnA := 1;\nnB := 1;\n", included); got != "nB@3" {
		t.Errorf("a resolved include: %q", got)
	}
	dataSource := assignmentOptions()
	dataSource.IsDataSourceFile = true
	if got := undeclaredAssignments(":DECLARE nB;\nnA := 1;\n:RETURN nA;\n", dataSource); got != "" {
		t.Errorf("a data source: %q", got)
	}
	// The check apart still takes the assignment as what makes the name.
	apart := assignmentOptions()
	apart.CheckUndeclaredVars = true
	if got := diagsWithCode(GetDiagnostics("nA := 1;\n:RETURN nA;\n", apart), CodeUndeclaredVariable); len(got) != 0 {
		t.Errorf("undeclared_variable: %+v", got)
	}
}
