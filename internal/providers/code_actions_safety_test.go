package providers

import (
	"strings"
	"testing"
)

func allDiagnosticOptions() DiagnosticOptions {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	return opts
}

func wholeText(src string) Range {
	return Range{End: Position{Line: strings.Count(src, "\n") + 1}}
}

func fixesFor(actions []CodeAction, code string) []CodeAction {
	var out []CodeAction
	for _, a := range actions {
		if a.Kind == CodeActionKindQuickFix && !strings.HasPrefix(a.Title, "Suppress") &&
			len(a.Diagnostics) == 1 && a.Diagnostics[0].Code == code {
			out = append(out, a)
		}
	}
	return out
}

// behaviorChangingFixes are the samples whose fix is the author's decision.
var behaviorChangingFixes = []struct {
	name         string
	code         string
	src          string
	wantContains string
}{
	{
		name:         "unqualified_field_read",
		code:         CodeUnqualifiedFieldRead,
		src:          ":CLASS Box;\n:DECLARE nCount;\n\n:PROCEDURE GetCount;\n    :RETURN nCount;\n:ENDPROC;\n",
		wantContains: ":RETURN Me:nCount;",
	},
	{
		name:         "unqualified_field_assignment",
		code:         CodeUnqualifiedFieldAssignment,
		src:          ":CLASS Box;\n:DECLARE nCount;\n\n:PROCEDURE Reset;\n    nCount := 0;\n:ENDPROC;\n",
		wantContains: "Me:nCount := 0;",
	},
	{
		name:         "prefer_exitcase_case_branch",
		code:         CodePreferExitCase,
		src:          ":DECLARE nVal, sLabel;\nnVal := 1;\n:BEGINCASE;\n:CASE nVal == 1;\n    sLabel := \"one\";\n:OTHERWISE;\n    sLabel := \"other\";\n    :EXITCASE;\n:ENDCASE;\n",
		wantContains: "    :EXITCASE;\n:OTHERWISE;",
	},
	{
		name:         "prefer_exitcase_otherwise_branch",
		code:         CodePreferExitCase,
		src:          ":DECLARE nVal, sLabel;\nnVal := 1;\n:BEGINCASE;\n:CASE nVal == 1;\n    sLabel := \"one\";\n    :EXITCASE;\n:OTHERWISE;\n    sLabel := \"other\";\n:ENDCASE;\n",
		wantContains: "    :EXITCASE;\n:ENDCASE;",
	},
	{
		name:         "prefer_exitcase_single_line_endcase",
		code:         CodePreferExitCase,
		src:          ":DECLARE nVal, sLabel;\nnVal := 1;\n:BEGINCASE;\n:CASE nVal == 1; sLabel := \"one\"; :ENDCASE;\n",
		wantContains: `:CASE nVal == 1; sLabel := "one"; :EXITCASE; :ENDCASE;`,
	},
	{
		name:         "prefer_exitcase_single_line_next_case",
		code:         CodePreferExitCase,
		src:          ":DECLARE nVal, sLabel;\nnVal := 1;\n:BEGINCASE;\n:CASE nVal == 1; sLabel := \"one\"; :CASE nVal == 2; sLabel := \"two\"; :EXITCASE; :ENDCASE;\n",
		wantContains: `:CASE nVal == 1; sLabel := "one"; :EXITCASE; :CASE nVal == 2;`,
	},
	{
		name:         "unqualified_field_assignment_with_later_reads",
		code:         CodeUnqualifiedFieldAssignment,
		src:          ":CLASS Box;\n:DECLARE nCount;\n\n:PROCEDURE Reset;\n    nCount := 0;\n    nCount += 1;\n    :RETURN nCount + Me:nCount;\n:ENDPROC;\n",
		wantContains: "    Me:nCount := 0;\n    Me:nCount += 1;\n    :RETURN Me:nCount + Me:nCount;\n",
	},
}

// [spec feature.code_actions/A10]
// [spec feature.code_actions/A11]
func TestCodeActions_BehaviorChangingFixesStayOffFixAll(t *testing.T) {
	for _, tc := range behaviorChangingFixes {
		t.Run(tc.name, func(t *testing.T) {
			opts := allDiagnosticOptions()
			target, diags := diagWithCode(t, tc.src, opts, tc.code)
			fixes := fixesFor(GetCodeActions(tc.src, nil, nil, nil, diags, target.Range, CodeActionContext{}, false), tc.code)
			if len(fixes) == 0 {
				t.Fatalf("no quick fix offered for %s", tc.code)
			}
			if fixes[0].IsPreferred {
				t.Errorf("%s must not be preferred: it changes what the script does", tc.code)
			}
			updated := applyProviderEdits(t, tc.src, fixes[0].Edits)
			if !strings.Contains(updated, tc.wantContains) {
				t.Errorf("expected %q in:\n%s", tc.wantContains, updated)
			}
			if hasDiagCode(GetDiagnostics(updated, opts), tc.code) {
				t.Errorf("%s persisted after the fix:\n%s", tc.code, updated)
			}
			for _, a := range GetCodeActions(tc.src, nil, nil, nil, diags, wholeText(tc.src), CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false) {
				t.Errorf("source.fixAll must leave this code alone, got %+v", a.Edits)
			}
		})
	}
}

// [spec feature.code_actions/A9]
// [spec feature.code_actions/A11]
func TestCodeActions_RefusesRewritesThatCannotStand(t *testing.T) {
	cases := []struct{ name, code, src string }{
		{"member access on a constructor call", CodeClassInstantiationCurly,
			":DECLARE bOk;\nbOk := SSLRegex('a'):IsMatch(\"b\");\n"},
		{"member access on CreateUdObject", CodeCreateUdObjectBuiltinMisuse,
			":DECLARE sX;\nsX := CreateUdObject(\"Email\"):Subject;\n"},
		{"comment beside the class name", CodeCreateUdObjectBuiltinMisuse,
			":DECLARE oMail;\noMail := CreateUdObject(\"Email\" /* why this class;\n);\n"},
		{"comment beside the method name", CodeDoProcInClass,
			":CLASS Demo;\n:PROCEDURE Run;\n    DoProc(\"Helper\", /* why these;\n {1});\n:ENDPROC;\n:PROCEDURE Helper;\n:PARAMETERS nA;\n:ENDPROC;\n"},
		{"field as loop variable", CodeUnqualifiedFieldAssignment,
			":CLASS Box;\n:DECLARE i;\n:PROCEDURE Run;\n    :FOR i := 1 :TO 3;\n    :NEXT;\n:ENDPROC;\n"},
		{"field in a placeholder", CodeUnqualifiedFieldAssignment,
			":CLASS Box;\n:DECLARE sId;\n:PROCEDURE Run;\n    sId := \"1\";\n    :RETURN SQLExecute(\"select a from t where b = ?sId?\");\n:ENDPROC;\n"},
		{"field in a code block", CodeUnqualifiedFieldAssignment,
			":CLASS Box;\n:DECLARE nBy;\n:PROCEDURE Run;\n    nBy := 2;\n    :RETURN {|n| n * nBy};\n:ENDPROC;\n"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			_, diags := diagWithCode(t, tc.src, allDiagnosticOptions(), tc.code)
			actions := GetCodeActions(tc.src, nil, nil, nil, diags, wholeText(tc.src), CodeActionContext{}, false)
			if fixes := fixesFor(actions, tc.code); len(fixes) != 0 {
				t.Errorf("expected no fix, got %q %+v", fixes[0].Title, fixes[0].Edits)
			}
		})
	}
}

// [spec feature.code_actions/A12]
func TestCodeActions_SizeFindingSuppressedForTheFile(t *testing.T) {
	src := ":DECLARE sX;\nsX := \"a\";\n"
	for _, code := range []string{CodeScriptSizeCeiling, CodeScriptSizeReview} {
		d := Diagnostic{Code: code, Severity: SeverityWarning}
		actions := GetCodeActions(src, nil, nil, nil, []Diagnostic{d}, Range{}, CodeActionContext{}, false)
		if len(actions) != 1 {
			t.Fatalf("%s: expected only the suppression, got %+v", code, actions)
		}
		updated := applyProviderEdits(t, src, actions[0].Edits)
		if want := "/* @ssl-disable " + code + ";\n" + src; updated != want {
			t.Errorf("%s: got\n%s\nwant\n%s", code, updated, want)
		}
	}
}

// A comment between `/*@private;` and its `:PROCEDURE` makes the procedure
// public. For a problem on that line the fix writes its comment above the
// annotation, which covers the procedure line from there.
// [spec feature.code_actions/A14]
func TestCodeActions_SuppressKeepsVisibilityAnnotationAttached(t *testing.T) {
	suppressions := func(t *testing.T, src string) ([]CodeAction, DiagnosticOptions) {
		t.Helper()
		opts := allDiagnosticOptions()
		_, diags := diagWithCode(t, src, opts, CodeKeywordUppercase)
		var first []Diagnostic
		for _, d := range diags {
			if d.Code == CodeKeywordUppercase {
				first = append(first, d)
				break
			}
		}
		var out []CodeAction
		for _, a := range GetCodeActions(src, nil, nil, nil, first, first[0].Range, CodeActionContext{}, false) {
			if strings.HasPrefix(a.Title, "Suppress '"+CodeKeywordUppercase+"'") {
				out = append(out, a)
			}
		}
		return out, opts
	}
	const lineTitle = "Suppress '" + CodeKeywordUppercase + "' on this line"
	const comment = "/* @ssl-disable-next-line " + CodeKeywordUppercase + ";"

	// The second lower-case keyword, `:endproc`, is the same problem on
	// another line: the fix must leave it reported.
	tests := []struct {
		name, src, want string
	}{
		{"private", ":PROCEDURE Pub;\n:RETURN DoProc(\"Hidden\", {1});\n:ENDPROC;\n\n/*@private;\n:procedure Hidden;\n:PARAMETERS a;\n:RETURN a;\n:endproc;\n",
			"\n\n" + comment + "\n/*@private;\n:procedure Hidden;\n"},
		{"protected", "/*@protected;\n:procedure Hidden;\n:PARAMETERS a;\n:RETURN a;\n:endproc;\n",
			comment + "\n/*@protected;\n:procedure Hidden;\n"},
		{"a header comment above the annotation", "/* Returns its argument;\n/*@private;\n:procedure Hidden;\n:PARAMETERS a;\n:RETURN a;\n:endproc;\n",
			"/* Returns its argument;\n" + comment + "\n/*@private;\n:procedure Hidden;\n"},
		{"indented", "\t/*@private;\n\t:procedure Hidden;\n\t:PARAMETERS a;\n\t:RETURN a;\n\t:endproc;\n",
			"\t" + comment + "\n\t/*@private;\n\t:procedure Hidden;\n"},
		{"CR LF", "/*@private;\r\n:procedure Hidden;\r\n:PARAMETERS a;\r\n:RETURN a;\r\n:endproc;\r\n",
			comment + "\r\n/*@private;\r\n:procedure Hidden;\r\n"},
		{"merged into the comment already above the annotation", "/* @ssl-disable-next-line max_params_warning -- by design;\n/*@private;\n:procedure Hidden;\n:PARAMETERS a;\n:RETURN a;\n:endproc;\n",
			"/* @ssl-disable-next-line max_params_warning, " + CodeKeywordUppercase + " -- by design;\n/*@private;\n:procedure Hidden;\n"},
		{"in a class file, where the annotation has no effect", ":CLASS Box;\n\n/*@private;\n:procedure Hidden;\n:PARAMETERS a;\n:RETURN a;\n:endproc;\n",
			":CLASS Box;\n\n" + comment + "\n/*@private;\n:procedure Hidden;\n"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			suppress, opts := suppressions(t, tc.src)
			if len(suppress) != 1 || suppress[0].Title != lineTitle {
				t.Fatalf("want one suppression, for the line, got %+v", suppress)
			}
			updated := applyProviderEdits(t, tc.src, suppress[0].Edits)
			if !strings.Contains(updated, tc.want) {
				t.Errorf("want %q in the text, got:\n%q", tc.want, updated)
			}
			before, after := GetDiagnostics(tc.src, opts), GetDiagnostics(updated, opts)
			if got := diagsWithCode(after, CodeKeywordUppercase); len(got) != 1 || !strings.Contains(strings.Split(updated, "\n")[got[0].Range.Start.Line], ":endproc") {
				t.Errorf("want the one %s on the `:endproc` line left, got %+v", CodeKeywordUppercase, got)
			}
			if b, a := len(diagsWithCode(before, CodeVisibilityAnnotation)), len(diagsWithCode(after, CodeVisibilityAnnotation)); a != b {
				t.Errorf("%s: %d before the fix, %d after", CodeVisibilityAnnotation, b, a)
			}
			// Asked again there is nothing left to suppress on that line.
			for _, d := range after {
				if d.Code == CodeKeywordUppercase && d.Range.Start.Line != strings.Count(updated, "\n")-1 {
					t.Errorf("still reported on line %d", d.Range.Start.Line)
				}
			}
		})
	}

	// With no annotation directly above the line the comment goes directly
	// above the `:PROCEDURE`: an ordinary comment, and an annotation a blank
	// line away, which is detached already.
	for _, above := range []string{"/* Returns its argument;", "/*@private;\n", "/*@Private;"} {
		src := above + "\n:procedure Hidden;\n:PARAMETERS a;\n:RETURN a;\n:ENDPROC;\n"
		suppress, _ := suppressions(t, src)
		if len(suppress) != 1 || suppress[0].Title != lineTitle {
			t.Fatalf("above %q: want the line form of the suppression, got %+v", above, suppress)
		}
		if updated := applyProviderEdits(t, src, suppress[0].Edits); !strings.Contains(updated, above+"\n"+comment+"\n:procedure Hidden;") {
			t.Errorf("above %q: want the comment directly above the procedure, got:\n%q", above, updated)
		}
	}

	// An annotation that shares its line with code has no line of its own
	// to write above: the fix is the form for the file, which moves nothing.
	shared := ":DECLARE nA; /*@private;\n:procedure Hidden;\n:PARAMETERS a;\n:RETURN a;\n:ENDPROC;\n"
	suppress, opts := suppressions(t, shared)
	if len(suppress) != 1 || suppress[0].Title != "Suppress '"+CodeKeywordUppercase+"' in this file" {
		t.Fatalf("annotation sharing its line: want the file form, got %+v", suppress)
	}
	updated := applyProviderEdits(t, shared, suppress[0].Edits)
	if !strings.Contains(updated, "/*@private;\n:procedure Hidden;") || len(diagsWithCode(GetDiagnostics(updated, opts), CodeKeywordUppercase)) != 0 {
		t.Errorf("annotation sharing its line: got\n%q", updated)
	}
}

// [spec feature.code_actions/A8]
func TestCodeActions_DataSourceBehindBannerAndCommentedDirective(t *testing.T) {
	src := "/*\nOrders by status\n*/\n/*:DSN := D;\n:TABLENAME := T1;\n:PARAMETERS sStatus := NIL;\nselect t.a from t1 t where t.a = 1 and t.b = 2\n/* and t.c = 3 */\n"
	opts := allDiagnosticOptions()
	opts.IsDataSourceFile = true
	diags := GetDiagnostics(src, opts)
	for _, a := range GetCodeActions(src, nil, nil, nil, diags, wholeText(src), CodeActionContext{}, true) {
		for _, e := range a.Edits {
			if e.Range.End.Line >= 6 {
				t.Errorf("%q edits the SQL body: %+v", a.Title, e)
			}
		}
	}
}

// fixSafetySamples covers every diagnostic that has a fix, alone and beside
// code a careless edit would damage.
var fixSafetySamples = []string{
	":DECLARE bA, bB, sX, oObj, sVal;\nbA := .T.;\nbB := .F.;\n:if bA AND NOT bB;\n    sX := \"AND\";\n:ENDIF;\noObj := CreateUdObject();\nsVal := oObj.Prop;\nbA := sX = \"o\";\nbB := sX <> \"z\";\nbB := sX # \"z\";\n",
	":DECLARE i, nX;\n:FOR i := 1 :TO 3;\n    nX := i;\n:ENDFOR;\n",
	"/* note */;\n:DECLARE a;\na := {1, , 3};\nDoProc(\"P\", {a, , 1});\n:PROCEDURE P;\n:PARAMETERS x, y, z;\n:ENDPROC;\n",
	":DECLARE sV;\nsV := LimsString(1,,);\n",
	":DECLARE oA, oB, bOk;\noA := Email();\noB := CreateUdObject(\"email\", {\"x\"});\nbOk := SSLRegex('a'):IsMatch(\"b\");\nbOk := CreateUdObject(\"Email\"):Subject;\n",
	":DECLARE nR;\nnR := AddOne(AddOne(1));\n:PROCEDURE AddOne;\n:PARAMETERS nX;\n:RETURN nX + 1;\n:ENDPROC;\n",
	":CLASS Demo;\n:DECLARE oRunner, nCount, sId;\n:PROCEDURE Run;\n    DoProc(\"Helper\", {1, 2});\n    Me:oRunner:DoProc(\"Task\");\n    nCount := 1;\n    sId := LimsString(nCount);\n    :RETURN SQLExecute(\"select a from t where b = ?sId?\");\n:ENDPROC;\n:PROCEDURE Helper;\n:PARAMETERS a, b;\n:ENDPROC;\n",
	":DECLARE n, s;\nn := 1;\n:BEGINCASE;\n:CASE n > 0;\n    s := \"pos\";\n:CASE n == 1;\n    s := \"one\";\n:OTHERWISE;\n    s := \"x\";\n:ENDCASE;\n",
	":DECLARE aRows, oRule, nVal, nA, nB, nC, oObj, bFlag;\noObj := CreateUdObject();\nbFlag := .T.;\naRows := RunDS(Orders.GetPending, {1});\noRule := CreateUdObject(Rules.DueRule);\nnVal := ExecFunction(Utils.Helper, {1});\nnA := 7e2;\nnB := 9E+1;\nnC := .5e1;\n:IF nA > 1e5.AND.bFlag;\n    nVal := oObj.prop.;\n:ENDIF;\n",
	":DECLARE x.r.s, r, b, o;\nb := .T.;\no := CreateUdObject();\n:IF b OR.x.r.s;\n    r := 1;\n:ENDIF;\no.A.B.;\n",
	":DECLARE o, x, x.r.s, b, o.p.q, c;\nb := .F.;\nc := .T.;\no := CreateUdObject();\nx := CreateUdObject();\n:IF o.p.OR.x.r.s;\n    c := .F.;\n:ENDIF;\n:IF b OR.o.p.q .AND. c;\n    b := .T.;\n:ENDIF;\nExecFunction(Orders.Sub1.GetPending.);\nExecFunction(Orders.V2);\n",
	":DECLARE o, x, foo, o.p.q.r, x1.q, c;\no := CreateUdObject();\nfoo := 1;\nc := .T.;\nx := o.v2e3;\nx := o.v2e+3;\nx := foo.5e1;\nExecFunction(Orders.V2e3);\n:IF o.p.q.r.AND.c;\n    c := .F.;\n:ENDIF;\n:IF o.p.OR.x1.q;\n    c := .T.;\n:ENDIF;\n:IF o.p.AND c;\n    c := .F.;\n:ENDIF;\n:IF o.p.q.r.AND c;\n    c := .T.;\n:ENDIF;\n:IF o.p.NOT c;\n    c := .F.;\n:ENDIF;\n",
	":DECLARE b, r, r.s, o, o.p.AND, c, x;\nb := .F.;\nr := CreateUdObject();\no := CreateUdObject();\no.p.AND := 1;\nc := .T.;\nx := o.p.AND + 1;\n:IF .NOT.r.s.OR c;\n    c := .F.;\n:ENDIF;\n:IF b OR.Request .AND. c;\n    b := .T.;\n:ENDIF;\n:IF b OR.Request.AND c;\n    b := .F.;\n:ENDIF;\nx := 7e2(1);\n",
	":DECLARE b, o, o.p.AND, r, r.s.t, r.s.t.u, r.s.t.u.v, u, c, x;\nb := .F.;\no := CreateUdObject();\no.p.AND := 1;\nr := CreateUdObject();\nr.s.t := .T.;\nr.s.t.u := .T.;\nr.s.t.u.v := .T.;\nu := CreateUdObject();\nc := .T.;\n:IF b OR.o.p.AND + 1 == 2;\n    c := .F.;\n:ENDIF;\n:IF b OR.r.s.t.u;\n    c := .T.;\n:ENDIF;\n:IF b OR.r.s.t.u.v;\n    c := .F.;\n:ENDIF;\n:IF o.p.AND.r.s.t.OR c;\n    c := .T.;\n:ENDIF;\n:IF o.p.AND.r.s.t.NOT c;\n    c := .F.;\n:ENDIF;\n:IF o.p.NOT.c;\n    c := .F.;\n:ENDIF;\n:IF NOT.o.p.NOT.c;\n    c := .T.;\n:ENDIF;\n:IF o.p.q.NOT.c;\n    c := .F.;\n:ENDIF;\n:IF b OR.r.s.t.NOT.c;\n    c := .T.;\n:ENDIF;\n7e2 := 1;\nx := 7e2 ! 1;\n:IF 7e2;\n    c := .F.;\n:ENDIF;\nx := 7e2 .OR. c;\n",
	":DECLARE b, t, t.u.v, u, o, o.p.q, r, r.s.t.u.v, c, x;\nb := .F.;\nt := CreateUdObject();\nt.u.v := .T.;\nu := CreateUdObject();\no := CreateUdObject();\no.p.q := .T.;\nr := CreateUdObject();\nr.s.t.u.v := .T.;\nc := .T.;\n:IF b OR.t.u.v;\n    c := .F.;\n:ENDIF;\n:IF b OR.t.OR c;\n    c := .T.;\n:ENDIF;\n:IF b OR.5e1;\n    c := .F.;\n:ENDIF;\n:IF b OR.o.p.q.AND.c;\n    c := .T.;\n:ENDIF;\n:IF b OR.r.s.t.u.v.AND.c;\n    c := .F.;\n:ENDIF;\n:IF o.p:q.NOT.c;\n    c := .T.;\n:ENDIF;\n:IF o.p[1].NOT.c;\n    c := .F.;\n:ENDIF;\n:IF o.p().NOT.c;\n    c := .T.;\n:ENDIF;\n:IF o.p.q NOT.c;\n    c := .F.;\n:ENDIF;\n:IF o.p NOT c;\n    c := .T.;\n:ENDIF;\nx := o.a[1e-1];\n",
	":DECLARE b, r;\nb := .F.;\nr := CreateUdObject();\n:IF b OR.r.s.t.u;\n    b := .T.;\n:ENDIF;\n:IF b OR.r.s.t.u.v.w;\n    b := .F.;\n:ENDIF;\n",
	":DECLARE b, t, t.u.v, u, o, a, c, x;\nb := .F.;\nt := CreateUdObject();\nt.u.v := 1;\nu := CreateUdObject();\no := CreateUdObject();\na := {1};\nc := .T.;\nx := o:OR.c;\nx := o:AND.c;\nx := o:NOT.c;\nx := o.p:NOT.c;\n:IF NOT.t.u.v == 1;\n    c := .F.;\n:ENDIF;\n:IF NOT.5e1 == 1;\n    c := .T.;\n:ENDIF;\n:IF b OR.t.OR.c;\n    c := .F.;\n:ENDIF;\n:IF (o.p).NOT.c;\n    c := .T.;\n:ENDIF;\n:IF (o.p + 1).NOT.c;\n    c := .F.;\n:ENDIF;\n:IF f(o.p, 1).NOT.c;\n    c := .T.;\n:ENDIF;\n:IF o.p + 1 .NOT. c;\n    c := .F.;\n:ENDIF;\n:IF a[o.p + 1].NOT.c;\n    c := .T.;\n:ENDIF;\nx := o.a[1.5];\nx := o.a[1.0e-1];\n:IF 1 OR b;\n    c := .F.;\n:ENDIF;\n:IF \"hi\" OR b;\n    c := .T.;\n:ENDIF;\n:IF 1 OR.b;\n    c := .F.;\n:ENDIF;\n",
	":DECLARE b, n, o, r, s, c;\nb := .F.;\nn := 1;\no := CreateUdObject();\nr := CreateUdObject();\ns := CreateUdObject();\nc := .T.;\n:IF NOT.n == 1;\n    c := .F.;\n:ENDIF;\n:IF NOT.o.p == 1;\n    c := .T.;\n:ENDIF;\n:IF NOT o:OR == 1;\n    c := .F.;\n:ENDIF;\n:IF NOT o:x == o:OR;\n    c := .T.;\n:ENDIF;\n:IF b OR.o.p.q.AND.r.NOT.c;\n    c := .F.;\n:ENDIF;\n:IF b OR.o.p.q.AND.r.AND.c;\n    c := .T.;\n:ENDIF;\n:IF b OR.o.p.q.AND.r.OR.s.NOT.c;\n    c := .F.;\n:ENDIF;\na.b := \"Orders.Run\";\nExecFunction(a.b);\n",
	":BEGININLINECODE Q;\n:DECLARE OR, NOT;\n:ENDINLINECODE;\n:DECLARE o, n, b;\no := CreateUdObject();\nn := 1;\nb := .T.;\no:x := 1;\nx.y := 5;\no:Orders := 1;\nExecFunction(Orders.Run);\na.v2 := \"Orders.Run\";\nExecFunction(a.v2);\n:IF NOT.n == 1 OR b;\n    b := .F.;\n:ENDIF;\n:IF NOT.n == 1 .OR b;\n    b := .T.;\n:ENDIF;\n:IF NOT.n == o.p.OR b;\n    b := .F.;\n:ENDIF;\n",
}

// Applies every action the server offers and checks the result again.
// [spec feature.code_actions/A13]
func TestCodeActions_EveryFixLeavesNoNewError(t *testing.T) {
	opts := allDiagnosticOptions()
	errorCounts := func(diags []Diagnostic) map[string]int {
		n := map[string]int{}
		for _, d := range diags {
			if d.Severity == SeverityError {
				n[d.Code]++
			}
		}
		return n
	}
	samples := append([]string(nil), fixSafetySamples...)
	samples = append(samples, strandedCloserSamples...)
	for _, tc := range behaviorChangingFixes {
		samples = append(samples, tc.src)
	}

	fixed := map[string]bool{}
	for _, src := range samples {
		diags := GetDiagnostics(src, opts)
		before := errorCounts(diags)
		for _, a := range GetCodeActions(src, nil, nil, nil, diags, wholeText(src), CodeActionContext{}, false) {
			updated := applyProviderEdits(t, src, a.Edits)
			after := GetDiagnostics(updated, opts)
			for code, n := range errorCounts(after) {
				if n > before[code] {
					t.Errorf("%q adds %s.\nBefore:\n%s\nAfter:\n%s", a.Title, code, src, updated)
				}
			}
			if a.Kind == CodeActionKindSourceFixAll {
				// An edit inside another one waits for the next request.
				again := []CodeAction{a}
				for pass := 0; pass < 3 && len(again) != 0; pass++ {
					again = GetCodeActions(updated, nil, nil, nil, GetDiagnostics(updated, opts), wholeText(updated), CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
					if len(again) != 0 {
						updated = applyProviderEdits(t, updated, again[0].Edits)
					}
				}
				if len(again) != 0 {
					t.Errorf("source.fixAll never finishes on:\n%s", updated)
				}
			} else if !strings.HasPrefix(a.Title, "Suppress") {
				fixed[a.Diagnostics[0].Code] = true
			}
		}
	}
	for _, code := range []string{
		CodeKeywordUppercase, CodeBareLogicalOperator, CodeEndForInvalid, CodeDotPropertyAccess,
		CodeNotPreferredOperator, CodeCStyleCommentCloser, CodeSpacedSkipCommas, CodeTrailingSkipCommas,
		CodeClassInstantiationCurly, CodeCreateUdObjectBuiltinMisuse, CodeDirectProcedureCall,
		CodeDoProcInClass, CodeUnqualifiedFieldRead, CodeUnqualifiedFieldAssignment, CodePreferExitCase,
		CodeEqualsVsStrictEquals, CodeExecFunctionMissingQuotes, CodeScientificNotation,
		CodeCommentTextAfterTerminator,
	} {
		if !fixed[code] {
			t.Errorf("no sample exercises the %s fix", code)
		}
	}
}
