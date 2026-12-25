package providers

import (
	"fmt"
	"slices"
	"strings"
	"testing"
	"time"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

func formatted(t *testing.T, text string, opts FormattingOptions) string {
	t.Helper()
	if edits := FormatDocument(text, opts); len(edits) == 1 {
		return edits[0].NewText
	}
	return text
}

// [spec feature.formatting/A3] — a number written with an exponent stays
// one literal: `1e - 6` is no number to SSL (the SSL runner: "could not
// convert string to float: '1e'"), in a statement, in a code block, and
// where a long line is wrapped.
func TestFormat_KeepsAnExponentWhole(t *testing.T) {
	text := ":DECLARE n, f;\nn := 1e-6 + 9E+1 + .5e-1 + 1.e-2 - 2;\nf := {|x| x * 1e-6 - 7e2};\n"
	got := formatted(t, text, DefaultFormattingOptions())
	for _, want := range []string{"1e-6 + 9E+1 + .5e-1 + 1.e-2 - 2", "{|x| x * 1e-6 - 7e2}"} {
		if !strings.Contains(got, want) {
			t.Errorf("format: want %q in\n%s", want, got)
		}
	}
	opts := DefaultFormattingOptions()
	opts.MaxLineLength = 10
	if got := formatted(t, ":DECLARE n;\nn := 9E+1 + 1e-6;\n", opts); strings.Contains(got, "9E\n") || strings.Contains(got, "1e\n") {
		t.Errorf("wrap at 10 cut an exponent:\n%s", got)
	}
}

// [spec feature.formatting/A3] — the name of a :LABEL is the text after
// the colon as written, and Branch() matches it exactly: the SSL runner
// fails `Branch("LABEL  SKIP")` once its label is written with one space.
func TestFormat_KeepsTheSpacesOfALabelName(t *testing.T) {
	text := ":DECLARE x;\nBranch(\"LABEL  SKIP\");\nx := 2;\n:LABEL  SKIP;\n:LABEL\tA  B;\n:RETURN x;\n"
	got := formatted(t, text, DefaultFormattingOptions())
	for _, want := range []string{":LABEL  SKIP;", ":LABEL\tA  B;"} {
		if !strings.Contains(got, want) {
			t.Errorf("format: want %q in\n%s", want, got)
		}
	}
}

// [spec diag.default_on_declare_line] — :DEFAULT takes several name and
// value pairs (the SSL runner: `:DEFAULT nA, 1, nB, 2;` gives {1, 2}),
// and every name of it must be a parameter.
func TestDefault_SeveralPairs(t *testing.T) {
	if got := allCodes(":PARAMETERS nA, nB;\n:DEFAULT nA, Max(1, 2), nB, {3, 4};\n:RETURN {nA, nB};\n"); got != "" {
		t.Errorf("two pairs: got %q, want none", got)
	}
	if got := allCodes(":PARAMETERS nA, nB;\n:DEFAULT nA, 1, nC, 2;\n:RETURN {nA, nB};\n"); got != CodeDefaultOnDeclareLine {
		t.Errorf("a second name that is no parameter: got %q, want %s", got, CodeDefaultOnDeclareLine)
	}
}

// [spec diag.invalid_operator_sequence] — a code block may have a line
// break or a comment between its `{` and its parameters; the SSL runner
// runs both.
func TestCodeBlock_BarsAfterALineBreakOrAComment(t *testing.T) {
	text := ":DECLARE a, f, n;\na := {3, 1, 2};\nn := AScan(a, {\n\t|n| n == 1});\nf := {/* the block; |q| q + 1};\n:RETURN n;\n"
	if got := allCodes(text); got != "" {
		t.Errorf("got %q, want none", got)
	}
	blocks := 0
	for _, tk := range lexText(text) {
		if tk.Type == lexer.TokenCodeBlock {
			blocks++
		}
	}
	if blocks != 2 {
		t.Errorf("%d code blocks lexed, want 2", blocks)
	}
	if got := allCodes(":DECLARE a;\na := {\n1, 2};\n:RETURN a;\n"); got != "" {
		t.Errorf("an array over two lines: got %q, want none", got)
	}
}

// [spec diag.doproc_args_not_array_literal] — parentheses change nothing
// on the target: the SSL runner refuses `DoProc(("Helper"), a)`.
func TestDoProcArgsNotArrayLiteral_ParenthesizedTarget(t *testing.T) {
	if !hasCode(t, ":DECLARE a;\na := {3};\n:RETURN DoProc((\"Helper\"), a);\n:PROCEDURE Helper;\n:PARAMETERS n;\n:RETURN n;\n:ENDPROC;\n", CodeDoProcArgsNotArrayLiteral) {
		t.Errorf("want %s", CodeDoProcArgsNotArrayLiteral)
	}
}

func allCodes(text string) string {
	var out []string
	for _, d := range GetDiagnostics(text, DefaultDiagnosticOptions()) {
		out = append(out, d.Code)
	}
	return strings.Join(out, " ")
}

// [spec diag.unknown_token] — `1.2.3`, `10.0.1`, `1.0e1.5` and `2.5e1e1`
// are no numbers: SSL reads one up to the second `.` or `e` and stops
// ("Expected ;, found .3"). Each is one error; the numbers SSL reads are
// none.
func TestNumber_NotOneNumber(t *testing.T) {
	got := allCodes(":DECLARE x;\nx := 1.2.3;\nx := 10.0.1 + 1.0e1.5 + 2.5e1e1;\nx := 1.5 + .5 + 1.0e1 + 12 + 1.0E-2;\n:RETURN x;\n")
	if got != "unknown_token unknown_token unknown_token unknown_token" {
		t.Errorf("got %q, want four unknown_token", got)
	}
}

// [spec feature.code_actions/A13] — the fix for a bare AND glued to a
// whole number keeps it an operator: `0.AND.` is the number `0.` and a
// glued name to SSL (the runner: "Expected ,, found AND").
func TestBareLogicalOperatorFix_AfterAWholeNumber(t *testing.T) {
	text := ":DECLARE a, n;\na := .T.;\nn := 0;\nn := IIf(n == 0AND a, 1, 2);\n:RETURN n;\n"
	var d Diagnostic
	for _, x := range GetDiagnostics(text, DefaultDiagnosticOptions()) {
		if x.Code == CodeBareLogicalOperator {
			d = x
		}
	}
	if d.Code == "" {
		t.Fatal("no bare_logical_operator")
	}
	var fix *CodeAction
	for _, a := range GetCodeActions(text, nil, nil, nil, []Diagnostic{d}, d.Range, CodeActionContext{}, false) {
		if len(a.Diagnostics) == 1 && a.Diagnostics[0].Code == CodeBareLogicalOperator {
			fix = &a
			break
		}
	}
	if fix == nil {
		t.Fatal("no fix")
	}
	if len(fix.Edits) != 1 || fix.Edits[0].NewText != " .AND." {
		t.Errorf("fix: %+v, want ' .AND.'", fix.Edits)
	}
}

// [spec diag.redeclare_is_noop] — a parameter named twice in one list is
// not ignored: it takes the later argument, and the message says so. A
// name a :DECLARE repeats keeps the old message.
func TestRedeclare_AParameterNamedTwice(t *testing.T) {
	for _, d := range GetDiagnostics(":PROCEDURE A;\n:PARAMETERS a, a, b;\n:DECLARE b;\n:RETURN {a, b};\n:ENDPROC;\n", DefaultDiagnosticOptions()) {
		if d.Code != CodeRedeclareIsNoop {
			continue
		}
		want := "silently ignored"
		if d.Range.Start.Line == 1 {
			want = "takes the later argument"
		}
		if !strings.Contains(d.Message, want) {
			t.Errorf("line %d: %q, want %q", d.Range.Start.Line+1, d.Message, want)
		}
	}
}

// [spec feature.diagnostics_pipeline] — suppression comments in a SQL
// data source's header reach the header's findings, at file and line
// scope.
func TestSuppression_InASQLHeader(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for _, text := range []string{
		"/* @ssl-disable-next-line keyword_uppercase;\n:parameters nA := 1;\nSELECT @nA FROM t",
		"/* @ssl-disable keyword_uppercase;\n:parameters nA := 1;\nSELECT @nA FROM t",
	} {
		for _, d := range GetDiagnostics(text, opts) {
			if d.Code == CodeKeywordUppercase {
				t.Errorf("%q: keyword_uppercase still reported", text)
			}
		}
	}
	for _, d := range GetDiagnostics("/* @ssl-disable-next-line keyword_uppercase;\n:parameters nA := 1;\n:parameters nB := 1;\nSELECT @nA, @nB FROM t", opts) {
		if d.Code == CodeKeywordUppercase && d.Range.Start.Line == 1 {
			t.Error("line 2 still reported")
		}
	}
}

// [spec diag.glued_logical_operator] — a number that starts with its
// decimal point takes a second one: `.5.AND.` is the number `.5.` to SSL
// (the runner fails it), where `2.5.AND.` and `0.5.AND.` run.
func TestGluedLogicalOperator_AfterALeadingPointNumber(t *testing.T) {
	if got := allCodes(":DECLARE nA, b, x;\nx := nA<.5.AND.b;\nx := nA<2.5.AND.b;\n:RETURN x;\n"); got != "glued_logical_operator" {
		t.Errorf("got %q, want one glued_logical_operator", got)
	}
}

// [spec diag.datasource_default_required] — a := with nothing after it is
// no default: the data source fails ("No default value for one or more
// parameters").
func TestDataSource_EmptyInlineDefault(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for _, text := range []string{":PARAMETERS nA :=;\n:RETURN nA;\n", ":PARAMETERS nA :=, nB := 2;\n:RETURN nA;\n", ":PARAMETERS nA := ;\nSELECT @nA FROM t"} {
		n := 0
		for _, d := range GetDiagnostics(text, opts) {
			if d.Code == CodeDatasourceDefaultRequired {
				n++
				if !strings.Contains(d.Message, "no value after it") {
					t.Errorf("%q: %q, want the empty default named", text, d.Message)
				}
			}
		}
		if n != 1 {
			t.Errorf("%q: %d datasource_default_required, want 1", text, n)
		}
	}
}

// [spec diag.code_block_structure] — a parameter list that holds only a
// comment is empty: the runner refuses `{| /* c; | 1}`.
func TestCodeBlock_ParametersOnlyAComment(t *testing.T) {
	if got := allCodes(":DECLARE x;\nx := Eval({| /* c; | 1});\nx := Eval({|n /* c; | n});\n:RETURN x;\n"); got != "code_block_structure" {
		t.Errorf("got %q, want one code_block_structure", got)
	}
}

// [spec feature.code_actions/A13] — in a data source, the Suppress fix for
// a line inside the data source's :PARAMETERS is the file form: a comment
// there ends the list at its ';' for the builder.
func TestSuppress_InsideADataSourceParameterList(t *testing.T) {
	text := ":PARAMETERS nA := 1,\n\tnB := 1e2,\n\tnC := 3;\n:RETURN nA + nB;\n"
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	var d Diagnostic
	for _, x := range GetDiagnostics(text, opts) {
		if x.Code == CodeScientificNotation {
			d = x
		}
	}
	if d.Code == "" {
		t.Fatal("no scientific_notation")
	}
	for _, a := range GetCodeActions(text, nil, nil, nil, []Diagnostic{d}, d.Range, CodeActionContext{}, true) {
		if !strings.HasPrefix(a.Title, "Suppress") {
			continue
		}
		if len(a.Edits) != 1 || a.Edits[0].Range.Start.Line != 0 || !strings.Contains(a.Edits[0].NewText, "@ssl-disable scientific_notation") {
			t.Errorf("%s: %+v, want the form for the file", a.Title, a.Edits)
		}
		return
	}
	t.Error("no Suppress fix")
}

// [spec diag.base_standalone] [spec diag.me_outside_class] — the first
// word of an :INCLUDE path is a category or a script: `:INCLUDE Base.Lib;`
// and `:INCLUDE Me;` run in the SSL runner and get no finding.
func TestInclude_APathThatStartsWithBaseOrMe(t *testing.T) {
	for _, text := range []string{":INCLUDE Base.Lib;\n:RETURN 1;\n", ":INCLUDE Base;\n:RETURN 1;\n", ":INCLUDE Me.Lib;\n:RETURN 1;\n", ":INCLUDE Me;\n:RETURN 1;\n"} {
		if got := allCodes(text); got != "" {
			t.Errorf("%q: %q, want none", text, got)
		}
	}
}

// [spec diag.glued_logical_operator] — line wrapping keeps a glued
// logical operator as written: a break before `.AND.` in `1<2.AND.2<3`
// made the failing line run (the SSL runner: "Expected ;, found AND.2",
// then True).
func TestWrap_KeepsAGluedOperator(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.MaxLineLength = 20
	got := formatted(t, ":DECLARE x, nB, nC;\nx := 1<2.AND.2<3;\nx := nB > 0 .AND. nB>0.OR.nC == 1;\n:RETURN x;\n", opts)
	for _, want := range []string{"2.AND.2", "0.OR.nC"} {
		if !strings.Contains(got, want) {
			t.Errorf("%q lost %q", got, want)
		}
	}
}

// [spec fmt.code_block_literals] — a parameter list with an empty item or
// a comment passes through as written: dropping the comma of `{|a,| a}`
// made code the SSL runner refuses ("Expected IDENT, found |") run.
func TestFormat_KeepsAnEmptyCodeBlockParameter(t *testing.T) {
	for _, lit := range []string{"{|a,| a}", "{|, a| a}", "{|a,,,b| a}", "{|,| 1}", "{|a, b /* c;, | a}"} {
		got := formatted(t, ":DECLARE fn;\nfn := "+lit+";\n:RETURN fn;\n", DefaultFormattingOptions())
		if !strings.Contains(got, lit) {
			t.Errorf("%s became %q", lit, got)
		}
	}
	if got := formatted(t, ":DECLARE fn;\nfn := {|a,b|a+b};\n:RETURN fn;\n", DefaultFormattingOptions()); !strings.Contains(got, "{|a, b| a + b}") {
		t.Errorf("a well-formed block: %q", got)
	}
}

// [spec feature.code_actions] — a data source whose SQL opens with a
// placeholder (`SELECT @nA AS v`) gets no SSL fix, Suppress included: the
// SSL comment never closes in SQL, and the query returned nothing in the
// SSL runner.
func TestCodeActions_NoneInASQLBodyThatOpensWithAPlaceholder(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for _, text := range []string{":PARAMETERS sA, nB := 1;\nSELECT @sA AS v, @nB AS w\n", ":PARAMETERS nA := 1;\n:DEFAULT nA, 2;\nSELECT @nA AS v\n"} {
		diags := GetDiagnostics(text, opts)
		if len(diags) == 0 {
			t.Fatalf("%q: no findings to act on", text)
		}
		if got := GetCodeActions(text, nil, nil, nil, diags, wholeText(text), CodeActionContext{}, true); len(got) != 0 {
			t.Errorf("%q: %d actions, want none", text, len(got))
		}
	}
}

// [spec feature.formatting/A6] — no `;` after a prefix `--`/`++` whose
// operand is on the next line: the SSL runner ran the original (12) and
// failed the result ("Expected expression, found ;"). A postfix one ends
// its statement and still takes the `;`.
func TestFormat_NoSemicolonAfterAPrefixIncrement(t *testing.T) {
	got := formatted(t, ":DECLARE nTotal, nCount;\nnTotal := 10;\nnCount := 3;\nnTotal := nTotal + --\n\tnCount;\nnCount++\n:RETURN nTotal;\n", DefaultFormattingOptions())
	if strings.Contains(got, "--;") {
		t.Errorf("a ';' after the prefix '--':\n%s", got)
	}
	if !strings.Contains(got, "nCount++;") {
		t.Errorf("the postfix '++' lost its ';':\n%s", got)
	}
}

// [spec diag.unclosed_delimiter] — a ';' ends the statement and the
// brackets open in it: `Max(a; 2)` is one finding at its '(' (the SSL
// runner: "Expected ,, found ;").
func TestUnclosedDelimiter_ASemicolonInsideBrackets(t *testing.T) {
	for _, line := range []string{"x := Max(a; 2);", "x := {a; 2};", "x := (a; 2);"} {
		if got := allCodes(":DECLARE a, x;\na := 1;\n" + line + "\n:RETURN x;\n"); got != "unclosed_delimiter" {
			t.Errorf("%s: %q, want one unclosed_delimiter", line, got)
		}
	}
}

// [spec diag.trailing_skip_commas] — commas with no real argument before
// them are what the call is given: `Empty(,)` is .T. in the SSL runner and
// `Empty()` fails, so the rule and its fix leave them. `SubStr(s, 2,)` is
// still reported.
func TestTrailingSkipCommas_NoRealArgument(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	n := 0
	for _, d := range GetDiagnostics(":DECLARE x;\nx := Empty(,);\nx := SubStr(\"hello\", 2,);\n:RETURN x;\n", opts) {
		if d.Code == CodeTrailingSkipCommas {
			n++
			if d.Range.Start.Line != 2 {
				t.Errorf("reported on line %d, want only line 3", d.Range.Start.Line+1)
			}
		}
	}
	if n != 1 {
		t.Errorf("%d findings, want 1", n)
	}
}

// [spec diag.unknown_method] — an :INHERIT whose path stands on the next
// line is the class's parent: `Me:Get()` of a parent method is no error
// (the SSL runner runs it).
func TestClass_InheritOnTheNextLine(t *testing.T) {
	for _, text := range []string{
		":CLASS Kid;\n:INHERIT\nCore.Par;\n:PROCEDURE Calc;\n:RETURN Me:Get();\n:ENDPROC;\n",
		":CLASS Kid;\n:INHERIT /* parent; Core.Par;\n:PROCEDURE Calc;\n:RETURN Me:Get();\n:ENDPROC;\n",
	} {
		if strings.Contains(allCodes(text), "unknown_method") {
			t.Errorf("%q: unknown_method", text)
		}
	}
}

// [spec feature.formatting/A3] — the indentation before `:ENDREGION` is
// the region's text (the SSL runner's GetRegion returns it), so formatting
// leaves that line as written, also when only it is formatted.
func TestFormat_KeepsTheLineOfEndRegion(t *testing.T) {
	text := ":PROCEDURE GetSql;\n:REGION Sql;\nSELECT a FROM t\n:ENDREGION;\n:RETURN GetRegion(\"Sql\");\n:ENDPROC;\n"
	if got := formatted(t, text, DefaultFormattingOptions()); !strings.Contains(got, "\n:ENDREGION;") {
		t.Errorf(":ENDREGION indented:\n%s", got)
	}
	if got := applyEdits(text, FormatDocumentRange(text, 3, 3, 11, DefaultFormattingOptions())); !strings.Contains(got, "\n:ENDREGION;") {
		t.Errorf("the range format indents :ENDREGION:\n%s", got)
	}
	indented := ":IF .T.;\n\t:REGION B;\n\tx\n\t:ENDREGION;\n:ENDIF;\n"
	if got := formatted(t, indented, DefaultFormattingOptions()); got != indented {
		t.Errorf("an indented region changed:\n%s", got)
	}
}

// [spec diag.comment_text_after_terminator] — a whole statement after a
// comment is code, whatever name it starts with: `Step++;` and
// `Case:AddProperty(...)` run in the SSL runner. A lone `Loop;` is still a
// stranded word.
func TestCommentTextAfterTerminator_AStatementStartingWithAKeywordName(t *testing.T) {
	for line, want := range map[string]bool{"Step++;": false, "Case:AddProperty(\"Closed\", .T.);": false, "Label[1] := 5;": false, "Loop;": true} {
		got := strings.Contains(allCodes(":DECLARE Step, Case, Label, Loop;\nStep := 1;\n/* next\n   step;\n"+line+"\n:RETURN 1;\n"), "comment_text_after_terminator")
		if got != want {
			t.Errorf("%s: reported %v, want %v", line, got, want)
		}
	}
}

// [spec feature.formatting/A3] — the text of a `:LABEL` is kept as
// written, line breaks and space before its ';' too: Branch() matches it
// exactly, and `:LABEL SKIP ;` does not compile until something drops the
// space.
func TestFormat_KeepsALabelAsWritten(t *testing.T) {
	// `nil` in a label is its text, not the value (the SSL runner: "Bad
	// label content" once `:LABEL retry NIL;` met `Branch("LABEL retry nil")`).
	for _, label := range []string{":LABEL\nSKIP;", ":LABEL SKIP ;", ":LABEL\tSKIP\t;", ":LABEL  SKIP/*c;;", ":LABEL SKIP/* c;\n;", ":LABEL retry  nil;", ":LABEL go Nil now;", ":LABEL go nil  now;", ":LABEL nil;", ":LABELRETRY  LOOP;", ":LABELx\ty;"} {
		if got := formatted(t, ":PROCEDURE P;\n"+label+"\n:RETURN 1;\n:ENDPROC;\n", DefaultFormattingOptions()); !strings.Contains(got, label) {
			t.Errorf("%q changed:\n%s", label, got)
		}
	}
	// A comment before a region's `;` stays there: moved after it, it
	// became the region's first text, and GetRegion returned it.
	for _, head := range []string{":REGION Q /* the query;;", ":ENDREGION /* end;;"} {
		text := ":DECLARE s;\ns := GetRegion(\"Q\");\n:RETURN s;\n:REGION Q;\nselect 1\n:ENDREGION;\n"
		if head[1] == 'R' {
			text = strings.Replace(text, ":REGION Q;", head, 1)
		} else {
			text = strings.Replace(text, ":ENDREGION;", head, 1)
		}
		if got := formatted(t, text, DefaultFormattingOptions()); !strings.Contains(got, head) {
			t.Errorf("%q changed:\n%s", head, got)
		}
	}
}

// [spec diag.bare_logical_operator] — a bare AND before a bracket string
// (`s AND [b]`) is the operator misspelt, and its fix is offered.
func TestBareLogicalOperator_BeforeABracketString(t *testing.T) {
	for _, line := range []string{"x := s==\"a\" AND [b]==[b];", "x := [a]==[a]AND[b]==[b];"} {
		if got := allCodes(":DECLARE x, s;\ns := \"a\";\n" + line + "\n:RETURN x;\n"); got != "bare_logical_operator" {
			t.Errorf("%s: %s, want bare_logical_operator", line, got)
		}
	}
}

// [spec diag.direct_procedure_call] — `c AND NOT(c)` is two bare logical
// words, not a call of a procedure named NOT.
func TestBareNot_AfterABareAnd(t *testing.T) {
	if got := allCodes(":DECLARE c;\nc := .T.;\n:RETURN c AND NOT(c);\n"); got != "bare_logical_operator bare_logical_operator" {
		t.Errorf("got %q", got)
	}
}

// [spec diag.exitcase_last_in_branch] [spec diag.class_or_script] — a
// :REGION is text, no statement: it may follow :EXITCASE and stand before
// :CLASS (the SSL runner runs both).
func TestRegion_IsNoStatement(t *testing.T) {
	for _, text := range []string{
		":DECLARE n, s;\nn := 1;\n:BEGINCASE;\n:CASE n == 1;\ns := \"a\";\n:EXITCASE;\n:REGION R;\nx\n:ENDREGION;\n:OTHERWISE;\ns := \"b\";\n:EXITCASE;\n:ENDCASE;\n:RETURN s;\n",
		":REGION Doc;\nnotes\n:ENDREGION;\n:CLASS K1;\n:PROCEDURE Run;\n:RETURN 1;\n:ENDPROC;\n",
	} {
		if got := allCodes(text); strings.Contains(got, "exitcase_last_in_branch") || strings.Contains(got, "class_or_script") {
			t.Errorf("%q: %s", text, got)
		}
	}
	if got := allCodes(":DECLARE n;\n:BEGINCASE;\n:CASE .T.;\n:EXITCASE;\nn := 1;\n:ENDCASE;\n:RETURN n;\n"); !strings.Contains(got, "exitcase_last_in_branch") {
		t.Errorf("a statement after :EXITCASE: %s", got)
	}
}

// [spec diag.builtin_excess_arguments] [spec diag.trailing_skip_commas] —
// the compiler counts IIf's arguments, a trailing empty one too, and
// refuses any count but three: an error, and no skip-comma note saying
// the comma is harmless.
func TestIIf_MoreThanThreeArguments(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	for _, call := range []string{"IIf(.T., 1, 2,)", "IIf(.T., 1,, )", "IIf(.T., 1, 2, 3)"} {
		var codes []string
		for _, d := range GetDiagnostics(":DECLARE x;\nx := "+call+";\n:RETURN x;\n", opts) {
			codes = append(codes, d.Code)
			if d.Code == CodeBuiltinExcessArguments && d.Severity != SeverityError {
				t.Errorf("%s: %v, want an error", call, d.Severity)
			}
		}
		if got := strings.Join(codes, " "); got != "builtin_excess_arguments" {
			t.Errorf("%s: %s", call, got)
		}
	}
}

// [spec feature.diagnostics_pipeline] — a directive opens its comment (D3); one inside
// prose or an inline-code body suppresses nothing.
func TestSuppression_OnlyAtTheStartOfAComment(t *testing.T) {
	for c, want := range map[string]bool{
		"/* note: x@ssl-disable *;":                  false,
		"/* see @ssl-disable bare_logical_operator;": false,
		"/* @ssl-disable bare_logical_operator;":     true,
		"/*@ssl-disable *;":                          true,
	} {
		got := !strings.Contains(allCodes(":DECLARE b;\n"+c+"\nb := .T. AND .F.;\n:RETURN b;\n"), "bare_logical_operator")
		if got != want {
			t.Errorf("%s: suppressed %v, want %v", c, got, want)
		}
	}
	if !strings.Contains(allCodes(":BEGININLINECODE Q;\n/* @ssl-disable *;\n:ENDINLINECODE;\n:DECLARE b;\nb := .T. AND .F.;\n:RETURN b;\n"), "bare_logical_operator") {
		t.Error("a directive in an inline-code body suppressed the file")
	}
}

// [spec diag.bare_logical_operator] — a bare NOT before a bracket string
// is the operator misspelt (the SSL runner reads `NOT [b]` as a variable
// NOT: "Variable [NOT] is undefined!"), unless the file declares NOT.
func TestBareNot_BeforeABracketString(t *testing.T) {
	for _, line := range []string{"x := NOT [b] == [b];", "x := not[b];", "x := IIf(NOT [b] == [b], 1, 2);"} {
		if got := allCodes(":DECLARE x;\n" + line + "\n:RETURN x;\n"); got != "bare_logical_operator" {
			t.Errorf("%s: %q", line, got)
		}
	}
	if got := allCodes(":DECLARE x, Not;\nNot := {1};\nx := Not[1];\n:RETURN x;\n"); got != "" {
		t.Errorf("a declared Not subscripted: %q", got)
	}
}

// quickFixesOf returns the quick fixes offered for the first diagnostic of code.
func quickFixesOf(t *testing.T, text, code string) []CodeAction {
	t.Helper()
	for _, d := range GetDiagnostics(text, DefaultDiagnosticOptions()) {
		if d.Code == code {
			var out []CodeAction
			for _, a := range GetCodeActions(text, nil, nil, nil, []Diagnostic{d}, d.Range, CodeActionContext{}, false) {
				if a.Kind == "quickfix" && len(a.Diagnostics) == 1 && a.Diagnostics[0].Code == code && len(a.Edits) > 0 && !strings.HasPrefix(a.Title, "Suppress") {
					out = append(out, a)
				}
			}
			return out
		}
	}
	t.Fatalf("no %s in %q", code, text)
	return nil
}

// [spec feature.code_actions] — a fix that would drop a comment, or make a
// glued operator of what it rewrites, is not offered.
func TestFixes_KeepCommentsAndOperators(t *testing.T) {
	proc := "\n:PROCEDURE P;\n:PARAMETERS n;\n:RETURN n;\n:ENDPROC;\n"
	if got := quickFixesOf(t, ":DECLARE x;\nx := P /* why; (1);\n:RETURN x;"+proc, CodeDirectProcedureCall); len(got) != 0 {
		t.Errorf("the DoProc rewrite drops the comment: %+v", got)
	}
	if got := quickFixesOf(t, ":DECLARE x;\nx := P(1);\n:RETURN x;"+proc, CodeDirectProcedureCall); len(got) != 1 {
		t.Errorf("no DoProc rewrite for a plain call: %+v", got)
	}
	if got := quickFixesOf(t, ":DECLARE x, o;\nx := o.p.AND..T.;\n:RETURN x;\n", CodeDotPropertyAccess); len(got) != 0 {
		t.Errorf("the dot fix glues '.AND.' to the member: %+v", got)
	}
	if got := quickFixesOf(t, ":DECLARE x, o;\nx := o.p + 1;\n:RETURN x;\n", CodeDotPropertyAccess); len(got) != 1 {
		t.Errorf("no dot fix for a plain member: %+v", got)
	}
}

// [spec diag.default_after_parameters] [spec diag.parameters_first]
// [spec diag.inherit_position] — a :REGION is text, no statement: the SSL
// runner runs `:PARAMETERS a;` then a region then `:DEFAULT a, 3;`.
func TestRegion_IsNoStatementForPlacement(t *testing.T) {
	for _, text := range []string{
		":PARAMETERS a;\n:REGION R;\nselect a from t\n:ENDREGION;\n:DEFAULT a, 3;\n:RETURN a;\n",
		":REGION R;\nx\n:ENDREGION;\n:PARAMETERS a;\n:RETURN a;\n",
		":CLASS K;\n:REGION R;\nx\n:ENDREGION;\n:INHERIT Core.P;\n:PROCEDURE Run;\n:RETURN 1;\n:ENDPROC;\n",
	} {
		if got := allCodes(text); got != "" {
			t.Errorf("%q: %s", text, got)
		}
	}
	if got := allCodes(":PARAMETERS a;\n:DECLARE b;\n:DEFAULT a, 3;\n:RETURN a;\n"); !strings.Contains(got, "default_after_parameters") {
		t.Errorf("a statement between :PARAMETERS and :DEFAULT: %s", got)
	}
}

// [spec diag.datasource_default_required] — an empty item in a data
// source's own :PARAMETERS (`,,`, a leading or a trailing comma) makes the
// builder refuse the list (RunDS: "Incorrect syntax in :PARAMETERS"), in
// an SSL and in a SQL data source.
func TestDataSource_EmptyParameterItem(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for _, head := range []string{":PARAMETERS nA := 1,, nB := 2;", ":PARAMETERS nA := 1, nB := 2,;", ":PARAMETERS , nA := 1;"} {
		for _, body := range []string{"\n:RETURN nA;\n", "\nSELECT @nA FROM t"} {
			n := 0
			for _, d := range GetDiagnostics(head+body, opts) {
				if d.Code == CodeDatasourceDefaultRequired {
					n++
				}
			}
			if n != 1 {
				t.Errorf("%q: %d datasource_default_required, want 1", head+body, n)
			}
		}
	}
	for _, d := range GetDiagnostics(":PARAMETERS nA := 1, nB := {1, 2};\n:RETURN nA;\n", opts) {
		t.Errorf("a correct list: %s", d.Code)
	}
}

// [spec diag.inherit_position] — a comment between :CLASS and its name is
// no statement before :INHERIT (the SSL runner builds the class).
func TestInherit_AfterACommentInTheClassStatement(t *testing.T) {
	for _, head := range []string{":CLASS /* the kid; Kid;", ":CLASS /* the kid;\nKid;"} {
		if got := allCodes(head + "\n:INHERIT Cls.Par;\n:PROCEDURE Go;\n:RETURN 1;\n:ENDPROC;\n"); strings.Contains(got, "inherit_position") {
			t.Errorf("%q: %s", head, got)
		}
	}
	if got := allCodes(":CLASS Kid;\n:DECLARE a;\n:INHERIT Cls.Par;\n"); !strings.Contains(got, "inherit_position") {
		t.Errorf("a statement before :INHERIT: %s", got)
	}
}

// [spec diag.trailing_skip_commas] — Eval passes a trailing skipped slot
// on to its code block, which counts it: the SSL runner gives "none" for
// the call below and fails without the comma, so it is not reported.
func TestTrailingSkipCommas_NotOnEval(t *testing.T) {
	src := ":DECLARE x;\nx := Eval({|a, b| IIf(Empty(b), \"none\", b)}, 1,);\n:RETURN x;\n"
	if got := diagsWithCode(GetDiagnostics(src, atomOpts(false)), CodeTrailingSkipCommas); len(got) != 0 {
		t.Errorf("Eval: %+v", got)
	}
	if got := diagsWithCode(GetDiagnostics(":DECLARE x;\nx := Len(\"ab\",);\n:RETURN x;\n", atomOpts(false)), CodeTrailingSkipCommas); len(got) != 1 {
		t.Errorf("Len: %+v, want one", got)
	}
}

// [spec feature.rename] [spec diag.undeclared_variable] — a procedure that
// reads a name it does not declare reads the own variable of the procedure
// that calls it (the SSL runner: "6/2" for one callee called from a
// procedure with its own `x` and from the script body). A rename that
// splits the two is refused from either side, when the caller reaches the
// reader through calls in the file; it goes ahead when no call joins them
// or a procedure in between declares its own.
func TestRename_ACallersVariableFromEitherSide(t *testing.T) {
	refused := map[string]string{
		"from the reader":                ":PROCEDURE Outer;\n:DECLARE x;\nx := 5;\n:RETURN DoProc(\"Inner\");\n:ENDPROC;\n:PROCEDURE Inner;\n:RETURN |@x + 1;\n:ENDPROC;\n",
		"an assignment in the callee":    ":PROCEDURE A;\n:DECLARE z;\nz := 1;\nDoProc(\"B\");\n:RETURN z;\n:ENDPROC;\n:PROCEDURE B;\n|@z := 7;\n:ENDPROC;\n",
		"two levels down, in a block":    ":PROCEDURE Outer;\n:DECLARE w;\nw := 9;\n:RETURN Mid();\n:ENDPROC;\n:PROCEDURE Mid;\n:RETURN ExecFunction(\"Lab.Dyn.Deep\");\n:ENDPROC;\n:PROCEDURE Deep;\n:RETURN Eval({|q| |@w * q}, 2);\n:ENDPROC;\n",
		"a class method":                 ":CLASS K;\n:PROCEDURE Outer;\n:DECLARE x;\nx := 5;\n:RETURN Me:Inner();\n:ENDPROC;\n:PROCEDURE Inner;\n:RETURN |@x + 1;\n:ENDPROC;\n",
		"a :PUBLIC the caller hides":     ":PUBLIC x;\nx := 1;\n:PROCEDURE Outer;\n:DECLARE x;\nx := 5;\n:RETURN DoProc(\"Inner\");\n:ENDPROC;\n:PROCEDURE Inner;\n:RETURN x + 1;\n:ENDPROC;\n:RETURN |@x;\n",
		"a call by a name in a variable": ":PROCEDURE Outer;\n:PARAMETERS sWhich;\n:DECLARE |@x;\nx := 5;\n:RETURN DoProc(sWhich);\n:ENDPROC;\n:PROCEDURE Inner;\n:RETURN x + 1;\n:ENDPROC;\n",
	}
	for what, text := range refused {
		if got := renamed(t, text, "y"); got != "" {
			t.Errorf("%s: renamed, want a refusal:\n%s", what, got)
		}
	}
	accepted := map[string]string{
		"no call joins them":         ":PROCEDURE O3;\n:DECLARE |@x3;\nx3 := 5;\n:RETURN 3;\n:ENDPROC;\n:PROCEDURE Other3;\n:DECLARE x3;\nx3 := 1;\n:RETURN DoProc(\"I3\");\n:ENDPROC;\n:PROCEDURE I3;\n:RETURN x3 + 1;\n:ENDPROC;\n",
		"one in between has its own": ":PROCEDURE Outer;\n:DECLARE |@x;\nx := 5;\n:RETURN Mid();\n:ENDPROC;\n:PROCEDURE Mid;\n:DECLARE x;\nx := 100;\n:RETURN Inner();\n:ENDPROC;\n:PROCEDURE Inner;\n:RETURN x + 1;\n:ENDPROC;\n",
	}
	for what, text := range accepted {
		if got := renamed(t, text, "y"); got == "" {
			t.Errorf("%s: refused, want the rename", what)
		}
	}
}

// [spec diag.dot_property_access] — the fix of `o.Name.Length` takes both
// dots, so no second Fix All is needed; a dot before .AND. stays.
func TestDotFix_TakesTheWholeChain(t *testing.T) {
	text := ":DECLARE x, o;\no := CreateUdObject();\nx := o.Name.Length;\n:RETURN x;\n"
	got := quickFixesOf(t, text, CodeDotPropertyAccess)
	if len(got) != 1 {
		t.Fatalf("fixes: %+v", got)
	}
	fixed := applyProviderEdits(t, text, got[0].Edits)
	if !strings.Contains(fixed, "x := o:Name:Length;") {
		t.Errorf("got:\n%s", fixed)
	}
	if left := diagsWithCode(GetDiagnostics(fixed, DefaultDiagnosticOptions()), CodeDotPropertyAccess); len(left) != 0 {
		t.Errorf("left after the fix: %+v", left)
	}
}

// [spec diag.array_index_whole_number] — a division of signed literals
// that comes out whole indexes fine (the SSL runner gives 6 for the two
// below); one that does not is still reported.
func TestArrayIndex_SignedLiteralQuotient(t *testing.T) {
	if got := allCodes(":DECLARE a;\na := {1,2};\n:RETURN a[-4 / -2] + a[(-4) / (-2)];\n"); got != "" {
		t.Errorf("whole quotients: %s", got)
	}
	if got := allCodes(":DECLARE a;\na := {1,2};\n:RETURN a[-3 / 2];\n"); got != "array_index_whole_number" {
		t.Errorf("a fractional quotient: %q", got)
	}
}

// [spec fmt.semicolon_enforcement] — a :BEGINCASE whose own `;` stands on
// a later line gets no second one, which would be an empty statement
// before the first :CASE ("Expected :, found ;" in the SSL runner).
func TestFormat_BeginCaseWithItsSemicolonBelow(t *testing.T) {
	for _, head := range []string{":BEGINCASE\n;", ":BEGINCASE /* note;\n;"} {
		got := formatted(t, ":DECLARE s;\ns := 1;\n"+head+"\n:CASE s == 1;\ns := 2;\n:EXITCASE;\n:ENDCASE;\n:RETURN s;\n", DefaultFormattingOptions())
		if strings.Contains(got, ":BEGINCASE;") || strings.Count(got, ";\n") != strings.Count(head+"\n:CASE s == 1;\ns := 2;\n:EXITCASE;\n:ENDCASE;\n:RETURN s;\n:DECLARE s;\ns := 1;\n", ";\n") {
			t.Errorf("%q:\n%s", head, got)
		}
	}
	if got := formatted(t, ":DECLARE s;\ns := 1;\n:BEGINCASE\n:CASE s == 1;\ns := 2;\n:ENDCASE;\n:RETURN s;\n", DefaultFormattingOptions()); !strings.Contains(got, ":BEGINCASE;") {
		t.Errorf("a :BEGINCASE with no `;` gets none:\n%s", got)
	}
}

// [spec feature.rename] [spec diag.undeclared_variable] — reads the call
// graph alone does not show: a `?name?` placeholder or a code block outside
// every procedure (read where it runs), a target built with `+`, a call in
// a code block the declarer runs, and a :DECLARE after a call or a read.
// Each rename below breaks the code in the SSL runner, and is refused.
func TestRename_FreeReadsTheCallsDoNotShow(t *testing.T) {
	for what, text := range map[string]string{
		"a script-level placeholder":                                 ":DECLARE sSql;\nsSql := \"select ?nId? * 2 as v\";\n:PROCEDURE Load;\n:PARAMETERS |@nId;\n:DECLARE a;\na := SQLExecute(sSql);\n:RETURN a[1][1];\n:ENDPROC;\n:RETURN DoProc(\"Load\", {21});\n",
		"a script-level code block":                                  ":DECLARE bTwice;\nbTwice := {|z| nId * 2};\n:PROCEDURE Load;\n:PARAMETERS |@nId;\n:RETURN Eval(bTwice, 0);\n:ENDPROC;\n:RETURN DoProc(\"Load\", {21});\n",
		"the script's variable, a placeholder and a procedure's own": ":DECLARE |@nLim, sSql;\nnLim := 1;\nsSql := \"select ?nLim? as v\";\n:PROCEDURE Run;\n:DECLARE nLim;\nnLim := 9;\n:RETURN SQLExecute(sSql);\n:ENDPROC;\n:RETURN DoProc(\"Run\");\n",
		"a target built with +":                                      ":PROCEDURE Decl;\n:PARAMETERS sKind;\n:DECLARE |@x;\nx := 7;\n:RETURN DoProc(\"Handle\" + sKind);\n:ENDPROC;\n:PROCEDURE HandleA;\n:RETURN x;\n:ENDPROC;\n",
		"a call in a block the declarer runs":                        ":DECLARE bF;\nbF := {|z| DoProc(\"Reader\")};\n:PROCEDURE Decl;\n:DECLARE |@x;\nx := 7;\n:RETURN Eval(bF, 0);\n:ENDPROC;\n:PROCEDURE Reader;\n:RETURN x;\n:ENDPROC;\n",
		"a :DECLARE after the call":                                  ":PROCEDURE Decl;\n:DECLARE |@x;\nx := 7;\n:RETURN DoProc(\"Mid\");\n:ENDPROC;\n:PROCEDURE Mid;\n:DECLARE n;\nn := DoProc(\"Reader\");\n:DECLARE x;\nx := 1;\n:RETURN n;\n:ENDPROC;\n:PROCEDURE Reader;\n:RETURN x;\n:ENDPROC;\n",
		"a :DECLARE after the read, from the caller":                 ":PROCEDURE Decl;\n:DECLARE |@x;\nx := 7;\n:RETURN DoProc(\"Reader\");\n:ENDPROC;\n:PROCEDURE Reader;\n:DECLARE n;\nn := x;\n:DECLARE x;\n:RETURN n;\n:ENDPROC;\n",
		"the script's, read before a procedure declares its own":     ":DECLARE |@x;\nx := 1;\n:PROCEDURE P;\n:DECLARE n;\nn := x;\n:DECLARE x;\n:RETURN n;\n:ENDPROC;\n:RETURN DoProc(\"P\");\n",
		"a :DECLARE after the read, from the reader":                 ":PROCEDURE Decl;\n:DECLARE x;\nx := 7;\n:RETURN DoProc(\"Reader\");\n:ENDPROC;\n:PROCEDURE Reader;\n:DECLARE n;\nn := x;\n:DECLARE |@x;\n:RETURN n;\n:ENDPROC;\n",
	} {
		if got := renamed(t, text, "yy"); got != "" {
			t.Errorf("%s: renamed, want a refusal:\n%s", what, got)
		}
	}
	// A placeholder in a procedure that does not declare the name reads it
	// through that procedure's callers: one that never reaches it renames.
	if got := renamed(t, ":PROCEDURE A;\n:DECLARE |@sId;\nsId := \"1\";\n:RETURN 1;\n:ENDPROC;\n:PROCEDURE B;\n:RETURN SQLExecute(\"select ?sId? as v\");\n:ENDPROC;\n", "sKey"); got == "" {
		t.Error("a placeholder in a procedure no caller of it declares: refused, want the rename")
	}
	// A :PUBLIC declared in a procedure is the script's variable.
	if got := renamed(t, ":PROCEDURE SetPub;\n:PUBLIC |@gZ;\ngZ := 5;\n:ENDPROC;\n:PROCEDURE ReadIt;\n:RETURN gZ;\n:ENDPROC;\n", "gY"); strings.Count(got, "gY") != 3 {
		t.Errorf("a :PUBLIC in a procedure: %q", got)
	}
	// A placeholder in the procedure that has the name reads that one.
	if got := renamed(t, ":PROCEDURE Load;\n:PARAMETERS |@nId;\n:RETURN SQLExecute(\"select ?nId? as v\");\n:ENDPROC;\n", "nKey"); !strings.Contains(got, "?nKey?") {
		t.Errorf("a placeholder in its own procedure: %q", got)
	}
}

// [spec diag.bare_logical_operator] — after a bare AND or OR written after
// an operand, or a bare NOT spaced from it, `[...]` is a bracket string,
// as after .AND.: nothing inside it is reported, and Fix All leaves it. A
// variable named `and` still indexes (the SSL runner gives 5).
func TestBareLogicalOperator_BracketStringAfterIt(t *testing.T) {
	for _, line := range []string{"x := a AND [x AND y] == s;", "x := a OR [x.y] == s;", "x := NOT [x AND y] == s;"} {
		if got := allCodes(":DECLARE a, s, x;\na := .T.;\ns := \"x\";\n" + line + "\n:RETURN x;\n"); got != "bare_logical_operator" {
			t.Errorf("%q: %s", line, got)
		}
	}
	if got := formatted(t, ":DECLARE a, x;\nx := a AND [a<>b,c];\n:RETURN x;\n", DefaultFormattingOptions()); !strings.Contains(got, "[a<>b,c]") {
		t.Errorf("the bracket string is respaced:\n%s", got)
	}
	if got := allCodes(":DECLARE and, x;\nand := {5};\nx := and[1];\n:RETURN x;\n"); got != "" {
		t.Errorf("a variable named and: %s", got)
	}
}

// [spec diag.bare_logical_operator] [spec diag.me_outside_class] — the name
// of a :LABEL, :REGION or :BEGININLINECODE is text, not an expression:
// `:LABEL SKIP AND EXIT;` and `:REGION Me;` run in the SSL runner.
func TestStatementNames_AreNoExpressions(t *testing.T) {
	for _, text := range []string{
		":DECLARE n;\nn := 1;\n:LABEL SKIP AND EXIT;\nn := n + 1;\n:RETURN n;\n",
		":LABEL Me;\n:RETURN 1;\n",
		":LABEL Base;\n:RETURN 1;\n",
		":REGION Me;\nx\n:ENDREGION;\n:RETURN 1;\n",
	} {
		for _, code := range []string{"bare_logical_operator", "me_outside_class", "base_standalone"} {
			if got := allCodes(text); strings.Contains(got, code) {
				t.Errorf("%q: %s", text, got)
			}
		}
	}
	if got := allCodes(":REGION A B;\ntext\n:ENDREGION;\n"); !strings.Contains(got, "unexpected_token") {
		t.Errorf("a region with two names: %s", got)
	}
}

// [spec diag.datasource_default_required] — the data source builder cuts
// :PARAMETERS at the first ';' at depth 0, a comment's included, and the
// cut item needs ':=' with a value: `sB := "a" + /* c;` then `"b";` runs
// (RunDS gives 'ab'), `, /* c;` does not, nor a ';' inside brackets.
func TestDataSource_CommentInsideALastDefault(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	count := func(head string) int {
		n := 0
		for _, d := range GetDiagnostics(head+"\n:RETURN 1;\n", opts) {
			if d.Code == CodeDatasourceDefaultRequired {
				n++
			}
		}
		return n
	}
	for _, head := range []string{`:PARAMETERS nA := 1, sB := "a" + /* c; "b";`, `:PARAMETERS nA := 1, sB := "ab" /* c; ;`, `:PARAMETERS nA := 1, sB := Upper(/* c; "ab");`} {
		if n := count(head); n != 0 {
			t.Errorf("%q: %d, want none", head, n)
		}
	}
	for _, head := range []string{`:PARAMETERS nA := 1, /* c; sB := "ab";`, ":PARAMETERS nLab := 1, /* the lab;\nnB := 2;",
		// The rest holds the list's next item, or there is no value: RunDS
		// fails each.
		":PARAMETERS nLab := 1 /* the lab;\n, nDays := 2;", ":PARAMETERS nLab := /* the lab;\n1, nDays := 2;",
		// The rest goes on with the value, but not as code (RunDS:
		// "Expected expression, found /", "Expected ;, found z").
		":PARAMETERS nA := /* a;b */ 3;", ":PARAMETERS nA := 1 + /* x;y */ 2;", ":PARAMETERS nA := /* x;y z */ 2;",
		":PARAMETERS nA := /* x;- */ 2;", ":PARAMETERS nA := /* x;y 2;", ":PARAMETERS nA :=\n/* x;y */ 2;",
		// One begun in a name that SSL ends past its `:=` takes the ','
		// the builder writes after the name ("Expected IDENT, found :").
		`:PARAMETERS /* [x */ nA := 1, sB := "x;y", sF := /* "q */ [p;q];`} {
		if n := count(head); n != 1 {
			t.Errorf("%q: %d, want one", head, n)
		}
	}
	// A `*/` after the `;` is the one thing wrong, and has its own finding
	// (diag.comment_text_after_terminator).
	for _, head := range []string{":PARAMETERS nA := 1, nC := /* c; */ 3;", ":PARAMETERS nA := 1, nC := 3 /* c; */ ;"} {
		if got := codeList(GetDiagnostics(head+"\n:RETURN 1;\n", opts)); got != CodeCommentTextAfterTerminator {
			t.Errorf("%q: got %s", head, got)
		}
	}
	for _, head := range []string{":PARAMETERS nA := 1, nB := Max(2 /* c; , 3);", ":PARAMETERS nA := 1 /* c;\n;", ":PARAMETERS nA := 1, nB := /* c; 2;"} {
		if n := count(head); n != 0 {
			t.Errorf("%q: %d, want none", head, n)
		}
	}
	// In SQL the rest is no SQL: every such comment fails, the last
	// default's too; a closed one the builder skips.
	sql := DefaultDiagnosticOptions()
	sql.IsDataSourceFile = true
	for head, want := range map[string]int{":PARAMETERS nA := 1, nB := 2 /* days;\n;": 1, ":PARAMETERS sS := \"A\" /* status;,\nnLab := 1;": 1, ":PARAMETERS nA := 1, nB := 2 /* c; */ ;": 0} {
		n := 0
		for _, d := range GetDiagnostics(head+"\nSELECT @nA AS v\n", sql) {
			if d.Code == CodeDatasourceDefaultRequired {
				n++
			}
		}
		if n != want {
			t.Errorf("SQL %q: %d, want %d", head, n, want)
		}
	}
}

// [spec diag.array_index_whole_number] — a fraction with a sign before it
// is no whole number either; another procedure's variable of the name
// does not make a 0 index a .NET one (both fail in the SSL runner).
func TestArrayIndex_SignedFractionAndAnotherProceduresVariable(t *testing.T) {
	for _, index := range []string{"-1.5", "-(1.5)", "(-1.5)"} {
		if got := allCodes(":DECLARE a;\na := {1, 2};\n:RETURN a[" + index + "];\n"); !strings.Contains(got, "array_index_whole_number") {
			t.Errorf("a[%s]: %s", index, got)
		}
	}
	text := ":PROCEDURE P1;\n:PARAMETERS o;\n:DECLARE aRows;\naRows := o:GetRows();\n:RETURN aRows;\n:ENDPROC;\n:PROCEDURE P2;\n:PARAMETERS aRows;\n:RETURN aRows[0];\n:ENDPROC;\n"
	// Read without a declaration of its own, too: P1's is not P2's.
	bare := strings.Replace(text, ":PROCEDURE P2;\n:PARAMETERS aRows;\n", ":PROCEDURE P2;\n", 1)
	if got := allCodes(bare); !strings.Contains(got, "zero_based_array_index") || bare == text {
		t.Errorf("aRows[0] in P2, undeclared: %s, want the error", got)
	}
	if got := allCodes(text); !strings.Contains(got, "zero_based_array_index") {
		t.Errorf("aRows[0] in P2: %s, want the error", got)
	}
	// The procedure's own .NET value keeps its advisory.
	own := ":PROCEDURE P1;\n:PARAMETERS o;\n:DECLARE aRows;\naRows := o:GetRows();\n:RETURN aRows[0];\n:ENDPROC;\n"
	for _, d := range GetDiagnostics(own, DefaultDiagnosticOptions()) {
		if d.Code == CodeZeroBasedArrayIndex && d.Severity == SeverityError {
			t.Error("aRows[0] of its own .NET value: an error, want the advisory")
		}
	}
}

// [spec diag.inherit_position] — an inline-code block between :CLASS and
// :INHERIT is text, no statement (the SSL runner makes the object).
func TestInherit_AfterAnInlineCodeBlock(t *testing.T) {
	if got := allCodes(":CLASS K;\n:BEGININLINECODE I;\nnX := 1;\n:ENDINLINECODE;\n:INHERIT C.Base;\n:PROCEDURE Run;\n:RETURN 1;\n:ENDPROC;\n"); strings.Contains(got, "inherit_position") {
		t.Errorf("got %s", got)
	}
}

// [spec feature.rename] — within one file: a two-part ExecFunction target
// ("W.Inner") is a call; a placeholder or code block a procedure passes to
// one with its own variable of the name is read there; a :DECLARE in a
// branch that does not run hides nothing; and a free read renamed alone is
// cut from the variable it takes. The SSL runner fails or changes each.
func TestRename_CallsAndBindingsTheGraphMissed(t *testing.T) {
	head := ":DECLARE nR;\nnR := DoProc(\"Outer\");\n:RETURN nR;\n"
	for _, c := range []struct{ what, text, at string }{
		{"a two-part target", head + ":PROCEDURE Outer;\n:DECLARE nX;\nnX := 1;\nExecFunction(\"W.Inner\");\n:RETURN nX;\n:ENDPROC;\n:PROCEDURE Inner;\nnX := nX + 41;\n:RETURN nX;\n:ENDPROC;\n", "nX;"},
		{"a code block passed down", head + ":PROCEDURE Outer;\n:DECLARE nX, b;\nnX := 1;\nb := {|z| nX + z};\n:RETURN DoProc(\"Runner\", {b}) * 1000 + nX;\n:ENDPROC;\n:PROCEDURE Runner;\n:PARAMETERS bB;\n:DECLARE nX;\nnX := 100;\n:RETURN Eval(bB, 1);\n:ENDPROC;\n", "nX, b"},
		{"the runner of the code block", head + ":PROCEDURE Outer;\n:DECLARE nX, b;\nnX := 1;\nb := {|z| nX + z};\n:RETURN DoProc(\"Runner\", {b}) * 1000 + nX;\n:ENDPROC;\n:PROCEDURE Runner;\n:PARAMETERS bB;\n:DECLARE nX;\nnX := 100;\n:RETURN Eval(bB, 1);\n:ENDPROC;\n", "nX;\nnX := 100"},
		{"a :DECLARE in a branch", head + ":PROCEDURE Outer;\n:DECLARE nX;\nnX := 1;\n:RETURN DoProc(\"Mid\") + nX;\n:ENDPROC;\n:PROCEDURE Mid;\n:IF .F.;\n:DECLARE nX;\n:ENDIF;\n:RETURN DoProc(\"Inner\");\n:ENDPROC;\n:PROCEDURE Inner;\n:RETURN nX + 41;\n:ENDPROC;\n", "nX;\nnX := 1"},
		{"a free read alone", ":PROCEDURE Other;\n:DECLARE nX;\nnX := 5;\n:RETURN nX;\n:ENDPROC;\n:PROCEDURE Inner;\nnX := nX + 41;\n:RETURN nX;\n:ENDPROC;\n", "nX := nX"},
	} {
		i := strings.Index(c.text, c.at)
		if i < 0 {
			t.Fatalf("%s: no %q", c.what, c.at)
		}
		if got := renamed(t, c.text[:i]+"|@"+c.text[i:], "nY"); got != "" {
			t.Errorf("%s: accepted, want a refusal:\n%s", c.what, got)
		}
	}
}

// [spec feature.rename] — a placeholder a built-in function runs where it
// stands goes nowhere: renaming the local of a procedure that runs its own
// SQL, and calls another with its own variable of the name, is accepted.
func TestRename_APlaceholderRunWhereItStands(t *testing.T) {
	text := ":PROCEDURE A;\n:DECLARE |@sId, a;\nsId := \"1\";\na := SQLExecute(\"select x from t where id = ?sId?\", \"DB\");\nDoProc(\"B\");\n:RETURN a;\n:ENDPROC;\n:PROCEDURE B;\n:DECLARE sId;\nsId := \"2\";\n:RETURN sId;\n:ENDPROC;\n"
	if got := renamed(t, text, "sKey"); got == "" {
		t.Error("refused, want the rename")
	}
}

// [spec diag.bare_logical_operator] [spec feature.code_actions/A13] — a bare
// NOT before a comparison negates the comparison: Fix All writes `.NOT.`
// around it in parentheses. `.NOT. n == 1` fails in the SSL runner (".NOT.
// is not implemented on type: SSLDouble"), and with literals it is a new
// error.
func TestBareNot_FixParenthesizesTheComparison(t *testing.T) {
	for src, want := range map[string]string{
		":DECLARE n;\nn := 2;\n:IF NOT n == 1;\nn := 3;\n:ENDIF;\n":                     ":IF .NOT. (n == 1);",
		":DECLARE a, r;\na := .T.;\nr := a AND \"x\" == \"x\" OR NOT \"y\" == \"z\";\n": `r := a .AND. "x" == "x" .OR. .NOT. ("y" == "z");`,
		":DECLARE a, r;\na := .T.;\nr := NOT a;\n":                                      "r := .NOT. a;",
		":DECLARE a, r;\na := .T.;\nr := Len(NOT a == .F., 1);\n":                       "Len(.NOT. (a == .F.), 1);",
		":DECLARE n, s;\nn := 3;\n:IF NOT -n > 0;\ns := 1;\n:ENDIF;\n":                  ":IF .NOT. (-n > 0);",
	} {
		diags := GetDiagnostics(src, DefaultDiagnosticOptions())
		actions := GetCodeActions(src, nil, nil, nil, diags, Range{}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
		if len(actions) != 1 {
			t.Fatalf("%q: %d fix-all actions", src, len(actions))
		}
		got := applyProviderEdits(t, src, actions[0].Edits)
		if !strings.Contains(got, want) {
			t.Errorf("got:\n%s\nwant it to hold %q", got, want)
		}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Code == CodeParenthesizeNegatedComparison {
				t.Errorf("%q: %s after Fix All", got, d.Code)
			}
		}
	}
}

// [spec diag.datasource_default_required] — the builder reads the file's
// text for its first :PARAMETERS, a :REGION body's among it (RunDS: "No
// default value for one or more parameters"); one after the data
// source's own is plain text.
func TestDataSource_ParametersInARegionFirst(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for text, want := range map[string]int{
		":REGION R;\n:PARAMETERS x;\n:ENDREGION;\n:PARAMETERS nA := 1;\n:RETURN nA;\n": 1,
		":PARAMETERS nA := 1;\n:REGION R;\n:PARAMETERS x;\n:ENDREGION;\n:RETURN nA;\n": 0,
	} {
		n := 0
		for _, d := range GetDiagnostics(text, opts) {
			if d.Code == CodeDatasourceDefaultRequired {
				n++
				if d.Range.Start.Line != 1 || !strings.Contains(d.Message, "':REGION' body") {
					t.Errorf("%q: %q on line %d, want the region's :PARAMETERS named", text, d.Message, d.Range.Start.Line)
				}
			}
		}
		if n != want {
			t.Errorf("%q: %d, want %d", text, n, want)
		}
	}
}

// [spec feature.rename] — a :DECLARE in a block may not run: the reads
// after it may take the caller's or the script's variable, from either
// side of a rename (the SSL runner: 41 before, "Variable [v] is
// undefined!" after).
func TestRename_ADeclareThatMayNotRun(t *testing.T) {
	text := ":DECLARE v, r;\nv := 41;\nr := DoProc(\"B\", {.F.});\n:RETURN r;\n:PROCEDURE B;\n:PARAMETERS bNew;\n:IF bNew;\n\t:DECLARE v;\n\tv := 1;\n:ENDIF;\n:RETURN v;\n:ENDPROC;\n"
	for _, at := range []string{"v, r", "v;\n\tv := 1"} {
		i := strings.Index(text, at)
		if got := renamed(t, text[:i]+"|@"+text[i:], "zqNew"); got != "" {
			t.Errorf("from %q: accepted, want a refusal:\n%s", at, got)
		}
	}
}

// [spec feature.rename] — what another script finds unbound: a read in a
// procedure before its :DECLARE, or after one in a block; a read outside
// every procedure of a name the script declares nowhere there.
func TestUnboundNames(t *testing.T) {
	text := ":DECLARE g;\ng := u;\n:PROCEDURE A;\n:PARAMETERS p;\n:DECLARE a;\na := p + w;\nw := 1;\n:DECLARE w;\n:IF .T.;\n\t:DECLARE c;\n:ENDIF;\n:IF .T.;\n\t:DECLARE e, k;\n\tk := 1;\n:ELSE;\n\ta := e;\n:ENDIF;\n:RETURN a + c + g;\n:ENDPROC;\n"
	tokens := lexer.NewLexer(text).Tokenize()
	procs, vars := parsedSymbols(text)
	got, _ := UnboundNames(tokens, procs, vars)
	for name, want := range map[string]bool{"g": true, "u": true, "p": false, "a": false, "w": true, "c": true, "e": true, "k": false} {
		if (got[name] != 0) != want {
			t.Errorf("%s: %v, want %v (all: %v)", name, got[name], want, got)
		}
	}
}

// [spec feature.rename] — strings joined into a built-in's argument, in
// grouping parentheses or not, are read where the built-in runs them:
// their names are no names passed on, as those joined into what DoProc
// hands another procedure are.
func TestUnboundNames_JoinedIntoABuiltinsArgument(t *testing.T) {
	text := ":DECLARE r;\nr := SQLExecute(\"select ?nQ? \" + \"as x\");\nr := SQLExecute((\"select ?nR? \" + \"as x\"));\nr := DoProc(\"P\", {\"select ?nS? \" + \"as x\"});\n:RETURN r;\n"
	tokens := lexer.NewLexer(text).Tokenize()
	procs, vars := parsedSymbols(text)
	got, _ := UnboundNames(tokens, procs, vars)
	for name, passed := range map[string]bool{"nq": false, "nr": false, "ns": true} {
		if got[name]&UnboundRead == 0 || (got[name]&UnboundPassed != 0) != passed {
			t.Errorf("%s: %v, want read and passed on %v", name, got[name], passed)
		}
	}
}

// [spec feature.rename] — a code block one procedure returns runs where
// its caller passes it: B runs C's block under A, and reads A's v (the SSL
// runner: 41, and "Variable [v] is undefined!" after either rename).
func TestRename_ABlockReturnedAndRunElsewhere(t *testing.T) {
	text := ":DECLARE r;\nr := DoProc(\"A\");\n:RETURN r;\n:PROCEDURE A;\n:DECLARE v;\nv := 41;\n:RETURN DoProc(\"B\", {DoProc(\"C\")});\n:ENDPROC;\n:PROCEDURE B;\n:PARAMETERS b;\n:RETURN Eval(b, 0);\n:ENDPROC;\n:PROCEDURE C;\n:DECLARE v;\nv := 7;\n:RETURN {|x| v};\n:ENDPROC;\n"
	for _, at := range []string{"v;\nv := 41", "v;\nv := 7"} {
		i := strings.Index(text, at)
		if got := renamed(t, text[:i]+"|@"+text[i:], "zqNew"); got != "" {
			t.Errorf("from %q: accepted, want a refusal:\n%s", at, got)
		}
	}
}

// [spec feature.rename] — a read in the branch of a nested :DECLARE, after
// it, has that variable: the procedure's own is renamed with it.
func TestRename_ADeclareInABranchBindsTheBranch(t *testing.T) {
	text := ":PROCEDURE A;\n:DECLARE v;\nv := 1;\n:RETURN DoProc(\"B\");\n:ENDPROC;\n:PROCEDURE B;\n:IF .T.;\n\t:DECLARE v;\n\tv := 2;\n\t:RETURN v;\n:ELSE;\n\t:RETURN 0;\n:ENDIF;\n:ENDPROC;\n"
	i := strings.Index(text, "v;\n\tv := 2")
	if got := renamed(t, text[:i]+"|@"+text[i:], "zqNew"); !strings.Contains(got, ":RETURN zqNew;") || !strings.Contains(got, ":DECLARE v;\nv := 1") {
		t.Errorf("B's own, read in its branch: %q, want B's three edited and A's kept", got)
	}
	tokens := lexer.NewLexer(text).Tokenize()
	procs, vars := parsedSymbols(text)
	if got, _ := UnboundNames(tokens, procs, vars); got["v"] != 0 {
		t.Error("UnboundNames: v counted free, want bound everywhere it is read")
	}
}

// [spec feature.formatting] — .T., .F. and NIL starting the next line are
// a keyword's operand: a `;` added after `:RETURN` made it return nothing
// (the SSL runner: True before, ” after), and after `:IF` a compile error.
func TestFormat_AnOperandOnTheNextLineThatIsAValue(t *testing.T) {
	for _, text := range []string{":PROCEDURE A;\n:RETURN\n\t.F.;\n:ENDPROC;\n", ":PROCEDURE A;\n:RETURN /* enough;\n\t.T.;\n:ENDPROC;\n", ":IF\n.T.;\n:ENDIF;\n", ":WHILE\nNIL == NIL;\n:ENDWHILE;\n"} {
		if got := formatted(t, text, DefaultFormattingOptions()); strings.Contains(got, ":RETURN;") || strings.Contains(got, ":IF;") || strings.Contains(got, ":WHILE;") {
			t.Errorf("%q formatted to %q: the operand is cut off", text, got)
		}
	}
}

// [spec diag.unexpected_token] [spec diag.comment_text_after_terminator]
// — a statement may start with a value; one that then does not parse is
// reported, as the rest of a comment a `;` ended (the SSL runner:
// "Expected ;, found when"). One that parses is no finding.
func TestStatement_StartingWithAValue(t *testing.T) {
	for text, want := range map[string]string{
		"/* Returns the row count; 0 when the table is empty;\n:RETURN 0;\n": "comment_text_after_terminator",
		"/* Result; .T. when saved, .F. otherwise;\n:RETURN 0;\n":            "comment_text_after_terminator",
		"5 when;\n:RETURN 0;\n":                "unexpected_token",
		"\"x\" y;\n:RETURN 0;\n":               "unexpected_token",
		"{1} when;\n:RETURN 0;\n":              "unexpected_token",
		"NIL when;\n:RETURN 0;\n":              "unexpected_token",
		"5;\n\"x\";\n.T.;\n{1};\n:RETURN 0;\n": "",
	} {
		if got := allCodes(text); got != want {
			t.Errorf("%q: %q, want %q", text, got, want)
		}
	}
}

// [spec diag.default_on_declare_line] [spec diag.unexpected_token] — a
// value .F., .T. or NIL ends no :DEFAULT pair, and is no keyword in a
// declaration list: the misspelled target after it is reported (the SSL
// runner: "Symbol: nTrys is not defined"), and an initializer has its
// one finding.
func TestDefault_TargetAfterAValue(t *testing.T) {
	if got := allCodes(":PROCEDURE Send;\n:PARAMETERS sTo, bUrgent, nTries;\n:DEFAULT bUrgent, .F., nTrys, 3;\n:RETURN nTries;\n:ENDPROC;\n"); got != "default_on_declare_line" {
		t.Errorf(":DEFAULT after .F.: %q, want default_on_declare_line", got)
	}
	if got := allCodes(":DECLARE x := .T., y;\n:RETURN x;\n"); got != "declare_initializer" {
		t.Errorf(":DECLARE x := .T.: %q, want declare_initializer alone", got)
	}
}

// [spec feature.rename] — a code block or `?name?` string written in a
// procedure that does not have the name, passed to one that does, reads
// that one's (the SSL runner: 10, then "Variable [nX] is undefined!").
func TestRename_AFreeBlockPassedDown(t *testing.T) {
	for _, made := range []string{"bB := {|a| nX * a};", "bB := \"SELECT ?nX? AS V\";"} {
		text := ":PROCEDURE Outer;\n\t:PARAMETERS bBlk;\n\t:DECLARE nX;\n\tnX := 5;\n\t:RETURN Eval(bBlk, 2);\n:ENDPROC;\n:PROCEDURE Caller;\n\t:DECLARE bB;\n\t" + made + "\n\t:RETURN DoProc(\"Outer\", {bB});\n:ENDPROC;\n:RETURN DoProc(\"Caller\");\n"
		i := strings.Index(text, "nX;")
		if got := renamed(t, text[:i]+"|@"+text[i:], "nY"); got != "" {
			t.Errorf("%s: accepted, want a refusal:\n%s", made, got)
		}
	}
}

// [spec feature.rename] — outside every procedure a :DECLARE binds the
// reads after it, and one in a block only its own branch.
func TestUnboundNames_OutsideEveryProcedure(t *testing.T) {
	text := ":IF .F.;\n\t:DECLARE t;\n:ENDIF;\nx := t;\n:DECLARE z;\nz := 1;\ny := q;\n:DECLARE q;\n"
	tokens := lexer.NewLexer(text).Tokenize()
	procs, vars := parsedSymbols(text)
	got, _ := UnboundNames(tokens, procs, vars)
	for name, want := range map[string]bool{"t": true, "z": false, "q": true} {
		if (got[name] != 0) != want {
			t.Errorf("%s: %v, want %v (all: %v)", name, got[name], want, got)
		}
	}
}

// [spec feature.rename] — a :PUBLIC binds the reads after it, as a
// :DECLARE does, and no read before it or outside its procedure (the SSL
// runner: 6 before, "Variable [zQ] is undefined!" after renaming a read
// before one); every :PUBLIC is marked, as what runs the file may read it
// once it has run (6: a caller's read of a callee's :PUBLIC).
func TestUnboundNames_APublicBindsByItsPlace(t *testing.T) {
	for _, c := range []struct {
		text string
		want map[string]Unbound
	}{
		{":DECLARE x;\nx := a;\n:PUBLIC a;\nx := a + b;\n:PUBLIC b;\n:PUBLIC c;\nc := 1;\n", map[string]Unbound{"a": UnboundRead | UnboundPublic, "b": UnboundRead | UnboundPublic, "c": UnboundPublic}},
		{":RETURN g + 1;\n:PROCEDURE P;\n:PUBLIC g;\ng := 2;\n:ENDPROC;\n", map[string]Unbound{"g": UnboundRead | UnboundPublic}},
		{":PROCEDURE P;\n:DECLARE x;\n:IF .F.;\n\t:PUBLIC h;\n:ENDIF;\nx := h;\n:ENDPROC;\n", map[string]Unbound{"h": UnboundRead | UnboundPublic}},
	} {
		tokens := lexer.NewLexer(c.text).Tokenize()
		procs, vars := parsedSymbols(c.text)
		got, _ := UnboundNames(tokens, procs, vars)
		for name, want := range c.want {
			if got[name] != want {
				t.Errorf("%q: %s is %v, want %v", c.text, name, got[name], want)
			}
		}
	}
}

// [spec feature.rename] — a block or SQL text a built-in runs that is not
// written in the call may come from another script; a literal block or
// string may not. A code block's body counts.
func TestRunsPassedCode(t *testing.T) {
	for text, want := range map[string]bool{
		"x := Eval(b, 1);\n":                        true,
		"x := Eval({|q| q + 1}, 1);\n":              false,
		"AEval(a, b);\n":                            true,
		"AEval(a, {|e| e});\n":                      false,
		"x := SQLExecute(s);\n":                     true,
		"x := SQLExecute(\"select 1 as v\");\n":     false,
		"x := LSearch(\"select 1\" + s);\n":         true,
		"f := {|q| Eval(q, 1)};\n":                  true,
		"x := Len(b);\n":                            false,
		"ArrayCalc(a, \"SORT\", bF);\n":             true,
		"ArrayCalc(a, \"SORT\", {|x, y| x - y});\n": false,
		"ArrayCalc(a, \"ADD\", 5);\n":               false,
	} {
		if got := RunsPassedCode(lexer.NewLexer(text).Tokenize()); got != want {
			t.Errorf("%q: %v, want %v", text, got, want)
		}
	}
}

// [spec feature.rename] — a code block given to Eval as its first
// argument runs where it stands: Q's own variable of the name is no reason
// to refuse (the SSL runner gives 4 before a hand rename and after).
func TestRename_ABlockEvalRunsWhereItStands(t *testing.T) {
	text := ":PROCEDURE P;\n:DECLARE nV;\nnV := 2;\nnV := Eval({|q| q + nV}, 1);\n:RETURN nV + DoProc(\"Q\", {1});\n:ENDPROC;\n:PROCEDURE Q;\n:PARAMETERS a;\n:DECLARE nV;\nnV := a;\n:RETURN 0;\n:ENDPROC;\n"
	i := strings.Index(text, "nV;")
	if got := renamed(t, text[:i]+"|@"+text[i:], "nW"); !strings.Contains(got, "Eval({|q| q + nW}, 1)") {
		t.Errorf("refused or wrong: %q", got)
	}
}

// [spec feature.rename] — a code block or `?name?` string kept in a
// variable, a field or an array may be run under any procedure: one that
// has its own variable of the name is not renamed apart from it (the SSL
// runner: 6, then "Variable [nLimit] is undefined!"). Passed straight to
// a procedure it calls with no tie between the two, it does not stop it.
func TestRename_ABlockKeptAndRunElsewhere(t *testing.T) {
	for _, keep := range []string{"fn := {|z| nLimit * 2};", "AAdd(aFns, {|z| nLimit * 2});", "Me:fn := {|z| nLimit * 2};", "sSql := \"select ?nLimit? as v\";"} {
		text := ":DECLARE fn, aFns, sSql, r;\naFns := {};\n:PROCEDURE Setup;\n" + keep + "\n:ENDPROC;\n:PROCEDURE Run;\n:DECLARE nLimit;\nnLimit := 3;\n:RETURN Eval(fn, 0);\n:ENDPROC;\nDoProc(\"Setup\");\nr := DoProc(\"Run\");\n:RETURN r;\n"
		i := strings.Index(text, "nLimit;")
		if got := renamed(t, text[:i]+"|@"+text[i:], "nCap"); got != "" {
			t.Errorf("%s: %q, want a refusal", keep, got)
		}
		// Library script with no top-level callers: Setup and Run are only
		// linked by the stored block in fn.
		lib := ":DECLARE fn, aFns, sSql;\naFns := {};\n:PROCEDURE Setup;\n" + keep + "\n:ENDPROC;\n:PROCEDURE Run;\n:DECLARE nLimit;\nnLimit := 3;\n:RETURN Eval(fn, 0);\n:ENDPROC;\n"
		j := strings.Index(lib, "nLimit;")
		if got := renamed(t, lib[:j]+"|@"+lib[j:], "nCap"); got != "" {
			t.Errorf("library %s: %q, want a refusal", keep, got)
		}
	}
}

// [spec feature.definition] [spec feature.hover] — a :LABEL, :REGION or
// :BEGININLINECODE name is no variable or procedure of that spelling:
// definition and hover answer nothing there, as references gives only the
// name itself.
func TestDefinitionAndHover_ABlockOrLabelName(t *testing.T) {
	text := ":PROCEDURE P;\n:DECLARE Done, Sql, Tmpl;\nDone := 1; Sql := 2; Tmpl := 3;\n:REGION Sql;\nselect 1 from dual\n:ENDREGION;\n:BEGININLINECODE Tmpl;\nx\n:ENDINLINECODE;\nBranch(\"LABEL Done\");\n:LABEL Done;\n:RETURN Done + Sql + Tmpl;\n:ENDPROC;\n"
	for _, at := range []string{"Sql;\nselect", "Tmpl;\nx", "Done;\n:RETURN"} {
		i := strings.Index(text, at)
		_, line, col := cursorText(t, text[:i]+"|@"+text[i:])
		procs, vars := parsedSymbols(text)
		if loc := FindDefinition(text, line, col, "file:///t.ssl", procs, vars); loc != nil {
			t.Errorf("definition on %q: %+v, want none", at, loc)
		}
		if h := GetHover(text, line, col, procs, vars); h != nil {
			t.Errorf("hover on %q: %+v, want none", at, h)
		}
	}
}

// [spec diag.code_block_structure] — white space or a comment before the
// first pipe leaves the parameter list empty all the same (the SSL
// runner: "Expected IDENT, found |").
func TestCodeBlock_EmptyParametersAfterABlank(t *testing.T) {
	for _, block := range []string{"{ || 1}", "{ | | 1}", "{\t||1}", "{\n|| 1}", "{ /* c; || 1}"} {
		if got := codesOf(t, ":DECLARE f;\nf := "+block+";\n:RETURN 1;\n", DiagnosticOptions{}, CodeCodeBlockStructure); len(got) != 1 {
			t.Errorf("%q: %v, want code_block_structure", block, got)
		}
	}
	if got := codesOf(t, ":DECLARE f;\nf := { |x| x};\n:RETURN 1;\n", DiagnosticOptions{}, CodeCodeBlockStructure); len(got) != 0 {
		t.Errorf("{ |x| x}: %v, want none", got)
	}
}

// [spec diag.unexpected_token] — a statement that starts with a comma
// does not compile (the SSL runner: "Expected expression, found ,").
func TestUnexpected_AStatementStartingWithAComma(t *testing.T) {
	for _, text := range []string{":DECLARE nA;\n\t, nB;\nnA := 1;\n:RETURN nA;\n", "nA := 1;,\n:RETURN nA;\n", ":IF .T.;\n, nB := 2;\n:ENDIF;\n"} {
		if got := codesOf(t, text, DiagnosticOptions{}, CodeUnexpectedToken); len(got) != 1 {
			t.Errorf("%q: %v, want one unexpected_token", text, got)
		}
	}
}

// [spec diag.parameters_first] — an empty statement is none: a
// :PARAMETERS after `:ENDPROC;;`, after `:PROCEDURE P;;` or after a lone
// `;` at the top stands first (the SSL runner runs all three).
func TestParametersFirst_AfterAnEmptyStatement(t *testing.T) {
	for _, text := range []string{
		":PROCEDURE Total;\n:PARAMETERS nA;\n:RETURN nA;\n:ENDPROC;;\n:PROCEDURE Twice;\n:PARAMETERS nX;\n:RETURN nX * 2;\n:ENDPROC;\n:RETURN DoProc(\"Twice\", {4});\n",
		":PROCEDURE P;;\n:PARAMETERS a;\n:RETURN a;\n:ENDPROC;\n",
		";\n:PARAMETERS a;\n:RETURN 1;\n",
	} {
		if got := codesOf(t, text, DiagnosticOptions{}, CodeParametersFirst); len(got) != 0 {
			t.Errorf("%q: %v, want none", text, got)
		}
	}
}

// [spec feature.code_actions] [spec diag.dot_property_access] — `NOT.b`
// is the operator with its dots lost: the fix writes `.NOT. b`, which the
// SSL runner runs, not `NOT:b` ("Variable [NOT] is undefined!"). With a
// variable NOT declared, it is a member of it.
func TestDotProperty_ALogicalWordBeforeTheDot(t *testing.T) {
	for _, c := range []struct{ text, want string }{
		{":DECLARE bDone;\n:IF NOT.bDone;\n:RETURN 1;\n:ENDIF;\n", ":IF .NOT. bDone;"},
		{":DECLARE bA, bB;\n:RETURN bA .AND.NOT.bB;\n", ":RETURN bA .AND. .NOT. bB;"},
		{":DECLARE a, b;\n:RETURN a AND.b;\n", ":RETURN a .AND. b;"},
		{":DECLARE Not, bDone;\n:RETURN Not.bDone;\n", ":RETURN Not:bDone;"},
	} {
		diags := GetDiagnostics(c.text, DefaultDiagnosticOptions())
		actions := GetCodeActions(c.text, nil, nil, nil, diags, Range{}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
		got := c.text
		if len(actions) == 1 {
			got = applyProviderEdits(t, c.text, actions[0].Edits)
		}
		if !strings.Contains(got, c.want) {
			t.Errorf("%q: %q, want %q", c.text, got, c.want)
		}
	}
}

// [spec feature.hover] [spec feature.rename] — a keyword is written with
// its colon: `Step` without one is a name (the SSL runner runs it as a
// variable and as a procedure). Hover answers the name, not the keyword,
// and rename takes it, though no name is renamed to a keyword's spelling.
func TestName_SpelledLikeAKeyword(t *testing.T) {
	text := ":PROCEDURE PStep;\n:PARAMETERS a;\n:DECLARE Step;\nStep := a;\n:RETURN Step;\n:ENDPROC;\n"
	i := strings.Index(text, "Step;\nStep")
	_, line, col := cursorText(t, text[:i]+"|@"+text[i:])
	procs, vars := parsedSymbols(text)
	if h := GetHover(text, line, col, procs, vars); h == nil || strings.Contains(h.Contents, "(keyword)") {
		t.Errorf("hover on the variable Step: %+v, want the variable", h)
	}
	// At the end of the name too (`Step|;`).
	if h := GetHover(text, line, col+4, procs, vars); h == nil || strings.Contains(h.Contents, "(keyword)") {
		t.Errorf("hover at the end of Step: %+v, want the variable", h)
	}
	if got := renamed(t, text[:i]+"|@"+text[i:], "nStep"); !strings.Contains(got, ":RETURN nStep;") {
		t.Errorf("rename from Step: %q, want it renamed", got)
	}
	j := strings.Index(text, "a;\n:DECLARE")
	if got := renamed(t, text[:j]+"|@"+text[j:], "Step"); got != "" {
		t.Errorf("rename to Step: %q, want a refusal", got)
	}
}

// [spec diag.datasource_default_required] — a comment that a ';' ends
// after the last default holds a comma: the builder reads an item with no
// default after it (RunDS: "No default value for one or more
// parameters"). Without the comma it runs.
func TestDataSourceDefault_ACommaInTheCuttingComment(t *testing.T) {
	opts := DiagnosticOptions{IsDataSourceFile: true}
	for _, head := range []string{":PARAMETERS sLab := \"A\", nDays := 7 /* days, at most 30;;", ":PARAMETERS nDays := Max(7, 1) /* a, b;;", ":PARAMETERS nDays := 7 /* a,;;",
		// Closed by '*/' too, and before the last item (RunDS fails alike).
		":PARAMETERS nLab := 1, /* lab, site */ nDays := 0;", ":PARAMETERS nDays := 1 /* lab, site */, nLab := 0;\n:DECLARE r;"} {
		if got := codesOf(t, head+"\n:RETURN LimsString(nDays);\n", opts, CodeDatasourceDefaultRequired); len(got) != 1 || !strings.Contains(got[0].Message, "this comment") {
			t.Errorf("%q: %v, want one finding on the comment", head, got)
		}
	}
	if got := codesOf(t, ":PARAMETERS nDays := 7 /* days at most 30;;\n:RETURN LimsString(nDays);\n", opts, CodeDatasourceDefaultRequired); len(got) != 0 {
		t.Errorf("no comma: %v, want none", got)
	}
}

// [spec diag.stray_block_keyword] — procedures do not nest, in a
// procedure or a block (the SSL runner: "Unsupported directive
// :PROCEDURE"), and :OTHERWISE is a :BEGINCASE's last clause ("Unexpected
// :OTHERWISE after :EXITCASE"). In an inline-code body a :PROCEDURE is
// text.
func TestStray_NestedProcedureAndClausesAfterOtherwise(t *testing.T) {
	for _, text := range []string{
		":PROCEDURE P;\n:PROCEDURE Q;\n:RETURN 1;\n:ENDPROC;\n:ENDPROC;\n",
		":IF .T.;\n:PROCEDURE P;\n:RETURN 1;\n:ENDPROC;\n:ENDIF;\n",
		":BEGINCASE;\n:CASE .T.;\n:EXITCASE;\n:OTHERWISE;\n:EXITCASE;\n:OTHERWISE;\n:EXITCASE;\n:ENDCASE;\n",
		":BEGINCASE;\n:OTHERWISE;\n:EXITCASE;\n:CASE .T.;\n:EXITCASE;\n:ENDCASE;\n",
	} {
		if got := codesOf(t, text, DiagnosticOptions{}, CodeStrayBlockKeyword); len(got) != 1 {
			t.Errorf("%q: %v, want one stray_block_keyword", text, got)
		}
	}
	for _, text := range []string{
		":BEGININLINECODE Tmpl;\n:PROCEDURE P;\n:RETURN 1;\n:ENDPROC;\n:ENDINLINECODE;\n",
		":BEGINCASE;\n:CASE .T.;\n:EXITCASE;\n:OTHERWISE;\n:EXITCASE;\n:ENDCASE;\n:BEGINCASE;\n:CASE .F.;\n:EXITCASE;\n:ENDCASE;\n",
		":BEGINCASE;\n:CASE .T.;\n:BEGINCASE;\n:OTHERWISE;\n:EXITCASE;\n:ENDCASE;\n:EXITCASE;\n:CASE .F.;\n:EXITCASE;\n:ENDCASE;\n",
	} {
		if got := codesOf(t, text, DiagnosticOptions{}, CodeStrayBlockKeyword); len(got) != 0 {
			t.Errorf("%q: %v, want none", text, got)
		}
	}
}

// [spec feature.rename] — a built-in that takes a variable's name in a
// string (IsDefined, GetByName, SetByName, GetInlineCode's list) or runs a
// string as code there (ExecUdf, LimsType) reads the variable: the SSL
// runner gave .F., undefined or another value once the string was left.
func TestRename_AVariableNamedInAString(t *testing.T) {
	for _, c := range []struct{ call, want string }{
		{`IsDefined("nK")`, `IsDefined("nZ")`},
		{`GetByName("nK")`, `GetByName("nZ")`},
		{`SetByName("nK", 9)`, `SetByName("nZ", 9)`},
		{`LimsType("nK")`, `LimsType("nZ")`},
		{`ExecUdf("nK * 2 + Len(sK)")`, `ExecUdf("nZ * 2 + Len(sK)")`},
		{`ExecUdf('nK + Val("1")')`, `ExecUdf('nZ + Val("1")')`},
		// Not a name: a message, and a member.
		{`UsrMes("nK")`, `UsrMes("nK")`},
		{`ExecUdf("o:nK")`, `ExecUdf("o:nK")`},
	} {
		got := renamed(t, ":PROCEDURE Go;\n:DECLARE n|@K, nA, sK, o;\nnK := 5;\n:RETURN "+c.call+";\n:ENDPROC;\n", "nZ")
		if !strings.Contains(got, ":RETURN "+c.want+";") || !strings.Contains(got, "nZ := 5;") {
			t.Errorf("%s: got %q, want %s", c.call, got, c.want)
		}
	}
}

// [spec feature.rename] — ExecUdf of text built where it runs, a region's
// or inline code's body among it, reads the names in that text there (the
// SSL runner: "Variable [nK] is undefined!" once the caller's is renamed).
func TestRename_ExecUdfOfABody(t *testing.T) {
	for _, body := range []string{
		":REGION R1;\nnK * 2\n:ENDREGION;\n",
		":BEGININLINECODE Calc;\nnK * 2\n:ENDINLINECODE;\n",
	} {
		for _, call := range []string{`ExecUdf(GetRegion("R1"))`, `ExecUdf(GetInlineCode("Calc"))`, `ExecUdf(sCode)`} {
			if got := renamed(t, body+":PROCEDURE Go;\n:DECLARE n|@K, sCode;\nnK := 5;\n:RETURN "+call+";\n:ENDPROC;\n", "nZ"); got != "" {
				t.Errorf("%s with %q: renamed, want a refusal", call, body)
			}
		}
	}
	// A string ExecUdf runs is edited; a body no ExecUdf can run is text.
	if got := renamed(t, ":REGION R1;\nnK * 2\n:ENDREGION;\n:PROCEDURE Go;\n:DECLARE n|@K;\nnK := 5;\n:RETURN ExecUdf(\"nK\") + Len(GetRegion(\"R1\"));\n:ENDPROC;\n", "nZ"); got == "" {
		t.Error("no ExecUdf of built text: refused, want the rename")
	}
}

// [spec diag.stray_block_keyword] — a middle clause inside a closed inner
// block does not reach its own block (the SSL runner: "Unsupported
// directive :ELSE"); one crossed by an inner block never closed is the
// recovery's.
func TestStray_AClauseInsideAClosedInnerBlock(t *testing.T) {
	for _, text := range []string{
		":DECLARE n;\n:IF .T.;\n:WHILE n < 1;\n:ELSE;\n:ENDWHILE;\n:ENDIF;\n",
		":DECLARE n;\n:TRY;\n:IF .T.;\n:CATCH;\n:ENDIF;\n:ENDTRY;\n",
		":DECLARE n;\n:TRY;\nn := 1;\n:FOR n := 1 :TO 2;\n:FINALLY;\n:NEXT;\n:ENDTRY;\n",
		":DECLARE n;\n:BEGINCASE;\n:CASE .T.;\n:WHILE .F.;\n:CASE .F.;\n:ENDWHILE;\n:EXITCASE;\n:ENDCASE;\n",
		":DECLARE n;\n:IF .T.;\n:BEGINCASE;\n:ELSE;\n:CASE .T.;\n:EXITCASE;\n:ENDCASE;\n:ENDIF;\n",
	} {
		if got := codesOf(t, text, DiagnosticOptions{}, CodeStrayBlockKeyword); len(got) != 1 {
			t.Errorf("%q: %v, want one stray_block_keyword", text, got)
		}
	}
	for _, text := range []string{
		":DECLARE n;\n:IF .T.;\n:WHILE n < 1;\n:ENDWHILE;\n:ELSE;\n:ENDIF;\n",
		":DECLARE n;\n:IF n;\n:WHILE n;\n:ELSE;\n:ENDIF;\n",
	} {
		if got := codesOf(t, text, DiagnosticOptions{}, CodeStrayBlockKeyword); len(got) != 0 {
			t.Errorf("%q: %v, want none", text, got)
		}
	}
}

// [spec diag.try_structure] — one finding per empty :TRY body, however
// many handler clauses follow it.
func TestTryStructure_OncePerEmptyBody(t *testing.T) {
	for _, text := range []string{
		":DECLARE n;\n:TRY;\n:CATCH;\n:CATCH;\nn := 9;\n:ENDTRY;\n",
		":DECLARE n;\n:TRY;\n:FINALLY;\nn := 1;\n:FINALLY;\nn := 2;\n:ENDTRY;\n",
		":DECLARE n;\n:TRY;\n:CATCH;\n:FINALLY;\nn := 2;\n:ENDTRY;\n",
	} {
		if got := codesOf(t, text, DiagnosticOptions{}, CodeTryStructure); len(got) != 1 {
			t.Errorf("%q: %v, want one try_structure", text, got)
		}
	}
}

// [spec diag.inherit_position] [spec diag.include_in_procedure] — an empty
// statement (`;`) is nothing in front of :INHERIT, and starts none.
func TestPlacement_AnEmptyStatementIsNone(t *testing.T) {
	for semis, want := range map[string]int{";": 0, ";;": 0, ";;;": 0} {
		text := ":CLASS K;\n" + semis + "\n:INHERIT Lab.Base;\n"
		if got := codesOf(t, text, DiagnosticOptions{}, CodeInheritPosition); len(got) != want {
			t.Errorf("%q: %v, want %d", text, got, want)
		}
	}
	for _, text := range []string{":CLASS K;\n:DECLARE a;;\n:INHERIT Lab.Base;\n", ":CLASS K;\n:DECLARE a;;;\n:INHERIT Lab.Base;\n", ":CLASS K;\n:PROCEDURE P;\n:ENDPROC;;\n:INHERIT Lab.Base;\n"} {
		if got := codesOf(t, text, DiagnosticOptions{}, CodeInheritPosition); len(got) != 1 {
			t.Errorf("%q: %v, want one", text, got)
		}
	}
	if got := codesOf(t, ":PROCEDURE P;\n:DECLARE a;;\n:INCLUDE Lab.Lib;\n:ENDPROC;\n", DiagnosticOptions{}, CodeIncludeInProcedure); len(got) != 1 {
		t.Errorf(":INCLUDE after an empty statement in a procedure: %v, want one", got)
	}
}

// [spec feature.signature_help/A7] — a call left open does not reach past
// the ';' that ends its statement.
func TestSignatureHelp_NotPastTheStatementsEnd(t *testing.T) {
	text := ":PROCEDURE A;\n:DECLARE x, y;\nx := SubStr(sQ, \ny := 5;\n:RETURN y;\n:ENDPROC;\n"
	tokens := lexText(text)
	if h := GetSignatureHelpFromTokens(tokens, 4, 1); h == nil {
		t.Error("in the open call's statement: nil, want SubStr")
	}
	for line := 5; line <= 6; line++ {
		if h := GetSignatureHelpFromTokens(tokens, line, 1); h != nil {
			t.Errorf("line %d, after the statement's ';': %+v, want nil", line, h)
		}
	}
}

// [spec feature.rename] — LCase runs one of its two strings as code; and
// text a by-name or code built-in gets as anything but one string may be
// any string or body of the file, so a name standing in one is refused
// (the SSL runner: "Variable [nPrice] is undefined!" once renamed).
func TestRename_LCaseAndBuiltText(t *testing.T) {
	const head = ":PROCEDURE Go;\n:DECLARE nP|@rice, nR, sExpr, sN;\nnPrice := 3;\n"
	if got := renamed(t, head+":RETURN LCase(.T., \"nPrice + 1\", \"0\") + LCase(.F., \"0\", \"nPrice\");\n:ENDPROC;\n", "nCost"); !strings.Contains(got, `LCase(.T., "nCost + 1", "0") + LCase(.F., "0", "nCost")`) {
		t.Errorf("LCase: got %q", got)
	}
	for _, body := range []string{
		"sExpr := \"nPrice * 2\";\n:RETURN ExecUdf(sExpr);\n",
		":RETURN ExecUdf(\"nPrice\" + \" * 2\");\n",
		":RETURN ExecUdf((\"nPrice\"));\n",
		":RETURN GetByName(IIf(.T., \"nPrice\", \"x\"));\n",
		":RETURN IsDefined((\"nPrice\"));\n",
		"sN := \"nPrice\";\n:RETURN LimsType(sN);\n",
		"sN := \"nPrice\";\n:RETURN GetInlineCode(\"Calc\", {sN});\n",
	} {
		if got := renamed(t, head+body+":ENDPROC;\n", "nCost"); got != "" {
			t.Errorf("%q: renamed, want a refusal", body)
		}
	}
	// Built text with no string or body holding the name: renamed.
	if got := renamed(t, head+"sExpr := \"1 + 1\";\n:RETURN ExecUdf(sExpr) + nPrice;\n:ENDPROC;\n", "nCost"); got == "" {
		t.Error("no string holds the name: refused, want the rename")
	}
	// A string holding the name with no built text: renamed.
	if got := renamed(t, head+"UsrMes(\"nPrice\");\n:RETURN ExecUdf(\"nPrice\");\n:ENDPROC;\n", "nCost"); got == "" {
		t.Error("no built text: refused, want the rename")
	}
}

// [spec diag.bare_logical_operator] [spec diag.label_keyword_form] — a
// compact label's text is text too, as a spaced one's is: the SSL runner
// runs `:LABELSTEP A OR B;` and `:LABELX Me;`, and a fix there broke it.
func TestStatementName_ACompactLabelsText(t *testing.T) {
	for _, label := range []string{":LABELSTEP A OR B;", ":LABELX Me;", ":LABELX Base;", ":LABELX\tBase;"} {
		text := ":DECLARE n;\nn := 0;\n" + label + "\nn++;\n:RETURN n;\n"
		for _, d := range GetDiagnostics(text, DefaultDiagnosticOptions()) {
			if d.Range.Start.Line == 2 && d.Severity <= SeverityWarning && d.Code != CodeDeprecatedKeyword {
				t.Errorf("%q: %s %s", label, d.Code, d.Message)
			}
		}
	}
}

// [spec diag.bare_logical_operator] — `.T.`, `.F.`, NIL and `n++` end an
// operand: a bare AND or OR after one is the operator misspelt (the SSL
// runner compiles each with `.AND.`), and a bracket string follows it.
func TestBareLogical_AfterAValueKeywordOrIncrement(t *testing.T) {
	for _, expr := range []string{".T. AND [x] == s", ".F. OR [x] == s", "NIL or [x] == s", "n++ AND b", "n-- OR b", ".t. AND b"} {
		text := ":DECLARE b, n, s, x;\nx := " + expr + ";\n"
		got := codesOf(t, text, DiagnosticOptions{}, CodeBareLogicalOperator)
		if len(got) != 1 || len(codesOf(t, text, DiagnosticOptions{}, CodeUnexpectedToken)) != 0 {
			t.Errorf("%q: bare_logical_operator %v, unexpected_token %v", expr, got, codesOf(t, text, DiagnosticOptions{}, CodeUnexpectedToken))
		}
	}
}

// [spec diag.zero_based_array_index] — a procedure's own parameter or
// declared variable is not the script's .NET-derived one of the name (the
// SSL runner: "Index was out of range").
func TestZeroBased_AProceduresOwnVariable(t *testing.T) {
	head := ":DECLARE aRows, oSrc;\noSrc := CreateUdObject();\naRows := oSrc:Items;\n:RETURN DoProc(\"First\", {{1, 2}});\n:PROCEDURE First;\n"
	for _, own := range []string{":PARAMETERS aRows;\n", ":DECLARE aRows;\n", ":PARAMETERS nA, aRows;\n"} {
		got := GetDiagnostics(head+own+":RETURN aRows[0];\n:ENDPROC;\n", DefaultDiagnosticOptions())
		if !slices.ContainsFunc(got, func(d Diagnostic) bool { return d.Code == CodeZeroBasedArrayIndex && d.Severity == SeverityError }) {
			t.Errorf("%q: no zero_based_array_index error", own)
		}
	}
	// Read from the caller, it is the script's: the advisory only.
	got := GetDiagnostics(head+":RETURN aRows[0];\n:ENDPROC;\n", DefaultDiagnosticOptions())
	if slices.ContainsFunc(got, func(d Diagnostic) bool { return d.Code == CodeZeroBasedArrayIndex && d.Severity == SeverityError }) {
		t.Error("the caller's .NET-derived variable: error, want the advisory")
	}
}

// [spec diag.glued_logical_operator] [spec fmt.operator_spacing] — a dot
// written straight after a ':' keyword is part of the directive to SSL
// ("Unsupported directive :RETURN.T." in the SSL runner): reported, and
// kept as written by formatting.
func TestGlued_ADotAfterAKeyword(t *testing.T) {
	for _, line := range []string{":IF.NOT.b;\n:ENDIF;", ":RETURN.T.;", ":IF.F.;\n:ENDIF;", ":WHILE.T.;\n:ENDWHILE;", ":RETURN.5;", ":RETURN.F..OR.b;", ":FOR i := 0 :TO.5;\n:NEXT;"} {
		text := ":DECLARE b, i;\n" + line + "\n"
		if got := codesOf(t, text, DiagnosticOptions{}, CodeGluedLogicalOperator); len(got) == 0 {
			t.Errorf("%q: no glued_logical_operator", line)
		}
		// The keyword and the dot after it stay one directive.
		at := strings.Index(line, ".")
		kept := line[:at+1+strings.IndexAny(line[at+1:], ".;")+1]
		if out := applyProviderEdits(t, text, FormatDocument(text, DefaultFormattingOptions())); !strings.Contains(out, kept) {
			first := kept
			t.Errorf("%q: formatted to %q, want it kept", first, out)
		}
	}
}

// [spec diag.dot_property_access] — a name with a dot in it that the file
// declares or takes as a parameter is a name: `:DECLARE x.y; x.y := 5;`
// runs in the SSL runner, and the fix's `x:y` fails. Its uses are not
// reported; an object's member written with a dot still is.
func TestDotAccess_ANameWithADotInIt(t *testing.T) {
	for _, text := range []string{
		":DECLARE x.y;\nx.y := 5;\n:RETURN x.y;\n",
		":PROCEDURE P;\n:PARAMETERS p.q;\n:RETURN p.q;\n:ENDPROC;\n",
		":PUBLIC g.h;\n:RETURN g.h;\n",
		":DECLARE i.j;\n:FOR i.j := 1 :TO 3;\n:NEXT;\n",
		":DECLARE o.p.q;\no.p.q := 1;\n:RETURN o.p.q;\n",
		":DECLARE f;\nf := {|a.b| a.b * 2};\n",
	} {
		if got := codesOf(t, text, DiagnosticOptions{}, CodeDotPropertyAccess); len(got) != 0 {
			t.Errorf("%q: %v", text, got)
		}
	}
	if got := codesOf(t, ":DECLARE o, x.y;\no := CreateUdObject();\nx.y := 1;\n:RETURN o.y;\n", DiagnosticOptions{}, CodeDotPropertyAccess); len(got) != 1 {
		t.Errorf("o.y beside a declared x.y: %v, want one finding", got)
	}
}

// [spec diag.dot_property_access] — `x.y := 5;` with no variable x sets a
// variable named x.y and runs; the colon fix would make it fail ("Variable
// [x] is undefined!" in the SSL runner), so it is reported with no fix.
// With x a variable of the file the fix stands.
func TestDotAccess_NoFixWithoutAReceiver(t *testing.T) {
	for text, want := range map[string]int{
		"x.y := 5;\n:RETURN x.y;\n":                        0,
		":DECLARE x;\nx := CreateUdObject();\nx.y := 5;\n": 1,
	} {
		diags := GetDiagnostics(text, DefaultDiagnosticOptions())
		fixes := 0
		for _, d := range diags {
			if d.Code == CodeDotPropertyAccess {
				fixes += len(fixesFor(GetCodeActions(text, nil, nil, nil, diags, d.Range, CodeActionContext{}, false), CodeDotPropertyAccess))
			}
		}
		if (fixes == 0) != (want == 0) {
			t.Errorf("%q: %d fixes, want %d", text, fixes, want)
		}
	}
}

// [spec feature.rename] — text built from a string and a computed part
// may be a name the string begins or ends: GetByName("nK" + LTrim(Str(n)))
// reads nK1 in the SSL runner, and LimsType(s + "K") reads nK.
func TestRename_ANameBuiltFromAPiece(t *testing.T) {
	for _, text := range []string{
		":DECLARE nK|@1, nI;\nnK1 := 3;\nnI := 1;\n:RETURN GetByName(\"nK\" + LTrim(Str(nI)));\n",
		":DECLARE nLimitL|@ab, sWho;\nnLimitLab := 3;\nsWho := \"Lab\";\n:RETURN ExecUdf(\"nLimit\" + sWho + \" * 2\");\n",
		":DECLARE n|@K, sPre;\nnK := 3;\n:RETURN LimsType(sPre + \"K\");\n",
	} {
		if got := renamed(t, text, "nZz"); got != "" {
			t.Errorf("%q: renamed, want a refusal", text)
		}
	}
	// A string joined to nothing builds no longer name.
	if got := renamed(t, ":DECLARE nK|@1, s;\nnK1 := 3;\nUsrMes(\"nK\");\n:RETURN ExecUdf(s);\n", "nZz"); got == "" {
		t.Error("a string joined to nothing: refused, want the rename")
	}
}

// [spec feature.references] — with includeDeclaration false, a procedure's
// header is left out when its name stands on the line after :PROCEDURE,
// or past a comment, as when it stands on the same line.
func TestReferences_ANameOnTheLineAfterProcedure(t *testing.T) {
	for _, header := range []string{":PROCEDURE Twice;", ":PROCEDURE\nTwice;", ":PROCEDURE /* note;\nTwice;"} {
		text := ":DECLARE n;\nn := DoProc(\"Twice\", {1});\n:RETURN n;\n" + header + "\n:PARAMETERS nN;\n:RETURN nN * 2;\n:ENDPROC;\n"
		at := strings.LastIndex(text, "Twice;")
		line := strings.Count(text[:at], "\n") + 1
		column := at - strings.LastIndex(text[:at], "\n") + 1
		procs, vars := parsedSymbols(text)
		got := FindReferencesWithScope(text, line, column, "file:///t.srvscr", false, procs, vars)
		if len(got) != 1 || got[0].Range.Start.Line != 1 {
			t.Errorf("%q: %+v, want the DoProc string alone", header, got)
		}
	}
}

// [spec diag.datasource_default_required] — an SSL data source is read
// as the builder reads its text (the SSL runner's RunDS): a comment's
// `*/` closes nothing to it, it counts the quotes and brackets of a
// comment in the list, skips a :PARAMETERS in quotes, and a quote a
// :REGION body opens pairs with the next one, wherever that is.
func TestDataSource_ReadAsTheBuilderReadsIt(t *testing.T) {
	opts := DiagnosticOptions{IsDataSourceFile: true}
	for _, text := range []string{
		":PARAMETERS nLab := 1, /* the lab */ ;\n\tsDay := \"\";\n:RETURN LTrim(Str(nLab)) + sDay;\n",
		":PARAMETERS /* ids */;\nnA := 1, nB := 2;\n:RETURN nA;\n",
		":PARAMETERS nLab := 1 /* the lab */;\n, sDay := \"\";\n:RETURN sDay;\n",
		":PARAMETERS nLab := 1,\n\tsDay := \"\" /* the user's day;\n;\n:RETURN sDay;\n",
		":PARAMETERS nLab := 1,\n\tsDay := \"\" /* the (day;\n;\n:RETURN sDay;\n",
		":REGION Note;\nDon't touch\n:ENDREGION;\n:PARAMETERS nA := 1, nB := 2;\n:RETURN nA + nB + Len(\"it's\");\n",
	} {
		if got := codesOf(t, text, opts, CodeDatasourceDefaultRequired); len(got) == 0 {
			t.Errorf("%q: no finding, want one", text)
		}
	}
	for _, text := range []string{
		":REGION Doc;\nexample: ':PARAMETERS z;'\n:ENDREGION;\n:PARAMETERS nA := 1;\n:RETURN nA;\n",
		":REGION Doc;\n/* :PARAMETERS z;\n:ENDREGION;\n:PARAMETERS nA := 1;\n:RETURN nA;\n",
		":PARAMETERS nLab := 1,\n\tsDay := \"\" /* the users day;\n;\n:RETURN sDay;\n",
		":parameters sStatus;\n:RETURN sStatus;\n",
	} {
		if got := codesOf(t, text, opts, CodeDatasourceDefaultRequired); len(got) != 0 {
			t.Errorf("%q: %v, want none", text, got)
		}
	}
}

// [spec feature.rename] — a script's variable renamed to the name a
// procedure has of its own: a procedure that procedure calls, directly
// or not, reads the variable by its name, and would find the caller's
// (the SSL runner: 105 before, 10 after). Refused.
func TestRename_AFreeReadUnderACallerOfTheNewName(t *testing.T) {
	get := "\n:PROCEDURE Get;\n:RETURN nLimit;\n:ENDPROC;\n"
	for _, text := range []string{
		":DECLARE nLimit;\nnLimit := 100;\n:RETURN DoProc(\"Run\");\n\n:PROCEDURE Run;\n:DECLARE nTmp;\nnTmp := 5;\n:RETURN DoProc(\"Get\") + nTmp;\n:ENDPROC;\n" + get,
		":PUBLIC nLimit;\nnLimit := 100;\n:RETURN DoProc(\"Run\");\n\n:PROCEDURE Run;\n:DECLARE nTmp;\nnTmp := 5;\n:RETURN DoProc(\"Mid\") + nTmp;\n:ENDPROC;\n\n:PROCEDURE Mid;\n:RETURN DoProc(\"Get\");\n:ENDPROC;\n" + get,
		":DECLARE nLimit;\nnLimit := 100;\n:RETURN DoProc(\"Run\", {5});\n\n:PROCEDURE Run;\n:PARAMETERS nTmp;\n:RETURN ExecFunction(\"G.Top.Get\") + nTmp;\n:ENDPROC;\n" + get,
		":DECLARE nLimit;\nnLimit := 100;\n:RETURN DoProc(\"Run\");\n\n:PROCEDURE Run;\n:DECLARE n;\nn := 0;\n:FOR nTmp := 1 :TO 2;\n\tn := n + DoProc(\"Get\");\n:NEXT;\n:RETURN n;\n:ENDPROC;\n" + get,
		":DECLARE nLimit, fb;\nnLimit := 100;\nfb := {|nTmp| nTmp + DoProc(\"Get\")};\n:RETURN Eval(fb, 5);\n" + get,
		":DECLARE nLimit, b;\nnLimit := 100;\n:RETURN DoProc(\"Run\");\n\n:PROCEDURE Run;\n:DECLARE b;\nb := {|nTmp| nTmp + DoProc(\"Get\")};\n:RETURN Eval(b, 5);\n:ENDPROC;\n" + get,
	} {
		if got := renameAt(text, 1, 10, "nTmp"); got != nil {
			t.Errorf("%q: renamed, want refused", text)
		}
	}
	// Run does not call Get: nothing changes which variable it reads.
	text := ":DECLARE nLimit;\nnLimit := 100;\n:RETURN DoProc(\"Run\") + DoProc(\"Get\");\n\n:PROCEDURE Run;\n:DECLARE nTmp;\nnTmp := 5;\n:RETURN nTmp;\n:ENDPROC;\n" + get
	if got := renameAt(text, 1, 10, "nTmp"); got == nil {
		t.Errorf("no caller between: refused, want renamed")
	}
}

func renameAt(text string, line, column int, newName string) *RenameResult {
	procs, vars := parsedSymbols(text)
	return Rename(text, line, column, newName, "file:///G/Top.srvscr", procs, vars)
}

// [spec feature.references] — the variable of a `?name?` placeholder in a
// :REGION body is a symbol, and hover reads the cursor there as
// definition and highlight do.
func TestHover_APlaceholderInARegion(t *testing.T) {
	text := ":REGION R1;\nselect * from t where id = ?sId?\n:ENDREGION;\n:DECLARE sId;\nsId := \"a\";\n:RETURN SQLExecute(GetRegion(\"R1\"));\n"
	tokens := lexer.NewLexer(text).Tokenize()
	for _, col := range []int{29, 30, 32} {
		if h := GetSQLPlaceholderHoverFromToken(tokens, 2, col); h == nil || !strings.Contains(h.Contents, "?sId?") {
			t.Errorf("column %d: %v, want the placeholder's hover", col, h)
		}
	}
	if h := GetSQLPlaceholderHoverFromToken(tokens, 2, 5); h != nil {
		t.Errorf("on 'from': %v, want none", h)
	}
}

// [spec diag.createudobject_builtin_misuse] — CreateUdObject("Class") with
// a built-in class looks for a script of that name and fails (the SSL
// runner: "There is no script with name"). The fix writes only a form
// that compiles: CreateUdObject() for an SSLExpando, `Class{}` where the
// class has a constructor taking no argument; `SSLExpando{}` and
// `SSLRegex{}` do not compile ("Invalid built-in class", "invalid
// arguments for constructor"), and get no fix.
func TestCreateUdObject_OnlyAFormThatCompiles(t *testing.T) {
	for text, want := range map[string]string{
		`o := CreateUdObject("SSLExpando");`:       "CreateUdObject()",
		`o := CreateUdObject("Email");`:            "Email{}",
		`o := CreateUdObject("SSLRegex");`:         "",
		`o := CreateUdObject("SSLRegex", {"a"});`:  `SSLRegex{"a"}`,
		`o := CreateUdObject("Sequence", {1, 2});`: "",
		`o := CreateUdObject("SSLSQLError");`:      "",
		`o := SSLExpando();`:                       "",
		`o := SSLRegex();`:                         "",
		`o := SSLRegex("a");`:                      `SSLRegex{"a"}`,
	} {
		text = ":DECLARE o;\n" + text + "\n"
		var got string
		all := GetDiagnostics(text, DefaultDiagnosticOptions())
		for _, d := range all {
			if d.Code != CodeCreateUdObjectBuiltinMisuse && d.Code != CodeClassInstantiationCurly {
				continue
			}
			for _, a := range GetCodeActions(text, nil, nil, nil, all, d.Range, CodeActionContext{}, false) {
				if a.Kind == CodeActionKindQuickFix && a.Diagnostics[0].Code == d.Code && !strings.Contains(a.Edits[0].NewText, "@ssl-disable") {
					got = applyProviderEdits(t, text, a.Edits)
				}
			}
		}
		if want == "" && got != "" || want != "" && !strings.Contains(got, want) {
			t.Errorf("%q: fix gives %q, want %q", text, got, want)
		}
	}
	for _, d := range GetDiagnostics(":DECLARE o;\no := CreateUdObject(\"SSLExpando\");\n", DefaultDiagnosticOptions()) {
		if d.Code == CodeCreateUdObjectBuiltinMisuse && !strings.Contains(d.Message, "CreateUdObject() with no argument") {
			t.Errorf("SSLExpando: %q, want CreateUdObject() named", d.Message)
		}
	}
}

// [spec diag.datasource_default_required] — the builder writes each item
// as `:DEFAULT name, value;`, and SSL ends a comment at the next ';': a
// comment in a default takes that line's ';' (the SSL runner's RunDS
// fails each flagged form), unless the rest of the statement goes on
// with the value.
func TestDataSource_ACommentInADefault(t *testing.T) {
	opts := DiagnosticOptions{IsDataSourceFile: true}
	for _, text := range []string{
		":PARAMETERS nA := 1 + /* c */ 2;\n:RETURN LimsString(nA);\n",
		":PARAMETERS nA := 1, nB := /* c */ 3;\n:RETURN LimsString(nA);\n",
		":PARAMETERS nA :=/* c */ 2;\n:RETURN LimsString(nA);\n",
		":PARAMETERS nA := /* c */\n 1;\n:RETURN LimsString(nA);\n",
		":PARAMETERS nA := 1 /* c */;\n:RETURN nA;\n",
		":PARAMETERS nA := 1 /* c */, nB := 2;\n:RETURN nA + nB;\n",
		":PARAMETERS nA := Max(1, /* c */ 2);\n:RETURN nA;\n",
		":PARAMETERS nA := 1 /* see [a;, nB := [b];\n:RETURN LimsString(nA);\n",
		":PARAMETERS nA /* [x; := 1, nB := [b];\n:RETURN LimsString(nA);\n",
		// In the name: the builder writes ', nB]' after the comment.
		":PARAMETERS nA /* [x;, nB] := 1;\n:RETURN LimsString(nA);\n",
	} {
		var got []string
		for _, d := range GetDiagnostics(text, opts) {
			if d.Code == CodeDatasourceDefaultRequired {
				got = append(got, d.Message)
			}
		}
		if len(got) != 1 || !strings.Contains(got[0], "comment") {
			t.Errorf("%q: %q, want one finding that names the comment", text, got)
		}
	}
	for _, text := range []string{
		":PARAMETERS sB := \"a\" + /* c;\n\"b\";\n:RETURN sB;\n",
		":PARAMETERS nA := Max(2 /* c; , 3);\n:RETURN nA;\n",
		":PARAMETERS nA := 1;\n/* c */\n:RETURN nA;\n",
	} {
		if got := codesOf(t, text, opts, CodeDatasourceDefaultRequired); len(got) != 0 {
			t.Errorf("%q: %v, want none", text, got)
		}
	}
}

// [spec diag.keyword_uppercase] — the data source builder takes the first
// :PARAMETERS in capitals: in an SSL data source the case fix is withheld
// where it would hand the builder a helper's `:parameters`, or one with
// no inline defaults (RunDS: 2 before Fix All, "No default value" after);
// where it gives the builder the defaults it needs, it stands.
func TestKeywordCase_NotTheBuildersParameters(t *testing.T) {
	opts := DiagnosticOptions{IsDataSourceFile: true}
	for text, want := range map[string]bool{
		":PROCEDURE Helper;\n:parameters x;\n:RETURN x * 2;\n:ENDPROC;\n:PARAMETERS nA := 1;\n:RETURN DoProc(\"Helper\", {nA});\n": false,
		":parameters sStatus;\n:RETURN sStatus;\n": false,
		":parameters nA := 1;\n:RETURN nA;\n":      true,
		":PARAMETERS nA := 1;\n:return nA;\n":      true,
	} {
		all := GetDiagnostics(text, opts)
		got := false
		for _, d := range all {
			if d.Code != CodeKeywordUppercase {
				continue
			}
			for _, a := range GetCodeActions(text, nil, nil, nil, all, d.Range, CodeActionContext{}, true) {
				if a.Kind == CodeActionKindQuickFix && a.Diagnostics[0].Code == d.Code && !strings.Contains(a.Edits[0].NewText, "@ssl-disable") {
					got = true
				}
			}
		}
		if got != want {
			t.Errorf("%q: fix offered %v, want %v", text, got, want)
		}
	}
}

// [spec diag.datasource_default_required] — the builder writes a name in
// the :PARAMETERS line and in its :DEFAULT line: a comment in the name
// that ends at its own ';' leaves the name, and the data source runs
// (RunDS); so does a comment in the last default that the rest goes on
// with.
func TestDataSource_ACommentInAName(t *testing.T) {
	opts := DiagnosticOptions{IsDataSourceFile: true}
	for _, text := range []string{
		":PARAMETERS nA := 1 , nB := 't' , /* (; nC := /* ) ; 1 ;\n:RETURN LimsString(nA);\n",
		":PARAMETERS nA /* [x; := [b] , nB := 1 ;\n:RETURN LimsString(nA);\n",
		":PARAMETERS /* [x; nA := [b] ;\n:RETURN LimsString(nA);\n",
		":PARAMETERS /* [x; nA := /* := ; [b] ;\n:RETURN LimsString(nA);\n",
	} {
		if got := codesOf(t, text, opts, CodeDatasourceDefaultRequired); len(got) != 0 {
			t.Errorf("%q: %v, want none", text, got)
		}
	}
}

// [spec diag.datasource_default_required] — a second comment in the
// statement a first one runs into takes its ';' too (RunDS: "Expected ;,
// found LimsString").
func TestDataSource_TwoCommentsInADefault(t *testing.T) {
	opts := DiagnosticOptions{IsDataSourceFile: true}
	for _, text := range []string{
		":PARAMETERS nA := /*; Max(1, 2) /* c */\n ;\n:RETURN LimsString(nA);\n",
		":PARAMETERS nA := /* c; -1 /**/ ;\n:RETURN LimsString(nA);\n",
	} {
		if got := codesOf(t, text, opts, CodeDatasourceDefaultRequired); len(got) != 1 {
			t.Errorf("%q: %v, want one finding", text, got)
		}
	}
	if got := codesOf(t, ":PARAMETERS nA := /* c; -1 /* d; + 2;\n:RETURN LimsString(nA);\n", opts, CodeDatasourceDefaultRequired); len(got) != 0 {
		t.Errorf("a statement that goes on: %v, want none", got)
	}
}

// [spec feature.references] — the words of an :INCLUDE path are never
// occurrences of a variable or procedure of the same spelling, nor of
// themselves; highlight says the same.
func TestReferences_NoneOnAnIncludePath(t *testing.T) {
	for _, text := range []string{
		":INCLUDE Core.Util;\n:DECLARE Util;\nUtil := 1;\n:RETURN Util;\n",
		":INCLUDE Core.Util;\n:DECLARE x;\nx := DoProc(\"Util\");\n:RETURN x;\n\n:PROCEDURE Util;\n:RETURN 2;\n:ENDPROC;\n",
	} {
		procs, vars := parsedSymbols(text)
		for _, col := range []int{10, 15} {
			for _, decl := range []bool{true, false} {
				if got := FindReferencesWithScope(text, 1, col, "file:///V.srvscr", decl, procs, vars); len(got) != 0 {
					t.Errorf("%q column %d: %v, want none", text, col, got)
				}
			}
		}
	}
}

// [spec feature.rename] — a procedure's own variable renamed to a name
// that a procedure it calls, directly or not, reads free: the read would
// find the renamed one (the SSL runner: 6 before, 2 after). Refused.
func TestRename_AnOwnVariableOverAFreeRead(t *testing.T) {
	p3 := "\n:PROCEDURE P3;\n:RETURN b;\n:ENDPROC;\n"
	for _, text := range []string{
		":DECLARE r, b;\nb := 5;\nr := DoProc(\"P1\", {1});\n:RETURN r;\n\n:PROCEDURE P1;\n:PARAMETERS c;\nc := c + DoProc(\"P3\");\n:RETURN c;\n:ENDPROC;\n" + p3,
		":DECLARE r, b;\nb := 5;\nr := DoProc(\"P1\");\n:RETURN r;\n\n:PROCEDURE P1;\n:DECLARE c;\nc := 1;\n:RETURN c + DoProc(\"P2\");\n:ENDPROC;\n\n:PROCEDURE P2;\n:RETURN ExecFunction(\"G.Top.P3\");\n:ENDPROC;\n" + p3,
	} {
		line := 8
		if got := renameAt(text, line, 1, "b"); got != nil {
			t.Errorf("%q: renamed, want refused", text)
		}
	}
	// P1 does not call P3: nothing finds its variable.
	text := ":DECLARE r, b;\nb := 5;\nr := DoProc(\"P1\", {1}) + DoProc(\"P3\");\n:RETURN r;\n\n:PROCEDURE P1;\n:PARAMETERS c;\n:RETURN c;\n:ENDPROC;\n" + p3
	if got := renameAt(text, 7, 13, "b"); got == nil {
		t.Errorf("no call between: refused, want renamed")
	}
}

// [spec feature.formatting] — formatting an SSL data source keeps the case
// of a lowercase `:parameters` that in capitals the builder would take
// and refuse (RunDS: 2 before, "No default value" after), and says why;
// one that gives the builder its defaults is written in capitals.
func TestFormat_KeepsAHelpersParametersInADataSource(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.DataSource = true
	helper := ":procedure Helper;\n:parameters q;\n:return q * 2;\n:endproc;\n:PARAMETERS nA := 1;\n:RETURN DoProc(\"Helper\", {nA});\n"
	if got := formatted(t, helper, opts); !strings.Contains(got, ":parameters q;") || !strings.Contains(got, ":RETURN q * 2;") {
		t.Errorf("helper: %q", got)
	}
	if got := formatted(t, ":parameters nA := 1;\n:return nA;\n", opts); !strings.Contains(got, ":PARAMETERS nA := 1;") {
		t.Errorf("the data source's own: %q", got)
	}
	for _, d := range GetDiagnostics(helper, DiagnosticOptions{IsDataSourceFile: true}) {
		if d.Code == CodeKeywordUppercase && d.Range.Start.Line == 1 && !strings.Contains(d.Message, "builder takes") {
			t.Errorf("message: %q", d.Message)
		}
	}
}

// [spec diag.datasource_default_required] — the builder reads a bracket
// string as one span (a quote in it opens nothing), and counts the quotes
// of a comment: one that pairs with a string's ends the list at a ';' in
// it. A comment in a name, or in an item before the last, that runs past
// it takes the builder's line's ';'. RunDS fails each flagged form and
// runs the other.
func TestDataSource_QuotesAndBracketsAsTheBuilderReadsThem(t *testing.T) {
	opts := DiagnosticOptions{IsDataSourceFile: true}
	for _, text := range []string{
		":PARAMETERS /* the user's list; sSep := ';', nMax := 10;\n:RETURN {sSep, nMax};\n",
		":PARAMETERS nMax := 10, /* the user's list; sSep := ';', nMin := 1;\n:RETURN {sSep, nMax};\n",
		":PARAMETERS sA := [it's], nB := 2 /* note */;\n:RETURN {sA, nB};\n",
		":PARAMETERS nA /* c */ := 1, nB := 1 /* end;;\n:RETURN {nA, nB};\n",
		":PARAMETERS nA /* c */ := 1 /* e;;\n:RETURN {nA};\n",
	} {
		if got := codesOf(t, text, opts, CodeDatasourceDefaultRequired); len(got) != 1 {
			t.Errorf("%q: %v, want one finding", text, got)
		}
	}
	// The finding is on the comment, whose quote is the fault, and not on
	// the string the list was cut in.
	for text, at := range map[string]int{
		":PARAMETERS /* the user's list; sSep := ';', nMax := 10;\n:RETURN {sSep, nMax};\n":            12,
		":PARAMETERS nMax := 10, /* the user's list; sSep := ';', nMin := 1;\n:RETURN {sSep, nMax};\n": 24,
	} {
		for _, d := range GetDiagnostics(text, opts) {
			if d.Code == CodeDatasourceDefaultRequired && (d.Range.Start != Position{Character: at} || !strings.Contains(d.Message, "the quotes in this comment")) {
				t.Errorf("%q: %v %s, want the comment's quote named, at %d", text, d.Range, d.Message, at)
			}
		}
	}
	if got := codesOf(t, ":PARAMETERS sMsg := [it's done], nMax := 10 /* rows;;\n:RETURN {sMsg, nMax};\n", opts, CodeDatasourceDefaultRequired); len(got) != 0 {
		t.Errorf("a bracket string with a quote: %v, want none", got)
	}
}

// [spec feature.rename] — a variable may not take a name that a lookup by
// a name built where it runs may find (`GetByName("g" + "E")`): the SSL
// runner gives 537 before renaming nR to gE and 505 after. A name no
// string may build is free.
func TestRename_NotToANameALookupBuilds(t *testing.T) {
	for _, lookup := range []string{`GetByName("g" + "E")`, `GetByName("gE" + "")`, `GetByName(Lower("gE"))`, `ExecUdf("g" + "E + 0")`} {
		text := ":DECLARE gE;\ngE := 37;\n:RETURN DoProc(\"Pf\", {});\n:PROCEDURE Pf;\n:DECLARE nR;\nnR := 5;\n:RETURN nR * 100 + " + lookup + ";\n:ENDPROC;\n"
		if renameAt(text, 6, 1, "gE") != nil {
			t.Errorf("%s: renaming nR to gE is accepted", lookup)
		}
	}
	text := ":DECLARE gE;\ngE := 37;\n:RETURN DoProc(\"Pf\", {});\n:PROCEDURE Pf;\n:DECLARE nR;\nnR := 5;\n:RETURN nR * 100 + GetByName(\"g\" + \"E\");\n:ENDPROC;\n"
	if renameAt(text, 6, 1, "kZ") == nil {
		t.Error("renaming nR to kZ is refused")
	}
}

// [spec feature.rename] — a code block or `?name?` string a procedure
// with its own variable writes may be returned to the script's code and
// run there, where it reads the script's: renaming either is refused
// (the SSL runner: 30 before, "Variable [nC] is undefined!" after).
func TestRename_ABlockReturnedToTheScript(t *testing.T) {
	for _, body := range []string{"{|z| nC + z}", "\"select ?nC? + 1 as v\""} {
		run := "Eval(b, 1)"
		if strings.HasPrefix(body, "\"") {
			run = "SQLExecute(b)"
		}
		text := ":DECLARE nC, b;\nnC := 29;\nb := DoProc(\"Pmk\", {});\n:RETURN " + run + ";\n:PROCEDURE Pmk;\n:DECLARE nC;\nnC := 53;\n:RETURN " + body + ";\n:ENDPROC;\n"
		for _, at := range [][2]int{{1, 10}, {6, 10}} {
			if renameAt(text, at[0], at[1], "zQ") != nil {
				t.Errorf("%s: renaming nC at %v is accepted", body, at)
			}
		}
	}
}

// [spec feature.code_actions/A9] — the fix for a bare NOT before a
// comparison keeps a comment between them, putting the parenthesis
// after it: the SSL runner runs the result (5), where it failed the
// original.
func TestCodeActions_NotKeepsACommentBeforeItsComparison(t *testing.T) {
	for text, want := range map[string]string{
		":DECLARE a;\na := 1;\n:IF NOT /* the lab is closed;\n  a == 2;\n  a := 5;\n:ENDIF;\n:RETURN a;\n": ":IF .NOT. /* the lab is closed;\n  (a == 2);",
		":DECLARE a;\na := 1;\n:IF NOT/* c;a == 2;\n  a := 5;\n:ENDIF;\n:RETURN a;\n":                      ":IF .NOT./* c;(a == 2);",
		":DECLARE a;\na := 1;\n:IF NOT a == 2;\n  a := 5;\n:ENDIF;\n:RETURN a;\n":                          ":IF .NOT. (a == 2);",
	} {
		all := GetDiagnostics(text, DefaultDiagnosticOptions())
		got := ""
		for _, d := range all {
			for _, a := range GetCodeActions(text, nil, nil, nil, all, d.Range, CodeActionContext{}, true) {
				if strings.HasSuffix(a.Title, "around the comparison") {
					got = applyProviderEdits(t, text, a.Edits)
				}
			}
		}
		if !strings.Contains(got, want) {
			t.Errorf("%q became %q, want it to hold %q", text, got, want)
		}
	}
}

// [spec diag.unknown_method] — a method every object has, which the type
// reference's `object` does not list, is no unknown method: the SSL
// runner runs each in a class with no :INHERIT.
func TestUnknownMethod_ObjectMethodsBeyondTheReference(t *testing.T) {
	for _, m := range []string{"GetMethods", "GetProperties", "ToJson", "OverridePropertyHandlers"} {
		text := ":CLASS Cu;\n:PROCEDURE Go;\n:DECLARE x;\nx := Me:" + m + "();\n:RETURN x;\n:ENDPROC;\n"
		if got := codesOf(t, text, DefaultDiagnosticOptions(), CodeUnknownMethod); len(got) != 0 {
			t.Errorf("%s: %v", m, got)
		}
	}
	if got := codesOf(t, ":CLASS Cu;\n:PROCEDURE Go;\n:DECLARE x;\nx := Me:NoSuchThing();\n:RETURN x;\n:ENDPROC;\n", DefaultDiagnosticOptions(), CodeUnknownMethod); len(got) != 1 {
		t.Errorf("NoSuchThing: %v", got)
	}
}

// [spec feature.code_actions/A13] — fixing a member glued to a word
// operator (`o.p.AND.b`) gives the member's last dot to the operator:
// Fix All, run until nothing changes, gives `o:p .AND. b`, which the SSL
// runner runs, where `o:p. .AND. b` failed ("Property not found").
func TestCodeActions_AMemberGluedToAWordOperator(t *testing.T) {
	for _, op := range []string{"AND", "OR"} {
		text := ":DECLARE o, b;\no := CreateUdObject();\nb := .T.;\n:RETURN o.p." + op + ".b;\n"
		for range 4 {
			all := GetDiagnostics(text, DefaultDiagnosticOptions())
			next := text
			for _, a := range GetCodeActions(text, nil, nil, nil, all, wholeText(text), CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, true) {
				next = applyProviderEdits(t, text, a.Edits)
			}
			if next == text {
				break
			}
			text = next
		}
		if want := ":RETURN o:p ." + op + ". b;"; !strings.Contains(text, want) {
			t.Errorf("%s: %q, want it to hold %q", op, text, want)
		}
	}
}

// [spec diag.return_in_finally] — a :TRY left open ends with its
// procedure: a :RETURN in the next one is in no :FINALLY, nor an
// :EXITWHILE in a :WHILE left open before it. The SSL runner reports
// only the unclosed block.
func TestFinally_LeftOpenEndsWithItsProcedure(t *testing.T) {
	text := ":PROCEDURE A;\n:TRY;\nx := 1;\n:FINALLY;\nx := 2;\n:ENDPROC;\n:PROCEDURE B;\n:RETURN 1;\n:ENDPROC;\n"
	if got := codesOf(t, text, DefaultDiagnosticOptions(), CodeReturnInFinally); len(got) != 0 {
		t.Errorf("return_in_finally: %v", got)
	}
	text = ":PROCEDURE A;\n:WHILE .T.;\n:ENDPROC;\n:PROCEDURE B;\n:EXITWHILE;\n:ENDPROC;\n"
	if got := codesOf(t, text, DefaultDiagnosticOptions(), CodeExitWhileOutsideLoop); len(got) != 1 {
		t.Errorf("exitwhile_outside_loop: %v", got)
	}
	text = ":PROCEDURE A;\n:TRY;\nx := 1;\n:FINALLY;\n:RETURN 2;\n:ENDTRY;\n:ENDPROC;\n"
	if got := codesOf(t, text, DefaultDiagnosticOptions(), CodeReturnInFinally); len(got) != 1 {
		t.Errorf("a :RETURN in a :FINALLY: %v", got)
	}
}

// [spec diag.non_logical_condition] — a comparison that starts with a
// number in exponent form (`:IF 1e5 > 3;`) is no number literal; the
// SSL runner runs each. A literal condition still is one.
func TestNonLogicalCondition_NotAComparisonFromAnExponent(t *testing.T) {
	for _, cond := range []string{"1e5 > 3", "1e-1 < 1", ".5e1 > 1", "1e0 == 1"} {
		for _, kw := range []string{":IF %s;\n:ENDIF;\n", ":WHILE %s;\n:EXITWHILE;\n:ENDWHILE;\n"} {
			text := fmt.Sprintf(kw, cond)
			if got := codesOf(t, text, DefaultDiagnosticOptions(), CodeNonLogicalCondition); len(got) != 0 {
				t.Errorf("%q: %v", text, got)
			}
		}
	}
	if got := codesOf(t, ":IF 1;\n:ENDIF;\n", DefaultDiagnosticOptions(), CodeNonLogicalCondition); len(got) != 1 {
		t.Errorf(":IF 1: %v", got)
	}
}

// [spec feature.diagnostics_pipeline] — a :PARAMETERS written after a SQL
// data source's body, the header holding the builder's, leaves it SQL:
// the builder sends it with the SQL (the SSL runner's SQL builder puts it
// in the query). The `@nA` is no unknown token,
// and no advice for SSL is given.
func TestDataSource_ParametersAfterTheSQL(t *testing.T) {
	text := ":PARAMETERS nA := 1;\nSELECT b FROM t WHERE a = @nA\n:PARAMETERS nB := 2;\n"
	if !IsSQLModeDataSource(text) {
		t.Fatal("read as SSL")
	}
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for _, d := range GetDiagnostics(text, opts) {
		if d.Code == CodeUnknownToken || d.Code == CodeInlineDefaultOutsideDatasource {
			t.Errorf("%s: %s", d.Code, d.Message)
		}
	}
	if IsSQLModeDataSource(":PARAMETERS nA := 1;\n:DECLARE x;\nx := nA;\n:RETURN x;\n") {
		t.Error("an SSL data source read as SQL")
	}
	// With no :PARAMETERS in the header, one after the SQL is the one
	// the builder takes, dropping the SQL before it: its `:=` is still
	// SSL's (scenario datasources/hybrid/parameters_after_sql).
	if IsSQLModeDataSource(":DSN := DATABASE;\nSELECT a\nFROM t\n:PARAMETERS sLabel := \"\";\nWHERE a = @sLabel\n") {
		t.Error("the builder's own :PARAMETERS after SQL read as SQL")
	}
}

// [spec feature.rename] — a procedure's own variable may not take the name
// a `?name?` string or code block reads that a procedure calling it,
// directly or not, passes down, whether or not that one has the name:
// where it runs it finds the callee's own first (the SSL runner: 29
// before, 2000 after).
func TestRename_NotToTheNameOfABlockPassedDown(t *testing.T) {
	for _, pass := range []string{
		":RETURN DoProc(\"Sx\", {\"SELECT ?c? AS V\"});",
		":DECLARE s;\ns := \"SELECT ?c? AS V\";\n:RETURN DoProc(\"Sx\", {s});",
		":DECLARE c;\nc := 3;\n:RETURN DoProc(\"Sx\", {\"SELECT ?c? AS V\"});",
	} {
		text := ":DECLARE c, res;\nc := 29;\nres := DoProc(\"P3\");\n:RETURN res;\n\n:PROCEDURE P3;\n" + pass + "\n:ENDPROC;\n\n:PROCEDURE Sx;\n:PARAMETERS sS;\n:DECLARE d;\nd := 2000;\n:RETURN SQLExecute(sS)[1][1];\n:ENDPROC;\n"
		line := strings.Count(text[:strings.Index(text, "d := 2000")], "\n") + 1
		if renameAt(text, line, 1, "c") != nil {
			t.Errorf("%q: Sx's d renamed to c", pass)
		}
		if renameAt(text, line, 1, "zq") == nil {
			t.Errorf("%q: Sx's d renamed to zq is refused", pass)
		}
	} // Returned up to the scope and run there.
	text := ":DECLARE c;\nc := 29;\n:RETURN DoProc(\"Sx\", {});\n:PROCEDURE Mk;\n:DECLARE c;\nc := 3;\n:RETURN {|z| c + z};\n:ENDPROC;\n:PROCEDURE Sx;\n:DECLARE d, b;\nd := 2000;\nb := DoProc(\"Mk\", {});\n:RETURN Eval(b, 1);\n:ENDPROC;\n"
	if renameAt(text, 11, 1, "c") != nil {
		t.Error("a block returned up: Sx's d renamed to c")
	}
	// Library script with no top-level caller of Sx: only abovePassed[Sx] joins Mk and Sx.
	libText := ":PROCEDURE Mk;\n:DECLARE c;\nc := 3;\n:RETURN {|z| c + z};\n:ENDPROC;\n:PROCEDURE Sx;\n:DECLARE d, b;\nd := 2000;\nb := DoProc(\"Mk\", {});\n:RETURN Eval(b, 1);\n:ENDPROC;\n"
	if renameAt(libText, 8, 1, "c") != nil {
		t.Error("a block returned up (library): Sx's d renamed to c")
	}
}

// [spec feature.code_actions/A13] — in a data source the builder ends
// :PARAMETERS at the first ';', a comment's among them: suppressing a
// finding on a later line of the list takes the form for the whole file,
// whatever the first default is (RunDS: 2 before, "No default value for
// one or more parameters" after a line comment inside it).
func TestSuppress_InAParametersListWhateverItsDefaults(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile, opts.CheckHungarianNotation = true, true
	for _, first := range []string{".T.", ".F.", "NIL", "nil", "{.T.}", "!.T.", "IIf(.T., 1, 2)", ".T. .AND. .F.", "1"} {
		text := ":PARAMETERS bReady := " + first + ",\n  count := 2;\n:RETURN count;\n"
		all := GetDiagnostics(text, opts)
		found := false
		for _, d := range all {
			if d.Code != CodeHungarianNotation || d.Range.Start.Line != 1 {
				continue
			}
			found = true
			for _, a := range GetCodeActions(text, nil, nil, nil, all, d.Range, CodeActionContext{}, true) {
				if len(a.Edits) == 0 || !strings.Contains(a.Edits[0].NewText, "@ssl-disable") {
					continue
				}
				if !strings.HasSuffix(a.Title, "in this file") {
					t.Errorf("first default %s: offered %q", first, a.Title)
				}
				if got := applyProviderEdits(t, text, a.Edits); len(codesOf(t, got, opts, CodeDatasourceDefaultRequired)) != 0 {
					t.Errorf("first default %s: the fix gives\n%s", first, got)
				}
			}
		}
		if !found {
			t.Errorf("first default %s: no hungarian_notation on line 2", first)
		}
	}
}

// [spec feature.formatting] — a region opened and closed on one line has
// the text between as its body, an empty one included: GetRegion returns
// it as written (the SSL runner: "[]" and "[ ]", "[\t]" once split), so
// formatting, of the file or of the line, keeps the line whole.
func TestFormat_ARegionOnOneLine(t *testing.T) {
	for _, line := range []string{":REGION R;:ENDREGION;", ":REGION R; :ENDREGION;", ":REGION R;  x  :ENDREGION;"} {
		text := ":PROCEDURE P;\n:DECLARE s;\n" + line + "\ns := GetRegion(\"R\");\n:RETURN \"[\" + s + \"]\";\n:ENDPROC;\n"
		if got := formatted(t, text, DefaultFormattingOptions()); !strings.Contains(got, "\t"+line+"\n") {
			t.Errorf("%q: formatted to\n%s", line, got)
		}
		if got := applyEdits(text, FormatDocumentRange(text, 2, 2, len(line), DefaultFormattingOptions())); !strings.Contains(got, line+"\n") {
			t.Errorf("%q: range formatted to\n%s", line, got)
		}
	}
	// After a body's last text, too.
	text := ":REGION R;\n{\"a\": 1}:ENDREGION;\n:RETURN 1;\n"
	if got := formatted(t, text, DefaultFormattingOptions()); !strings.Contains(got, "}:ENDREGION;") {
		t.Errorf("formatted to\n%s", got)
	}
}

// [spec diag.unclosed_block] — as the compiler reads a region, the first
// `:ENDREGION` that whitespace, line ends included, and `;` follow closes
// it; one with no `;` after it is body text, at the start of a line too
// (the SSL runner: "first\n:ENDREGION\nmore").
func TestRegion_ClosedOnlyByAnEndregionWithItsSemicolon(t *testing.T) {
	for text, want := range map[string]string{
		":DECLARE s;\n:REGION R;\nfirst\n:ENDREGION\nmore\n:ENDREGION;\ns := GetRegion(\"R\");\n:RETURN s;\n": "\nfirst\n:ENDREGION\nmore\n",
		":DECLARE s;\n:REGION R;\nfirst\n:ENDREGION\n;\ns := GetRegion(\"R\");\n:RETURN s;\n":                 "\nfirst\n",
	} {
		if got := GetDiagnostics(text, DefaultDiagnosticOptions()); len(got) != 0 {
			t.Errorf("%q: %v, want none", text, got)
		}
		for _, tk := range lexer.NewLexer(text).Tokenize() {
			if tk.Type == lexer.TokenRegionBody && tk.Text != want {
				t.Errorf("%q: body %q, want %q", text, tk.Text, want)
			}
		}
		if got := formatted(t, text, DefaultFormattingOptions()); !strings.Contains(got, want) {
			t.Errorf("%q: formatted to\n%s", text, got)
		}
	}
	text := ":DECLARE s;\n:REGION R;\nfirst\n  :ENDREGION /* c */;\ns := GetRegion(\"R\");\n:RETURN s;\n"
	if got := codesOf(t, text, DefaultDiagnosticOptions(), CodeUnclosedBlock); len(got) != 1 {
		t.Errorf("a comment before the ';': %v, want the region unclosed", got)
	}
}

// [spec diag.catch_order_before_finally] — a :PROCEDURE or :ENDPROC ends
// every block left open before it (unclosed_block's): a clause in the
// next procedure belongs to no :TRY or :BEGINCASE of the last, and the
// rules for clause order say nothing of it.
func TestBlocks_LeftOpenEndWithTheirProcedure(t *testing.T) {
	for text, codes := range map[string][]string{
		":PROCEDURE A;\n:DECLARE i;\n:TRY;\ni := 1;\n:FINALLY;\n:ENDPROC;\n:PROCEDURE B;\n:CATCH;\n:ENDPROC;\n":            {CodeCatchOrderBeforeFinally},
		":PROCEDURE A;\n:DECLARE i;\n:TRY;\ni := 1;\n:FINALLY;\ni := 2;\n:ENDPROC;\n:PROCEDURE B;\n:FINALLY;\n:ENDPROC;\n": {CodeSingleFinally},
		":PROCEDURE A;\n:DECLARE i;\n:TRY;\ni := 1;\n:CATCH;\ni := 2;\n:ENDPROC;\n:PROCEDURE B;\n:CATCH;\n:ENDPROC;\n":     {CodeSingleCatch},
		":PROCEDURE A;\n:DECLARE i;\n:TRY;\ni := 1;\n:ENDPROC;\n:PROCEDURE B;\n:ENDTRY;\n:ENDPROC;\n":                      {CodeTryRequiresHandler},
		":PROCEDURE A;\n:BEGINCASE;\n:CASE .T.;\n:EXITCASE;\n:ENDPROC;\n:PROCEDURE B;\n:RETURN 1;\n:ENDPROC;\n":            {CodeExitCaseLastInBranch},
	} {
		for _, code := range codes {
			if got := codesOf(t, text, DefaultDiagnosticOptions(), code); len(got) != 0 {
				t.Errorf("%q: %v", text, got)
			}
		}
	}
	text := ":PROCEDURE A;\n:BEGINCASE;\n:CASE .T.;\n:ENDPROC;\n:PROCEDURE B;\n:EXITCASE;\n:ENDPROC;\n"
	got := codesOf(t, text, DefaultDiagnosticOptions(), CodeExitCaseLastInBranch)
	if len(got) != 1 || got[0].Range.Start.Line != 5 || strings.Contains(got[0].Message, "Statement after") {
		t.Errorf("an :EXITCASE in the next procedure: %v, want the one outside a branch, on it", got)
	}
}

// [spec diag.duplicate_procedure] — the compiler reads a dotted procedure
// name whole (the SSL runner: `:PROCEDURE A.B;` beside `:PROCEDURE A;`
// runs, two `A.B` give "Duplicate procedure a.b").
func TestDuplicateProcedure_ADottedNameIsWhole(t *testing.T) {
	if got := codesOf(t, ":PROCEDURE A.B;\n:RETURN 1;\n:ENDPROC;\n:PROCEDURE A;\n:RETURN 2;\n:ENDPROC;\n:RETURN DoProc(\"A\");\n", DefaultDiagnosticOptions(), CodeDuplicateProcedure); len(got) != 0 {
		t.Errorf("A.B and A: %v", got)
	}
	if got := codesOf(t, ":PROCEDURE A.B;\n:RETURN 1;\n:ENDPROC;\n:PROCEDURE a.b;\n:RETURN 2;\n:ENDPROC;\n", DefaultDiagnosticOptions(), CodeDuplicateProcedure); len(got) != 1 || !strings.Contains(got[0].Message, "'a.b'") {
		t.Errorf("A.B twice: %v", got)
	}
}

// [spec feature.hover] — a variable named like a keyword is the variable
// in a code block too: written without its colon it is a name (the SSL
// runner: 25).
func TestHover_AKeywordNamedVariableInABlock(t *testing.T) {
	text := ":DECLARE step, IF, next, to, b, n, return, case;\nstep := 1; IF := 2; next := 3; to := 4; return := 5; case := 6;\nb := {|x| x + step + IF + next + to + return + case};\nn := Eval(b, 1) + step + IF;\n:RETURN n;\n"
	block := strings.Index(text, "{|x|")
	procs, vars := parsedSymbols(text)
	for _, name := range []string{"step", "IF", "next", "to", "return", "case"} {
		at := block + strings.Index(text[block:], " "+name) + 1
		for _, k := range []int{0, len(name) / 2, len(name)} {
			_, line, col := cursorText(t, text[:at+k]+"|@"+text[at+k:])
			if h := GetHover(text, line, col, procs, vars); h == nil || strings.Contains(h.Contents, "keyword") {
				t.Errorf("%s at +%d: %+v", name, k, h)
			}
		}
	}
}

// [spec diag.builder_directive_left_in_sql] [spec diag.nullasblank_value]
// — the SQL data source builder lifts `:NAME := word;` only, and drops
// what stands before the first :PARAMETERS; a directive it leaves goes to
// the database with the SQL (the SSL runner: `near ":NULLASBLANK":
// syntax error`), and a word it reads is on for true and y, off for any
// other.
func TestDataSource_ADirectiveTheBuilderLeavesInTheSQL(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for text, want := range map[string]string{
		":NULLASBLANK := .F.;\nselect 1 as v\n":                       CodeBuilderDirectiveLeftInSQL,
		":PARAMETERS n := 1;\n:NULLASBLANK := .F.;\nselect @n as v\n": CodeBuilderDirectiveLeftInSQL,
		":DSN := my-db;\nselect 1 as v\n":                             CodeBuilderDirectiveLeftInSQL,
		":TABLENAME := dbo.ORDERS;\nselect 1 as v\n":                  CodeBuilderDirectiveLeftInSQL,
		":NULLASBLANK := .F.;\n:PARAMETERS n := 1;\nselect @n as v\n": CodeNullAsBlankValue,
		":NULLASBLANK := no;\nselect 1 as v\n":                        CodeNullAsBlankValue,
		":DSN := DATABASE;\n:NULLASBLANK := true;\nselect 1 as v\n":   "",
	} {
		got := GetDiagnostics(text, opts)
		if want == "" && len(got) != 0 || want != "" && (len(got) != 1 || got[0].Code != want) {
			t.Errorf("%q: %v, want %q alone", text, got, want)
		}
		if want == CodeNullAsBlankValue && strings.Contains(text, "no;") && !strings.Contains(got[0].Message, "'no' as off") {
			t.Errorf("%q: %q", text, got[0].Message)
		}
	}
}

// [spec diag.comment_text_after_terminator] — a statement after a
// comment's `;` that starts with a number glued to its exponent is
// scientific_notation's, not stranded text (the SSL runner compiles it).
func TestCommentText_NotAnExponentNumber(t *testing.T) {
	for _, stmt := range []string{"1e2;", "1E2;", "1e+2;", "1e2 + 1;"} {
		if got := codesOf(t, "/* c;\n"+stmt+"\n", DefaultDiagnosticOptions(), CodeCommentTextAfterTerminator); len(got) != 0 {
			t.Errorf("%q: %v", stmt, got)
		}
	}
	if got := codesOf(t, "/* c;\nis a note;\n", DefaultDiagnosticOptions(), CodeCommentTextAfterTerminator); len(got) != 1 {
		t.Errorf("stranded prose: %v, want the finding", got)
	}
}

// [spec diag.code_block_structure] — a code block whose parameter list
// has no closing '|' does not compile (the SSL runner: "Expected |, found
// }").
func TestCodeBlock_MissingItsSecondPipe(t *testing.T) {
	for _, block := range []string{"{|a}", "{|a + 1}", "{|1}", "{|a, 1}"} {
		if got := codesOf(t, ":DECLARE x;\nx := "+block+";\n:RETURN 1;\n", DefaultDiagnosticOptions(), CodeCodeBlockStructure); len(got) != 1 {
			t.Errorf("%s: %v, want one finding", block, got)
		}
	}
	if got := codesOf(t, ":DECLARE x;\nx := {|a| a + 1};\n:RETURN 1;\n", DefaultDiagnosticOptions(), CodeCodeBlockStructure); len(got) != 0 {
		t.Errorf("a whole block: %v", got)
	}
}

// [spec feature.hover] — a code-block parameter spelled like a keyword is
// the parameter in its `|…|` list too, not the keyword, as the server
// asks (CodeBlockAt, Symbols).
func TestHover_AKeywordNamedBlockParameterInItsList(t *testing.T) {
	text := ":DECLARE f;\nf := {|while, step| while + step};\n:RETURN Eval(f, 1, 2);\n"
	for _, name := range []string{"while", "step"} {
		at := strings.Index(text, name)
		for _, k := range []int{0, len(name) / 2, len(name)} {
			_, line, col := cursorText(t, text[:at+k]+"|@"+text[at+k:])
			procs, vars := parsedSymbols(text)
			if block := CodeBlockAt(lexText(text), line, col); block != nil {
				procs, vars = block.Symbols(line, col, procs, vars)
			}
			if h := GetHover(text, line, col, procs, vars); h == nil || !strings.Contains(h.Contents, "code block parameter") {
				t.Errorf("%s at +%d: %+v", name, k, h)
			}
		}
	}
}

// [spec diag.builder_directive_left_in_sql] — the SQL data source builder
// takes out the first `:NAME := word;` of each name and every copy of it
// written the same, and drops what stands before the :PARAMETERS; any
// other directive goes to the database with the SQL (each shape compared
// with the SSL runner's builder).
func TestDataSource_DirectivesAsTheBuilderLiftsThem(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	const p, q = ":PARAMETERS nA := 1;\n", "SELECT id FROM item WHERE id = @nA\n"
	for text, left := range map[string]bool{
		p + ":DSN := DATABASE;\n:DSN := DICTIONARY;\n" + q:                   true,
		p + ":TABLENAME := a;\n:TABLENAME := b;\n" + q:                       true,
		p + ":NULLASBLANK := true;\n:NULLASBLANK := false;\n" + q:            true,
		p + ":DSN := DATABASE;\n:DSN:=DATABASE;\n" + q:                       true,
		p + ":DSN := DATABASE;\n:DSN := DATABASE;\n" + q:                     false,
		":DSN := DATABASE;\n" + p + ":DSN := DICTIONARY;\n" + q:              true,
		":DSN := DATABASE;\n:DSN := DICTIONARY;\nSELECT id FROM item\n":      true,
		":DSN := DATABASE;\n:DSN := DICTIONARY;\n" + p + q:                   false,
		p + ":INVARIANTDATECOLUMNS := a;\n:INVARIANTDATECOLUMNS := b;\n" + q: true,
		p + ":TABLENAME = item;\n" + q:                                       true,
		p + ":TABLENAME item;\n" + q:                                         true,
		p + ":DSN := ;\n" + q:                                                true,
		p + ":INVARIANTDATECOLUMNS = a;\n" + q:                               true,
		p + ":INVARIANTDATECOLUMNS := ;\n" + q:                               false,
		p + ":TABLENAME := itemé;\n" + q:                                     false,
		p + ":DSN := my-db;\n:DSN := X;\n" + q:                               true,
		p + ":DSN /* c */ := X;\n" + q:                                       false,
	} {
		if got := codesOf(t, text, opts, CodeBuilderDirectiveLeftInSQL); (len(got) > 0) != left {
			t.Errorf("%q: %v, want left in the SQL %v", text, got, left)
		}
	}
}

// [spec diag.datasource_default_required] — the builder writes each item
// of an SSL data source's :PARAMETERS as `:DEFAULT name, value;`; an
// item that is not a name and one expression does not compile (each
// shape run with RunDS in the SSL runner).
func TestDataSource_AParametersItemTheBuilderCannotWrite(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for head, at := range map[string]string{
		"nA := 1\n\tnB := 2":          "nB",
		"n A := 1":                    "A",
		"1x := 1":                     "x",
		"\"x\" := 1":                  "\"x\"",
		"nA[1] := 1":                  "[",
		"nA := 1 2":                   "2",
		"nA := (1, 2)":                ",",
		"nA := Max(1, 2) nB := 2":     "nB",
		"nA := 1, nB := 2":            "",
		"nA := {1, 2}, nB := \"x;y\"": "",
		"nA := .T., sB := 'q'":        "",
		"nA := {|x| x}":               "",
		"step := 1":                   "",
	} {
		text := ":PARAMETERS " + head + ";\n:RETURN 1;\n"
		var got []string
		for _, d := range GetDiagnostics(text, opts) {
			if d.Code == CodeDatasourceDefaultRequired {
				got = append(got, textAt(text, d.Range))
			}
		}
		if at == "" && len(got) != 0 || at != "" && (len(got) != 1 || !strings.HasPrefix(got[0], at)) {
			t.Errorf("%q: %q, want one at %q", head, got, at)
		}
	}
}

// textAt is the text of a one-line range, in characters.
func textAt(text string, r Range) string {
	line := []rune(strings.Split(text, "\n")[r.Start.Line])
	return string(line[r.Start.Character:min(r.End.Character, len(line))])
}

// [spec diag.missing_semicolon] — in a SQL data source, a header whose
// last statement has no `;` is not the file's last statement when SQL
// follows it; the message says so.
func TestMissingSemicolon_TheHeadersLastBeforeSQL(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for _, text := range []string{":PARAMETERS nA := 1\nSELECT id FROM item WHERE id = @nA\n", ":INVARIANTDATECOLUMNS := a\nSELECT id FROM item\n"} {
		var got []string
		for _, d := range GetDiagnostics(text, opts) {
			if d.Code == CodeMissingSemicolon {
				got = append(got, d.Message)
			}
		}
		if len(got) != 1 || !strings.Contains(got[0], "before the SQL") {
			t.Errorf("%q: %q", text, got)
		}
	}
}

// [spec diag.builder_directive_left_in_sql] [spec feature.diagnostics_pipeline]
// — the builder takes a directive out from anywhere, after the SQL too:
// such a file stays a SQL data source, the directive's `;` is no
// misplaced semicolon, and one the builder leaves is reported (each
// shape compared with the SSL runner's builder).
func TestDataSource_ADirectiveAfterTheSQL(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	const b = ":PARAMETERS nA := 1;\nSELECT id FROM item WHERE id = @nA AND name <> 'x'\n"
	for text, want := range map[string]string{
		b + ":DSN := DATABASE;\n":              "",
		b + ":NULLASBLANK := false;\n":         "",
		b + ":INVARIANTDATECOLUMNS := a, b;\n": "",
		b + ":DSN := DATA-BASE;\n":             CodeBuilderDirectiveLeftInSQL,
		b + ":DSN = DATABASE;\n":               CodeBuilderDirectiveLeftInSQL,
		":PARAMETERS nA := 1;\n:DSN := DATABASE;\nSELECT id FROM item WHERE id = @nA\n:DSN := DICTIONARY;\n": CodeBuilderDirectiveLeftInSQL,
		":PARAMETERS nA := 1;\n:DSN := DATABASE;\nSELECT id FROM item WHERE id = @nA\n:DSN := DATABASE;\n":   "",
	} {
		var got []string
		for _, d := range GetDiagnostics(text, opts) {
			got = append(got, d.Code)
		}
		if want == "" && len(got) != 0 || want != "" && !slices.Equal(got, []string{want}) {
			t.Errorf("%q: %v, want [%s]", text, got, want)
		}
	}
}

// [spec diag.builder_directive_left_in_sql] — the builder takes the
// comments out first, then the first `:NAME := value;` of each name and
// its copies, from anywhere; a directive it leaves in the SQL, also one
// with no `;` after the SQL or one not in capitals, fails (each shape run
// with RunDS in the SSL runner).
func TestDataSource_DirectivesAsTheBuilderReadsTheWholeFile(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	const p, q = ":PARAMETERS nA := 1;\n", "SELECT @nA AS v\n"
	for text, want := range map[string]string{
		p + q + ":DSN := DATABASE\n":                             CodeBuilderDirectiveLeftInSQL,
		p + q + ":TABLENAME := item\n":                           CodeBuilderDirectiveLeftInSQL,
		p + q + ":INVARIANTDATECOLUMNS := a\n":                   CodeBuilderDirectiveLeftInSQL,
		"SELECT 1 AS v\n:DSN := DATABASE\n":                      CodeBuilderDirectiveLeftInSQL,
		"SELECT 1 AS v\r\n:DSN := DATABASE\r\n":                  CodeBuilderDirectiveLeftInSQL,
		p + "SELECT @nA AS v :DSN := DATABASE\n":                 CodeBuilderDirectiveLeftInSQL,
		p + q + ":DSN := DATABASE /* note */\n":                  CodeBuilderDirectiveLeftInSQL,
		"SELECT 1 AS v\n:dsn := DATABASE;\n":                     CodeBuilderDirectiveLeftInSQL,
		p + q + ":NullAsBlank := false;\n":                       CodeBuilderDirectiveLeftInSQL,
		p + ":DSN : = DATABASE;\n" + q:                           CodeBuilderDirectiveLeftInSQL,
		"SELECT 1 AS v\n:DSN := DATABASE;\n":                     "",
		"SELECT 1 AS v\n:DSN /* c */ := DATABASE;\n":             "",
		p + "-- :DSN := my-db;\n" + q:                            "",
		p + "/* old: :NULLASBLANK := .F.; */\n" + q:              "",
		p + ":DSN := DATABASE;\n/* :DSN := DICTIONARY; */\n" + q: "",
		p + "SELECT @nA AS v -- :DSN := my-db;\n":                "",
		p + "/*+ :DSN := my-db; */\n" + q:                        "",
		p + "SELECT @nA AS v, ':DSN := my-db;' AS w\n":           "",
	} {
		var got []string
		for _, d := range GetDiagnostics(text, opts) {
			if d.Severity == SeverityError {
				got = append(got, d.Code)
			}
		}
		if want == "" && len(got) != 0 || want != "" && !slices.Equal(got, []string{want}) {
			t.Errorf("%q: %v, want [%s]", text, got, want)
		}
	}
}

// A one-part ExecFunction name is a script's, never a procedure's (the SSL
// runner runs the script `Calc` beside a procedure Calc of the caller):
// definition, colouring and the array's hints leave it; a one-part DoProc
// keeps them.

// [spec feature.definition/A7]
func TestFindDefinitionCrossFile_AOnePartExecFunction(t *testing.T) {
	const text = ":PROCEDURE Calc;\n:PARAMETERS nA;\n:ENDPROC;\nx := ExecFunction(\"Calc\", {1});\ny := DoProc(\"Calc\", {1});\n"
	procs, vars := parseText(text)
	tokens := lexer.NewLexer(text).Tokenize()
	if locs := FindDefinitionCrossFile(text, tokens, 4, 20, "file:///t.ssl", procs, vars, nil); len(locs) != 0 {
		t.Errorf("ExecFunction: %+v, want nothing", locs)
	}
	if locs := FindDefinitionCrossFile(text, tokens, 5, 14, "file:///t.ssl", procs, vars, nil); len(locs) != 1 {
		t.Errorf("DoProc: %+v, want the procedure", locs)
	}
}

// [spec feature.semantic_tokens/A13]
func TestSemanticTokens_AOnePartExecFunction(t *testing.T) {
	got := semanticDesc(":PROCEDURE Local;\n:ENDPROC;\nx := ExecFunction(\"Local\");\n", SemanticTokenOptions{IncludesResolved: true})
	if n := strings.Count(strings.Join(got, "\n"), "Local function"); n != 1 {
		t.Errorf("Local has %d function tokens, want the header alone:\n  %s", n, strings.Join(got, "\n  "))
	}
}

// [spec feature.inlay_hints]
func TestInlayHints_AOnePartExecFunction(t *testing.T) {
	const procedure = ":PROCEDURE P;\n:PARAMETERS nA, nB;\n:ENDPROC;\n"
	if got := labelled(t, procedure+`ExecFunction("P", {1, 2});`); strings.Contains(got, "nA@") {
		t.Errorf("ExecFunction: %s, want no procedure parameter hints", got)
	}
	if got := labelled(t, procedure+`DoProc("P", {1, 2});`); !strings.Contains(got, "nA@1") {
		t.Errorf("DoProc: %s, want the procedure's parameters", got)
	}
}

// [spec diag.dot_property_access] — a :PROCEDURE name keeps its dot (the
// SSL runner compiles `:PROCEDURE A.B;`): no finding on it.
func TestDotPropertyAccess_ADottedProcedureName(t *testing.T) {
	for _, d := range GetDiagnostics(":PROCEDURE A.B;\n:RETURN 2;\n:ENDPROC;\n:RETURN 1;\n", DefaultDiagnosticOptions()) {
		if d.Severity == SeverityError {
			t.Errorf("%s: %s", d.Code, d.Message)
		}
	}
	procs, _ := parseText(":PROCEDURE A.B;\n:RETURN 2;\n:ENDPROC;\n")
	if len(procs) != 1 || procs[0].Name != "A.B" {
		t.Errorf("%+v, want the procedure A.B", procs)
	}
}

// [spec diag.datasource_default_required] — in an SSL data source a
// default glued to its exponent (`1e2`) is scientific_notation's alone
// (the SSL runner: RunDS gives 100); a value split by a space is not.
func TestDataSource_AnExponentDefault(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for value, want := range map[string]bool{"1e2": false, "2e-1": false, "(1e2)": false, "{1e2}": false, "1e2 + 1": false, "1 e2": true} {
		got := false
		for _, d := range GetDiagnostics(":PARAMETERS nA := "+value+";\n:RETURN nA;\n", opts) {
			got = got || d.Code == CodeDatasourceDefaultRequired
		}
		if got != want {
			t.Errorf("%s: datasource_default_required %v, want %v", value, got, want)
		}
	}
}

// [spec diag.no_default_statements_in_datasource] — the builder reads
// only `:PARAMETERS` in capitals: a helper procedure's `:parameters` is
// plain SSL, and its :DEFAULT is how it defaults (the SSL runner: RunDS
// gives '6').
func TestDataSource_ALowerCaseParametersInAHelper(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for _, d := range GetDiagnostics(":PROCEDURE H;\n:parameters p;\n:DEFAULT p, 5;\n:RETURN p;\n:ENDPROC;\n:PARAMETERS nA := 1;\n:RETURN LimsString(DoProc(\"H\")+nA);\n", opts) {
		if d.Code == CodeNoDefaultStatementsInDatasource {
			t.Errorf("%s", d.Message)
		}
	}
}

// [spec diag.default_on_declare_line] [spec diag.redeclare_is_noop] — a
// `.T.`, `.F.` or NIL default is a value, not the end of the list: the
// names after it are parameters (the SSL runner: RunDS runs
// `:PARAMETERS bA := .T., nB := 2;` and gives 2).
func TestDataSource_AKeywordValuedDefault(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	codes := func(text string) map[string]bool {
		out := map[string]bool{}
		for _, d := range GetDiagnostics(text, opts) {
			out[d.Code] = true
		}
		return out
	}
	for _, v := range []string{".T.", ".F.", "NIL", "(.T.)"} {
		if got := codes(":PARAMETERS bA := " + v + ", nB := 2;\n:DEFAULT nB, 3;\n:RETURN nB;\n"); got[CodeDefaultOnDeclareLine] {
			t.Errorf("%s: nB called no parameter", v)
		}
		if got := codes(":PARAMETERS bA := " + v + ", nB := 2, nB := 3;\n:RETURN nB;\n"); !got[CodeRedeclareIsNoop] {
			t.Errorf("%s: nB named twice, no hint", v)
		}
	}
}

// [spec diag.unknown_method] — an inline-code body is text, not code: a
// `Me:Nope()` there is no call (the SSL runner compiles the class and
// runs it); one in a procedure is.
func TestUnknownMethod_InAnInlineCodeBody(t *testing.T) {
	const class = ":CLASS Kls;\n:PROCEDURE Run;\n:RETURN GetInlineCode(\"X\");\n:ENDPROC;\n:BEGININLINECODE X;\nMe:Nope();\n:ENDINLINECODE;\n"
	tokens := lexer.NewLexer(class).Tokenize()
	if got := checkUnknownMethods(tokens, ExtractClassSites(tokens)); len(got) != 0 {
		t.Errorf("inline body: %+v", got)
	}
	called := strings.Replace(class, ":RETURN GetInlineCode", "Me:Nope();\n:RETURN GetInlineCode", 1)
	tokens = lexer.NewLexer(called).Tokenize()
	if got := checkUnknownMethods(tokens, ExtractClassSites(tokens)); len(got) != 1 {
		t.Errorf("in a procedure: %+v, want one", got)
	}
}

// [spec diag.unknown_method] [spec diag.base_requires_inherit]
// [spec diag.one_class_per_file] — what an inline-code body declares is
// text: its :PROCEDURE is no method, its :INHERIT no parent and its :CLASS
// no second class; and `:PROCEDURE B.X` declares no `B` (the SSL runner:
// "Invalid method in call Base:b()" for the first two, 1 for the class
// that holds a :CLASS in its body).
func TestClassRules_WhatAnInlineCodeBodyDeclares(t *testing.T) {
	codes := func(src string) map[string]int {
		out := map[string]int{}
		for _, d := range GetDiagnostics(src, DefaultDiagnosticOptions()) {
			out[d.Code]++
		}
		return out
	}
	for src, want := range map[string]string{
		":CLASS T;\n:PROCEDURE A;\n:RETURN Me:B();\n:ENDPROC;\n:BEGININLINECODE I;\n:PROCEDURE B;\n:RETURN 2;\n:ENDPROC;\n:ENDINLINECODE;\n": CodeUnknownMethod,
		":CLASS T;\n:PROCEDURE A;\n:RETURN Me:B();\n:ENDPROC;\n:PROCEDURE B.X;\n:RETURN 2;\n:ENDPROC;\n":                                     CodeUnknownMethod,
		":CLASS T;\n:BEGININLINECODE I;\n:INHERIT T.P;\n:ENDINLINECODE;\n:PROCEDURE A;\n:RETURN Base:B();\n:ENDPROC;\n":                      CodeBaseRequiresInherit,
		":CLASS T;\n:BEGININLINECODE I;\n:INHERIT T.P;\n:ENDINLINECODE;\n:PROCEDURE A;\n:RETURN Me:B();\n:ENDPROC;\n":                        CodeUnknownMethod,
	} {
		if got := codes(src); got[want] != 1 {
			t.Errorf("%q: %v, want one %s", src, got, want)
		}
	}
	const inner = ":CLASS T;\n:BEGININLINECODE I;\n:CLASS D;\n:ENDINLINECODE;\n:PROCEDURE A;\n:RETURN 1;\n:ENDPROC;\n"
	if got := codes(inner); got[CodeOneClassPerFile] != 0 {
		t.Errorf("a :CLASS in an inline-code body: %v", got)
	}
	const declared = ":CLASS T;\n:PROCEDURE A;\n:RETURN Me:B();\n:ENDPROC;\n:PROCEDURE B;\n:RETURN 2;\n:ENDPROC;\n"
	if got := codes(declared); got[CodeUnknownMethod] != 0 {
		t.Errorf("a declared B: %v", got)
	}
}

// [spec diag.dot_property_access] — a member call may name a dotted
// procedure of the class whole (the SSL runner: `Me:B.X()` gives 2); a dot
// after a receiver that names none is still reported.
func TestDotPropertyAccess_ACallOfADottedMethod(t *testing.T) {
	count := func(src string) (n int) {
		for _, d := range GetDiagnostics(src, DefaultDiagnosticOptions()) {
			if d.Code == CodeDotPropertyAccess {
				n++
			}
		}
		return n
	}
	const class = ":CLASS T;\n:PROCEDURE A;\n:RETURN Me:B.X() + Me:b.x();\n:ENDPROC;\n:PROCEDURE B.X;\n:RETURN 2;\n:ENDPROC;\n"
	if n := count(class); n != 0 {
		t.Errorf("a call of B.X: %d findings, want none", n)
	}
	if n := count(strings.Replace(class, "Me:b.x()", "Me:B.Y()", 1)); n != 1 {
		t.Errorf("a call of B.Y, which nothing declares: %d findings, want one", n)
	}
}

// [spec diag.non_logical_condition] [spec diag.step_zero_literal]
// [spec diag.mixed_type_operator] — a number written with a unary plus is
// a number, as one with a minus is (the SSL runner: "invalid operand: 2
// … for operator: asBool" for `:IF +2;`, a loop that never ends for
// `:STEP +0`, "invalid operand: 1 … for operator: +" for `"a" + +1`).
func TestRules_ANumberWithAUnaryPlus(t *testing.T) {
	for src, code := range map[string]string{
		":DECLARE x;\n:IF +2;\nx := 1;\n:ENDIF;\n":           CodeNonLogicalCondition,
		":DECLARE x;\nx := +1 .AND. .T.;\n":                  CodeNonLogicalCondition,
		":DECLARE x;\n:WHILE (+0);\nx := 1;\n:ENDWHILE;\n":   CodeNonLogicalCondition,
		":DECLARE i;\n:FOR i := 1 :TO 3 :STEP +0;\n:NEXT;\n": CodeStepZeroLiteral,
		":DECLARE s;\ns := \"a\" + +1;\n":                    CodeMixedTypeOperator,
	} {
		n := 0
		for _, d := range GetDiagnostics(src, DefaultDiagnosticOptions()) {
			if d.Code == code {
				n++
			}
		}
		if n != 1 {
			t.Errorf("%q: %d %s, want one", src, n, code)
		}
	}
}

// nFindings is how many findings of code GetDiagnostics gives src.
func nFindings(src, code string, opts DiagnosticOptions) int {
	n := 0
	for _, d := range GetDiagnostics(src, opts) {
		if d.Code == code {
			n++
		}
	}
	return n
}

// [spec diag.base_standalone] [spec diag.me_outside_class] — a builder
// directive's value is a word of the data source's header, no `Base` or
// `Me` (the SSL runner's RunDS returns [[1]] for `:TABLENAME := Base;`).
func TestClassReferences_ADirectiveValueIsNoBaseOrMe(t *testing.T) {
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	for _, src := range []string{":PARAMETERS nLab := 1;\n:TABLENAME := Base;\nSELECT @nLab AS v\n", ":DSN := Me;\nSELECT 1 AS v\n", ":tablename := base;\nSELECT 1 AS v\n", ":NULLASBLANK Me;\nSELECT 1 AS v\n"} {
		if n := nFindings(src, CodeBaseStandalone, ds) + nFindings(src, CodeMeOutsideClass, ds); n != 0 {
			t.Errorf("%q: %d findings", src, n)
		}
	}
	if n := nFindings(":DECLARE x;\nx := Base;\n", CodeBaseStandalone, DefaultDiagnosticOptions()); n != 1 {
		t.Errorf("a script's Base: %d findings, want one", n)
	}
}

// [spec diag.non_logical_condition] [spec diag.arithmetic_type_mismatch] —
// a number with any signs is a number (the SSL runner: "invalid operand:
// -1 … for operator: asBool" for `:IF -+1;`, and "invalid operand: 1 …
// for operator: -" for `"a" - +1`).
func TestRules_ANumberWithSeveralSigns(t *testing.T) {
	for src, code := range map[string]string{
		":DECLARE x;\n:IF -+1;\nx := 1;\n:ENDIF;\n":   CodeNonLogicalCondition,
		":DECLARE x;\n:IF - -2;\nx := 1;\n:ENDIF;\n":  CodeNonLogicalCondition,
		":DECLARE x;\n:IF -(+2);\nx := 1;\n:ENDIF;\n": CodeNonLogicalCondition,
		":DECLARE b;\nb := +-1 .OR. .T.;\n":           CodeNonLogicalCondition,
		":DECLARE s;\ns := \"a\" - +1;\n":             CodeArithmeticTypeMismatch,
		":DECLARE s;\ns := +2 * \"a\";\n":             CodeArithmeticTypeMismatch,
	} {
		if n := nFindings(src, code, DefaultDiagnosticOptions()); n != 1 {
			t.Errorf("%q: %d %s, want one", src, n, code)
		}
	}
}

// [spec diag.stray_block_keyword] — an :IF has one :ELSE (the SSL runner:
// "Unsupported directive :ELSE" for a second); nested blocks each have
// their own.
func TestStrayBlockKeyword_ASecondElse(t *testing.T) {
	if n := nFindings(":DECLARE x;\n:IF .T.;\nx:=1;\n:ELSE;\nx:=2;\n:ELSE;\nx:=3;\n:ENDIF;\n", CodeStrayBlockKeyword, DefaultDiagnosticOptions()); n != 1 {
		t.Errorf("second :ELSE: %d findings, want one", n)
	}
	for _, src := range []string{
		":DECLARE x;\n:IF .T.;\n:IF .F.;\nx:=1;\n:ELSE;\nx:=2;\n:ENDIF;\n:ELSE;\nx:=3;\n:ENDIF;\n",
		":DECLARE x;\n:IF .T.;\n:ELSE;\n:IF .F.;\n:ELSE;\n:ENDIF;\n:ENDIF;\n",
	} {
		if n := nFindings(src, CodeStrayBlockKeyword, DefaultDiagnosticOptions()); n != 0 {
			t.Errorf("%q: %d findings", src, n)
		}
	}
}

// [spec diag.invariant_date_columns_quoted] — single quotes break the
// code the builder writes (the SSL runner: "Expected ,, found a"), double
// quotes only match no column.
func TestInvariantDateColumns_SingleQuotesAreAnError(t *testing.T) {
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	severity := func(src string) DiagnosticSeverity {
		for _, d := range GetDiagnostics(src, ds) {
			if d.Code == CodeInvariantDateColumnsQuoted {
				return d.Severity
			}
		}
		return 0
	}
	if s := severity(":PARAMETERS nLab := 1;\n:INVARIANTDATECOLUMNS := 'a';\nSELECT 1 AS v\n"); s != SeverityError {
		t.Errorf("single quotes: severity %v, want error", s)
	}
	if s := severity(":PARAMETERS nLab := 1;\n:INVARIANTDATECOLUMNS := \"a\";\nSELECT 1 AS v\n"); s != SeverityWarning {
		t.Errorf("double quotes: severity %v, want warning", s)
	}
}

// [spec feature.diagnostics_pipeline] — an SSL data source whose header
// holds a `--` note or a `/* note;` comment is still SSL: a line that
// starts with a keyword ends a header statement with no `;`, and a
// `/* note;` the SSL way leaves the SSL below it, where a `*/` further
// down made one comment of it (the SSL runner: "Incorrect synatx in
// :PARAMETERS" for the first; RunDS returns [1, 2] for the second). A
// comment that holds a `;` in a SQL data source's list stays SQL's.
func TestDataSource_NotesInAnSSLHeader(t *testing.T) {
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	for text, want := range map[string]string{
		":PARAMETERS nX := 1 -- c, nY;\n:RETURN nX;\n":                                      CodeDatasourceDefaultRequired,
		":PARAMETERS nX := 1 -- c;\n:RETURN nX;\n":                                          CodeDatasourceDefaultRequired,
		":PARAMETERS nA := /* c; 1;\n:DECLARE nB;\nnB := nA AND 1;\n:RETURN nB; /* x */;\n": CodeBareLogicalOperator,
	} {
		if IsSQLModeDataSource(text) {
			t.Errorf("%q: read as SQL", text)
		}
		if n := nFindings(text, want, ds); n == 0 {
			t.Errorf("%q: no %s", text, want)
		}
	}
	for _, text := range []string{
		":PARAMETERS aIds := {1, /* more later; 2};\nz := 1;\n:RETURN aIds; /* the list */;\n",
		":PARAMETERS nA := /* the a; 1;\n:RETURN nA;\n/* done */;\n",
	} {
		if IsSQLModeDataSource(text) {
			t.Errorf("%q: read as SQL", text)
		}
		if got := GetDiagnostics(text, ds); len(got) != 0 {
			t.Errorf("%q: %v, want none", text, got)
		}
	}
	for _, text := range []string{
		":PARAMETERS nX := 1\n:DSN := Me;\nSELECT 1 AS v\n",
		":PARAMETERS sDay := \"\", /* old; kept\n for now */ nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n",
	} {
		if !IsSQLModeDataSource(text) {
			t.Errorf("%q: not read as SQL", text)
		}
	}
}

// [spec diag.invariant_date_columns_quoted] — a single quote inside a
// double-quoted or bracketed name breaks the builder's code as single
// quotes around it do (the SSL runner: "Unterminated string").
func TestInvariantDateColumns_AQuoteInsideTheName(t *testing.T) {
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	for _, name := range []string{`"it's"`, `[it's]`} {
		for _, d := range GetDiagnostics(":INVARIANTDATECOLUMNS := "+name+";\n:PARAMETERS nA := 1;\nSELECT @nA AS a", ds) {
			if d.Code == CodeInvariantDateColumnsQuoted && d.Severity != SeverityError {
				t.Errorf("%s: severity %v, want error", name, d.Severity)
			}
		}
	}
}

// [spec diag.dot_property_access] — a name with a dot in it that the file
// declares is one name to every rule: it may be a path ExecFunction takes,
// start a line after a comment's `;`, have members and be indexed (the
// SSL runner: 6, 5, 1; "Index was out of range" for `a.b[0]`, a loop that
// never ends for `:STEP 0`).
func TestRules_ADeclaredNameWithADotInIt(t *testing.T) {
	for text, want := range map[string]string{
		":DECLARE s.Target;\ns.Target := \"T.Lib.P\";\n:RETURN ExecFunction(s.Target, {3});\n": "",
		":DECLARE o.a;\n/* note;\no.a := 5;\n:RETURN o.a;\n":                                   "",
		":DECLARE V.W;\nV.W := CreateUdObject();\nV.W:Foo := 1;\n:RETURN V.W:Foo;\n":           "",
		":PROCEDURE P;\n:PARAMETERS p.a;\n/* note;\np.a += 2;\n:RETURN p.a;\n:ENDPROC;\n":      "",
		":DECLARE a.b;\na.b := {5, 6};\n:RETURN a.b[0];\n":                                     CodeZeroBasedArrayIndex,
		":DECLARE a.b, x;\na.b := {5, 6};\nx := a.b[1] + {1, 2}[0];\n:RETURN x;\n":             CodeZeroBasedArrayIndex,
		":DECLARE a.b;\na.b := {5, 6};\n:RETURN a.b[1.5];\n":                                   CodeArrayIndexWholeNumber,
		":DECLARE i.x;\n:FOR i.x := 1 :TO 3 :STEP 0;\n:NEXT;\n":                                CodeStepZeroLiteral,
		":DECLARE i.x;\n:FOR i.x := \"a\" :TO 3;\n:NEXT;\n":                                    CodeForNumericValues,
	} {
		var got []string
		for _, d := range GetDiagnostics(text, DefaultDiagnosticOptions()) {
			if d.Severity <= SeverityWarning {
				got = append(got, d.Code)
			}
		}
		if want == "" && len(got) != 0 || want != "" && !slices.Contains(got, want) {
			t.Errorf("%q: %v, want %q", text, got, want)
		}
	}
	// An object's member written with a dot is still reported, and its
	// Suppress comment is no comment cut short.
	if got := codesOf(t, ":DECLARE o, x.y;\no := CreateUdObject();\nx.y := 1;\n:RETURN o.y;\n", DiagnosticOptions{}, CodeDotPropertyAccess); len(got) != 1 {
		t.Errorf("o.y beside a declared x.y: %v, want one finding", got)
	}
	if got := codesOf(t, ":DECLARE o;\no := CreateUdObject();\n/* @ssl-disable-next-line dot_property_access;\no.a := 5;\n", DefaultDiagnosticOptions(), CodeCommentTextAfterTerminator); len(got) != 0 {
		t.Errorf("a Suppress comment: %v, want none", got)
	}
}

// [spec diag.invalid_limstypeex_comparison] — a side the comparison
// reads is the call or the literal alone: `"N" + LimsTypeEx(x) ==
// "NNUMERIC"` is true (the SSL runner), and so is a literal built with
// `+`.
func TestLimsTypeEx_OnlyAWholeSide(t *testing.T) {
	for text, want := range map[string]int{
		`"N" + LimsTypeEx(x) == "NNUMERIC"`:   0,
		`"X" + LimsTypeEx(x) != "XNUMERIC"`:   0,
		`LimsTypeEx(x) == "NUM" + "ERIC"`:     0,
		`"NUM" + "ERIC" == LimsTypeEx(x)`:     0,
		`LimsTypeEx(x) + "" == "NUMERIC"`:     0,
		`LimsTypeEx(x) == "NUMBER"`:           1,
		`"NUMBER" == LimsTypeEx(x)`:           1,
		`.T. .AND. "NUMBER" == LimsTypeEx(x)`: 1,
	} {
		if got := codesOf(t, ":DECLARE x;\nx := 1;\n:RETURN "+text+";\n", DefaultDiagnosticOptions(), CodeInvalidLimsTypeExComparison); len(got) != want {
			t.Errorf("%s: %d findings, want %d", text, len(got), want)
		}
	}
}

// [spec feature.diagnostics_pipeline] — a colon word before :PARAMETERS
// that is neither a builder directive nor an SSL keyword is a header
// statement the builder drops (the SSL runner's RunDS returns [[1]]): the
// file stays SQL, and only the word is reported. After :PARAMETERS it is
// SQL text, and an SSL data source keeps its code.
func TestDataSource_AnUnknownDirective(t *testing.T) {
	for text, sql := range map[string]bool{
		":TABLENAMES t;\n:PARAMETERS nA := 1;\nselect @nA as a\n":       true,
		":DSN x;\n:COMMENT x;\n:PARAMETERS nA := 1;\nselect @nA as a\n": true,
		":DECALRE x;\nx := 1;\n:RETURN x;\n":                            false,
		":DECLARE x;\nx := 1;\n:RETURN x;\n":                            false,
		":RETURN 1;\n":                                                  false,
	} {
		if IsSQLModeDataSource(text) != sql {
			t.Errorf("%q: read as SQL %v, want %v", text, !sql, sql)
		}
	}
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	if got := codesOf(t, ":TABLENAMES t;\n:PARAMETERS nA := 1;\nselect @nA as a\n", ds, CodeUnknownToken); len(got) != 0 {
		t.Errorf("the SQL's @nA: %v, want none", got)
	}
	if got := codesOf(t, ":PARAMETERS nA := 1;\n:FOO x;\nselect @nA as a\n", ds, CodeUnknownKeyword); len(got) != 0 {
		t.Errorf("after :PARAMETERS, SQL text: %v, want no unknown keyword", got)
	}
}

// [spec diag.builder_directive_left_in_sql] — a builder directive's value
// in a SQL data source's header is SQL text the builder takes out (the
// SSL runner: [[1]] for each), and no SSL rule speaks of it; the data
// source's own rules still do.
func TestDataSource_ADirectiveValueInTheHeader(t *testing.T) {
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	for _, v := range []string{":TABLENAME := dbo.T;", ":DSN := a.b;", ":INVARIANTDATECOLUMNS := t.D1;", ":TABLENAME := T.AND.U;", ":TABLENAME := a and b;", ":TABLENAME := 1.2.3;"} {
		text := v + "\n:PARAMETERS nA := 1;\nSELECT @nA AS v\n"
		for _, d := range GetDiagnostics(text, ds) {
			if d.Severity <= SeverityWarning {
				t.Errorf("%q: %s %s", v, d.Code, d.Message)
			}
		}
	}
	if got := codesOf(t, ":INVARIANTDATECOLUMNS := 'a'b';\n:PARAMETERS nA := 1;\nSELECT @nA AS v\n", ds, CodeInvariantDateColumnsQuoted); len(got) == 0 {
		t.Errorf("a quote in the column name: no %s", CodeInvariantDateColumnsQuoted)
	}
	if got := codesOf(t, ":TABLENAME := T\n:PARAMETERS nA := 1;\nSELECT @nA AS v\n", ds, CodeMissingSemicolon); len(got) == 0 {
		t.Errorf("a value with no ';': no %s", CodeMissingSemicolon)
	}
}

// [spec code_actions.A13] — `:NEXT` is offered for `:ENDFOR` only where it
// ends an open :FOR: elsewhere it ends the wrong block, or none, and is an
// error of its own (mismatched_block_end, unmatched_block_end).
func TestEndForFix_OnlyWhereAForIsOpen(t *testing.T) {
	for text, offered := range map[string]bool{
		":DECLARE n;\n:FOR n := 1 :TO 3;\n:ENDFOR;\n:RETURN n;\n":                      true,
		":DECLARE n;\n:FOR n := 1 :TO 3;\n:IF n > 1;\n:ENDIF;\n:ENDFOR;\n:RETURN n;\n": true,
		":DECLARE n;\nn := 0;\n:WHILE n < 3;\n\tn += 1;\n:ENDFOR;\n:RETURN n;\n":       false,
		":DECLARE n;\nn := 0;\n:ENDFOR;\n:RETURN n;\n":                                 false,
		":DECLARE n;\n:FOR n := 1 :TO 3;\n:WHILE .F.;\n:ENDFOR;\n:NEXT;\n:RETURN n;\n": false,
	} {
		var got bool
		for _, d := range GetDiagnostics(text, DefaultDiagnosticOptions()) {
			if d.Code != CodeEndForInvalid {
				continue
			}
			for _, a := range GetCodeActions(text, nil, nil, nil, []Diagnostic{d}, d.Range, CodeActionContext{}, false) {
				got = got || strings.Contains(a.Title, ":NEXT")
			}
		}
		if got != offered {
			t.Errorf("%q: :NEXT offered %v, want %v", text, got, offered)
		}
	}
}

// [spec fmt.semicolon_enforcement] — a `(` or `[` after a keyword that
// takes no expression is a member's call or subscript, kept on its
// receiver (the SSL runner: 42 and 63 before and after); after one that
// takes an expression the keyword stays, and the lost ';' is put back.
func TestFormat_AMemberNamedLikeANameTakingKeyword(t *testing.T) {
	head := ":DECLARE o, x;\no := CreateUdObject(\"T.Cls\");\nx := o\n"
	for member, kept := range map[string]bool{
		":Default(21);": true, ":Include(21);": true, ":Declare(21);": true, ":Procedure(21);": true,
		":For(21);": true, ":Next[1];": true, ":Next(10);": true, ":Default (21);": true, ":Next (10);": true,
		":RETURN (21);": false, ":ENDIF;": false,
	} {
		text := head + member + "\n:RETURN x;\n"
		out := applyProviderEdits(t, text, FormatDocument(text, DefaultFormattingOptions()))
		if got := !strings.Contains(out, "x := o;"); got != kept {
			t.Errorf("%s: kept on its receiver %v, want %v:\n%s", member, got, kept, out)
		}
	}
}

// [spec feature.code_actions] — code after `:ENDINLINECODE;` on its line
// is suppressed for the file: a comment on the line before would stand in
// the body, which GetInlineCode returns (the SSL runner: "\nnote\n"
// before, the comment added after), and would suppress nothing.
func TestSuppress_CodeAfterAnInlineBody(t *testing.T) {
	src := ":DECLARE s, a;\na := {1, 2};\n:BEGININLINECODE I;\nnote\n:ENDINLINECODE; s := a[0];\n:RETURN GetInlineCode(\"I\");\n"
	diags := GetDiagnostics(src, DiagnosticOptions{})
	found := false
	for _, d := range diags {
		if d.Code != CodeZeroBasedArrayIndex {
			continue
		}
		found = true
		for _, a := range GetCodeActions(src, nil, nil, nil, []Diagnostic{d}, d.Range, CodeActionContext{}, false) {
			if strings.Contains(a.Title, "on this line") {
				t.Errorf("offered %q, edits %+v", a.Title, a.Edits)
			}
			for _, e := range a.Edits {
				if e.Range.Start.Line >= 2 && e.Range.Start.Line <= 4 {
					t.Errorf("%q edits line %d, in or at the body", a.Title, e.Range.Start.Line)
				}
			}
		}
	}
	if !found {
		t.Fatal("no zero_based_array_index finding")
	}
}

// [spec diagnostic.named_sql_param_unsupported] — a single-quoted SQL
// value is text, never a marker: the compiler's SqlParamsSsl matches
// `('[^']*')|(\?[^\?]+\?)` and keeps the first as it is (the SSL runner:
// LSearch("SELECT '?x?' AS a") gives "?x?").
func TestPlaceholders_NoneInAQuotedSQLValue(t *testing.T) {
	sql := "SELECT '?a?' || ?b? || '?' || ?'x'? || 'it''s ?c?' FROM T"
	for _, c := range []struct {
		marker string
		quoted bool
	}{{"?a?", true}, {"?b?", false}, {"?'x'?", false}, {"?c?", true}} {
		if got := InSQLQuote(sql, strings.Index(sql, c.marker)); got != c.quoted {
			t.Errorf("%s in a quoted value: %v, want %v", c.marker, got, c.quoted)
		}
	}
	// A quote inside a marker is the marker's, as the compiler's pattern
	// takes `?...?` before a quote that follows it.
	odd := "SELECT ?Fn(')? AS a, '?b?' FROM T"
	if !InSQLQuote(odd, strings.Index(odd, "?b?")) {
		t.Errorf("?b? after a marker holding a quote is not in a quoted value")
	}
	for src, want := range map[string]bool{
		":DECLARE r;\nr := LSearch(\"SELECT '?x?' AS a\");\n:RETURN r;\n":            false,
		":DECLARE r;\nr := LSearch(\"SELECT 'x' LIKE '?abc?' AS a\");\n:RETURN r;\n": false,
		":DECLARE r;\nr := LSearch(\"SELECT ?x? AS a\");\n:RETURN r;\n":              true,
		// A piece of joined text: its quotes may pair with the text joined
		// to it, which makes `?x?` a marker.
		":DECLARE r, s;\ns := \"a\";\nr := LSearch(\"SELECT '?x?' AS a, '\" + s + \"'\");\n:RETURN r;\n": true,
	} {
		found := false
		for _, d := range GetDiagnostics(src, DiagnosticOptions{}) {
			found = found || d.Code == CodeNamedSqlParamUnsupported
		}
		if found != want {
			t.Errorf("%q: named_sql_param_unsupported %v, want %v", src, found, want)
		}
	}
}

// [spec feature.formatting] — a :BEGININLINECODE body is text GetInlineCode
// returns as it stands, from after the `;` that ends :BEGININLINECODE up
// to :ENDINLINECODE, the indentation before :ENDINLINECODE included; the
// formatter writes it as it does a :REGION body (the SSL runner: "abc"
// from ExecUdf of a body `s` before, "" once formatting made it `s;`).
func TestFormat_AnInlineCodeBodyStaysAsWritten(t *testing.T) {
	for _, c := range []struct{ src, body string }{
		{":DECLARE s;\ns := \"abc\";\n:BEGININLINECODE I;\ns\n:ENDINLINECODE;\n:RETURN ExecUdf(GetInlineCode(\"I\"));\n", "\ns\n"},
		{":BEGININLINECODE I;  tail\n  note\n    :ENDINLINECODE;\n:RETURN GetInlineCode(\"I\");\n", "  tail\n  note\n    "},
		{":PROCEDURE P;\n:BEGININLINECODE I;\nnote\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I\");\n:ENDPROC;\n:RETURN DoProc(\"P\");\n", "\nnote\n"},
		{":BEGININLINECODE I;\nx :ENDINLINECODE;\n:RETURN GetInlineCode(\"I\");\n", "\nx "},
		{":BEGININLINECODE I;\r\n<td>a  b</td>\r\n\r\n\r\n\r\n  :ENDINLINECODE;\r\n:RETURN GetInlineCode(\"I\");\r\n", "\r\n<td>a  b</td>\r\n\r\n\r\n\r\n  "},
		{":BEGININLINECODE I;:ENDINLINECODE;\n:RETURN GetInlineCode(\"I\");\n", ""},
		// The compiler ends a body at the first `:ENDINLINECODE` with its
		// `;`: a comment or a quote in the body does not run past it, a
		// name may end right before it, and one without `;` is body text.
		{":BEGININLINECODE Q;SELECT a FROM t:ENDINLINECODE;\n:RETURN GetInlineCode(\"Q\");\n", "SELECT a FROM t"},
		{":BEGININLINECODE Q;\n/* the keys */\nSELECT a FROM t\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"Q\");\n", "\n/* the keys */\nSELECT a FROM t\n"},
		{":BEGININLINECODE I;\nit's prose\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I\");\n", "\nit's prose\n"},
		{":BEGININLINECODE I;\n:REGION X;\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I\");\n", "\n:REGION X;\n"},
	} {
		got := formatted(t, c.src, DefaultFormattingOptions())
		head := strings.Index(got, ":BEGININLINECODE")
		begin := head + strings.Index(got[head:], ";") + 1
		end := strings.Index(got, ":ENDINLINECODE")
		if begin < 2 || end < begin || got[begin:end] != c.body {
			t.Errorf("formatted %q: body %q, want %q", got, got[begin:max(begin, end)], c.body)
		}
		if again := formatted(t, got, DefaultFormattingOptions()); again != got {
			t.Errorf("formatting %q again gave %q", got, again)
		}
	}
}

// [spec diagnostic.dot_property_access] — a dotted :CLASS name is a name,
// as a dotted :INHERIT one is (the SSL runner: `:CLASS T.Kid;` runs, and
// its method gives 42).
func TestDotAccess_NotInADottedClassName(t *testing.T) {
	for _, src := range []string{":CLASS T.Kid;\n:PROCEDURE Get;\n:RETURN 42;\n:ENDPROC;\n", ":CLASS T.Kid;\n:DECLARE o;\no := 1;\n"} {
		for _, d := range GetDiagnostics(src, DiagnosticOptions{}) {
			if d.Code == CodeDotPropertyAccess {
				t.Errorf("%q: %s", src, d.Message)
			}
		}
	}
	if !slices.ContainsFunc(GetDiagnostics(":CLASS Kid;\n:DECLARE o;\no.Name := 1;\n", DiagnosticOptions{}), func(d Diagnostic) bool { return d.Code == CodeDotPropertyAccess }) {
		t.Error("o.Name after a :CLASS is no longer reported")
	}
}

// [spec feature.rename] — SQL markers are read as the compiler's
// SqlParamsSsl reads them, `('[^']*')|(\?[^\?]+\?)` from the left: a
// quoted value is passed over whole, a marker runs to the next `?`, and a
// span with a space at either end is passed over but names nothing (3,000
// random strings gave the pattern's spans).
func TestSQLMarkers_AsTheCompilerReadsThem(t *testing.T) {
	for sql, want := range map[string][]string{
		"select 'a?b' as d, ?nA? as c":        {"?nA?"},
		"select ?IIf(n > 1, 'a', 'b')? as c":  {"?IIf(n > 1, 'a', 'b')?"},
		"select ?'k' + x? as c":               {"?'k' + x?"},
		"A = ? AND B = ?nA? and C = ?nB?":     {"? AND B = ?", "? and C = ?"},
		"select '?nA?' || ?nB? as c":          {"?nB?"},
		"where a in (?,?) and b = ??nA?":      {"?,?", "?nA?"},
		"select 'x' || '\x01' || '?nA?' as c": {},
		"select ? nA ? as x":                  {"? nA ?"},
	} {
		var got []string
		for _, m := range sqlMarkers(sql, true) {
			if !m.quoted {
				got = append(got, sql[m.start:m.end])
			}
		}
		if !slices.Equal(got, want) && len(got)+len(want) > 0 {
			t.Errorf("%q: markers %q, want %q", sql, got, want)
		}
	}
}

// [spec feature.formatting] — `:ENDINLINECODE` without its `;` is body text
// (the SSL runner: "\n:ENDINLINECODE\n"), which formatting keeps; given a
// `;` it no longer compiles ("Unsupported directive :ENDINLINECODE").
func TestFormat_AnInlineCloserWithoutItsSemicolonIsBody(t *testing.T) {
	src := ":BEGININLINECODE I;\n:ENDINLINECODE\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I\");\n"
	if got := formatted(t, src, DefaultFormattingOptions()); !strings.HasPrefix(got, ":BEGININLINECODE I;\n:ENDINLINECODE\n:ENDINLINECODE;") {
		t.Errorf("formatted %q", got)
	}
}

// [spec feature.diagnostics_pipeline/A39] — a block's body is judged as the
// same expression is outside it: `aBytes[0]` on a .NET-derived variable is
// info there too, where the body read alone knew no assignment of it.
func TestZeroIndex_InABlockAsOutsideIt(t *testing.T) {
	for src, want := range map[string]DiagnosticSeverity{
		":DECLARE aBytes, oInt, f;\naBytes := oInt:ToByteArray();\nf := {|i| aBytes[0] + i};\n":     SeverityInfo,
		":DECLARE a, f;\na := LimsNetConnect(\"x\");\nf := {|i| {|j| a[0]}};\n":                     SeverityInfo,
		":PROCEDURE P;\n:DECLARE a, f;\na := LimsNetConnect(\"x\");\nf := {|i| a[0]};\n:ENDPROC;\n": SeverityInfo,
		":DECLARE a, f;\na := {1, 2};\nf := {|i| a[0] + i};\n":                                      SeverityError,
		":DECLARE a, f;\nf := {|i| a[0]};\na := LimsNetConnect(\"x\");\n":                           SeverityError,
	} {
		var got []DiagnosticSeverity
		opts := DefaultDiagnosticOptions()
		opts.IncludeInfoDiagnostics = true
		for _, d := range GetDiagnostics(src, opts) {
			if d.Code == CodeZeroBasedArrayIndex {
				got = append(got, d.Severity)
			}
		}
		if len(got) != 1 || got[0] != want {
			t.Errorf("%q: severities %v, want one %v", src, got, want)
		}
	}
}

// [spec feature.rename] — SQL markers over joined pieces, read as the
// compiler reads the joined text (the SSL runner, before and after each
// rename): a name wholly in one piece is edited there; one split across
// pieces, one built from text that is not a literal, and one whose quotes
// that text may pair otherwise refuse the rename. A span that trims to a
// word is that word's marker (`? nA ?` reads nA).
func TestRename_SQLMarkersOverJoinedPieces(t *testing.T) {
	head := ":DECLARE nA, aR, s;\nn|@A := 5;\n"
	for _, c := range []struct{ body, want string }{
		{`aR := SQLExecute("select ?nA ? as x");`, `aR := SQLExecute("select ?nB ? as x");`},
		{`aR := SQLExecute("select ? nA ? as x");`, `aR := SQLExecute("select ? nB ? as x");`},
		{`aR := RunSQL("A = ? AND nA = ?", , {1, 2});`, `aR := RunSQL("A = ? AND nA = ?", , {1, 2});`},
		{`aR := SQLExecute("select ?" + "nA" + "? as x");`, `aR := SQLExecute("select ?" + "nB" + "? as x");`},
		{`aR := SQLExecute(("select ?nA") + ("? as x"));`, `aR := SQLExecute(("select ?nB") + ("? as x"));`},
		{"aR := SQLExecute(\"select ?nA\" +\n  \"? as x\");", "aR := SQLExecute(\"select ?nB\" +\n  \"? as x\");"},
		{`aR := SQLExecute("select " + Chr(39) + "?nA?" + Chr(39) + " as x");`, `aR := SQLExecute("select " + Chr(39) + "?nA?" + Chr(39) + " as x");`},
		{`aR := SQLExecute("select ?n" + "A? as x");`, ""},
		{`aR := SQLExecute("select ?" + s + "? as x"); s := "nA";`, ""},
		{`aR := SQLExecute("select ?n" + Left("A?", 3) + " as x");`, ""},
		{`aR := SQLExecute(s + "?nA?' as x");`, ""},
		{`aR := SQLExecute(StrTran("select '?nA?' as x", "'", ""));`, ""},
		{`aR := SQLExecute(StrTran("select '" + "?nA?' as x", "'", ""));`, ""},
	} {
		got := renamed(t, head+c.body+"\n", "nB")
		if c.want == "" {
			if got != "" {
				t.Errorf("%s: renamed to %q, want it refused", c.body, got)
			}
			continue
		}
		if !strings.Contains(got, c.want) {
			t.Errorf("%s: got %q, want %s", c.body, got, c.want)
		}
	}
}

// [spec feature.rename] — GetInlineCode fills in a name of its list
// wherever the body has it as a word, spelled as the list spells it, in
// strings and comments too (the SSL runner's replacement): a rename edits
// the list and every such word together, or is refused (the runner:
// "x 7 y" before, "x nA y" after renaming the fetcher's variable alone).
func TestRename_AnInlineListAndItsBody(t *testing.T) {
	proc := func(body, list string) string {
		return ":DECLARE aR;\n:BEGININLINECODE I1;\n" + body + "\n:ENDINLINECODE;\naR := DoProc(\"Get\");\n:PROCEDURE Get;\n:DECLARE nA;\nn|@A := 7;\n:RETURN GetInlineCode(\"I1\", {" + list + "});\n:ENDPROC;\n"
	}
	top := func(body, list string) string {
		return ":DECLARE n|@A, aR;\nnA := 5;\n:BEGININLINECODE I1;\n" + body + "\n:ENDINLINECODE;\naR := GetInlineCode(\"I1\", {" + list + "});\n"
	}
	for _, c := range []struct{ name, src, want string }{
		{"one scope", top("x nA y", `"nA"`), "x nB y"},
		{"two spellings listed", top("x NA nA y", `"NA", "nA"`), "x nB nB y"},
		{"the body outside the variable's scope", proc("x nA y", `"nA"`), ""},
		{"a word in a quoted value", top("WHERE b = 'nA' AND c = nA", `"nA"`), ""},
		{"a word in a comment", top("/* nA */ nA", `"nA"`), ""},
		{"a word after a digit", top("x 1nA nA", `"nA"`), ""},
		{"a body in no file read here", ":DECLARE n|@A, aR;\nnA := 5;\naR := GetInlineCode(\"Other\", {\"nA\"});\n", ""},
		{"from the body word", strings.Replace(proc("x n|@A y", `"nA"`), "n|@A := 7", "nA := 7", 1), ""},
	} {
		got := renamed(t, c.src, "nB")
		if (c.want == "") != (got == "") || !strings.Contains(got, c.want) {
			t.Errorf("%s: got %q, want %q", c.name, got, c.want)
		}
	}
	// The new name a word of the listed body takes the list's value.
	for _, body := range []string{"x nA nZ", "x nA 'nZ'"} {
		if got := renamed(t, top(body, `"nA"`), "nZ"); got != "" {
			t.Errorf("%q: renamed to a word of the body: %q", body, got)
		}
	}
}

// [spec feature.formatting/A24] — Format Selection on a line of a label whose
// text goes on to the next line takes in the whole statement, as Format
// Document does: `:LABEL A;⏎B;` gave "Bad label content in ILGenerator"
// in the SSL runner, where the script returned 3.
func TestFormatRange_ALabelOverTwoLines(t *testing.T) {
	for _, doc := range []string{
		":DECLARE n;\nn := 0;\n:LABEL A\nB;\nn := n + 1;\n:IF n < 3;\nBranch(\"LABEL A\nB\");\n:ENDIF;\n:RETURN n;\n",
		":DECLARE n;\nn := 0;\n:LABEL A\n  B C;\nn := n + 1;\n",
	} {
		for _, r := range [][3]int{{2, 2, 8}, {2, 2, 0}, {0, 2, 8}, {1, 2, 3}} {
			got := applyProviderEdits(t, doc, FormatDocumentRange(doc, r[0], r[1], r[2], DefaultFormattingOptions()))
			if !strings.Contains(got, ":LABEL A\n") || strings.Contains(got, "A;") {
				t.Errorf("range %v of %q: %q", r, doc, got)
			}
		}
	}
	// A label written in one word, and one whose line ends in a number or a
	// string: `:LABEL A 1⏎B;` got a `;` before B.
	for _, label := range []string{
		":LABELRETRY\nB;", ":LABELRETRY\n  B C;", ":LABEL A 1\nB;", ":LABEL A \"s\"\nB;", ":LABEL 1\nB;",
		":LABEL A\nB 1\nC;", ":LABEL A nil\nB;", ":LABEL A /* c;\nB;",
	} {
		doc := ":DECLARE n;\nn := 0;\n" + label + "\nn := n + 1;\n"
		for line := 2; line <= 2+strings.Count(label, "\n"); line++ {
			got := applyProviderEdits(t, doc, FormatDocumentRange(doc, line, line, 1, DefaultFormattingOptions()))
			if !strings.Contains(got, label) {
				t.Errorf("line %d of %q: %q", line, doc, got)
			}
		}
		if got := formatted(t, doc, DefaultFormattingOptions()); !strings.Contains(got, label) {
			t.Errorf("whole %q: %q", doc, got)
		}
	}
}

// [spec diag.duplicate_procedure] — a block keyword in an inline-code body
// is text: an :INCLUDE after the body still joins its script (the SSL
// runner: "Duplicate procedure x").
func TestIncludeTargets_PastAnInlineBodyWithABlockKeyword(t *testing.T) {
	src := ":BEGININLINECODE Q;\n:IF .T.;\n:ENDINLINECODE;\n:INCLUDE T.Lib;\n:PROCEDURE x;\n:ENDPROC;\n"
	if got := ExtractIncludeTargets(lexer.NewLexer(src).Tokenize()); len(got) != 1 {
		t.Errorf("targets %v, want T.Lib", got)
	}
}

// [spec feature.rename] — SQL whose use is not seen here (kept in a
// variable) is read with care: a span is a marker only when it reads as an
// expression, so positional `?` of SQL RunSQL runs are none (the SSL
// runner: renaming `Status` edited `a=?,STATUS=?`, and the SQL failed).
// SQL handed to RunSQL, LSearch and the like has no marker at all.
func TestSQLMarkers_WhereTheUseIsNotSeen(t *testing.T) {
	for sql, want := range map[string][]string{
		"UPDATE t SET a=?,STATUS=? WHERE id=?":               nil,
		"where a = ? AND b = ?":                              nil,
		"select ?nA? as x, ?aR[1]? as y":                     {"?nA?", "?aR[1]?"},
		"select ?nA ? as x":                                  {"?nA ?"},
		"select ? aR[nI, 1] ? as x":                          {"? aR[nI, 1] ?"},
		"select ?(nA + 1) * 2? as x":                         {"?(nA + 1) * 2?"},
		"where a = ? AND b = ?nA? and c = ?":                 nil,
		"where a = ? and b in (select c from t where d = ?)": nil,
		"where a = ? or b ?":                                 nil,
		// Text may be joined before or after it: a name between an end
		// and a `?` may be a marker's.
		"Save? Yes, the data you entered will be kept?": {"Save?"},
		"nA? as y":                               {"nA?"},
		"select ?nA":                             {"?nA"},
		`<?xml version="1.0" encoding="utf-8"?>`: nil,
		"select ? oR : nA ? as v":                {"? oR : nA ?"},
		// With text joined in that is not a literal, a span is read by
		// its first and last character.
		"where a = ?, " + opaqueText + " = ?": nil,
		"select ?(" + opaqueText + ")? as x":  {"?(" + opaqueText + ")?"},
	} {
		var got []string
		for _, m := range sqlMarkers(sql, false) {
			got = append(got, sql[max(m.start, 0):min(m.end, len(sql))])
		}
		if !slices.Equal(got, want) {
			t.Errorf("%q: markers %q, want %q", sql, got, want)
		}
	}
	src := ":DECLARE Stat|@us, r;\nStatus := 2;\nRunSQL(\"UPDATE t SET a=?,STATUS=? WHERE id=?\", , {5, Status, 1});\nr := LSearch(\"select ?Status? from t\", 0);\n"
	if got := renamed(t, src, "nQ"); !strings.Contains(got, "a=?,STATUS=?") || !strings.Contains(got, "?Status?") {
		t.Errorf("positional SQL edited: %q", got)
	}
	exec := renamed(t, ":DECLARE aR, n|@I, r;\naR := {{4, 6}, {5, 7}}; nI := 2;\nr := SQLExecute(\"select ? aR[nI, 1] ? as x\");\n", "nRow")
	if !strings.Contains(exec, "? aR[nRow, 1] ?") {
		t.Errorf("SQLExecute's spaced marker left: %q", exec)
	}
	// Kept in a variable, such a span may be SQLExecute's marker or SQL's
	// words: the rename is refused (the SSL runner: [[9]], then
	// "Variable [nI] is undefined!" had it been left).
	if got := renamed(t, ":DECLARE n|@I, aR, sS, x;\nnI := 2;\naR := {{7, 8}, {9, 10}};\nsS := \"select ? aR[nI, 1] ? as v\";\nx := SQLExecute(sS);\n", "nJ"); got != "" {
		t.Errorf("a spaced span kept in a variable renamed: %q", got)
	}
	before := renamed(t, ":DECLARE n|@A, r, sQ;\nr := SQLExecute(\"select ?nA? as x, \" + sQ + \"v' as v\");\n", "nB")
	if !strings.Contains(before, "?nB?") {
		t.Errorf("a marker before the joined text refused: %q", before)
	}
}

// A comment in the list an SSL data source's builder reads stays where it
// stands. Moved out of its bracket to the line end, after the list's comma,
// its `;` cut the list there: RunDS gave [10, "A"] before formatting and
// "No default value for one or more parameters" after (the SSL runner).
func TestFormat_ACommentInTheBuildersList(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.DataSource = true
	for _, src := range []string{
		":PARAMETERS nLimit := Min(10, /* rows per page; 25),\n\tsStatus := \"A\";\n:RETURN {nLimit, sStatus};\n",
		":PARAMETERS nA := {1, /* one; 2},\n\tnB := 3;\n:RETURN {nA, nB};\n",
		":PARAMETERS nA := {1, /* one; 2}, nB := 3,\n\tnC := 4;\n:RETURN {nA, nB, nC};\n",
		":PARAMETERS nA := 1,\n\tnB := Max(2, /* pick; 3),\n\tnC := 4;\n:RETURN {nA, nB, nC};\n",
	} {
		lines := strings.Count(src, "\n")
		for _, got := range []string{
			applyProviderEdits(t, src, FormatDocument(src, opts)),
			applyProviderEdits(t, src, FormatDocumentRange(src, 1, 1, 0, opts)),
			applyProviderEdits(t, src, FormatDocumentRange(src, 0, lines-1, 0, opts)),
		} {
			if d := checkDataSourceParameterDefaults(lexer.NewLexer(got).Tokenize(), true, ""); len(d) > 0 {
				t.Errorf("formatting %q gave %q, whose list the builder cuts: %v", src, got, d[0].Message)
			}
			if b := sslBuilderParameters(got); len(b.items) != len(sslBuilderParameters(src).items) {
				t.Errorf("formatting %q gave %q: %d parameters, want %d", src, got, len(b.items), len(sslBuilderParameters(src).items))
			}
		}
	}
	// One at its line's end already is laid out as any such comment.
	end := ":PARAMETERS nA := {1,     /* one;\n\t2},\n\tnB := 3;\n:RETURN {nA, nB};\n"
	if got := applyProviderEdits(t, end, FormatDocument(end, opts)); !strings.Contains(got, "{1,  /* one;\n") {
		t.Errorf("formatting %q gave %q", end, got)
	}
	// Outside the list a comment still goes to the line end.
	src := ":PARAMETERS nA := 1;\n:DECLARE x;\nx := Min(1, /* c; 2);\n:RETURN {nA, x};\n"
	if got := applyProviderEdits(t, src, FormatDocument(src, opts)); !strings.Contains(got, "x := Min(1, 2);  /* c;") {
		t.Errorf("formatting %q gave %q", src, got)
	}
}

// The forty-fifth pass's SQL text, each with the SSL runner's result had
// the rename been made: a quote an earlier statement opened swallows the
// marker ([["a?nA?"]], then [["a?nQ?"]]); a message's words are no
// marker ("Overwrite? (y/n)?" became "(y/nRow)"); a span SqlParamsSsl
// takes for a constant reads no name; a quote no literal closes before
// joined text may be closed by it.
func TestRename_SQLTextTheUseOfWhichIsNotSeen(t *testing.T) {
	for _, src := range []string{
		":DECLARE n|@A, s;\nnA := 5;\ns := \"select 'a\";\ns += \"?nA?' as x\";\n:RETURN SQLExecute(s);\n",
		":DECLARE n|@A, s;\nnA := 5;\ns := \"select 'a\";\ns += \"?nA?\";\ns += \"' as x\";\n:RETURN SQLExecute(s);\n",
		":DECLARE n|@A, s;\nnA := 5;\ns := \"select 'a\";\ns := s + \"?nA?\";\ns := s + \"' as x\";\n:RETURN SQLExecute(s);\n",
		":DECLARE n|@A, s;\nnA := 5;\ns := \"' as x\";\n:RETURN SQLExecute(\"select '?nA?\" + s);\n",
		":DECLARE |@n, s;\nn := 1;\ns := \"Overwrite? (y/n)?\";\n:RETURN s + Str(n);\n",
		":DECLARE |@n;\nn := 1;\n:RETURN \"Overwrite? (y/n)?\" + Str(n);\n",
		":DECLARE n|@Count, s;\nnCount := 3;\ns := \"Delete the rows? nCount?\";\n:RETURN s;\n",
	} {
		if got := renamed(t, src, "nQ"); got != "" {
			t.Errorf("renamed %q: %q", src, got)
		}
	}
	for src, want := range map[string]string{
		":DECLARE n|@A, s;\nnA := 5;\ns := \"select 'a', \";\ns += \"?nA? as x\";\n:RETURN SQLExecute(s);\n": "?nQ? as x",
		":DECLARE n|@A, s;\nnA := 5;\ns := \"select ?nA? as x\";\n:RETURN SQLExecute(s);\n":                  "?nQ? as x",
	} {
		if got := renamed(t, src, "nQ"); !strings.Contains(got, want) {
			t.Errorf("renamed %q: %q, want %q in it", src, got, want)
		}
	}
	for _, sql := range []string{"select ?'a' + Str(nA) + 'b'? as x", "select ?NaN? as x", "select ? Infinity ? as x"} {
		if m := sqlMarkers(sql, true); len(m) > 0 {
			t.Errorf("%q: markers %v, want none", sql, m)
		}
	}
	if m := sqlMarkers("select ? nA + "+opaqueText+" ? as x", false); len(m) != 1 || !m[0].unsure {
		t.Errorf("a spaced span with joined text: %v, want one unsure", m)
	}
	text, line, column := cursorText(t, ":DECLARE n|@A;\nnA := 5;\n:RETURN SQLExecute(\"select ?nA? as x\");\n")
	procs, vars := parsedSymbols(text)
	for name, want := range map[string]bool{"Infinity": true, "NaN": true, "nan": false, "nB": false} {
		if got := RenameMakesAMarkerANumber(text, line, column, name, procs, vars); got != want {
			t.Errorf("RenameMakesAMarkerANumber(%q) = %v, want %v", name, got, want)
		}
	}
}

// A GetInlineCode list fills in the body registered last, and a script
// run between this file's body and the fetch may register its own (the
// SSL runner: "x 7 y", then "x nA y" after the rename): the list is not
// renamed with this file's body.
func TestRename_AListWithACallBetweenItsBodyAndTheFetch(t *testing.T) {
	src := ":DECLARE n|@A, s;\nnA := 7;\n:BEGININLINECODE B;\nx nA z\n:ENDINLINECODE;\nExecFunction(\"Core.Other\");\ns := GetInlineCode(\"B\", {\"nA\"});\n:RETURN s;\n"
	if got := renamed(t, src, "nQ"); got != "" {
		t.Errorf("renamed: %q", got)
	}
	own := ":DECLARE n|@A, s;\nnA := 7;\n:BEGININLINECODE B;\nx nA z\n:ENDINLINECODE;\ns := GetInlineCode(\"B\", {\"nA\"});\n:RETURN s;\n"
	if got := renamed(t, own, "nQ"); !strings.Contains(got, "x nQ z") || !strings.Contains(got, `{"nQ"}`) {
		t.Errorf("its own body, fetched with no call between: %q", got)
	}
}

// The forty-fifth pass's problems, each against the SSL runner.
func TestProblems_FortyFifthPass(t *testing.T) {
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	codes := func(text string, opts DiagnosticOptions) (out []string) {
		for _, d := range GetDiagnostics(text, opts) {
			out = append(out, fmt.Sprintf("%s:%d", d.Code, d.Severity))
		}
		return out
	}
	// A directive whose value ends in a dotted name, with no `;`, goes to
	// the database ("near ":TABLENAME": syntax error").
	for _, text := range []string{
		":PARAMETERS nA := 1;\n:TABLENAME := dbo.T\nSELECT @nA AS a FROM T\n",
		":PARAMETERS nA := 1;\n:INVARIANTDATECOLUMNS := dX, T.dY\nSELECT @nA AS a FROM T\n",
		":PARAMETERS nA := 1;\n:TABLENAME := dbo.T\n:DSN := X;\nSELECT @nA AS a FROM T\n",
	} {
		if got := codes(text, ds); !slices.ContainsFunc(got, func(c string) bool { return strings.HasPrefix(c, CodeMissingSemicolon+":") }) {
			t.Errorf("%q: %v, want missing_semicolon", text, got)
		}
	}
	// The methods a property handler calls, and two that compile and fail
	// only when run, are every object's (["AB","AB",true]).
	class := ":CLASS Up;\n:PROCEDURE Constructor;\n\tMe:OverridePropertyHandlers(\"SetP\", \"GetP\");\n:ENDPROC;\n" +
		":PROCEDURE SetP;\n\t:PARAMETERS sName, vValue;\n\tMe:_CallBuiltinSetProperty(sName, Upper(vValue));\n:ENDPROC;\n" +
		":PROCEDURE GetP;\n\t:PARAMETERS sName;\n\t:RETURN Me:_CallBuiltinGetProperty(sName);\n:ENDPROC;\n" +
		":PROCEDURE Has;\n\t:PARAMETERS sName;\n\t:RETURN Me:_CallBuiltinIsProperty(sName);\n:ENDPROC;\n" +
		":PROCEDURE Never;\n\tMe:Invoke();\n\t:RETURN Me:GetDynamicFieldNames();\n:ENDPROC;\n"
	if got := codes(class, DefaultDiagnosticOptions()); len(got) != 0 {
		t.Errorf("a class of property handlers: %v", got)
	}
	// A block's parameter is its own variable: "Index was out of range".
	block := ":DECLARE aB, o, f;\no := CreateUdObject();\no:p := {5};\naB := o:GetProperty(\"p\");\nf := {|aB| aB[0]};\n:RETURN Eval(f, {{1}});\n"
	if got := codes(block, DefaultDiagnosticOptions()); !slices.Contains(got, fmt.Sprintf("%s:%d", CodeZeroBasedArrayIndex, SeverityError)) {
		t.Errorf("a block parameter: %v", got)
	}
	// .NOT. on a signed number raises (".NOT. is not implemented on type:
	// SSLDouble").
	for _, e := range []string{".NOT. -1 < 2", ".NOT. +1 < 2", ".NOT. (-1) < 2"} {
		if got := codes(":DECLARE r;\nr := "+e+";\n:RETURN r;\n", DefaultDiagnosticOptions()); !slices.Contains(got, fmt.Sprintf("%s:%d", CodeParenthesizeNegatedComparison, SeverityError)) {
			t.Errorf("%s: %v", e, got)
		}
	}
}

// A comment kept where it stands in a data source's builder list is set
// off by one space: a comma's space came and went on alternate passes, the
// format never settled, and the whole document was left unformatted.
func TestFormat_ACommentKeptInTheBuildersListSettles(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.DataSource = true
	for _, src := range []string{
		":PARAMETERS sStatus := IIf(.T., /* default; \"Logged\", \"Done\"),\n\tnDays := 7;\n:DECLARE   sSQL;\nsSQL:=\"x\";\n",
		":PARAMETERS nA := Min(10,/* c; 25),\n\tnB := 1;\n:DECLARE   sSQL;\n",
		":PARAMETERS nA := Min(10 /* c; , 25),\n\tnB := 1;\n:DECLARE   sSQL;\n",
	} {
		got := applyProviderEdits(t, src, FormatDocument(src, opts))
		if !strings.Contains(got, ":DECLARE sSQL;") || !strings.Contains(got, " /* ") {
			t.Errorf("formatting %q gave %q", src, got)
		}
	}
}

// The forty-sixth pass's SQL text: a quote the text kept in a variable
// leaves unpaired, or one a statement joins the variable beside, may be
// paired where it runs (the SSL runner: [["?nA?"]], then [["?nQ?"]] had
// the marker been renamed), also around a loop.
func TestRename_SQLTextJoinedBesideAQuote(t *testing.T) {
	for _, src := range []string{
		":DECLARE n|@A, s, x;\nnA := 5;\ns := \"select '?nA?\";\ns += \"' as x\";\nx := SQLExecute(s);\n:RETURN x;\n",
		":DECLARE n|@A, s, x;\nnA := 5;\ns := \"select '?nA?\";\nx := SQLExecute(s + \"' as x\");\n:RETURN x;\n",
		":DECLARE n|@A, s, x;\nnA := 5;\ns := \"?nA?' as x\";\ns := \"select '\" + s;\nx := SQLExecute(s);\n:RETURN x;\n",
		":DECLARE n|@A, s, x, i;\nnA := 5;\ns := \"select \";\n:FOR i := 1 :TO 2;\n\ts += \"?nA? as c\";\n\ts += \", '\";\n:NEXT;\ns += \" as d\";\nx := SQLExecute(s);\n:RETURN x;\n",
		":DECLARE n|@A, s, y;\nnA := 5;\ns := \"select \";\ns += \"?nA?\";\ns := \"'k\" + s + \"' as y\";\ny := SQLExecute(s);\n:RETURN y;\n",
		":DECLARE n|@A, a, x;\nnA := 5;\na := {\"select '?nA?\", \"' as x\"};\nx := SQLExecute(a[1] + a[2]);\n:RETURN x;\n",
	} {
		if got := renamed(t, src, "nQ"); got != "" {
			t.Errorf("renamed %q: %q", src, got)
		}
	}
	// Quotes that pair within each statement leave the markers sure.
	src := ":DECLARE n|@A, s, x;\nnA := 5;\ns := \"select 1 as a where b = 'x'\";\ns += \" and c = ?nA? and 'a' = 'a'\";\nx := SQLExecute(s);\n:RETURN x;\n"
	if got := renamed(t, src, "nQ"); !strings.Contains(got, "?nQ?") {
		t.Errorf("renamed %q: %q", src, got)
	}
	// NaN as an element's index is a variable there: `?aR[NaN]?` reads it.
	text, line, column := cursorText(t, ":DECLARE n|@I, aR;\nnI := 2;\naR := {3, 4};\n:RETURN SQLExecute(\"select ?aR[nI]? as b\");\n")
	procs, vars := parsedSymbols(text)
	if RenameMakesAMarkerANumber(text, line, column, "NaN", procs, vars) {
		t.Errorf("NaN refused as an index")
	}
}

// A GetInlineCode list is renamed with the file's body when only built-ins
// that run no code stand between them (SQLExecute(GetInlineCode(...)) is
// how inline SQL runs), and not when a label stands between, which Branch()
// may reach from code that ran another script ("x 7 y x nA y").
func TestRename_AListAndTheBodyBetweenThem(t *testing.T) {
	head := ":DECLARE n|@A, x, r, i, z;\nnA := 7;\n:BEGININLINECODE B;\nx nA y\n:ENDINLINECODE;\n"
	for between, want := range map[string]bool{
		"x := SQLExecute(GetInlineCode(\"B\", {\"nA\"}));\n":                                     true,
		"r := Len(\"a\");\nx := GetInlineCode(\"B\", {\"nA\"});\n":                               true,
		"x := LTrim(GetInlineCode(\"B\", {\"nA\"}));\n":                                          true,
		":LABEL L1;\nx := GetInlineCode(\"B\", {\"nA\"});\n:IF z;\n\tBranch(\"L1\");\n:ENDIF;\n": false,
		":LABEL L1;\nx := GetInlineCode(\"B\", {\"nA\"});\n":                                     true,
		"r := ExecFunction(\"Core.Other\");\nx := GetInlineCode(\"B\", {\"nA\"});\n":             false,
		"r := o:Run();\nx := GetInlineCode(\"B\", {\"nA\"});\n":                                  false,
		"r := o:Len();\nx := GetInlineCode(\"B\", {\"nA\"});\n":                                  false,
	} {
		got := renamed(t, head+between+":RETURN x;\n", "nQ")
		if (got != "") != want {
			t.Errorf("%q: renamed %v, want %v: %q", between, got != "", want, got)
		}
	}
}

// The forty-sixth pass's problems (C13): a directive whose value is empty
// or goes on, with no `;`, takes the SQL below it as its value, and the
// builder sends it to the database ("near ":TABLENAME": syntax error");
// a member named NIL is a name (the SSL runner sets and reads `o:NIL`).
func TestProblems_FortySixthPass(t *testing.T) {
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	for _, value := range []string{"", " T,", " T.", " .T", " @T", " T +", " ?T?", " /* c */"} {
		text := ":PARAMETERS nA := 1;\n:TABLENAME :=" + value + "\nSELECT @nA AS X\n"
		var got []string
		for _, d := range GetDiagnostics(text, ds) {
			got = append(got, d.Code)
		}
		if !slices.Equal(got, []string{CodeMissingSemicolon}) {
			t.Errorf("%q: %v, want missing_semicolon", text, got)
		}
	}
	for _, text := range []string{
		":PARAMETERS nA := 1;\n:TABLENAME := T;\nSELECT @nA AS X\n",
		":PARAMETERS nA := 1;\nSELECT @nA AS X\n",
	} {
		if got := GetDiagnostics(text, ds); len(got) != 0 {
			t.Errorf("%q: %v", text, got)
		}
	}
	// An open :PARAMETERS is reported where its list stops reading; a
	// second error would name the same mistake.
	for _, d := range GetDiagnostics(":PARAMETERS nA :=\nSELECT @nA AS X\n", ds) {
		if d.Code == CodeMissingSemicolon {
			t.Errorf("an open :PARAMETERS: %v", d)
		}
	}
	text := ":DECLARE o;\no := CreateUdObject();\no:AddProperty(\"NIL\");\no:NIL := 1;\no:Nil++;\n:RETURN IIf(o:NIL == 2, o:NIL, 0);\n"
	if got := GetDiagnostics(text, DefaultDiagnosticOptions()); len(got) != 0 {
		t.Errorf("a member named NIL: %v", got)
	}
	if got := GetDiagnostics(":DECLARE x;\nx := NIL:ToString();\n:RETURN x;\n", DefaultDiagnosticOptions()); len(got) != 1 || got[0].Code != CodeNilMethodCall {
		t.Errorf("NIL:ToString(): %v", got)
	}
}

// The forty-seventh pass's SQL text (D15): a quote joined in from any text
// the file builds, a variable, Chr(39), a call, an array element, a
// region, a built-in given one, may put a marker in a quoted value ([["?nA?"]]
// in the SSL runner, then [["?nQ?"]] had it been renamed).
func TestRename_SQLTextWhoseQuotesComeFromElsewhere(t *testing.T) {
	head := ":DECLARE n|@A, s, t, q, u, x;\nnA := 5;\n"
	for _, body := range []string{
		"s := \"?nA?\";\nt := \"select '\";\nt += s;\nt += \"' as x\";\nx := SQLExecute(t);\n",
		"s := \"?nA?\";\nt := \"select '\";\nt := t + s;\nt += \"' as x\";\nx := SQLExecute(t);\n",
		"s := \"select '\";\nt := s;\nt += \"?nA?\";\nu := \"' as x\";\nt += u;\nx := SQLExecute(t);\n",
		"s := \"?nA?\";\nx := SQLExecute(\"select \" + Chr(39) + s + Chr(39) + \" as x\");\n",
		"s := \"select \" + Chr(39);\ns += \"?nA?\";\ns += Chr(39) + \" as x\";\nx := SQLExecute(s);\n",
		"q := \"'\";\nx := SQLExecute(\"select \" + q + \"?nA?\" + q + \" as x\");\n",
		"q := DoProc(\"Q\");\nx := SQLExecute(\"select \" + q + \"?nA?\" + q + \" as x\");\n",
		"u := {\"select '\", \"?nA?\", \"' as x\"};\nx := SQLExecute(u[1] + u[2] + u[3]);\n",
		"x := SQLExecute(GetRegion(\"R1\") + \"?nA?\" + GetRegion(\"R2\"));\n",
		"x := SQLExecute(StrTran(\"select #?nA?# as x\", \"#\", \"'\"));\n",
		"s := StrTran(\"select #?nA?# as x\", \"#\", \"'\");\nx := SQLExecute(s);\n",
		"s := \"?nA?\";\nt := s;\nx := SQLExecute(\"select '\" + t + \"' as x\");\n",
		"q := StrTran(\"#\", \"#\", \"'\");\nx := SQLExecute(\"select \" + q + \"?nA?\" + q + \" as x\");\n",
		"s := \"select #?nA?# as x\";\nx := SQLExecute(StrTran(s, \"#\", \"'\"));\n",
		"x := SQLExecute(StrTran(\"select #\" + \"?nA?# as x\", \"#\", \"'\"));\n",
	} {
		src := head + body + ":RETURN x;\n:PROCEDURE Q;\n:RETURN \"'\";\n:ENDPROC;\n"
		if got := renamed(t, src, "nQ"); got != "" {
			t.Errorf("renamed %q: %q", body, got)
		}
	}
	// Quotes that pair where the marker stands leave it sure.
	for _, body := range []string{
		"s := \"select a from t where b = '\" + t + \"' and c = ?nA?\";\nx := SQLExecute(s);\n",
		"x := SQLExecute(\"select ?nA? as a where b = \" + Str(nA));\n",
		"s := \"select ?nA? as a, \" + Chr(39) + \"k\" + Chr(39) + \" as b\";\nx := SQLExecute(s);\n",
		"x := SQLExecute(\"select ?nA? as a, b from \" + DoProc(\"Q\"));\n",
	} {
		if got := renamed(t, head+body+":RETURN x;\n:PROCEDURE Q;\n:RETURN \"t\";\n:ENDPROC;\n", "nQ"); !strings.Contains(got, "?nQ?") {
			t.Errorf("not renamed %q: %q", body, got)
		}
	}
	// -Infinity is a number SqlParamsSsl takes whole ([[-5]], then
	// [[-Infinity]]); +Infinity, -NaN and --Infinity are not ([[5]],
	// [[-5]], [[4]]).
	for _, c := range []struct {
		marker, name string
		number       bool
	}{
		{"?-nA?", "Infinity", true}, {"? -nA ?", "Infinity", true}, {"?nA?", "NaN", true},
		{"?+nA?", "Infinity", false}, {"?-nA?", "NaN", false}, {"?--nA?", "Infinity", false}, {"?nA?", "nan", false},
	} {
		text, line, column := cursorText(t, ":DECLARE n|@A;\nnA := 5;\n:RETURN SQLExecute(\"select "+c.marker+" as x\");\n")
		procs, vars := parsedSymbols(text)
		if RenameMakesAMarkerANumber(text, line, column, c.name, procs, vars) != c.number {
			t.Errorf("%s renamed to %s: number %v", c.marker, c.name, !c.number)
		}
	}
}

// What may run code between a file's inline body and its fetch (D15): a
// property read or set, through the object's handlers, and SQLExecute of
// text holding a call, which it runs through ExecUdf ("p nA q" fetched).
func TestRename_CodeRunBetweenTheBodyAndItsFetch(t *testing.T) {
	head := ":DECLARE n|@A, x, o, i;\nnA := 7;\no := CreateUdObject(\"Core.K\");\n:BEGININLINECODE B;\nx nA y\n:ENDINLINECODE;\n"
	for between, want := range map[string]bool{
		"o:Foo := 1;\n": false,
		"i := o:Foo;\n": false,
		"x := SQLExecute(\"select ?ExecFunction('Core.Other')? as y\");\n": false,
		"x := SQLExecute(\"select ?nA? as y\");\n":                         true,
	} {
		got := renamed(t, head+between+"x := GetInlineCode(\"B\", {\"nA\"});\n:RETURN x;\n", "nQ")
		if (got != "") != want {
			t.Errorf("%q: renamed %v, want %v: %q", between, got != "", want, got)
		}
	}
}

// The forty-seventh pass's problems (C14).
func TestProblems_FortySeventhPass(t *testing.T) {
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	codes := func(text string, opts DiagnosticOptions) (out []string) {
		for _, d := range GetDiagnostics(text, opts) {
			out = append(out, fmt.Sprintf("%s:%d", d.Code, d.Severity))
		}
		return out
	}
	// A procedure named NIL is a procedure (the SSL runner: 9 and 8).
	for _, text := range []string{
		":CLASS K;\n:PROCEDURE NIL;\n:PARAMETERS n;\n:RETURN n * 3;\n:ENDPROC;\n:PROCEDURE Use;\n:RETURN Me:NIL(3);\n:ENDPROC;\n",
		":DECLARE x;\nx := DoProc(\"Nil\", {4});\n:RETURN x;\n:PROCEDURE Nil;\n:PARAMETERS n;\n:RETURN n * 2;\n:ENDPROC;\n",
	} {
		if got := codes(text, DefaultDiagnosticOptions()); len(got) != 0 {
			t.Errorf("%q: %v", text, got)
		}
	}
	// A directive the builder lifts from after the SQL: its quoted names
	// break the code it writes ("Expected ,, found T"), and its `?T?` is
	// no marker of the SQL; one it leaves has one finding.
	for text, want := range map[string][]string{
		":PARAMETERS nA := 3;\nSELECT @nA AS x\n:INVARIANTDATECOLUMNS := 'T';\n":      {"invariant_date_columns_quoted:1"},
		":PARAMETERS nA := 3;\nSELECT @nA AS x\n:INVARIANTDATECOLUMNS := \"T\", U;\n": {"invariant_date_columns_quoted:2"},
		":PARAMETERS nA := 3;\nSELECT @nA AS x\n:INVARIANTDATECOLUMNS := ?T?;\n":      nil,
		":PARAMETERS nA := 3;\nSELECT @nA AS x\n:DSN := ?T?;\n":                       {"builder_directive_left_in_sql:1"},
		":PARAMETERS nA := 3;\nSELECT @nA AS x WHERE y = ?T?\n":                       {"datasource_sql_question_placeholder:1"},
	} {
		if got := codes(text, ds); !slices.Equal(got, want) {
			t.Errorf("%q: %v, want %v", text, got, want)
		}
	}
	// `.AND` with no closing dot before a sign or a `[` is the operator
	// misspelt: the colon gave `b :AND-1`, "Invalid property: AND".
	for _, e := range []string{"b .AND-1 < 0", "b .AND [x] == \"x\"", "b .OR+1 > 0"} {
		text := ":DECLARE b, r, x;\nb := .T.;\nr := " + e + ";\n:RETURN r;\n"
		if got := codes(text, DefaultDiagnosticOptions()); !slices.Equal(got, []string{"unexpected_token:1"}) {
			t.Errorf("%q: %v", e, got)
		}
	}
	// A member's member written with a dot gets the colon fix, so Fix All
	// mends both in one pass (the SSL runner: 2).
	text := ":DECLARE o, r;\no := CreateUdObject();\nr := o.q;\nr := o:q.r;\n:RETURN r;\n"
	tokens := lexer.NewLexer(text).Tokenize()
	ast := parser.NewParser(tokens).Parse()
	procs, _ := parsedSymbols(text)
	fixed := 0
	for _, a := range GetCodeActions(text, tokens, ast, procs, GetDiagnostics(text, DefaultDiagnosticOptions()), Range{End: Position{Line: 5}}, CodeActionContext{}, false) {
		if strings.HasPrefix(a.Title, "Fix all") {
			fixed = len(a.Diagnostics)
		}
	}
	if fixed != 2 {
		t.Errorf("Fix All mends %d, want 2", fixed)
	}
}

// An empty inline-code body stays empty when the block's name is on a
// line of its own: GetInlineCode returned "\n" after formatting, "" before.
func TestFormat_AnEmptyBodyAfterANameOnItsOwnLine(t *testing.T) {
	for _, text := range []string{
		":DECLARE x;\nx := 1;\n:BEGININLINECODE\nCalc;:ENDINLINECODE;\n:RETURN GetInlineCode(\"Calc\");\n",
		":DECLARE x;\n:IF .T.;\n\t:REGION\n\tR;:ENDREGION;\n:ENDIF;\n:RETURN 1;\n",
	} {
		got := applyProviderEdits(t, text, FormatDocument(text, DefaultFormattingOptions()))
		if !strings.Contains(got, ";:ENDINLINECODE;") && !strings.Contains(got, ";:ENDREGION;") {
			t.Errorf("%q formatted to %q", text, got)
		}
	}
}

// Where a quote comes from, read in every place the file gives text (the
// forty-eighth pass, D16): each refused rename here edited a marker the
// SSL runner reads as text ([["?nA?"]] became [["?nQ?"]]).
func TestRename_QuotesFromWhereverTheFileGivesThem(t *testing.T) {
	head := ":DECLARE n|@A, s, t, q, x, o, aS, aQ, b;\nnA := 5;\n"
	tail := ":RETURN x;\n:PROCEDURE RunQ;\n:PARAMETERS sPart;\n:RETURN SQLExecute(\"select '\" + sPart + \"' as x\");\n:ENDPROC;\n"
	for _, body := range []string{
		"o := CreateUdObject();\no:s := \"select '\";\no:s += \"?nA?\";\no:s += \"' as x\";\nx := SQLExecute(o:s);\n",
		"aS := {\"\"};\naS[1] := \"select '\";\naS[1] += \"?nA?\";\naS[1] += \"' as x\";\nx := SQLExecute(aS[1]);\n",
		"o := CreateUdObject();\no:q := \"'\";\ns := o:q;\nx := SQLExecute(\"select \" + s + \"?nA?\" + s + \" as x\");\n",
		"aQ := {\"\"};\naQ[1] := Chr(39);\nx := SQLExecute(\"select \" + aQ[1] + \"?nA?\" + aQ[1] + \" as x\");\n",
		"aQ := {};\nAAdd(aQ, \"'\");\nx := SQLExecute(\"select \" + aQ[1] + \"?nA?\" + aQ[1] + \" as x\");\n",
		"b := {|y| s := \"'\"};\nEval(b, 1);\nx := SQLExecute(\"select \" + s + \"?nA?\" + s + \" as x\");\n",
		"aQ := {\"'\"};\nAEval(aQ, {|c| s := c});\nx := SQLExecute(\"select \" + s + \"?nA?\" + s + \" as x\");\n",
		"s := \"?nA?\";\nx := DoProc(\"RunQ\", {s});\n",
		"s := \"?nA?\";\nx := RunQ(s);\n",
		"s := \"select '  \" - \"\";\nx := SQLExecute(s + \"?nA?\" + s + \" as x\");\n",
		// A quote given in a loop after the text that copies it.
		"t := \"\";\n:WHILE nA < 9;\nx := SQLExecute(\"select \" + t + \"?nA?\" + t + \" as x\");\nt := q;\nq := \"'\";\nnA += 1;\n:ENDWHILE;\n",
	} {
		if got := renamed(t, head+body+tail, "nQ"); got != "" {
			t.Errorf("renamed %q: %q", body, got)
		}
	}
	for _, src := range []string{
		// A :DEFAULT, and a data source's :PARAMETERS default.
		":DECLARE n|@A, x;\nnA := 5;\nx := DoProc(\"Q\");\n:RETURN x;\n:PROCEDURE Q;\n:PARAMETERS sQ;\n:DEFAULT sQ, \"'\";\n:RETURN SQLExecute(\"select \" + sQ + \"?nA?\" + sQ + \" as x\");\n:ENDPROC;\n",
		":PARAMETERS n|@A := 5, sQ := \"'\";\n:RETURN SQLExecute(\"select \" + sQ + \"?nA?\" + sQ + \" as x\");\n",
	} {
		if got := renamed(t, src, "nQ"); got != "" {
			t.Errorf("renamed %q: %q", src, got)
		}
	}
	// A procedure's own variable is not another's: the runner gives [[7]]
	// for ById, renamed or not.
	src := ":PROCEDURE Warn;\n:DECLARE s;\ns := \"Can't find the row\";\ns += \" - check the id\";\n:RETURN s;\n:ENDPROC;\n" +
		":PROCEDURE ById;\n:PARAMETERS n|@Id;\n:DECLARE s;\ns := \"select ?nId? as a\";\ns += \" where ?nId? > 0\";\n:RETURN SQLExecute(s);\n:ENDPROC;\n"
	if got := renamed(t, src, "nQ"); strings.Count(got, "?nQ?") != 2 {
		t.Errorf("not renamed: %q", got)
	}
	// SQLExecute runs a span that is a call: the names its strings read
	// by name, or run as code, are the variable's ([[1]], [[10]]).
	for _, span := range []string{"?IIf(IsDefined('nA'), 1, 0)?", "?ExecUdf('nA * 2')?"} {
		got := renamed(t, head+"x := SQLExecute(\"select "+span+" as x\");\n:RETURN x;\n", "nQ")
		if !strings.Contains(got, "'nQ") {
			t.Errorf("%s: %q", span, got)
		}
	}
	// `-` joins text (`"ab  " - "cd"` is "abcd"): a marker over it is one;
	// Chr(39.0) is a quote, and the marker between two of them text.
	for body, want := range map[string]string{
		"x := SQLExecute(\"select ?nA\" - \"? as x\");\n":                                "\"select ?nQ\" - \"? as x\"",
		"x := SQLExecute(\"select \" + Chr(39.0) + \"?nA?\" + Chr(39.0) + \" as x\");\n": "+ \"?nA?\" +",
		"x := SQLExecute(\"select '\" - \"?nA?\" - \"' as x\");\n":                       "- \"?nA?\" -",
	} {
		if got := renamed(t, head+body+":RETURN x;\n", "nQ"); !strings.Contains(got, want) || !strings.Contains(got, "nQ := 5") {
			t.Errorf("%q: %q", body, got)
		}
	}
}

// The forty-eighth pass's formatting problems (C15).
func TestFormat_FortyEighthPass(t *testing.T) {
	closer := func(x string) string {
		for _, l := range strings.Split(x, "\n") {
			if strings.Contains(l, ":END") {
				return l
			}
		}
		return ""
	}
	// A range keeps the closer's line, which is the body's: under a head
	// indented past its level, GetRegion gave "[abc]", then "[abc\n\t]".
	for _, text := range []string{
		":DECLARE n;\nn := 1;\n\t:REGION R1;\nabc\n:ENDREGION;\n:RETURN \"[\" + GetRegion(\"R1\") + \"]\";\n",
		":DECLARE n;\n\t:BEGININLINECODE I1;\nabc\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I1\");\n",
		":DECLARE n;\n\tn := 1; :REGION R1;\nabc\n:ENDREGION;\n:RETURN 1;\n",
	} {
		n := strings.Count(text, "\n")
		for a := 0; a < n; a++ {
			for b := a; b < n; b++ {
				got := applyProviderEdits(t, text, FormatDocumentRange(text, a, b, 0, DefaultFormattingOptions()))
				if closer(got) != closer(text) {
					t.Errorf("%q lines %d-%d: %q", text, a, b, got)
				}
			}
		}
	}
	// A label's text keeps the space before its line break: Branch()
	// matches it as written (3, then "Bad label content").
	label := ":DECLARE n;\nn := 0;\n:LABEL A \nB;\nn := n + 1;\n:IF n < 3;\n\tBranch(\"LABEL A \nB\");\n:ENDIF;\n:RETURN n;\n"
	if got := applyProviderEdits(t, label, FormatDocument(label, DefaultFormattingOptions())); !strings.Contains(got, ":LABEL A \nB;") {
		t.Errorf("label: %q", got)
	}
	// A region whose head's `;` a comment took is no region: its text is
	// not code, and formatting adds no `;` (5, then "Variable [abc] is
	// undefined!").
	region := ":DECLARE n;\nn := 1;\n:REGION R1 /* c */ ;\nabc\n:ENDREGION;\n:RETURN 5;\n"
	if got := applyProviderEdits(t, region, FormatDocument(region, DefaultFormattingOptions())); !strings.Contains(got, ":REGION R1 /* c */ ;\nabc\n:ENDREGION;") {
		t.Errorf("region: %q", got)
	}
}

// The forty-eighth pass's other problems (C15).
func TestProblems_FortyEighthPass(t *testing.T) {
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	codes := func(text string, opts DiagnosticOptions) (out []string) {
		for _, d := range GetDiagnostics(text, opts) {
			out = append(out, string(d.Code))
		}
		return out
	}
	// No fix edits an inline body on its head's or closer's line ([[1]],
	// then "near \".\": syntax error").
	for _, text := range []string{
		":BEGININLINECODE Q; SELECT 1 AS x WHERE 1 = 1 AND 2 = 2\n:ENDINLINECODE;\n:RETURN SQLExecute(GetInlineCode(\"Q\"));\n",
		":BEGININLINECODE Q;\nSELECT 1 AS x WHERE 1 = 1 OR 2 = 2 :ENDINLINECODE;\n:RETURN SQLExecute(GetInlineCode(\"Q\"));\n",
		":DECLARE x;\n:BEGININLINECODE I; :if .T.; x := 1; :endif; :ENDINLINECODE;\n:RETURN GetInlineCode(\"I\");\n",
	} {
		tokens := lexer.NewLexer(text).Tokenize()
		procs, _ := parsedSymbols(text)
		for _, a := range GetCodeActions(text, tokens, parser.NewParser(tokens).Parse(), procs, GetDiagnostics(text, DefaultDiagnosticOptions()), Range{End: Position{Line: 9}}, CodeActionContext{}, false) {
			if len(a.Edits) > 0 && !strings.HasPrefix(a.Title, "Suppress") {
				t.Errorf("%q: %s", text, a.Title)
			}
		}
	}
	// The comment that took a region head's `;` is the finding.
	region := ":DECLARE n;\nn := 1;\n:REGION R1 /* c */ ;\nabc\n:ENDREGION;\n:RETURN 5;\n"
	if d := GetDiagnostics(region, DefaultDiagnosticOptions()); len(d) != 1 || !strings.Contains(d[0].Message, "a comment runs to its first ';'") {
		t.Errorf("region: %v", d)
	}
	// A procedure named NIL is a procedure for hover and rename.
	text, line, column := cursorText(t, ":DECLARE x;\nx := DoProc(\"NIL\", {4});\n:RETURN x;\n:PROCEDURE N|@IL;\n:PARAMETERS n;\n:RETURN n * 2;\n:ENDPROC;\n")
	procs, vars := parsedSymbols(text)
	if h := GetHover(text, line, column, procs, vars); h == nil || strings.Contains(h.Contents, "literal") {
		t.Errorf("hover: %v", h)
	}
	if r := Rename(text, line, column, "Dbl", "file:///a.srvscr", procs, vars); r == nil {
		t.Error("NIL not renamed")
	}
	// A directive left after the SQL is one finding: its `;` on the next
	// line and a `?name?` in it with no header are the same cause; one
	// written `: DSN` is left too (RunDS: `near ":"`).
	for text, want := range map[string][]string{
		"SELECT 1 AS x\n:DSN := a b\n;\n":     {"builder_directive_left_in_sql"},
		"SELECT 1 AS x\n:DSN := ?nA?;\n":      {"builder_directive_left_in_sql"},
		"SELECT 1 AS x\n: DSN := DATABASE;\n": {"builder_directive_left_in_sql"},
	} {
		if got := codes(text, ds); !slices.Equal(got, want) {
			t.Errorf("%q: %v", text, got)
		}
	}
	// `.AND` before `++`, `--` or a comment is the operator misspelt: the
	// colon gave code that still fails.
	for _, e := range []string{"b .AND ++n > 0", "b .or --n > 0", "b .AND /* k; */ c", "b .AND /* k;"} {
		got := codes(":DECLARE b, r, c, n;\nb := .T.;\nr := "+e+";\n:RETURN r;\n", DefaultDiagnosticOptions())
		if slices.Contains(got, "dot_property_access") {
			t.Errorf("%q: %v", e, got)
		}
	}
	// A dotted name set apart by a space ("Unexpected character '.'").
	for _, text := range []string{":CLASS A .B;\n:DECLARE x;\n", ":REGION R .S;\nabc\n:ENDREGION;\n:RETURN 1;\n", ":INCLUDE Lab .Lib;\n:RETURN 1;\n"} {
		if got := codes(text, DefaultDiagnosticOptions()); !slices.Equal(got, []string{"unexpected_token"}) {
			t.Errorf("%q: %v", text, got)
		}
	}
}

// The forty-ninth pass's quote flow (D17): each body gives the quote the
// SQL is joined with in a way the flow did not follow, and the runner
// gave [["?nA?"]] before a rename and [["?nQ?"]] after.
func TestRename_FortyNinthPass(t *testing.T) {
	head := ":DECLARE n|@A, q, s, a, b, o, x;\nnA := 1;\nq := \"\";\n"
	use := ":RETURN SQLExecute(\"select \" + q + \"?nA?\" + q + \" as x\");\n"
	proc := ":PROCEDURE Use;\n:PARAMETERS t;\n:RETURN SQLExecute(\"select \" + t + \"?nA?\" + t + \" as x\");\n:ENDPROC;\n"
	for _, body := range []string{
		":RETURN DoProc(\"Use\", {\"'\"});\n" + proc,
		":IF DoProc(\"Use\", {\"'\"}) > 0;\n:ENDIF;\n:RETURN 1;\n" + proc,
		"x := ExecFunction(\"App.Main.Use\", {\"'\"});\n:RETURN x;\n" + proc,
		"a := {\"'\"};\nx := ExecFunction(\"App.Main.Use\", a);\n:RETURN x;\n" + proc,
		"x := Me:Use(\"'\");\n:RETURN x;\n" + proc,
		"b := {|y| q := y};\nEval(b, \"'\");\n" + use,
		"b := {|y| q := y};\nAEval({\"'\"}, b);\n" + use,
		"a := {\"\"};\nb := a;\nb[1] := \"'\";\nq := a[1];\n" + use,
		"a := {\"\"};\nb := {a};\nb[1][1] := \"'\";\nq := a[1];\n" + use,
		"SetByName(\"q\", Chr(39));\n" + use,
		"ExecUdf(\"q := Chr(39)\");\n" + use,
		"ExecUdf(\"q += [']\");\n" + use,
		"q := LSearch(\"select char(39)\");\n" + use,
		"s := \"select '\";\ns -= \"?nA?\";\ns -= \"' as x\";\n:RETURN SQLExecute(s);\n",
		"s := \"select \";\ns -= Chr(39);\ns -= \"?nA?\";\ns -= \"' as x\";\n:RETURN SQLExecute(s);\n",
		":RETURN SQLExecute(\"select ?n   \" - \"A? as x\");\n",
		":RETURN SQLExecute(\"select ?ExecUdf(IIf(.T., 'nA', 'nB'))? as x\");\n",
	} {
		if got := renamed(t, head+body, "nQ"); got != "" {
			t.Errorf("renamed %q: %q", body, got)
		}
	}
	// A variable the file never names may be an included script's.
	if got := renamed(t, ":INCLUDE App.Lib;\n:DECLARE n|@A;\nnA := 1;\n:RETURN SQLExecute(\"select \" + q + \"?nA?\" + q + \" as x\");\n", "nQ"); got != "" {
		t.Errorf("renamed beside an include: %q", got)
	}
	// A new name a span may build is taken ([[0]], then [[1]]).
	if got := renamed(t, head+":RETURN SQLExecute(\"select ?IIf(IsDefined('n' + 'Q'), 1, 0)? as x\");\n", "nQ"); got != "" {
		t.Errorf("renamed to a built name: %q", got)
	}
	// A name in a string of a string of a span is renamed with it ([[6]]
	// before and after).
	if got := renamed(t, head+":RETURN SQLExecute(\"select ?ExecUdf('ExecUdf([nA * 2])')? as x\");\n", "nQ"); !strings.Contains(got, "[nQ * 2]") {
		t.Errorf("nested span: %q", got)
	}
}

// A quote that has to travel back up a long chain is read once per
// statement it reaches (D17: 3.2 s at 4,000 statements).
func TestQuoteFlow_TravelsBackInLinearTime(t *testing.T) {
	read := func(n int) time.Duration {
		var b strings.Builder
		b.WriteString(":DECLARE nA")
		for i := 0; i < n+2; i++ {
			fmt.Fprintf(&b, ", v%d", i)
		}
		b.WriteString(";\n")
		for i := 1; i <= n; i++ {
			fmt.Fprintf(&b, "v%d := v%d + \" ?nA? \";\n", i, i+1)
		}
		fmt.Fprintf(&b, "v%d := \"'\";\n:RETURN SQLExecute(v1);\n", n+1)
		tokens := lexer.NewLexer(b.String()).Tokenize()
		start := time.Now()
		if f := quoteFlowOf(tokens); !f.q["v1"] {
			t.Fatal("the quote did not reach v1")
		}
		return time.Since(start)
	}
	read(500)
	if small, big := read(1000), read(8000); big > 40*small+50*time.Millisecond {
		t.Errorf("1,000 statements: %v; 8,000: %v", small, big)
	}
}

// The forty-ninth pass's other problems (C16, and an inline-code head).
func TestProblems_FortyNinthPass(t *testing.T) {
	format := func(text string) string {
		return applyProviderEdits(t, text, FormatDocument(text, DefaultFormattingOptions()))
	}
	codes := func(text string, opts DiagnosticOptions) (out []string) {
		for _, d := range GetDiagnostics(text, opts) {
			out = append(out, string(d.Code))
		}
		return out
	}
	fixAll := func(text string) string {
		tokens := lexer.NewLexer(text).Tokenize()
		procs, _ := parsedSymbols(text)
		for _, a := range GetCodeActions(text, tokens, parser.NewParser(tokens).Parse(), procs, GetDiagnostics(text, DefaultDiagnosticOptions()), Range{End: Position{Line: 99}}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false) {
			return applyProviderEdits(t, text, a.Edits)
		}
		return text
	}
	// A dotted name in a code block stays one name (42, then "Unexpected
	// character '.'").
	for _, block := range []string{"{|n.val| n.val * 2}", "{|a.b| -a.b + Str(a.b) + (a.b) + a.b + 1}", "{|a.b.c| a.b.c * 2}", "{|q| q + x.y}"} {
		if got := format(":DECLARE x.y, f;\nf := " + block + ";\n"); !strings.Contains(got, block) {
			t.Errorf("%s: %q", block, got)
		}
	}
	// A directive whose `;` an earlier one took is left in the SQL (RunDS:
	// `near ":INVARIANTDATECOLUMNS"`).
	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	for _, tail := range []string{":INVARIANTDATECOLUMNS := DUEDATE\n:DSN := DATABASE;\n", ":INVARIANTDATECOLUMNS := a :TABLENAME := T;\n", ":INVARIANTDATECOLUMNS := a, :DSN := DATABASE;\n"} {
		if got := codes(":PARAMETERS sLab := 'A';\nSELECT @sLab AS lab\n"+tail, ds); !slices.Equal(got, []string{"builder_directive_left_in_sql"}) {
			t.Errorf("%q: %v", tail, got)
		}
	}
	if got := codes(":PARAMETERS sLab := 'A';\nSELECT @sLab AS lab\n:INVARIANTDATECOLUMNS := DUEDATE;\n:DSN := DATABASE;\n", ds); len(got) != 0 {
		t.Errorf("both closed: %v", got)
	}
	// `o :Label` is a member (21): no `:LABEL`, which is a label ("Expected
	// ;, found LABEL").
	member := ":DECLARE o, r;\no := CreateUdObject();\no:Label := 21;\nr := o :Label;\nr := o\n:Label;\n:RETURN r;\n"
	if got := format(member); strings.Contains(got, ":LABEL") || strings.Contains(got, "o;") {
		t.Errorf("format: %q", got)
	}
	if got := fixAll(member); strings.Contains(got, ":LABEL") {
		t.Errorf("fix all: %q", got)
	}
	// A dotted name split in a declaration list gets no colon fix
	// ("Expected ;, found :").
	for _, s := range []string{":DECLARE a .b;", ":PUBLIC a .b;", ":PARAMETERS c, a .b;", ":FOR a .b := 1 :TO 2;\n:NEXT;"} {
		text := s + "\n:RETURN 1;\n"
		if got := codes(text, DefaultDiagnosticOptions()); !slices.Equal(got, []string{"unexpected_token"}) {
			t.Errorf("%q: %v", s, got)
		}
		if got := fixAll(text); got != text {
			t.Errorf("%q fixed: %q", s, got)
		}
	}
	// One Fix All mends `b AND.o.p` ("Variable [o.p] is undefined!" after
	// the first, before).
	if got := fixAll(":DECLARE x, b, o;\nx := b AND.o.p;\n:RETURN x;\n"); !strings.Contains(got, "b .AND. o:p;") {
		t.Errorf("AND.o.p: %q", got)
	}
	if got := fixAll(":DECLARE x, b, o;\nx := b OR.o.r.s;\n:RETURN x;\n"); !strings.Contains(got, "b .OR. o:r:s;") {
		t.Errorf("OR.o.r.s: %q", got)
	}
	// A dotted variable the file has no receiver for stays (`x.y.z.w :=
	// 5` sets a variable of that name).
	if text := ":x.y.z.w := 5;\n:RETURN x.y.z.w;\n"; fixAll(text) != text {
		t.Errorf("dotted variable: %q", fixAll(text))
	}
	// A label spelled like NIL or a built-in is a label.
	for _, name := range []string{"NIL", "Len"} {
		text, line, column := cursorText(t, ":DECLARE n;\nn := 0;\n:LABEL "+name[:1]+"|@"+name[1:]+";\nn := n + 1;\n:IF n < 3;\n\tBranch(\"LABEL "+name+"\");\n:ENDIF;\n:RETURN n;\n")
		procs, vars := parsedSymbols(text)
		if h := GetHover(text, line, column, procs, vars); h != nil {
			t.Errorf("%s hovered: %v", name, h.Contents)
		}
	}
	// A comment that takes an inline-code head's `;` is the finding, and
	// the text stays as written (GetInlineCode gives "").
	// One before the name stays before it (a comment runs to its first `;`).
	if text := ":BEGININLINECODE /* note; I1;\nabc\n:ENDINLINECODE;\n:RETURN 1;\n"; format(text) != text {
		t.Errorf("head comment: %q", format(text))
	}
	inline := ":BEGININLINECODE I1 /* c */;\nabc\n:ENDINLINECODE;\n:RETURN 1;\n"
	if got := format(inline); got != inline {
		t.Errorf("inline: %q", got)
	}
	if d := GetDiagnostics(inline, DefaultDiagnosticOptions()); len(d) != 1 || !strings.Contains(d[0].Message, "no inline code is made") {
		t.Errorf("inline: %v", d)
	}
}

// The fiftieth pass's renames (D18). Each refused body changed the SSL
// runner's result when renamed by hand ([["?nA?"]] to [["?nQ?"]], or [[5]]
// to "Variable [nA] is undefined!").
func TestRename_FiftiethPass(t *testing.T) {
	head := ":DECLARE n|@A, q, s, a, b, c, i, t;\nnA := 1;\nq := \"\";\n"
	use := ":RETURN SQLExecute(\"select \" + q + \"?nA?\" + q + \" as x\");\n"
	proc := ":PROCEDURE Use;\n:PARAMETERS p;\nq := p;\n:ENDPROC;\n"
	for _, body := range []string{
		// A marker split inside brackets.
		":RETURN SQLExecute((\"select ?n\" + \"A\") + \"? as x\");\n",
		":RETURN SQLExecute(\"select \" + (\"?n  \" - \"A?\") + \" as x\");\n",
		// A marker a built-in makes, or a name one cuts.
		":RETURN SQLExecute(StrTran(\"select ?nZ\", \"Z\", \"A\") + \"? as x\");\n",
		":RETURN SQLExecute(SubStr(\"select ?nAZ\", 1, 10) + \"? as x\");\n",
		":RETURN GetByName(Left(\"nAx\", 2));\n",
		":RETURN GetByName(StrTran(\"nZ\", \"Z\", \"A\"));\n",
		":RETURN SQLExecute(\"select ?GetByName(Left('nAx', 2))? as x\");\n",
		// Quote flow.
		":FOR i := 1 :TO DoProc(\"Use\", {\"'\"});\n:NEXT;\n" + use + proc,
		":FOR i := 1 :TO 2 :STEP DoProc(\"Use\", {\"'\"});\n:NEXT;\n" + use + proc,
		"DoProc(\"U\" + \"se\", {\"'\"});\n" + use + proc,
		"t := \"Use\";\nDoProc(t, {\"'\"});\n" + use + proc,
		"ExecFunction(Lower(\"App.Main.Use\"), {\"'\"});\n" + use + proc,
		"a := {\"x\"};\nEval({|y| y[1] := \"'\"}, a);\nq := a[1];\n" + use,
		"a := {\"x\"};\nAEval({a}, {|y| y[1] := \"'\"});\nq := a[1];\n" + use,
		"a := {\"x\"};\nc := {};\nAAdd(c, a);\nc[1][1] := \"'\";\nq := a[1];\n" + use,
		"LCase(.T., \"q := Chr(39)\", \"\");\n" + use,
		"LCase(.F., \"\", \"SetByName('q', Chr(39))\");\n" + use,
		"LimsType(\"q := Chr(39)\");\n" + use,
		"q := \"'x\"[1];\n" + use,
		"q := UrlDecode(\"%27\");\n" + use,
		":INCLUDE App.Lib;\nDoProc(\"SetQ\");\n" + use,
		":INCLUDE App.Lib;\nSetQ();\n" + use,
		"a := {\"x\"};\nDoProc(\"Set1\", {a});\nq := a[1];\n" + use + ":PROCEDURE Set1;\n:PARAMETERS p;\np[1] := \"'\";\n:ENDPROC;\n",
	} {
		if got := renamed(t, head+body, "nQ"); got != "" {
			t.Errorf("renamed %q: %q", body, got)
		}
	}
	// A marker built from text that is not a literal says so.
	text, line, column := cursorText(t, head+"s := \"nA\";\n:RETURN SQLExecute(\"select ?\" + s + \"? as x\");\n")
	procs, vars := parsedSymbols(text)
	if why := RenameSplitsABinding(text, line, column, procs, vars); !strings.Contains(why, "?name? placeholder of SQL builds") {
		t.Errorf("built marker: %q", why)
	}
	// The new name a built-in cuts is taken ("Variable [nQ] is
	// undefined!", then 5).
	if got := renamed(t, head+":RETURN GetByName(Left(\"nQx\", 2));\n", "nQ"); got != "" {
		t.Errorf("renamed to a cut name: %q", got)
	}
	// Renamed, the runner's result kept: a whole marker in brackets, an
	// IIf whose branches pair their quotes, Upper of a literal, and a
	// group a `-` joins.
	for body, want := range map[string]string{
		":RETURN SQLExecute(\"select ?nA? as x\" + (\", ?nA? as y\" + \"\"));\n":                     "(\", ?nQ? as y\"",
		":RETURN SQLExecute(\"select \" + IIf(.T., \"'y' as c, \", \"\") + \"?nA? as x\");\n":        "\"?nQ? as x\"",
		"s := \"select ?nA? as x\";\ns += IIf(.T., \", 'y' as c\", \"\");\n:RETURN SQLExecute(s);\n": "\"select ?nQ? as x\"",
		":RETURN SQLExecute(\"select \" + Upper(\"'y' as c, \") + \"?nA? as x\");\n":                 "\"?nQ? as x\"",
		":RETURN SQLExecute(\"select \" + (\"?nA\" + \"?\") + \" as x\");\n":                         "(\"?nQ\" + \"?\")",
		":RETURN SQLExecute(\"select ?n \" + (\" \" - \"A? as x\"));\n":                              "(\" \" - \"A? as x\")",
		":RETURN SQLExecute(\"select '\" + IIf(.T., \"'\", \"x'\") + \"?nA? as x\");\n":              "\"?nQ? as x\"",
		":RETURN SQLExecute(\"select ?nA  \" - (\"  ?\" + \" as x\"));\n":                            "\"select ?nQ  \"",
	} {
		if got := renamed(t, head+body, "nQ"); !strings.Contains(got, want) {
			t.Errorf("%q: %q", body, got)
		}
	}
}

// A long statement that reads many variables is read again once they
// settle (D18: 4.5 s for an array of 3,000 a quote reaches one by one).
func TestQuoteFlow_ReadsALongStatementOnce(t *testing.T) {
	read := func(n int) time.Duration {
		names := make([]string, n+1)
		for i := range names {
			names[i] = fmt.Sprintf("v%d", i)
		}
		var b strings.Builder
		b.WriteString("a := {" + strings.Join(names, ", ") + "};\nt := " + strings.Join(names, " + ") + ";\n")
		for i := 0; i < n; i++ {
			fmt.Fprintf(&b, "v%d := v%d;\n", i, i+1)
		}
		fmt.Fprintf(&b, "v%d := \"'\";\n", n)
		tokens := lexer.NewLexer(b.String()).Tokenize()
		start := time.Now()
		if f := quoteFlowOf(tokens); !f.q["v0"] {
			t.Fatal("the quote did not reach v0")
		}
		return time.Since(start)
	}
	read(300)
	if small, big := read(500), read(4000); big > 30*small+50*time.Millisecond {
		t.Errorf("500 variables: %v; 4,000: %v", small, big)
	}
}

// The fiftieth pass's problems (C17).
func TestProblems_FiftiethPass(t *testing.T) {
	format := func(text string) string {
		return applyProviderEdits(t, text, FormatDocument(text, DefaultFormattingOptions()))
	}
	// `o :Region` and `o :Procedure` are members (21), in any case: the
	// statement stays whole, with no finding.
	head := ":DECLARE o, x;\no := CreateUdObject();\no:Region := 21;\n"
	for _, line := range []string{"x := (o :Region);", "x := o :Region + 1;", "o :REGION := 22;", "x := Str(o\t:region);", "x := o :Procedure;", "x := o :Class;"} {
		text := head + line + "\n:RETURN x;\n"
		if got := format(text); strings.Count(got, ";") != strings.Count(text, ";") || strings.Contains(got, "o;") {
			t.Errorf("%s: %q", line, got)
		}
		if d := GetDiagnostics(text, DefaultDiagnosticOptions()); len(d) != 0 {
			t.Errorf("%s: %v", line, d)
		}
	}
	// On its own line it is still a block keyword.
	if got := lexer.NewLexer("x := o\n:REGION R1;\nabc\n:ENDREGION;\n").Tokenize(); !slices.ContainsFunc(got, func(t lexer.Token) bool { return t.Type == lexer.TokenRegionBody }) {
		t.Error("a :REGION on its own line no longer begins a region")
	}
	// A region or inline-code name spelled NIL is a name.
	for _, text := range []string{":REGION N|@IL;\nabc\n:ENDREGION;\n:RETURN 1;\n", ":BEGININLINECODE n|@il;\nabc\n:ENDINLINECODE;\n:RETURN 1;\n"} {
		text, line, column := cursorText(t, text)
		procs, vars := parsedSymbols(text)
		if h := GetHover(text, line, column, procs, vars); h != nil {
			t.Errorf("%q hovered: %v", text, h.Contents)
		}
		if got := GetDocumentHighlights(text, line, column, "file:///t.ssl", nil, procs, vars); len(got) != 1 {
			t.Errorf("%q highlights: %v", text, got)
		}
	}
	// A comment before an inline-code name takes the head's `;`: no inline
	// code is made (GetInlineCode gives ""), it is reported, and the text
	// stays.
	for _, text := range []string{
		":BEGININLINECODE /* note */ Q;\nSELECT a FROM t WHERE b = 1 AND c = 2\n:ENDINLINECODE;\n:RETURN 1;\n",
		":BEGININLINECODE/*c*/Q;\nabc\n:ENDINLINECODE;\n:RETURN 1;\n",
		":BEGININLINECODE /* c */ \"Q\" /* d */;\nabc\n:ENDINLINECODE;\n:RETURN 1;\n",
	} {
		if got := format(text); got != text {
			t.Errorf("format: %q", got)
		}
		if d := GetDiagnostics(text, DefaultDiagnosticOptions()); len(d) != 1 || !strings.Contains(d[0].Message, "no inline code is made") {
			t.Errorf("%q: %v", text, d)
		}
	}
}

// The fifty-first pass's renames (D19). Each refused body changed the SSL
// runner's result when renamed by hand.
func TestRename_FiftyFirstPass(t *testing.T) {
	head := ":DECLARE n|@A, q, s, a, c, o, sP;\nnA := 1;\nq := \"\";\n"
	use := ":RETURN SQLExecute(\"select \" + q + \"?nA?\" + q + \" as x\");\n"
	for _, body := range []string{
		// Another script's procedure sees this file's variables.
		"ExecFunction(\"App.Lib.SetQ\");\n" + use,
		"sP := \"App.Lib.SetQ\";\nExecFunction(sP);\n" + use,
		"o := CreateUdObject(\"App.Cls\");\no:SetQ();\n" + use,
		"RunDS(\"App.SetQ\");\n" + use,
		"CreateLocal(\"q\", Chr(39));\n" + use,
		"CreatePublic(\"q\", Chr(39));\n" + use,
		// Aliases through calls that give back what they are given.
		"a := {\"\"};\nc := DoProc(\"Id\", {a});\nc[1] := Chr(39);\nq := a[1];\n" + use + ":PROCEDURE Id;\n:PARAMETERS p;\n:RETURN p;\n:ENDPROC;\n",
		"a := {\"\"};\nc := IIf(.T., a, {});\nc[1] := Chr(39);\nq := a[1];\n" + use,
		"a := {\"\"};\nc := Eval({|x| x}, a);\nc[1] := Chr(39);\nq := a[1];\n" + use,
		"a := {\"\"};\nc := GetByName(\"a\");\nc[1] := Chr(39);\nq := a[1];\n" + use,
		// A built-in makes a whole marker in its literal.
		":RETURN SQLExecute(StrTran(\"select ?nZ? as x\", \"Z\", \"A\"));\n",
		":RETURN SQLExecute(\"select \" + Replace(\"?nZ?\", \"Z\", \"A\") + \" as x\");\n",
		":RETURN SQLExecute(Left(\"select ?nAB? as x\", 10) + \"? as x\");\n",
		// A built-in or a subscript may leave a `?` that another piece
		// closes.
		":RETURN SQLExecute(Trim(\"select ?\") + \"nA? as x\");\n",
		":RETURN SQLExecute(Upper(\"select ?\") + \"nA? as x\");\n",
		":RETURN SQLExecute((\"select ?\" + \"x\")[1] + \"nA? as x\");\n",
		":RETURN SQLExecute(\"select \" + \"?x\"[1] + \"nA? as x\");\n",
		":RETURN SQLExecute(\"select \" + (\"?nA\" + \"?\")[1] + \"nA? as x\");\n",
	} {
		if got := renamed(t, head+body, "nQ"); got != "" {
			t.Errorf("renamed %q: %q", body, got)
		}
	}
	// A free read in a library may be its caller's quote.
	if got := renamed(t, ":PROCEDURE Run;\n:DECLARE n|@A;\nnA := 5;\n:RETURN SQLExecute(\"select \" + q + \"?nA?\" + q + \" as x\");\n:ENDPROC;\n", "nQ"); got != "" {
		t.Errorf("renamed beside a free read: %q", got)
	}
	// A code block's parameter is its own name, not a caller's: what AEval
	// gives it is all it holds.
	block := ":DECLARE n|@A, a, s;\nnA := 1;\na := {\"b\"};\ns := \"\";\nAEval(a, {|q| s := s + q});\n"
	if got := renamed(t, block+":RETURN SQLExecute(\"select \" + s + \", ?nA? as x\");\n", "nQ"); !strings.Contains(got, "?nQ?") {
		t.Errorf("beside a block parameter: %q", got)
	}
	// Outside the block, a name it uses for one is free.
	if got := renamed(t, block+":RETURN SQLExecute(\"select \" + s + q + \", ?nA? as x\");\n", "nQ"); got != "" {
		t.Errorf("beside a free name a block uses: %q", got)
	}
	// A group inside a group is pieces of the chain ([[5]] before and
	// after).
	if got := renamed(t, head+":RETURN SQLExecute(\"select \" + (Trim(\"x\") + (\"?nA\" + \"?\")) + \" as x\");\n", "nQ"); !strings.Contains(got, "(\"?nQ\" + \"?\")") {
		t.Errorf("nested group: %q", got)
	}
}

// Calls nested in calls are read once each (D19: 22 IIfs took 23 s).
func TestQuoteFlow_ReadsNestedCallsOnce(t *testing.T) {
	procs := ":PROCEDURE A;\n:PARAMETERS p, p2;\n:RETURN p;\n:ENDPROC;\n:PROCEDURE B;\n:PARAMETERS p;\n:RETURN p;\n:ENDPROC;\n"
	for _, shape := range []string{`IIf(t == "a", %s, "q")`, `DoProc(t, {%s, "y"})`, `DoProc("A", {%s})`, `A(%s, "y")`} {
		read := func(n int) time.Duration {
			e := `"x"`
			for i := 0; i < n; i++ {
				e = fmt.Sprintf(shape, e)
			}
			tokens := lexer.NewLexer(":DECLARE t, r;\nt := \"A\";\nr := " + e + ";\n:RETURN r;\n" + procs).Tokenize()
			start := time.Now()
			quoteFlowOf(tokens)
			return time.Since(start)
		}
		read(5)
		if small, big := read(8), read(24); big > 40*small+50*time.Millisecond {
			t.Errorf("%s: 8 deep %v, 24 deep %v", shape, small, big)
		}
	}
}

// Each bracket is read once, without reading to the end of the ones it
// is in: 3,000 nested IIfs took 10 s to prepare a rename, and `1 * (…)`
// read each group once for every group around it (2^n).
func TestQuoteFlow_DeepNestingCostsNoMoreThanFlat(t *testing.T) {
	for _, shape := range []string{`IIf(.T., n, %s)`, `1 * (%s)`, `Str(n + (%s))`} {
		read := func(n int) time.Duration {
			e := `"x"`
			for i := 0; i < n; i++ {
				e = fmt.Sprintf(shape, e)
			}
			tokens := lexer.NewLexer(":DECLARE n, r;\nn := 1;\nr := \"select ?n? as x\" + " + e + ";\nSQLExecute(r);\n").Tokenize()
			start := time.Now()
			quoteFlowOf(tokens)
			return time.Since(start)
		}
		// A reading that grows as 2^n does not end: stop waiting.
		done := make(chan [2]time.Duration, 1)
		go func() {
			read(50)
			done <- [2]time.Duration{read(375), read(3000)}
		}()
		select {
		case d := <-done:
			if small, big := d[0], d[1]; big > 25*small+100*time.Millisecond {
				t.Errorf("%s: 375 deep %v, 3000 deep %v", shape, small, big)
			}
		case <-time.After(10 * time.Second):
			t.Fatalf("%s: not read in 10 s", shape)
		}
	}
}

// A block head with a comment (which SSL keeps as written, and which
// makes no region or inline code) is set off by a blank line as any head
// is.
func TestFormat_AHeadCommentKeepsTheBlankLine(t *testing.T) {
	for _, head := range []string{":REGION /* c */;", ":REGION R /* c */;", ":BEGININLINECODE /* c */;", ":BEGININLINECODE R /* c; */;"} {
		text := ":DECLARE x;\n" + head + "\nx := 1;\n"
		if strings.HasPrefix(head, ":REGION") {
			text += ":ENDREGION;\n"
		} else {
			text += ":ENDINLINECODE;\n"
		}
		want := strings.Replace(text, ";\n:", ";\n\n:", 1)
		if got := applyProviderEdits(t, text, FormatDocument(text, DefaultFormattingOptions())); got != want {
			t.Errorf("%q: %q", head, got)
		}
	}
}

// The fifty-first pass's problems (C18). Every expectation is the SSL
// runner's.
func TestProblems_FiftyFirstPass(t *testing.T) {
	format := func(text string) string {
		return applyProviderEdits(t, text, FormatDocument(text, DefaultFormattingOptions()))
	}
	codes := func(text string) (out []string) {
		for _, d := range GetDiagnostics(text, DefaultDiagnosticOptions()) {
			out = append(out, string(d.Code))
		}
		return out
	}
	fixAll := func(text string) string {
		tokens := lexer.NewLexer(text).Tokenize()
		procs, _ := parsedSymbols(text)
		for _, a := range GetCodeActions(text, tokens, parser.NewParser(tokens).Parse(), procs, GetDiagnostics(text, DefaultDiagnosticOptions()), Range{End: Position{Line: 99}}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false) {
			return applyProviderEdits(t, text, a.Edits)
		}
		return text
	}
	// After a value, `:Word` is a member ("Hi", 5, 6): a word that begins
	// Label but not in capitals on the next line too, any keyword on the
	// value's line in a statement that reads an expression.
	head := ":DECLARE o, s;\no := CreateUdObject();\no:LabelText := \"Hi\";\no:Default := 5;\no:Error := 5;\n"
	for _, line := range []string{"s := o\n\t:LabelText;", "s := o :LabelText;", "s := o\n:labelText;", "s := o :Default;", "s := o :Error + 1;", ":RETURN o :Default;", ":IF o :Error == 5;\n\ts := 1;\n:ENDIF;"} {
		text := head + line + "\n:RETURN s;\n"
		if got := format(text); strings.Count(got, ";") != strings.Count(text, ";") || strings.Contains(got, "o;") {
			t.Errorf("%q: %q", line, got)
		}
		if got := codes(text); len(got) != 0 {
			t.Errorf("%q: %v", line, got)
		}
	}
	// A word that begins LABEL in capitals is the keyword, written against
	// the value too ("Expected ;, found LABELID").
	for _, line := range []string{"s := o:LABELID;", "s := o:LABEL;", "s := o :LABELID;"} {
		if got := codes(head + line + "\n:RETURN s;\n"); !slices.Contains(got, "unexpected_token") {
			t.Errorf("%q: %v", line, got)
		}
	}
	// A header's own words stay keywords; its expressions read members
	// (11).
	if got := codes(":DECLARE i, n;\nn := 3;\n:FOR i := n :TO n + 1;\n:NEXT;\n"); len(got) != 0 {
		t.Errorf(":FOR: %v", got)
	}
	if got := codes(head + ":DECLARE i;\n:FOR i := o :Error :TO 6 :STEP 1;\ns := i;\n:NEXT;\n:RETURN s;\n"); len(got) != 0 {
		t.Errorf(":FOR member: %v", got)
	}
	// The compiler names a region or inline code with letters, digits and
	// `_` alone; with any other head it makes none.
	for _, h := range []string{":REGION Sql.Main;", ":REGION R-1;", ":REGION Ré;", ":REGION R$;", ":REGION R .S;", ":BEGININLINECODE R x;", ":BEGININLINECODE R.x;", ":BEGININLINECODE \"R\" x;", ":BEGININLINECODE Ré;"} {
		body := "\nabc\n:ENDREGION;"
		if strings.HasPrefix(h, ":BEGIN") {
			body = "\nabc := 1;\n:ENDINLINECODE;" // code: a bare name is a finding
		}
		if got := codes(h + body + "\n:RETURN 1;\n"); !slices.Contains(got, "unexpected_token") {
			t.Errorf("%q: %v", h, got)
		}
	}
	for _, h := range []string{":REGION _R1;\nabc\n:ENDREGION;", ":BEGININLINECODE 'R';\nabc := 1;\n:ENDINLINECODE;", ":BEGININLINECODE R_1;\nabc := 1;\n:ENDINLINECODE;"} {
		if got := codes(h + "\n:RETURN 1;\n"); len(got) != 0 {
			t.Errorf("%q: %v", h, got)
		}
	}
	if got := codes(":BEGININLINECODE \"\";\nabc := 1;\n:ENDINLINECODE;\n:RETURN 1;\n"); !slices.Contains(got, "inline_code_naming") {
		t.Errorf("empty inline name: %v", got)
	}
	// An :ENDINLINECODE the compiler does not take for the closer is body
	// text: no rule reads it as the end, and no fix or format edits it.
	for _, text := range []string{
		":BEGININLINECODE R;\nx := 1;\n:EndInlineCode x\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"R\");\n",
		":BEGININLINECODE R;\nx := 1; :ENDINLINECODE /* c */; y := 2;\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"R\");\n",
	} {
		if got := codes(text); slices.Contains(got, "unmatched_block_end") || slices.Contains(got, "keyword_uppercase") || slices.Contains(got, "unknown_token") {
			t.Errorf("%q: %v", text, got)
		}
		if got := fixAll(text); got != text {
			t.Errorf("fix all: %q", got)
		}
		if got := format(text); got != text {
			t.Errorf("format: %q", got)
		}
	}
	// An assignment to what is no variable, member or element does not
	// compile ("Assignment: invalid left-hand side").
	decl := ":DECLARE a, b, n, x, o;\na := {1};\nb := 0;\nn := 0;\nx := 0;\no := CreateUdObject();\n"
	for _, s := range []string{"1 := 2;", "Len(a) := 2;", "a + n := 20;", "-x := 1;", "Len(a) += 1;", "x := (b + 1 := 2);", ":IF a == 1 .AND. b := 2;\n:ENDIF;"} {
		if got := codes(decl + s + "\n:RETURN x;\n"); !slices.Contains(got, "unexpected_token") {
			t.Errorf("%q: %v", s, got)
		}
	}
	for _, s := range []string{"(x) := 1;", "{a}[1] := 3;", "x := b := 3;", "(o):p := 1;", "a[1] += 1;", ":IF (b := 2) == 2;\n:ENDIF;"} {
		if got := codes(decl + s + "\n:RETURN x;\n"); slices.Contains(got, "unexpected_token") {
			t.Errorf("%q: %v", s, got)
		}
	}
	// Index 0 in any spelling fails.
	for _, ix := range []string{"0.0", "00", "-0", "+0", "(0)", ".0"} {
		if got := codes(":DECLARE a;\na := {5};\n:RETURN a[" + ix + "];\n"); !slices.Contains(got, "zero_based_array_index") {
			t.Errorf("a[%s]: %v", ix, got)
		}
	}
	// Branch() matches a label's text exactly, its spaces too.
	label := func(l, target string) []string {
		return codes(":PROCEDURE P;\n:DECLARE n;\nn := 0;\n:" + l + ";\nn := n + 1;\n:IF n < 3;\nBranch(\"" + target + "\");\n:ENDIF;\n:RETURN n;\n:ENDPROC;\n")
	}
	if got := label("LABEL  Top", "LABEL Top"); !slices.Contains(got, "branch_target_label") {
		t.Errorf("folded label: %v", got)
	}
	if got := label("LABEL  Top", "LABEL  Top"); slices.Contains(got, "branch_target_label") {
		t.Errorf("exact label: %v", got)
	}
	// A comment after a quoted inline-code name takes the head's `;`, and
	// is what is reported (the SSL runner: GetInlineCode gives "").
	for _, text := range []string{":DECLARE abc;\n:BEGININLINECODE \"R\" /* c */;\nabc := 1;\n:ENDINLINECODE;\n", ":BEGININLINECODE 'R' /* c */;"} {
		found := false
		for _, d := range GetDiagnostics(text, DefaultDiagnosticOptions()) {
			if d.Code == "unexpected_token" && strings.Contains(d.Message, "/* c */") && d.Range.Start.Line == strings.Count(text[:strings.Index(text, "/*")], "\n") {
				found = true
			}
		}
		if !found {
			t.Errorf("%q: no finding on the comment", text)
		}
	}
}

// A dispatch target held in a variable is what the file assigns it (D19:
// `ExecFunction(sP)` ran App.Lib.Get, which read the caller's nA).
func TestLooseTargets_AHeldNameIsWhatTheFileGivesIt(t *testing.T) {
	tokens := lexer.NewLexer(":DECLARE sP;\nsP := \"App.Lib.Get\";\n:IF .F.;\n\tsP := \"App.\" + \"Other\";\n:ENDIF;\n:RETURN ExecFunction(sP);\n").Tokenize()
	var got []string
	for _, l := range ExtractLooseTargets(tokens) {
		got = append(got, l.Name)
	}
	if !slices.Contains(got, "App.Lib.Get") || !slices.Contains(got, "App.Other") {
		t.Errorf("targets: %v", got)
	}
}

// The fifty-second pass's problems (C19). Every expectation is the SSL
// runner's.
func TestProblems_FiftySecondPass(t *testing.T) {
	format := func(text string) string {
		return applyProviderEdits(t, text, FormatDocument(text, DefaultFormattingOptions()))
	}
	codes := func(text string) map[string]int {
		out := map[string]int{}
		for _, d := range GetDiagnostics(text, DefaultDiagnosticOptions()) {
			out[string(d.Code)]++
		}
		return out
	}
	// On the line after a value, a keyword is a member when what follows
	// it can only go on from one (5, 6 and 7 before and after a format).
	head := ":DECLARE o, x;\no := CreateUdObject();\no:Default := 5;\n"
	for _, line := range []string{"x := o\n\t:Default;", "x := o\n\t:Return;", ":RETURN o\n\t:Default;", "x := o /* c;\n:Default;", "x := o\n:default;", "x := o\n:Default\n;", "x := o\n:Default\n+ 1;", "o\n:Default := 7;", "x := o\n:Declare;", "x := o\n:Default (21);", "x := o\n:Next (10);"} {
		text := head + line + "\n:RETURN x;\n"
		if got := format(text); strings.Count(got, ";") != strings.Count(text, ";") {
			t.Errorf("%q: formatted %q", line, got)
		}
		if got := codes(text); got["unexpected_token"]+got["keyword_uppercase"] != 0 {
			t.Errorf("%q: %v", line, got)
		}
	}
	// A statement that lost its `;` before one is still mended: a name
	// follows the keyword, or a block keyword stands alone, or an operand
	// begins after a space.
	for _, line := range []string{"x := o\n:RETURN x;", ":IF .T.;\n\tx := o\n:ENDIF;", "x := o\n:IF (x == 1);\n:ENDIF;", "x := o\n:RETURN (x);"} {
		text := head + line + "\n:RETURN x;\n"
		if got := format(text); !strings.Contains(got, "x := o;") {
			t.Errorf("%q: no ';' added: %q", line, got)
		}
	}
	// A comment before an inline-code head's `;` makes no inline code.
	for _, h := range []string{":BEGININLINECODE Q /* c;;", ":BEGININLINECODE Q/* c;;", ":BEGININLINECODE Q\n/* c;\n;"} {
		if got := codes(":DECLARE x;\n" + h + "\nx := 99;\n:ENDINLINECODE;\n"); got["unexpected_token"] != 1 {
			t.Errorf("%q: %v", h, got)
		}
	}
	// Branch(): a label in an inline-code body is none, and a `[...]`
	// target is computed.
	if got := codes(":DECLARE n;\nn := 1;\nBranch(\"LABEL Top\");\nn := 2;\n:BEGININLINECODE \"Q\";\n:LABEL Top;\n:ENDINLINECODE;\n:RETURN n;\n"); got["branch_target_label"] != 1 {
		t.Errorf("label in an inline body: %v", got)
	}
	if got := codes(":DECLARE n;\nn := 1;\nBranch([LABEL Top]);\nn := 2;\n:LABEL Top;\n:RETURN n;\n"); got["branch_literal_target"] != 1 || got["branch_target_label"] != 0 {
		t.Errorf("bracket target: %v", got)
	}
	// A :FOR head reads `:TO`, then `:STEP`, where due, glued or not;
	// any other `:Word` after a value is a member.
	loop := ":DECLARE i, n, o;\nn := 6;\no := CreateUdObject();\n%s\n:NEXT;\n"
	for h, bad := range map[string]bool{
		":FOR i := 1 :TO n:STEP 2;": false, ":FOR i := 1 :TO Max(n, 1):STEP 2;": false, ":FOR i := n:TO 8;": false,
		":FOR i := o :Step :TO 6;": false, ":FOR i := 1 :TO o :To;": false, ":FOR i := 1 :TO 6 :STEP o :Step;": false,
		":FOR i := 1 :TO o:Step;": true, ":FOR i := o:To :TO 6;": true,
	} {
		if got := codes(fmt.Sprintf(loop, h)); (got["unexpected_token"] > 0) != bad {
			t.Errorf("%q: %v", h, got)
		}
	}
	// A subscript may assign.
	for _, line := range []string{"x := a[y := 1];", "x := \"abc\"[y := 1];", "x := a[y += 0];", "a[y := 1] := 5;"} {
		if got := codes(":DECLARE a, x, y;\na := {7, 8};\ny := 1;\n" + line + "\n:RETURN x;\n"); got["unexpected_token"] != 0 {
			t.Errorf("%q: %v", line, got)
		}
	}
	// A member of a literal or an operation in brackets does not compile.
	for line, bad := range map[string]bool{"x := (NIL):Name;": true, "x := (\"a\"):Name;": true, "x := ({1}):Name;": true, "x := (1 + 2):Name;": true, "x := (NIL):Name();": true,
		"x := (o):Name;": false, "x := (Len(\"a\")):Name;": false, "x := (o:Name):Name;": false} {
		if got := codes(":DECLARE o, x;\no := CreateUdObject();\n:IF .F.;\n\t" + line + "\n:ENDIF;\n"); (got["unexpected_token"] > 0) != bad {
			t.Errorf("%q: %v", line, got)
		}
	}
}

// A rename beside deeply nested calls costs about what the nesting's
// size does: each argument, list and enclosing bracket is read once, not
// once for every call that holds it (D20: 320 deep took 1 to 3 s).
func TestRename_DeepCallsCostNoMoreThanFlat(t *testing.T) {
	shapes := map[string][2]string{
		"IIf":     {`IIf(a[`, `] > 0, s, "'")`},
		"DoProc":  {`DoProc("P", {`, `})`},
		"StrTran": {`StrTran(`, `, "a", "b")`},
	}
	for name, s := range shapes {
		read := func(n int) time.Duration {
			src := ":PROCEDURE P;\n:PARAMETERS s;\n:RETURN s;\n:ENDPROC;\n:PROCEDURE Main;\n:DECLARE s, a, nA, r, t;\nn|@A := 1; a := {1}; s := \"select \";\nr := " +
				strings.Repeat(s[0], n) + "s" + strings.Repeat(s[1], n) + ";\nt := SQLExecute(r + \"?nA? as x\");\n:RETURN t;\n:ENDPROC;\n"
			text, line, column := cursorText(t, src)
			procs, vars := parsedSymbols(text)
			start := time.Now()
			Rename(text, line, column, "nQ", "file:///t.ssl", procs, vars)
			return time.Since(start)
		}
		done := make(chan [2]time.Duration, 1)
		go func() {
			read(50)
			done <- [2]time.Duration{read(375), read(3000)}
		}()
		select {
		case d := <-done:
			if small, big := d[0], d[1]; big > 25*small+100*time.Millisecond {
				t.Errorf("%s: 375 deep %v, 3000 deep %v", name, small, big)
			}
		case <-time.After(20 * time.Second):
			t.Fatalf("%s: not renamed in 20 s", name)
		}
	}
}

// The fifty-second pass's rename findings (D20). Every refusal is one the
// SSL runner shows needed: the accepted rename changed what ran.
func TestRename_FiftySecondPass(t *testing.T) {
	// 1. Code of another script, which sees this one's variables, may give
	// q and w any text: a quote around the marker.
	main := ":PROCEDURE Main;\n:PARAMETERS oP, bP;\n:DECLARE n|@A, q, w, t, o;\nnA := 1;\nq := \"select \";\nw := \"\";\n%s\nt := SQLExecute(q + \"?nA? as x\" + w);\n:RETURN t;\n:ENDPROC;\n:PROCEDURE Use;\n:PARAMETERS a, b;\n:RETURN a + b;\n:ENDPROC;\n"
	for _, call := range []string{`DoProc("B.Lib.Set");`, `DoProc("B." + "Lib.Set");`, `o := CreateUdObject("B.Cls");`, `oP:Set();`, `Me:Set();`,
		`ExecInternal(oP, "Set");`, `ExecUdf("DoProc('B.Lib.Set')");`, `Eval({|x| DoProc("B.Lib.Set")}, 1);`, `Eval(bP);`, `DoProc("A.T.Use", {"select '", "' as y"});`} {
		if got := renamed(t, fmt.Sprintf(main, call), "nQ"); got != "" {
			t.Errorf("%s: renamed", call)
		}
	}
	for _, call := range []string{`DoProc("Use", {1, 2});`, `Eval({|x| x}, 1);`, `ExecUdf("1");`} {
		if got := renamed(t, fmt.Sprintf(main, call), "nQ"); !strings.Contains(got, "?nQ?") {
			t.Errorf("%s: not renamed", call)
		}
	}
	// 2. A target the file builds, holds in an element or works on is
	// followed.
	for _, body := range []string{`sT := "B.Lib."; sT += "Get";`, `sT := "B.Lib."; sT := sT + "Get";`, `aT := {"B.Lib.Get"}; sT := aT[1];`,
		`sT := Upper("b.lib.get");`, `aT := "B.Lib.Get"; sT := {aT}[1];`, `sT := ""; sT += "B.Lib.Get";`} {
		tokens := lexer.NewLexer(":DECLARE sT, aT;\n" + body + "\n:RETURN ExecFunction(AllTrim(sT));\n").Tokenize()
		if !slices.ContainsFunc(ExtractLooseTargets(tokens), func(l LooseTarget) bool {
			return strings.EqualFold(l.Name, "B.Lib.Get") || l.Prefix && strings.EqualFold(l.Name, "B.Lib.")
		}) {
			t.Errorf("%s: target not followed: %v", body, ExtractLooseTargets(tokens))
		}
	}
	// A value is folded through what the file gives its variables: one
	// that begins with text from outside it names no target, not every
	// script; a call's argument is not its result.
	for body, want := range map[string]string{
		`sT := ""; sT := sT + sX;`:           "",
		`sC := "B"; sT := sC + "." + sN;`:    "B.+",
		`sT := GetSetting("B.Lib.Get");`:     "",
		`sT := "B.Lib.Get"[1];`:              "",
		`sT := "B." + IIf(b, "L.X", "M.Y");`: "B.L.X B.M.Y",
	} {
		var got []string
		for _, l := range ExtractLooseTargets(lexer.NewLexer(":DECLARE sT, sC;\n" + body + "\n:RETURN ExecFunction(sT);\n").Tokenize()) {
			got = append(got, l.Name+map[bool]string{true: "+"}[l.Prefix])
		}
		if strings.Join(got, " ") != want {
			t.Errorf("%s: targets %v, want %q", body, got, want)
		}
	}
	// A call the fold does not read may give any string in it.
	if l := ExtractLooseTargets(lexer.NewLexer(`ExecFunction(StrTran("B.Lib.Get", "x", "y"));`).Tokenize()); len(l) == 0 || l[0].Name != "B.Lib.Get" {
		t.Errorf("a call's strings: %v", l)
	}
	// 3 and 4. A `?` from another piece, or from what the text is joined
	// to, opens or closes a marker.
	sql := ":PROCEDURE Main;\n:PARAMETERS sP;\n:DECLARE n|@A, t, s, x;\nnA := 5;\n%s\nt := SQLExecute(%s);\n:RETURN t;\n:ENDPROC;\n"
	for _, c := range [][2]string{
		{`s := "select ?";`, `s + "nA? as x"`}, {`s := "select ?"; s += "nA? as x";`, `s`}, {``, `sP + "nA? as x"`},
		{``, `"select " + Chr(63) + "nA? as x"`}, {``, `"select " + {"?"}[1] + "nA? as x"`},
		{`x := "select ?nA";`, `x + "? as y"`}, {`x := "nA? as y";`, `"select ?" + x`},
		{``, `"select " + IIf(.T., "?nA", "?nB") + "? as x"`}, {``, `"select " + IIf(.T., "?", "?") + "nA? as x"`},
		{``, `"select " + {"?nA"}[1] + "? as x"`},
		// A spaced span is still a marker (the SSL runner: 5).
		{``, `"select " + IIf(.T., "?", "?") + " nA ? as x"`}, {``, `"select " + {"?"}[1] + " nA ? as x"`},
	} {
		if got := renamed(t, fmt.Sprintf(sql, c[0], c[1]), "nQ"); got != "" {
			t.Errorf("%s %s: renamed", c[0], c[1])
		}
	}
	if got := renamed(t, fmt.Sprintf(sql, `s := "1";`, `"select ?nA? as x, " + s + " as y"`), "nQ"); !strings.Contains(got, "?nQ?") {
		t.Errorf("a whole marker: not renamed")
	}
	// A message that ends in a word and `?` builds no name the file's
	// other strings hold.
	if got := renamed(t, ":DECLARE n|@A, s, w;\nnA := 1;\ns := \"Continue?\";\nw := \"nA is set\";\n:RETURN nA;\n", "nQ"); !strings.Contains(got, ":RETURN nQ;") {
		t.Errorf("a message: not renamed")
	}
	// 5. An array handed back through code text or a list's element is
	// the same array.
	alias := ":DECLARE n|@A, a, b, t;\nnA := 1;\na := {\"select \", \"\"};\nb := %s;\nb[1] := \"select '\";\nb[2] := \"' as y\";\nt := SQLExecute(a[1] + \"?nA? as x\" + a[2]);\n"
	for _, v := range []string{`ExecUdf("a")`, `ExecUdf("IIf(.T., a, 1)")`, `LCase(.F., "x", "a")`, `{a}[1]`, `{{a}}[1][1]`, `{a, 1}[1]`} {
		if got := renamed(t, fmt.Sprintf(alias, v), "nQ"); got != "" {
			t.Errorf("%s: renamed", v)
		}
	}
	if got := renamed(t, fmt.Sprintf(alias, `{1, 2}`), "nQ"); !strings.Contains(got, "?nQ?") {
		t.Errorf("another array: not renamed")
	}
}

// The fifty-third pass's rename findings (D21). Each refusal is one the
// SSL runner shows needed: the accepted rename failed or changed a result.
func TestRename_FiftyThirdPass(t *testing.T) {
	// A call runs a script this server cannot name when its target is
	// text the file gives in a way it does not fold; text from outside
	// the file is left, as before.
	unnamed := map[string]bool{
		`t := {}; AAdd(t, "A.B.C"); ExecFunction(t[1]);`:               true,
		`AAdd(aP, "A.B.C"); ExecFunction(aP[Len(aP)]);`:                true,
		`t := {""}; u := t; u[1] := "A.B.C"; ExecFunction(t[1]);`:      true,
		`SetByName("t", "A.B.C"); ExecFunction(t);`:                    true,
		`Me:sT := "A.B.C"; ExecFunction(Me:sT);`:                       true,
		`ExecUdf("o:Get()");`:                                          true,
		`LCase(.T., "ExecInternal(o, 'Get')", "1");`:                   true,
		`SQLExecute("select ?o:Get()? as x");`:                         true,
		`ExecUdf("ExecFunction('A.B." + "C')");`:                       true,
		"ExecUdf(GetRegion(\"R\"));\n:REGION R;\no:Get()\n:ENDREGION;": true,
		`ExecFunction(sP);`:                                            false,
		`ExecFunction(GetName());`:                                     false,
		`s := aP[i]; ExecFunction(s);`:                                 false,
		`s := oRow:Field("NAME"); ExecFunction(s);`:                    false,
		`Eval({|x| x:Get()}, o);`:                                      false,
		`sP := "A.B.C"; ExecFunction(sP);`:                             false,
		`ExecFunction("A." + "B.C");`:                                  false,
		`CreateUdObject(sClass);`:                                      false,
	}
	for body, want := range unnamed {
		if got := len(UnnamedRuns(lexer.NewLexer(":PARAMETERS sP, aP, o, sClass;\n"+body+"\n").Tokenize())) > 0; got != want {
			t.Errorf("%s: unnamed %v, want %v", body, got, want)
		}
	}
	// A class named by more than one string, held, or in a code block or
	// code text is followed as a script is.
	for _, body := range []string{`CreateUdObject(("A.Obj"));`, `CreateUdObject("A." + "Obj");`, `c := "A.Obj"; CreateUdObject(c);`,
		`Eval({|x| CreateUdObject("A.Obj")}, 1);`, `ExecUdf("CreateUdObject('A.Obj')");`} {
		if !slices.ContainsFunc(ExtractLooseTargets(lexer.NewLexer(body+"\n").Tokenize()), func(l LooseTarget) bool { return l.Name == "A.Obj" }) {
			t.Errorf("%s: class not followed", body)
		}
	}
	// Text that doubles with each join is no name, and folds no further
	// (30 lines once took 2 GB).
	doubling := "t1 := \"a\";\n"
	for i := 1; i <= 20; i++ {
		doubling += fmt.Sprintf("t%d := t%d + t%d;\n", i+1, i, i)
	}
	if l := ExtractLooseTargets(lexer.NewLexer(doubling + "ExecFunction(t21);\n").Tokenize()); slices.ContainsFunc(l, func(l LooseTarget) bool { return len(l.Name) > 256 }) {
		t.Errorf("doubling: a target longer than any name")
	}
	// A variable that folds to more targets than any file names is read
	// as an unknown target, not resolved target by target (100 values by
	// 100 additions took 0.8 s a request).
	many := "t := \"\";\n"
	for i := range 9 {
		many += fmt.Sprintf("t := \"A.L%d.\";\n", i)
	}
	for i := range 9 {
		many += fmt.Sprintf("t += \"G%d\";\n", i)
	}
	if len(UnnamedRuns(lexer.NewLexer(many+"ExecFunction(t);\n").Tokenize())) == 0 {
		t.Errorf("81 targets: followed")
	}
	// A call in a `?...?` span, and an array in brackets, are read by the
	// quote flow.
	for _, src := range []string{
		":PARAMETERS o;\n:DECLARE n|@A, a, t;\nnA := 5;\nt := \"\";\nSQLExecute(\"select ?o:Set()? as y\");\na := SQLExecute(\"select \" + t + \"?nA?\" + t + \" as x\");\n",
		":DECLARE n|@A, a, b;\nnA := 5;\na := {\"\"};\nb := (a);\nb[1] := Chr(39);\n:RETURN SQLExecute(\"select \" + a[1] + \"?nA?\" + a[1] + \" as x\");\n",
		":DECLARE n|@A, a, c;\nnA := 5;\na := {\"\"};\nc := {(a)};\nc[1][1] := Chr(39);\n:RETURN SQLExecute(\"select \" + a[1] + \"?nA?\" + a[1] + \" as x\");\n",
	} {
		if got := renamed(t, src, "nQ"); got != "" {
			t.Errorf("renamed %q", src)
		}
	}
	if got := renamed(t, ":DECLARE n|@A, a, b;\nnA := 5;\na := {\"\"};\nb := ({\"\"});\nb[1] := Chr(39);\n:RETURN SQLExecute(\"select \" + a[1] + \"?nA?\" + a[1] + \" as x\");\n", "nQ"); !strings.Contains(got, "?nQ?") {
		t.Errorf("another array in brackets: not renamed")
	}
	// LimsType's code is read for calls, as ExecUdf's is.
	if !slices.ContainsFunc(ExtractLooseTargets(lexer.NewLexer(`a := LimsType("ExecFunction('A.B.C')");`+"\n").Tokenize()), func(l LooseTarget) bool { return l.Name == "A.B.C" }) {
		t.Errorf("LimsType's code: not read")
	}
	// A new name a marker of pieces may build is refused for that reason,
	// not as a name already used.
	{
		text, line, column := cursorText(t, ":DECLARE |@nCount, q;\nnCount := 2;\nq := \"select ?n\";\nq += \"A? as x\";\n:RETURN nCount;\n")
		procs, vars := parsedSymbols(text)
		if !RenameNameMayBeBuilt(text, line, column, "nA", procs, vars) || RenameNameMayBeBuilt(text, line, column, "zTotal", procs, vars) {
			t.Errorf("built names: nA %v, zTotal %v", RenameNameMayBeBuilt(text, line, column, "nA", procs, vars), RenameNameMayBeBuilt(text, line, column, "zTotal", procs, vars))
		}
	}
	// The reason names the first procedure, each time.
	text, line, column := cursorText(t, ":CLASS Obj;\n:PROCEDURE Constructor;\n|@t := \"'\";\n:ENDPROC;\n:PROCEDURE Set;\nt := \"'\";\n:RETURN 1;\n:ENDPROC;\n")
	procs, vars := parsedSymbols(text)
	for range 20 {
		if why := RenameSplitsABinding(text, line, column, procs, vars); !strings.Contains(why, "'Constructor' uses") {
			t.Fatalf("reason: %q", why)
		}
	}
}
