package providers

import (
	"starlims-lsp/internal/lexer"
	"strings"
	"testing"
)

// A mistake inside a code block is the mistake it is in a statement: the
// same rule reports it, with the same message and severity, at its place
// in the block. The lexer keeps a block as one token, and the rules read
// tokens, so a block used to hide whatever was written in it.
// [spec feature.diagnostics_pipeline/A39]
func TestCodeBlockBody_RulesReportWhatTheyReportInAStatement(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true

	const pre = ":PROCEDURE Demo;\n:PARAMETERS n, bFlag, oRow, aRows, sText, bA, bB, bC;\n:DECLARE x;\n"
	const post = "\n:RETURN x;\n:ENDPROC;\n\n:PROCEDURE Helper;\n:PARAMETERS a, b;\n:RETURN a + b;\n:ENDPROC;\n"
	const open = "{|q| "

	cases := []struct{ expr, code string }{
		{"n > 1 and n < 5", CodeBareLogicalOperator},
		{"not bFlag", CodeBareLogicalOperator},
		{"oRow.Name", CodeDotPropertyAccess},
		{"Helper(n, 1)", CodeDirectProcedureCall},
		{"n > 1 && n < 5", CodeInvalidOperatorSequence},
		{"n === 1", CodeInvalidOperatorSequence},
		{"aRows[0]", CodeZeroBasedArrayIndex},
		{"aRows[1.5]", CodeArrayIndexWholeNumber},
		{"Email()", CodeClassInstantiationCurly},
		{"CreateUdObject(\"Email\")", CodeCreateUdObjectBuiltinMisuse},
		{"n * 1e5", CodeScientificNotation},
		{"ExecFunction(Lab.Helper, {n})", CodeExecFunctionMissingQuotes},
		{"LimsTypeEx(n) == \"N\"", CodeInvalidLimsTypeExComparison},
		{"LSearch(\"select a from t where b = ?sText?\")", CodeNamedSqlParamUnsupported},
		{"DoProc(\"Helper\", aRows)", CodeDoProcArgsNotArrayLiteral},
		{"SQLExecute(\"select * from t where a = '\" + sText + \"'\")", CodeSqlInjection},
		{"RunSQL(\"select a from t\")", CodeRunSQLNonDML},
		{"!n == 1", CodeParenthesizeNegatedComparison},
		{"bA .AND. bB .OR. bC", CodeParenthesizeMixedLogical},
		{"NIL + 1", CodeNilInOperations},
		{"\"a\" + 1", CodeMixedTypeOperator},
		{"sText = \"\"", CodeEqualsEmptyString},
		{"n <> 1", CodeNotPreferredOperator},
		{"NIL:ToString()", CodeNilMethodCall},
		{"Upper(sText, 1, 2)", CodeBuiltinExcessArguments},
		{"IIf(Empty(aRows), 0, aRows[1])", CodeIIfGuardIneffective},
		{"\"a\" - \"b\"", CodePreferExplicitTrimConcat},
		// Found silent in a block by the independent checker of the mend.
		{"\"x\" .AND. bFlag", CodeNonLogicalCondition},
		{"Me:Total", CodeMeOutsideClass},
		{"Base", CodeBaseStandalone},
		{"{|| 42}", CodeCodeBlockStructure},
		{"sText = \"a\"", CodeEqualsVsStrictEquals},
		{"NIL == \"\"", CodeNilNotEmptyString},
		{"ExecFunction(\"Lab.Helper\", {})", CodeEmptyOptionalParamArray},
		{"SQLExecute(\"select a from t where b = N'x'\")", CodeUnicodeLiteralPrefix},
		{"SQLExecute(\"select * from t\")", "sql_select_star"},
		{"SQLExecute(\"select a from t where b = '\" + sText + \"'\")", "sql_literal_splice"},
		{"n + `q`", CodeUnknownToken},
		{"(n + 2]", CodeMismatchedDelimiter},
		{"n + 2)", CodeUnmatchedDelimiter},
		{"Len((sText)", CodeUnclosedDelimiter},
	}
	for _, c := range cases {
		inStatement := diagsWithCode(GetDiagnostics(pre+"x := "+c.expr+";"+post, opts), c.code)
		if len(inStatement) == 0 {
			t.Errorf("%s: `%s` is not reported in a statement, so the case proves nothing", c.code, c.expr)
			continue
		}
		inBlock := diagsWithCode(GetDiagnostics(pre+"x := "+open+c.expr+"};"+post, opts), c.code)
		if len(inBlock) != len(inStatement) {
			t.Errorf("%s: `%s` in a block: want %d finding(s), got %+v", c.code, c.expr, len(inStatement), inBlock)
			continue
		}
		for i, want := range inStatement {
			got := inBlock[i]
			want.Range.Start.Character += len(open)
			want.Range.End.Character += len(open)
			if got.Range != want.Range || got.Message != want.Message || got.Severity != want.Severity {
				t.Errorf("%s: `%s` in a block:\n got %+v\nwant %+v", c.code, c.expr, got, want)
			}
		}
	}

	// A block inside a block, and a block over several lines: each mistake
	// once, where it stands.
	nested := pre + "x := AEval(aRows, {|aRow| AEval(aRow, {|oCell|\n\toCell.Name + (bFlag and bA)})});" + post
	diags := GetDiagnostics(nested, opts)
	if got := diagsWithCode(diags, CodeDotPropertyAccess); len(got) != 1 || got[0].Range.Start.Line != 4 || got[0].Range.Start.Character != 6 {
		t.Errorf("nested block: want one dot_property_access at line 4 column 6, got %+v", got)
	}
	if got := diagsWithCode(diags, CodeBareLogicalOperator); len(got) != 1 || got[0].Range.Start.Line != 4 || got[0].Range.Start.Character != 21 {
		t.Errorf("nested block: want one bare_logical_operator at line 4 column 21, got %+v", got)
	}

	// A body that is not one expression is a syntax error, as the same
	// text is in a statement, and the message names the `}` that ends the
	// body where a statement's names the `;`. [spec diag.unexpected_token]
	grammar := []struct {
		body, want string
		column     int
	}{
		{"n n", "Unexpected identifier 'n' - expected an operator or '}'", 13},
		{"n + 1, n + 2", "Unexpected ',' - expected an operator or '}'", 16},
		{"n +", "Unexpected '}' - expected an expression", 14},
		{"", "Unexpected '}' - expected an expression", 11},
		{"Upper(sText 1)", "Unexpected number '1' - expected ',' or ')'", 23},
		{"AEval(aRows, {|z| z z})", "Unexpected identifier 'z' - expected an operator or '}'", 31},
	}
	for _, c := range grammar {
		all := GetDiagnostics(pre+"x := "+open+c.body+"};"+post, opts)
		got := diagsWithCode(all, CodeUnexpectedToken)
		if len(got) != 1 || len(all) != 1 || got[0].Message != c.want || got[0].Range.Start.Line != 3 || got[0].Range.Start.Character != c.column-1 {
			t.Errorf("{|q| %s}: want only %q at column %d, got %+v", c.body, c.want, c.column, all)
		}
	}
	// A mistake another rule names is that rule's alone.
	for body, code := range map[string]string{
		"n and bFlag": CodeBareLogicalOperator, "n === 1": CodeInvalidOperatorSequence,
		"Len((sText)": CodeUnclosedDelimiter, "n + 2)": CodeUnmatchedDelimiter, "sText + 'abc": CodeUnterminatedString,
	} {
		if all := GetDiagnostics(pre+"x := "+open+body+"};"+post, opts); len(all) != 1 || all[0].Code != code {
			t.Errorf("{|q| %s}: want one %s, got %+v", body, code, all)
		}
	}

	// Correct code in a block gets nothing, and neither does a parameter
	// list: a name there is a name, whatever it spells. An assignment or
	// an increment inside the body's expression is not advised against:
	// a block has no statement of its own to move it to.
	for _, body := range []string{
		"{|oCell| oCell:Name}",
		"{|nValue| nValue > 1 .AND. nValue < 5}",
		"{|nValue| DoProc(\"Helper\", {nValue, 1})}",
		"{|a, b| a + b}",
		"{|nValue| nTotal := nValue + 1}",
		"{|and, or| and + or}",
		"{|nValue| IIf(nValue > nTotal, nTotal := nValue, NIL)}",
		"{|nValue| nTotal++ > nValue}",
		"{|sName| Upper(sName) == \"A.B\"}",
	} {
		if got := GetDiagnostics(pre+":DECLARE nTotal;\nx := "+body+";"+post, opts); len(got) != 0 {
			t.Errorf("%s: want no diagnostics, got %+v", body, got)
		}
	}

	// A suppression comment covers a finding inside the block on its line.
	suppressed := pre + "/* @ssl-disable-next-line dot_property_access;\nx := {|q| oRow.Name};" + post
	if got := diagsWithCode(GetDiagnostics(suppressed, opts), CodeDotPropertyAccess); len(got) != 0 {
		t.Errorf("suppressed: got %+v", got)
	}

	// A fix never edits the text of a block (feature.code_actions A8): a
	// finding there is offered a suppression and no automatic fix. On a
	// line inside a block that began on an earlier line the suppression
	// is the one for the whole file, because a comment above that line
	// would stand inside the block (feature.code_actions A15).
	// [spec feature.code_actions/A15]
	offered := func(src string) []string {
		var titles []string
		everything := Range{End: Position{Line: strings.Count(src, "\n") + 1}}
		for _, a := range GetCodeActions(src, nil, nil, nil, GetDiagnostics(src, opts), everything, CodeActionContext{}, false) {
			if a.IsPreferred || a.Kind == CodeActionKindSourceFixAll || !strings.HasPrefix(a.Title, "Suppress '") {
				t.Errorf("a fix is offered for the text of a block: %q %+v", a.Title, a.Edits)
			}
			for _, e := range a.Edits {
				if strings.HasPrefix(a.Title, "Suppress 'dot_property_access'") {
					titles = append(titles, a.Title+" at line "+string(rune('0'+e.Range.Start.Line)))
				}
			}
		}
		return titles
	}
	if got := offered(nested); len(got) != 1 || got[0] != "Suppress 'dot_property_access' in this file at line 0" {
		t.Errorf("inside a block over several lines: want the whole-file suppression, got %v", got)
	}
	// Every rule that has a fix in a statement offers none in a block,
	// also where the fix would take a comment with it.
	for _, c := range cases {
		offered(pre + "x := " + open + c.expr + "};" + post)
	}
	for _, body := range []string{"Empty(q,,)", "Empty(q, /* keep this note; ,)", "Empty(q, , 1)", "AEval(aRows, {|z| Empty(z,,)})", ".not. bFlag", "nil", "upper(sText)"} {
		offered(pre + "x := " + open + body + "};" + post)
		offered(pre + "x := {|q|\n\t" + body + "\n};" + post)
	}
	oneLine := pre + "x := {|q| oRow.Name};" + post
	if got := offered(oneLine); len(got) != 1 || got[0] != "Suppress 'dot_property_access' on this line at line 3" {
		t.Errorf("a block on one line: want the line suppression above it, got %v", got)
	}
}

// A code block whose braces never balance holds the rest of the file: the
// lexer reads it to the end, and no rule saw anything after its `{`. It is
// an opener that never closes, reported where it stands.
// [spec diag.unclosed_delimiter]
func TestCodeBlock_NeverClosedIsReported(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	for name, src := range map[string]string{
		"no closing brace":         ":DECLARE fn, x;\nfn := {|q| q + 1;\nx := 2;\n",
		"a wrong closer inside":    ":DECLARE fn, x;\nfn := {|q| Len({1, 2, 3)};\nx := 2;\n",
		"at the end of the file":   ":DECLARE fn;\nfn := {|q| q",
		"an inner block left open": ":DECLARE fn, x;\nfn := {|q| AEval(q, {|z| z + 1)};\nx := 2;\n",
		// One cause, one finding: what was open before the block has its
		// closer inside it, and a parameter list is not judged before it
		// is written.
		"in a procedure":            ":PROCEDURE Demo;\nfn := {|q| q + 1;\n:RETURN fn;\n:ENDPROC;\n",
		"in a call and a condition": ":IF Empty(x);\nfn := {|q| q + 1);\n:ENDIF;\n",
		"while the list is typed":   ":DECLARE fn;\nfn := {| ",
		"with nothing in it yet":    ":DECLARE fn;\nfn := {|",
	} {
		got := GetDiagnostics(src, opts)
		if len(got) != 1 || got[0].Code != CodeUnclosedDelimiter || got[0].Severity != SeverityError ||
			got[0].Range != (Range{Start: Position{Line: 1, Character: 6}, End: Position{Line: 1, Character: 7}}) {
			t.Errorf("%s: want one unclosed_delimiter on the block's `{` at 1:6, got %+v", name, got)
		}
	}
	// The `(` of the call the block is an argument of has its `)` inside
	// the block: it is not a second finding.
	inCall := GetDiagnostics(":DECLARE x, a;\nx := AEval(a, {|q| q + 1);\n", opts)
	if len(inCall) != 1 || inCall[0].Code != CodeUnclosedDelimiter || inCall[0].Range.Start != (Position{Line: 1, Character: 14}) {
		t.Errorf("a block left open in a call: want one unclosed_delimiter on its `{` at 1:14, got %+v", inCall)
	}
	// A block that closes is not one, whatever braces its strings hold.
	for _, src := range []string{
		":DECLARE fn;\nfn := {|q| q + \"{\"};\n",
		":DECLARE fn;\nfn := {|q| AEval(q, {|z| {z, 1}})};\n",
	} {
		if got := GetDiagnostics(src, opts); len(got) != 0 {
			t.Errorf("%q: want no diagnostic, got %+v", src, got)
		}
	}
}

// A comment in a code block is a comment: a brace in it neither opens nor
// closes anything. The SSL runner evaluates all three blocks below. The
// lexer counted the braces, so `{` in a comment read the rest of the file
// into the block and `}` in one ended the block early.
// [spec diag.unclosed_delimiter]
func TestCodeBlock_BraceInACommentIsText(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	for _, body := range []string{
		"/* a note; q + 1",
		"/* an opening { brace; q + 1",
		"/* a closing } brace; q + 1",
		"/* both } and {; q + 1",
		"AEval(q, {|z| /* inner } note; z + 1})",
		"q + /* first }; /* second {; 1",
	} {
		src := ":DECLARE fn, x;\nfn := {|q| " + body + "};\nx := Eval(fn, 3);\n"
		if got := GetDiagnostics(src, opts); len(got) != 0 {
			t.Errorf("{|q| %s}: want no diagnostic, got %+v", body, got)
		}
		blocks := 0
		for _, tok := range lexer.NewLexer(src).Tokenize() {
			if tok.Type == lexer.TokenCodeBlock && tok.Text == "{|q| "+body+"}" && !tok.Unterminated {
				blocks++
			}
		}
		if blocks != 1 {
			t.Errorf("{|q| %s}: the block should be one token ending at its own `}`", body)
		}
	}
	// A mistake after such a comment is still found, where it stands.
	got := GetDiagnostics(":DECLARE fn;\nfn := {|q| /* a } brace; q.Name};\n", opts)
	if len(got) != 1 || got[0].Code != CodeDotPropertyAccess || got[0].Range.Start != (Position{Line: 1, Character: 26}) {
		t.Errorf("a mistake after a comment with a brace: want dot_property_access at 1:26, got %+v", got)
	}
	// A comment with no `;` is not one: the block still ends at its `}`.
	open := GetDiagnostics(":DECLARE fn;\nfn := {|q| q + 1 /* no end }", opts)
	for _, d := range open {
		if d.Code == CodeUnclosedDelimiter {
			t.Errorf("a comment with no end in a block: the block closes at its `}`, got %+v", open)
		}
	}
}

// [spec diag.bare_logical_operator] Each bare word is reported at once:
// the AND before a NOT is no operand, and `o.N` is one. Reported one pass
// at a time, Fix All left `.AND. NOT bC` and `o:N AND bA`, which the SSL
// runner refuses.
func TestBareLogicalOperator_EveryMistakeAtOnce(t *testing.T) {
	for src, want := range map[string]int{
		":DECLARE bA, bB, bC;\n:IF bB AND NOT bC;\n:ENDIF;\n":       2,
		":DECLARE bA, bB, bC;\n:IF bA AND bB OR NOT bC;\n:ENDIF;\n": 3,
		":DECLARE o, bA;\n:IF \"x\" == o.N AND bA;\n:ENDIF;\n":      1,
	} {
		n := 0
		for _, d := range GetDiagnostics(src, DefaultDiagnosticOptions()) {
			if d.Code == CodeBareLogicalOperator {
				n++
			}
		}
		if n != want {
			t.Errorf("%q: %d bare_logical_operator findings, want %d", src, n, want)
		}
	}
}
