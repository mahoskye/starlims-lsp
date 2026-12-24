package providers

import (
	"strings"
	"testing"
)

func strictFindings(text string) []Diagnostic {
	opts := DefaultDiagnosticOptions()
	opts.CheckUndeclaredVars = true
	return GetDiagnostics(text, opts)
}

func codeList(diagnostics []Diagnostic) string {
	var codes []string
	for _, d := range diagnostics {
		codes = append(codes, d.Code)
	}
	return strings.Join(codes, ",")
}

// [spec diag.bare_keyword_statement] One finding for the word, the
// undeclared-variable check on or off, and the preferred fix clears it.
// [spec feature.code_actions/A17]
func TestBareKeywordStatement_EachWordAndItsFix(t *testing.T) {
	loop := ":DECLARE i, nA;\n:FOR i := 1 :TO 3;\n\tnA := i;\n\t%s;\n:NEXT;\n"
	while := ":DECLARE nA;\nnA := 1;\n:WHILE nA < 3;\n\tnA += 1;\n\t%s;\n:ENDWHILE;\n"
	branch := ":DECLARE nA;\nnA := 1;\n:BEGINCASE;\n:CASE nA == 1;\n\tnA := 2;\n\t%s;\n:OTHERWISE;\n\t:EXITCASE;\n:ENDCASE;\n"
	for _, c := range []struct{ text, word, fixed string }{
		{loop, "EXITFOR", ":EXITFOR"}, {loop, "exitfor", ":EXITFOR"}, {loop, "Loop", ":LOOP"},
		{while, "EXITWHILE", ":EXITWHILE"}, {branch, "EXITCASE", ":EXITCASE"}, {branch, "RETURN", ":RETURN"},
		{":DECLARE nA;\nnA := 1;\n%s;\n", "RETURN", ":RETURN"},
	} {
		text, want := strings.Replace(c.text, "%s", c.word, 1), strings.Replace(c.text, "%s", c.fixed, 1)
		found := strictFindings(text)
		if codeList(found) != CodeBareKeywordStatement || found[0].Severity != SeverityError {
			t.Errorf("%s: want one error and nothing else, got %q", c.word, codeList(found))
			continue
		}
		if got := applyFixAll(t, text); got != want {
			t.Errorf("%s: Fix All gave %q, want %q", c.word, got, want)
		}
	}
}

// applyFixAll applies source.fixAll to text, or gives text back when there
// is none.
func applyFixAll(t *testing.T, text string) string {
	t.Helper()
	diagnostics := GetDiagnostics(text, DefaultDiagnosticOptions())
	for _, a := range GetCodeActions(text, nil, nil, nil, diagnostics, Range{}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false) {
		return applyProviderEdits(t, text, a.Edits)
	}
	return text
}

// [spec diag.bare_keyword_statement] A word that is a variable, or text,
// or part of a longer statement, is not one.
func TestBareKeywordStatement_Silent(t *testing.T) {
	for _, text := range []string{
		":DECLARE Loop;\nLoop;\n", "Loop := 1;\nLoop;\n", ":PARAMETERS exitfor;\nEXITFOR;\n",
		":DECLARE Loop;\n:BEGININLINECODE C;\nLoop;\n:ENDINLINECODE;\n",
		":BEGININLINECODE C;\n:DECLARE Loop;\nLoop;\n:ENDINLINECODE;\n",
		":BEGININLINECODE C;\nLoop := 1;\nLoop;\n:ENDINLINECODE;\n",
		":REGION Js;\nfunction f() { g(); return; }\nreturn;\n:ENDREGION;\n", "/* return;\n", ":DECLARE s;\ns := \"x; return;\";\n",
		"RETURN nA;\n", "o:Loop;\n", ":IF .T.;\nENDIF;\n", "LoopAgain;\n",
	} {
		if got := findingsOf(t, text, CodeBareKeywordStatement); len(got) != 0 {
			t.Errorf("%q: want nothing, got %+v", text, got)
		}
	}
}

// [spec diag.bare_keyword_statement] An inline-code body is SSL that must
// compile (D23), so the word is reported in it, once, on its own line and
// on the block's. [spec feature.code_actions/A15] No fix edits a body.
func TestBareKeywordStatement_InlineBody(t *testing.T) {
	for _, text := range []string{
		":BEGININLINECODE C;\n:DECLARE i;\n:FOR i := 1 :TO 3;\n\tEXITFOR;\n:NEXT;\n:RETURN i;\n:ENDINLINECODE;\n",
		":BEGININLINECODE C;return;:ENDINLINECODE;\n",
		":BEGININLINECODE A;\n:DECLARE Loop;\nLoop;\n:ENDINLINECODE;\n:BEGININLINECODE B;\nLoop;\n:ENDINLINECODE;\n",
		":PROCEDURE P;\n\t:BEGININLINECODE \"C\";\n\t:DECLARE n;\n\tn := 1;\n\tReturn;\n\t:ENDINLINECODE;\n:ENDPROC;\n",
	} {
		if got := codeList(strictFindings(text)); got != CodeBareKeywordStatement {
			t.Errorf("%q: want one %s and nothing else, got %q", text, CodeBareKeywordStatement, got)
			continue
		}
		d, all := diagWithCode(t, text, DefaultDiagnosticOptions(), CodeBareKeywordStatement)
		for _, a := range GetCodeActions(text, nil, nil, nil, all, d.Range, CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false) {
			if !strings.HasPrefix(a.Title, "Suppress") {
				t.Errorf("%q: got the fix %q in a body", text, a.Title)
			}
		}
		if got := applyFixAll(t, text); got != text {
			t.Errorf("%q: Fix All gave %q", text, got)
		}
	}
}

// [spec feature.code_actions/A17] No fix writes a keyword that does not
// compile where it stands.
func TestBareKeywordStatement_NoFixThatAddsAnError(t *testing.T) {
	text := ":DECLARE nA;\nnA := 1;\nEXITFOR;\n"
	d, all := diagWithCode(t, text, DefaultDiagnosticOptions(), CodeBareKeywordStatement)
	for _, a := range GetCodeActions(text, nil, nil, nil, all, d.Range, CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false) {
		if !strings.HasPrefix(a.Title, "Suppress") {
			t.Errorf("outside a loop: got the fix %q", a.Title)
		}
	}
	if got := applyFixAll(t, text); got != text {
		t.Errorf("Fix All gave %q", got)
	}
}
