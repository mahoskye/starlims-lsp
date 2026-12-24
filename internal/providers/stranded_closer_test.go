package providers

import (
	"strings"
	"testing"
	"time"
)

var strandedCloserSamples = []string{
	":DECLARE nA;\n/* one; */\n/* two; */\nnA := Max(1, /* c; */ 2) /* d; */;\n",
	":DECLARE nA;\n/* one; */ foo bar;\n/* two; */\nnA := 1;\n",
	":DECLARE nA;\n/* one; */;\n/* region X; **/\nnA := 1; EXITFOR;\n",
}

// strandedCloserQuickFix applies the fix of the finding on the first
// comment, "" when none is offered.
func strandedCloserQuickFix(t *testing.T, text string) string {
	t.Helper()
	d, all := diagWithCode(t, text, DefaultDiagnosticOptions(), CodeCommentTextAfterTerminator)
	for _, a := range GetCodeActions(text, nil, nil, nil, all, d.Range, CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false) {
		if strings.HasPrefix(a.Title, "Remove the '") {
			if !a.IsPreferred {
				t.Errorf("%q: the fix is not preferred", text)
			}
			return applyProviderEdits(t, text, a.Edits)
		}
	}
	return ""
}

// [spec diag.comment_text_after_terminator] The finding is on the
// comment's `;`, is the only one, and says that the closer has to go.
// [spec feature.code_actions/A19] The fix takes it away and nothing else.
func TestStrandedCloser_MessageAndFix(t *testing.T) {
	const head = ":DECLARE nA, sA;\n"
	for _, c := range []struct{ text, closer, want string }{
		{"/* set it; */\nnA := 1;\n", "*/", "/* set it;\nnA := 1;\n"},
		{"/* set it;*/ nA := 1;\n", "*/", "/* set it; nA := 1;\n"},
		{"/* größe 😀; */\nnA := 1;\n", "*/", "/* größe 😀;\nnA := 1;\n"},
		{"/* set\n * it;\n */\nnA := 1;\n", "*/", "/* set\n * it;\nnA := 1;\n"},
		{"/***\n * it;\n ***/\nnA := 1;\n", "***/", "/***\n * it;\nnA := 1;\n"},
		{"/***\n * it;\n ********/;\nnA := 1;\n", "**…*/", "/***\n * it;\nnA := 1;\n"},
		{"/* set it;\n\n*/\nnA := 1;\n", "*/", "/* set it;\nnA := 1;\n"},
		{"/* set it; */;\nnA := 1;\n", "*/", "/* set it;\nnA := 1;\n"},
		{"/* set it; */\n ;\nnA := 1;\n", "*/", "/* set it;\nnA := 1;\n"},
		{"/* set it; */ */\nnA := 1;\n", "*/ */", "/* set it;\nnA := 1;\n"},
		{"nA := 1 /* set it; */;\n", "*/", "nA := 1 /* set it;;\n"},
		{"nA := Max(1, /* c; */ 2);\n", "*/", "nA := Max(1, /* c; 2);\n"},
		{"/* region X; */\nnA := 1;\n", "*/", "/* region X;\nnA := 1;\n"},
		{"/* last; */", "*/", "/* last;"},
		{"/* set it;\n\t* /\n\tnA := 1;\n", "* /", "/* set it;\n\tnA := 1;\n"},
		{"/* set it; */\r\nnA := 1;\r\n", "*/", "/* set it;\r\nnA := 1;\r\n"},
	} {
		text := head + c.text
		found := GetDiagnostics(text, DefaultDiagnosticOptions())
		if codeList(found) != CodeCommentTextAfterTerminator {
			t.Errorf("%q: want one finding, got %q", c.text, codeList(found))
			continue
		}
		if m := found[0].Message; !strings.Contains(m, "remove the '"+c.closer+"' and keep the ';'") {
			t.Errorf("%q: message %q", c.text, m)
		}
		got := strandedCloserQuickFix(t, text)
		if got != head+c.want {
			t.Errorf("%q: got %q, want %q", c.text, got, head+c.want)
			continue
		}
		if left := codeList(GetDiagnostics(got, DefaultDiagnosticOptions())); left != "" {
			t.Errorf("%q: the fixed text has %s", got, left)
		}
		if all := applyFixAll(t, text); all != got {
			t.Errorf("%q: Fix All gave %q", c.text, all)
		}
	}
}

// [spec diag.comment_text_after_terminator] Of several in a row each is
// reported. [spec feature.code_actions/A19] Fix All mends them in one pass.
func TestStrandedCloser_EveryComment(t *testing.T) {
	text := ":DECLARE nA;\n/* one; */\n/* two; */\n\n/* three; */\nnA := 1; /* four; */\n"
	if n := len(findingsOf(t, text, CodeCommentTextAfterTerminator)); n != 4 {
		t.Errorf("got %d findings, want 4", n)
	}
	if got, want := applyFixAll(t, text), strings.ReplaceAll(text, "; */", ";"); got != want {
		t.Errorf("Fix All gave %q, want %q", got, want)
	}
}

// [spec diag.comment_text_after_terminator] Text stranded with the closer
// keeps the advice to remove the `;`, and stars and slashes that are no
// closer are not taken for one. [spec feature.code_actions/A19]
func TestStrandedCloser_NotAlone(t *testing.T) {
	for _, text := range []string{
		":DECLARE nA;\n/* set it; then reset it */\nnA := 1;\n",
		":DECLARE nA;\n/* set it; *\n/\nnA := 1;\n",
		":DECLARE nA;\n/* set it;\n*****\nnA := 1;\n",
	} {
		found := findingsOf(t, text, CodeCommentTextAfterTerminator)
		if len(found) != 1 || !strings.Contains(found[0].Message, "remove the ';' from the comment text") {
			t.Errorf("%q: got %+v", text, found)
			continue
		}
		if got := strandedCloserQuickFix(t, text); got != "" {
			t.Errorf("%q: offered a fix, %q", text, got)
		}
	}
	for _, text := range []string{"/* set it;\n", ":DECLARE nA;\n/* set it */;\nnA := 2 * 3 / 1;\n", ":DECLARE nA;\nnA := 2 /* c; * 3 / 1;\n", ":DECLARE nA;\nnA := 2 /* c; */* d; 3;\n"} {
		if got := findingsOf(t, text, CodeCommentTextAfterTerminator); len(got) != 0 {
			t.Errorf("%q: got %+v", text, got)
		}
	}
}

// [spec diag.comment_text_after_terminator] The code behind the closer is
// read as it is without it: an error there is reported beside the closer,
// and code that runs once the closer is gone draws nothing.
// [spec feature.code_actions/A19] The fix is offered in each case.
func TestStrandedCloser_CodeBehindIt(t *testing.T) {
	const closer = CodeCommentTextAfterTerminator
	for _, c := range []struct{ text, before, after string }{
		{":DECLARE nA;\n/* one; */\nnA := 1 2;\n", closer + "," + CodeUnexpectedToken, CodeUnexpectedToken},
		{":DECLARE nA;\n/* one; */\nnA 1;\n", closer + "," + CodeUnexpectedToken, closer},
		{":DECLARE nA, oX;\nnA := oX:First() /* one; */\n\t:Second() /* two; */\n\t:Third();\n", closer + "," + closer, ""},
		{":PROCEDURE X; /* a; */\n:PARAMETERS p; /* b; */\n:DEFAULT p, 1;\n:RETURN p;\n:ENDPROC;\n", closer + "," + closer, ""},
		{":DECLARE nA, bB;\nbB := nA /* c; */== 1;\n", closer, ""},
		{":DECLARE aA, nA;\nnA := aA /* c; */[1 /* d; */];\n", closer + "," + closer, ""},
	} {
		if got := codeList(GetDiagnostics(c.text, DefaultDiagnosticOptions())); got != c.before {
			t.Errorf("%q: got %s, want %s", c.text, got, c.before)
		}
		if strandedCloserQuickFix(t, c.text) == "" {
			t.Errorf("%q: no fix", c.text)
		}
		fixed := applyFixAll(t, c.text)
		if strings.Contains(fixed, "*/") {
			t.Errorf("%q: Fix All gave %q", c.text, fixed)
		}
		if got := codeList(GetDiagnostics(fixed, DefaultDiagnosticOptions())); got != c.after {
			t.Errorf("%q: got %s, want %s", fixed, got, c.after)
		}
	}
}

// [spec diag.comment_text_after_terminator] In a code block too, where no
// fix is offered (feature.code_actions A15).
func TestStrandedCloser_InCodeBlock(t *testing.T) {
	text := ":DECLARE fnA;\nfnA := {|x| x /* größe; */ + {|y| y /* d; */ }};\n"
	found := GetDiagnostics(text, DefaultDiagnosticOptions())
	if codeList(found) != CodeCommentTextAfterTerminator+","+CodeCommentTextAfterTerminator {
		t.Fatalf("got %+v", found)
	}
	if got, want := found[0].Range.Start, (Position{Line: 1, Character: len("fnA := {|x| x /* grose")}); got != want {
		t.Errorf("the finding is at %+v, want %+v", got, want)
	}
	if got := strandedCloserQuickFix(t, text); got != "" {
		t.Errorf("offered %q", got)
	}
}

// A file can hold hundreds of these: Fix All and the fixes of the whole
// file are still quick, for no fix is checked by a run of every rule.
func TestStrandedCloser_ManyInOneFile(t *testing.T) {
	text := ":DECLARE nA;\n" + strings.Repeat("/* set it; */\nnA := 1;\n", 1500) + "LOOP;\n"
	all := GetDiagnostics(text, DefaultDiagnosticOptions())
	start := time.Now()
	GetCodeActions(text, nil, nil, nil, all, Range{End: Position{Line: 5000}}, CodeActionContext{}, false)
	if took := time.Since(start); took > 8*time.Second {
		t.Errorf("took %v", took)
	}
}

// [spec feature.formatting/A23] A comment and its stranded closer stay as
// they are written, and the code after them is laid out as after a comment.
func TestStrandedCloser_Formatting(t *testing.T) {
	for _, c := range []struct{ text, want string }{
		{"/* one; */\n/* two; */\nnA:=1;\n", "/* one; */\n/* two; */\nnA := 1;\n"},
		{"nA := Max(1, /* c; */ 2);\n", "nA := Max(1, 2);  /* c; */\n"},
		{"/* one; */;\nnA:=1;\n", "/* one; */;\nnA := 1;\n"},
		{"nA:=1 /* one; */;\n", "nA := 1;  /* one; */\n"},
		{"nA := oA:First() /* one; */\n\t:Second() /* two; */\n\t:Third();\n", "nA := oA:First()  /* one; */\n\t:Second()  /* two; */\n\t:Third();\n"},
		{"fnA:={|x| x /* c; */ };\n", "fnA := {|x| x /* c; */ };\n"},
		{":IF nA /* c; */== 1;\n:ENDIF;\n", ":IF nA == 1;  /* c; */\n:ENDIF;\n"},
		{"/*\n * set it;\n **/\nnA:=1;\n", "/*\n * set it;\n **/\nnA := 1;\n"},
	} {
		got := FormatDocument(c.text, DefaultFormattingOptions())
		if len(got) != 1 || got[0].NewText != c.want {
			t.Errorf("%q: got %+v, want %q", c.text, got, c.want)
			continue
		}
		if again := FormatDocument(c.want, DefaultFormattingOptions()); len(again) > 0 && again[0].NewText != c.want {
			t.Errorf("%q: formatted again gives %q", c.want, again[0].NewText)
		}
	}
}
