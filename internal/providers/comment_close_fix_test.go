package providers

import "testing"

// closeCommentFix applies the fix that ends the comment, "" when none is
// offered.
func closeCommentFix(t *testing.T, text string) string {
	t.Helper()
	opts := DefaultDiagnosticOptions()
	d, all := diagWithCode(t, text, opts, CodeCommentSwallowsCode)
	for _, a := range GetCodeActions(text, nil, nil, nil, all, d.Range, CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false) {
		if a.Title == "End the comment at its '*/' with ';'" {
			if a.IsPreferred {
				t.Errorf("%q: the fix is preferred", text)
			}
			return applyProviderEdits(t, text, a.Edits)
		}
	}
	return ""
}

// [spec feature.code_actions/A18] The `;` goes right after the `*/`, on
// whichever line that is, and Fix All leaves the comment.
func TestCommentSwallowsCode_TheFixEndsTheComment(t *testing.T) {
	const head = ":DECLARE nA;\n"
	for _, c := range []struct{ text, want string }{
		{"/* set it */\nnA := 1;\n", "/* set it */;\nnA := 1;\n"},
		{"/* set\n * it\n */\nnA := 1;\n", "/* set\n * it\n */;\nnA := 1;\n"},
		{"/* größe 😀 */\nnA := 1;\n", "/* größe 😀 */;\nnA := 1;\n"},
		{"\t/* set it */ nA := 1;\n", "\t/* set it */; nA := 1;\n"},
	} {
		got := closeCommentFix(t, head+c.text)
		if got != head+c.want {
			t.Errorf("%q: got %q, want %q", c.text, got, head+c.want)
			continue
		}
		if left := findingsOf(t, got, CodeCommentSwallowsCode); len(left) != 0 {
			t.Errorf("%q: still reported: %+v", got, left)
		}
		if fixed := applyFixAll(t, head+c.text); fixed != head+c.text {
			t.Errorf("%q: Fix All changed it to %q", c.text, fixed)
		}
	}
}

// [spec feature.code_actions/A18] Code that would not compile is not set
// free.
func TestCommentSwallowsCode_NoFixThatAddsAnError(t *testing.T) {
	if got := closeCommentFix(t, ":DECLARE nA;\n/* old */\n:NEXT;\nnA := 1;\n"); got != "" {
		t.Errorf("got %q, want no fix", got)
	}
}
