package providers

import (
	"strings"
	"testing"
)

// A `/*@private;` or `/*@protected;` annotation and the `:PROCEDURE` line
// directly below it open the procedure together: an `@ssl-disable-next-line`
// comment directly above the annotation covers both lines, so a problem on
// the `:PROCEDURE` line can be suppressed without a comment between the two.
// [spec feature.code_actions/A16]
func TestSuppressionComments_AboveVisibilityAnnotation(t *testing.T) {
	const body = ":procedure Hidden;\n:PARAMETERS a;\n:RETURN a;\n:endproc;\n"
	lines := func(src string) []int {
		var got []int
		for _, d := range GetDiagnostics(src, allDiagnosticOptions()) {
			if d.Code == CodeKeywordUppercase {
				got = append(got, d.Range.Start.Line)
			}
		}
		return got
	}
	same := func(a, b []int) bool {
		if len(a) != len(b) {
			return false
		}
		for i := range a {
			if a[i] != b[i] {
				return false
			}
		}
		return true
	}

	// Baseline: both lower-case keywords are reported.
	if got := lines("/*@private;\n" + body); !same(got, []int{1, 4}) {
		t.Fatalf("baseline: got lines %v, want [1 4]", got)
	}

	covered := []struct{ name, src string }{
		{"private", "/* @ssl-disable-next-line keyword_uppercase;\n/*@private;\n" + body},
		{"protected", "/* @ssl-disable-next-line keyword_uppercase;\n/*@protected;\n" + body},
		{"a list and a reason", "/* @ssl-disable-next-line max_params_warning, Keyword_Uppercase -- kept as written;\n/*@private;\n" + body},
		{"the wildcard", "/* @ssl-disable-next-line *;\n/*@private;\n" + body},
		{"CR LF", "/* @ssl-disable-next-line keyword_uppercase;\r\n/*@private;\r\n" + strings.ReplaceAll(body, "\n", "\r\n")},
		{"indented", "\t/* @ssl-disable-next-line keyword_uppercase;\n\t/*@private;\n\t" + body},
		{"a comment over two lines", "/* @ssl-disable-next-line keyword_uppercase --\nkept as written;\n/*@private;\n" + body},
		{"in a class file", ":CLASS Box;\n/* @ssl-disable-next-line keyword_uppercase;\n/*@private;\n" + body},
		{"a character outside the BMP in the reason", "/* @ssl-disable-next-line keyword_uppercase -- \U0001F9EA;\n/*@private;\n" + body},
	}
	for _, tc := range covered {
		got := lines(tc.src)
		last := strings.Count(tc.src, "\n") - 1
		if !same(got, []int{last}) {
			t.Errorf("%s: got lines %v, want only the `:endproc` line %d", tc.name, got, last)
		}
	}

	// Only the line directly below the comment is covered when what
	// stands there is not an annotation directly above a `:PROCEDURE`.
	notCovered := []struct {
		name, src string
		want      []int
	}{
		{"an ordinary comment below", "/* @ssl-disable-next-line keyword_uppercase;\n/* Returns its argument;\n" + body, []int{2, 5}},
		{"a near miss of the annotation", "/* @ssl-disable-next-line keyword_uppercase;\n/*@Private;\n" + body, []int{2, 5}},
		{"a blank line under the annotation", "/* @ssl-disable-next-line keyword_uppercase;\n/*@private;\n\n" + body, []int{3, 6}},
		{"a comment under the annotation", "/* @ssl-disable-next-line keyword_uppercase;\n/*@private;\n/* note;\n" + body, []int{3, 6}},
		{"a blank line above the annotation", "/* @ssl-disable-next-line keyword_uppercase;\n\n/*@private;\n" + body, []int{3, 6}},
		{"another rule named", "/* @ssl-disable-next-line max_params_warning;\n/*@private;\n" + body, []int{2, 5}},
		{"an annotation with no procedure below", "/* @ssl-disable-next-line keyword_uppercase;\n/*@private;\n:declare nA;\n", []int{2}},
	}
	for _, tc := range notCovered {
		if got := lines(tc.src); !same(got, tc.want) {
			t.Errorf("%s: got lines %v, want %v", tc.name, got, tc.want)
		}
	}

	// The line below the `:PROCEDURE` line is not covered.
	below := "/* @ssl-disable-next-line keyword_uppercase;\n/*@private;\n:PROCEDURE Hidden;\n:parameters a;\n:RETURN a;\n:ENDPROC;\n"
	if got := lines(below); !same(got, []int{3}) {
		t.Errorf("the line below the procedure line: got lines %v, want [3]", got)
	}

	// The annotation line itself is the line below the comment, as ever.
	class := ":CLASS Box;\n/* @ssl-disable-next-line visibility_annotation;\n/*@private;\n:PROCEDURE Hidden;\n:ENDPROC;\n"
	if got := diagsWithCode(GetDiagnostics(class, allDiagnosticOptions()), CodeVisibilityAnnotation); len(got) != 0 {
		t.Errorf("a problem on the annotation line: %+v", got)
	}
}
