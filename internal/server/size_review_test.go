package server

import (
	"strings"
	"testing"
)

// [spec diag.script_size_review] An open script of unit tests is known by
// the name in its URI, and its count of procedures is not reported
// (issue #425).
func TestScriptSizeReview_UnitTestsByURI(t *testing.T) {
	content := strings.Repeat(":PROCEDURE Step;\n\t:RETURN 1;\n:ENDPROC;\n\n", 13)
	for uri, want := range map[string]int{
		"file:///wells/Server%20Scripts/Wells/LevelsTests.ssl": 0,
		"file:///wells/LevelsTests/Levels.ssl":                 1,
		"file:///wells/Levels.ssl":                             1,
	} {
		s := newTestServerWithDocument("")
		s.settings.Diagnostics.IncludeInfoDiagnostics = true
		openDocument(s, uri, content)
		_, _, diags, _, ok := s.computeDiagnostics(uri)
		if !ok {
			t.Fatalf("%s: no diagnostics", uri)
		}
		got := 0
		for _, d := range diags {
			if d.Code == "script_size_review" {
				got++
			}
		}
		if got != want {
			t.Errorf("%s: %d findings, want %d", uri, got, want)
		}
	}
}
