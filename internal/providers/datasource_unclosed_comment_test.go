package providers

import (
	"fmt"
	"slices"
	"strings"
	"testing"
)

const readingsSQL = "SELECT R.WELL, R.DEPTH\nFROM READINGS R\nWHERE R.DEPTH > 10 and R.WELL IS NOT NULL\n"

func dataSourceFindings(text string, rules map[string]string) []Diagnostic {
	opts := allDiagnosticOptions()
	opts.IsDataSourceFile = true
	opts.RuleOverrides = rules
	return GetDiagnostics(text, opts)
}

func TestDataSourceUnclosedComment_IsTheOneFinding(t *testing.T) {
	// [spec diag.datasource_sql_unclosed_comment]
	// [spec feature.diagnostics_pipeline/A31]
	for name, tc := range map[string]struct {
		text       string
		start, end Position
	}{
		"one line":          {"/* Readings;\n" + readingsSQL, Position{0, 0}, Position{0, 12}},
		"several lines":     {"/*\n * Readings\n;\n" + readingsSQL, Position{0, 0}, Position{2, 1}},
		"after blanks":      {"\n  /* Rød 😀;\n\n" + readingsSQL, Position{1, 2}, Position{1, 11}},
		"a -- line below":   {"/* Readings;\n-- by well\n" + readingsSQL, Position{0, 0}, Position{0, 12}},
		"closed one above":  {"/* Wells */\n-- by well\n/* Readings;\n" + readingsSQL, Position{2, 0}, Position{2, 12}},
		"on the SQL's line": {"/* Readings; " + readingsSQL, Position{0, 0}, Position{0, 12}},
		"with":              {"/* Readings;\nwith W as (SELECT 1 AS N)\nselect W.N from W\n", Position{0, 0}, Position{0, 12}},
		"update":            {"/* Readings;\nUPDATE READINGS SET DEPTH = 1\n", Position{0, 0}, Position{0, 12}},
		"a file mark":       {"\uFEFF/* Readings;\n" + readingsSQL, Position{0, 0}, Position{0, 12}},
	} {
		got := dataSourceFindings(tc.text, nil)
		if len(got) != 1 || got[0].Code != CodeDatasourceSQLUnclosedComment || got[0].Severity != SeverityError {
			t.Errorf("%s: got %+v, want the one finding on the comment", name, got)
			continue
		}
		if r := got[0].Range; r.Start != tc.start || r.End != tc.end {
			t.Errorf("%s: range %+v, want %+v to %+v", name, r, tc.start, tc.end)
		}
		if got := dataSourceFindings(tc.text, map[string]string{CodeDatasourceSQLUnclosedComment: "off"}); len(got) != 0 {
			t.Errorf("%s: turned off, got %+v", name, got)
		}
	}
}

func TestDataSourceUnclosedComment_NotFlagged(t *testing.T) {
	// [spec diag.datasource_sql_unclosed_comment]
	for name, tc := range map[string]struct {
		text string
		sql  bool
	}{
		"closed":             {"/* Readings */\n" + readingsSQL, true},
		"closed and a ;":     {"/* Readings */;\n" + readingsSQL, true},
		"closed further on":  {"/* Readings; by well;\n   kept short */\n" + readingsSQL, true},
		"above a header":     {"/* Readings;\n:PARAMETERS nA := 1;\n" + readingsSQL, true},
		"SSL":                {"/* Readings;\n:DECLARE aRows;\naRows := {1};\n:RETURN aRows;\n", false},
		"SSL below a SELECT": {"/* Readings;\nSELECT 1;\n:RETURN {1};\n", false},
		"a name":             {"/* Readings;\nSelect[1];\n", false},
		"an assignment":      {"/* Readings;\nUpdate := 1;\n", false},
		"a name and a blank": {"/* Readings;\nUpdate [1];\n", false},
		"a longer word":      {"/* Readings;\nSELECTED R;\n", false},
		"a comment only":     {"/* Readings;\n", false},
		"no end at all":      {"/* Readings\n" + readingsSQL, false},
	} {
		if got := IsSQLModeDataSource(tc.text); got != tc.sql {
			t.Errorf("%s: SQL mode %v, want %v", name, got, tc.sql)
		}
		if got := diagsWithCode(dataSourceFindings(tc.text, nil), CodeDatasourceSQLUnclosedComment); len(got) != 0 {
			t.Errorf("%s: got %+v", name, got)
		}
	}
	// A script is not a data source.
	if got := diagsWithCode(GetDiagnostics("/* Readings;\n"+readingsSQL, allDiagnosticOptions()), CodeDatasourceSQLUnclosedComment); len(got) != 0 {
		t.Errorf("a script: got %+v", got)
	}
}

// Closing the comment as the message says leaves nothing to report.
func TestDataSourceUnclosedComment_ClosedAsTheMessageSays(t *testing.T) {
	// [spec diag.datasource_sql_unclosed_comment]
	text := "/* Readings;\n" + readingsSQL
	if got := dataSourceFindings(strings.Replace(text, ";", " */", 1), nil); len(got) != 0 {
		t.Errorf("got %+v", got)
	}
}

// What is wrong in the SQL is reported with the banner, where it stands,
// and is what is left once the banner is closed.
func TestDataSourceUnclosedComment_TheSQLIsCheckedToo(t *testing.T) {
	// [spec diag.datasource_sql_unclosed_comment]
	findings := func(text string) string {
		opts := DefaultDiagnosticOptions()
		opts.IsDataSourceFile = true
		var out []string
		for _, d := range GetDiagnostics(text, opts) {
			out = append(out, fmt.Sprintf("%s %d:%d", d.Code, d.Range.Start.Line, d.Range.Start.Character))
		}
		slices.Sort(out)
		return strings.Join(out, ", ")
	}
	const banner, semicolon = CodeDatasourceSQLUnclosedComment, CodeDatasourceSQLSemicolon
	for name, tc := range map[string]struct{ text, want, closed, left string }{
		"clean": {"/* Readings;\nselect * from t\n", banner + " 0:0",
			"/* Readings*/\nselect * from t\n", ""},
		"a last ;": {"/* Readings;\nselect * from t;\n", semicolon + " 1:15, " + banner + " 0:0",
			"/* Readings*/\nselect * from t;\n", semicolon + " 1:15"},
		"on the SQL's line": {"/* Rød 😀; select * from t;\n", semicolon + " 0:25, " + banner + " 0:0",
			"/* Rød 😀*/ select * from t;\n", semicolon + " 0:26"},
		"CR LF": {"/*\r\nReadings\r\n;\r\nselect * from t;\r\n", semicolon + " 3:15, " + banner + " 0:0",
			"/*\r\nReadings\r\n*/\r\nselect * from t;\r\n", semicolon + " 3:15"},
		"a placeholder": {"/* Readings;\nselect * from t where a = @sA\n", banner + " 0:0, " + CodeDatasourceUndeclaredPlaceholder + " 1:26",
			"/* Readings*/\nselect * from t where a = @sA\n", CodeDatasourceUndeclaredPlaceholder + " 1:26"},
		"two banners": {"/* Readings;\n-- by well;\n/* By well;\nselect * from t\n", banner + " 0:0, " + banner + " 2:0",
			"/* Readings*/\n-- by well;\n/* By well*/\nselect * from t\n", ""},
		// No banner: the SQL is complete without a `;` and refused with one.
		"alone": {"select * from t", "", "select * from t;", semicolon + " 0:15"},
	} {
		if got := findings(tc.text); got != tc.want {
			t.Errorf("%s: got %s, want %s", name, got, tc.want)
		}
		if got := findings(tc.closed); got != tc.left {
			t.Errorf("%s, then: got %s, want %s", name, got, tc.left)
		}
	}
}
