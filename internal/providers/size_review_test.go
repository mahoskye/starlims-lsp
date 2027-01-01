package providers

import (
	"strings"
	"testing"
)

func sizeOpts() DiagnosticOptions {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	return opts
}

// procedureOf builds a procedure with n code lines in total, counting its
// :PROCEDURE and :ENDPROC lines, padded with blank and comment lines.
func procedureOf(name string, n int) string {
	var b strings.Builder
	b.WriteString(":PROCEDURE " + name + ";\n\n/* not\ncode;\n")
	for i := 0; i < n-2; i++ {
		b.WriteString("\tUsrMes(\"x\");\n")
	}
	b.WriteString(":ENDPROC;\n")
	return b.String()
}

// [spec diag.procedure_length_review] The default threshold is 80 code
// lines, blank and comment lines excluded; the range covers the keyword
// and the name; the setting moves or disables it (issue #344).
func TestProcedureLengthReview(t *testing.T) {
	opts := sizeOpts()
	if got := diagsWithCode(GetDiagnostics(procedureOf("Fits", 80), opts), CodeProcedureLengthReview); len(got) != 0 {
		t.Errorf("80 code lines: want none, got %+v", got)
	}
	got := diagsWithCode(GetDiagnostics(procedureOf("Long", 81), opts), CodeProcedureLengthReview)
	if len(got) != 1 {
		t.Fatalf("81 code lines: want 1, got %+v", got)
	}
	if got[0].Severity != SeverityInfo || got[0].Range.Start.Character != 0 || got[0].Range.End.Character != 15 {
		t.Errorf("got %+v, want info over ':PROCEDURE Long'", got[0])
	}
	if want := "Procedure 'Long' has 81 code lines (review trigger: 80)"; !strings.HasPrefix(got[0].Message, want) {
		t.Errorf("message = %q, want prefix %q", got[0].Message, want)
	}

	// Hidden without the info tier.
	if got := diagsWithCode(GetDiagnostics(procedureOf("Long", 81), DefaultDiagnosticOptions()), CodeProcedureLengthReview); len(got) != 0 {
		t.Errorf("info tier off: want none, got %+v", got)
	}

	opts.MaxProcedureCodeLines = 0
	if got := diagsWithCode(GetDiagnostics(procedureOf("Long", 500), opts), CodeProcedureLengthReview); len(got) != 0 {
		t.Errorf("disabled: want none, got %+v", got)
	}

	// Data sources are not measured.
	opts = sizeOpts()
	opts.IsDataSourceFile = true
	if got := diagsWithCode(GetDiagnostics(procedureOf("Long", 81), opts), CodeProcedureLengthReview); len(got) != 0 {
		t.Errorf("data source: want none, got %+v", got)
	}
}

// [spec diag.script_size_review] A script over 400 code lines or 12
// procedures reports once on line 1; class files are not measured
// (issue #344).
func TestScriptSizeReview(t *testing.T) {
	opts := sizeOpts()
	var twelve, thirteen strings.Builder
	for i := 0; i < 13; i++ {
		p := procedureOf("P", 2)
		if i < 12 {
			twelve.WriteString(p)
		}
		thirteen.WriteString(p)
	}
	if got := diagsWithCode(GetDiagnostics(twelve.String(), opts), CodeScriptSizeReview); len(got) != 0 {
		t.Errorf("12 procedures: want none, got %+v", got)
	}
	got := diagsWithCode(GetDiagnostics(thirteen.String(), opts), CodeScriptSizeReview)
	if len(got) != 1 || got[0].Range.Start.Line != 0 {
		t.Fatalf("13 procedures: want 1 on line 1, got %+v", got)
	}
	if want := "This script has 26 code lines and 13 procedures"; !strings.HasPrefix(got[0].Message, want) {
		t.Errorf("message = %q, want prefix %q", got[0].Message, want)
	}

	lines := strings.Repeat("UsrMes(\"x\");\n", 400)
	if got := diagsWithCode(GetDiagnostics(lines, opts), CodeScriptSizeReview); len(got) != 0 {
		t.Errorf("400 lines: want none, got %+v", got)
	}
	if got := diagsWithCode(GetDiagnostics(lines+"/* comment;\n\nUsrMes(\"y\");\n", opts), CodeScriptSizeReview); len(got) != 1 {
		t.Errorf("401 lines: want 1, got %+v", got)
	}

	if got := diagsWithCode(GetDiagnostics(":CLASS Big;\n"+thirteen.String(), opts), CodeScriptSizeReview); len(got) != 0 {
		t.Errorf("class file: want none, got %+v", got)
	}

	opts.MaxScriptCodeLines, opts.MaxScriptProcedures = 0, 0
	if got := diagsWithCode(GetDiagnostics(thirteen.String(), opts), CodeScriptSizeReview); len(got) != 0 {
		t.Errorf("disabled: want none, got %+v", got)
	}
}

// [spec diag.script_size_review] A script of unit tests has one procedure
// for each case, so their count is no reason to split it; its lines are
// (issue #425).
func TestScriptSizeReview_UnitTests(t *testing.T) {
	opts := sizeOpts()
	opts.IsUnitTestFile = true
	thirteen := strings.Repeat(procedureOf("P", 2), 13)
	if got := diagsWithCode(GetDiagnostics(thirteen, opts), CodeScriptSizeReview); len(got) != 0 {
		t.Errorf("13 procedures: want none, got %+v", got)
	}
	got := diagsWithCode(GetDiagnostics(thirteen+strings.Repeat("UsrMes(\"x\");\n", 400), opts), CodeScriptSizeReview)
	if len(got) != 1 {
		t.Fatalf("426 lines: want 1, got %+v", got)
	}
	if want := "This script has 426 code lines (review trigger: 400 lines). Check"; !strings.HasPrefix(got[0].Message, want) {
		t.Errorf("message = %q, want prefix %q", got[0].Message, want)
	}
}

func TestIsUnitTestScript(t *testing.T) {
	for name, want := range map[string]bool{
		"LevelsTests.ssl":                   true,
		"LevelsTests.srvscr":                true,
		"LevelsTests.SSL.txt":               true,
		"Wells.LevelsTests.ssl":             true,
		"LevelsTests":                       true,
		"/wells/Gauge Work/LevelsTests.ssl": true,
		`C:\wells\LevelsTests.ssl`:          true,
		"Levels.ssl":                        false,
		"LevelsTest.ssl":                    false,
		"Contests.ssl":                      false,
		"TestsOfLevels.ssl":                 false,
		"Tests.ssl":                         false,
		"/LevelsTests/Levels.ssl":           false,
		"stdin":                             false,
	} {
		if got := IsUnitTestScript(name); got != want {
			t.Errorf("IsUnitTestScript(%q) = %v, want %v", name, got, want)
		}
	}
}

// [spec diag.script_size_ceiling] A file over 50 KB, line endings
// included, warns once on line 1, class files and data sources too; the
// setting moves or disables it (issue #358).
func TestScriptSizeCeiling(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	line := "UsrMes(\"0123456789\");\n" // 22 bytes
	fits := strings.Repeat(line, 51200/len(line))
	fits += strings.Repeat(" ", 51200-len(fits))
	if got := diagsWithCode(GetDiagnostics(fits, opts), CodeScriptSizeCeiling); len(got) != 0 {
		t.Errorf("51,200 bytes: want none, got %+v", got)
	}
	got := diagsWithCode(GetDiagnostics(fits+"\n", opts), CodeScriptSizeCeiling)
	if len(got) != 1 {
		t.Fatalf("51,201 bytes: want 1, got %+v", got)
	}
	if got[0].Severity != SeverityWarning || got[0].Range.Start.Line != 0 || got[0].Range.End != (Position{Line: 0, Character: 21}) {
		t.Errorf("got %+v, want a warning over line 1", got[0])
	}
	if want := "This file is 51 KB; the limit is 50 KB. Split it by responsibility until each part fits"; got[0].Message != want {
		t.Errorf("message = %q, want %q", got[0].Message, want)
	}

	// CRLF counts one byte more per line than LF.
	crlf := strings.ReplaceAll(fits, "\n", "\r\n")
	if got := diagsWithCode(GetDiagnostics(crlf, opts), CodeScriptSizeCeiling); len(got) != 1 {
		t.Errorf("CRLF copy of a fitting LF file: want 1, got %+v", got)
	}

	// Class files and data sources are measured, SQL-mode bodies whole.
	if got := diagsWithCode(GetDiagnostics(":CLASS Big;\n"+fits, opts), CodeScriptSizeCeiling); len(got) != 1 {
		t.Errorf("class file: want 1, got %+v", got)
	}
	ds := opts
	ds.IsDataSourceFile = true
	sql := strings.Repeat("SELECT name FROM samples\n", 2100)
	for name, src := range map[string]string{
		"SQL body":       sql,
		"header and SQL": ":PARAMETERS sId;\n" + sql,
		"SSL":            fits + "\n",
	} {
		if got := diagsWithCode(GetDiagnostics(src, ds), CodeScriptSizeCeiling); len(got) != 1 {
			t.Errorf("data source, %s: want 1, got %+v", name, got)
		}
	}

	// A limit that is no whole number of KB reads in bytes.
	opts.MaxScriptBytes = 1000
	got = diagsWithCode(GetDiagnostics(strings.Repeat(line, 48), opts), CodeScriptSizeCeiling)
	if len(got) != 1 || !strings.HasPrefix(got[0].Message, "This file is 1056 bytes; the limit is 1000 bytes.") {
		t.Errorf("1,000-byte limit: got %+v", got)
	}

	opts.MaxScriptBytes = 0
	if got := diagsWithCode(GetDiagnostics(fits+"\n", opts), CodeScriptSizeCeiling); len(got) != 0 {
		t.Errorf("disabled: want none, got %+v", got)
	}
}
