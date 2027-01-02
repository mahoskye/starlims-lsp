package main

import (
	"fmt"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
)

// [spec feature.diagnostics_pipeline/A14] --validate on a .ds file applies
// the same data-source SQL-mode classification as the editor path: no SSL
// diagnostic fires on SQL content (issue #141).
func TestValidateFilePath_DataSourceSQLMode(t *testing.T) {
	dir := t.TempDir()

	// Hybrid shape: inline-defaults :PARAMETERS header, then raw SQL with a
	// dot-qualified column — the issue #141 repro.
	hybrid := ":PARAMETERS sMode := \"Post\";\nselect IO.OBJECT_NAME as name, @sMode\n"
	hybridPath := filepath.Join(dir, "hybrid.ds")
	if err := os.WriteFile(hybridPath, []byte(hybrid), 0o644); err != nil {
		t.Fatal(err)
	}
	result := validateFilePath(hybridPath, validateFlags{})
	if !result.Valid {
		t.Errorf("hybrid .ds file should be valid, got diagnostics: %+v", result.Diagnostics)
	}
	for _, d := range result.Diagnostics {
		if strings.Contains(d.Message, "property access") {
			t.Errorf("dot_property_access fired on SQL body of .ds file: %s", d.Message)
		}
	}

	// Plain SQL document.
	plainPath := filepath.Join(dir, "plain.ds")
	if err := os.WriteFile(plainPath, []byte("SELECT T.COL1, T.COL2 FROM MYTABLE T WHERE T.ID = 1\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	result = validateFilePath(plainPath, validateFlags{})
	if len(result.Diagnostics) != 0 {
		t.Errorf("plain SQL .ds file should produce no diagnostics, got: %+v", result.Diagnostics)
	}

	// SSL-content .ds file keeps the full data-source diagnostic set:
	// a :DEFAULT statement is rejected in data sources.
	sslPath := filepath.Join(dir, "sslcontent.ds")
	if err := os.WriteFile(sslPath, []byte(":PARAMETERS sName;\n:DEFAULT sName, '';\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	result = validateFilePath(sslPath, validateFlags{})
	if result.Valid {
		t.Error("SSL-content .ds file with :DEFAULT statement should produce data-source diagnostics")
	}
}

// [spec feature.diagnostics_pipeline/A15] --ds classifies extensionless
// content (the stdin case) as a data-source document; without it the same
// content is an ordinary SSL document.
func TestValidateContent_DsFlag(t *testing.T) {
	content := ":PARAMETERS sMode := \"Post\";\nselect IO.OBJECT_NAME as name, @sMode\n"

	asDataSource := validateContent("stdin", content, validateFlags{dataSource: true})
	if len(asDataSource.Diagnostics) != 0 {
		t.Errorf("with --ds, SQL-mode content should produce no diagnostics, got: %+v", asDataSource.Diagnostics)
	}

	asSSL := validateContent("stdin", content, validateFlags{})
	if asSSL.Valid {
		t.Error("without --ds, the SQL body should produce SSL diagnostics (dot property access on IO.OBJECT_NAME)")
	}
}

// [spec feature.diagnostics_pipeline/A28] The opt-in diagnostic options
// --validate exposes are off unless their flag is passed.
func TestValidateOptInFlags(t *testing.T) {
	// `#` is a not-preferred operator (info severity); nCode := SubStr(...)
	// promises a number and produces a string (hungarian_type_mismatch),
	// and `notes` carries no recognized prefix (hungarian_notation).
	content := `:PROCEDURE Demo;
:DECLARE nCode, sText, notes;
nCode := SubStr(sText, 1, 4);
:IF nCode # 2;
:ENDIF;
:ENDPROC;
`
	codes := func(flags validateFlags) map[string]bool {
		out := map[string]bool{}
		for _, d := range validateContent("stdin", content, flags).Diagnostics {
			out[d.Code] = true
		}
		return out
	}

	base := codes(validateFlags{})
	for _, code := range []string{"not_preferred_operator", "hungarian_type_mismatch", "hungarian_notation"} {
		if base[code] {
			t.Errorf("%s fired without its flag — CLI defaults must match the editor defaults", code)
		}
	}

	if !codes(validateFlags{includeInfo: true})["not_preferred_operator"] {
		t.Error("--info did not deliver info-severity diagnostics")
	}

	withHungarian := codes(validateFlags{hungarian: true})
	for _, code := range []string{"hungarian_type_mismatch", "hungarian_notation"} {
		if !withHungarian[code] {
			t.Errorf("--hungarian did not enable %s", code)
		}
	}
	if withHungarian["not_preferred_operator"] {
		t.Error("--hungarian must not imply --info")
	}

	// --hungarian-types takes the correctness check without the
	// convention audit, which is what a consumer reviewing code that does
	// not use the convention wants.
	typesOnly := codes(validateFlags{hungarianTypes: true})
	if !typesOnly["hungarian_type_mismatch"] {
		t.Error("--hungarian-types did not enable hungarian_type_mismatch")
	}
	if typesOnly["hungarian_notation"] {
		t.Error("--hungarian-types must not enable hungarian_notation")
	}
}

// [spec feature.diagnostics_pipeline/A29] --strict turns on the three
// checks the editor leaves off, and nothing else. They are the checks a
// human mid-edit does not want and a finished-code consumer does
// (issue #249).
func TestValidateStrictFlag(t *testing.T) {
	// sTypo is read but never declared; sUnused is declared but never
	// read; ?sMissing? names no variable in scope. None of the three is
	// visible to a default run.
	content := `:PROCEDURE Demo;
:DECLARE sName, sUnused;
sName := "x" + sTypo;
SQLExecute("SELECT a FROM t WHERE b = ?sMissing?");
:IF sName # "";
:ENDIF;
:RETURN sName;
:ENDPROC;
`
	codes := func(flags validateFlags) map[string]bool {
		out := map[string]bool{}
		for _, d := range validateContent("stdin", content, flags).Diagnostics {
			out[d.Code] = true
		}
		return out
	}

	strictCodes := []string{"undeclared_variable", "unused_variable", "invalid_sql_param"}

	base := codes(validateFlags{})
	for _, code := range strictCodes {
		if base[code] {
			t.Errorf("%s fired without --strict — CLI defaults must match the editor defaults", code)
		}
	}

	strict := codes(validateFlags{strict: true})
	for _, code := range strictCodes {
		if !strict[code] {
			t.Errorf("--strict did not enable %s", code)
		}
	}

	// Each flag carries one concern: --strict no more implies the info
	// tier than --hungarian does.
	if strict["not_preferred_operator"] {
		t.Error("--strict must not imply --info")
	}
	if strict["hungarian_notation"] || strict["hungarian_type_mismatch"] {
		t.Error("--strict must not imply the Hungarian checks")
	}

	// All three are warning or hint severity, so a file whose only
	// findings are strict findings stays valid and the CLI still exits 0.
	result := validateContent("stdin", content, validateFlags{strict: true})
	if !result.Valid {
		t.Errorf("--strict findings must not flip valid; got %+v", result.Diagnostics)
	}
}

// [spec diag.unexpected_token] An unexpected token is an error, so —
// like unterminated_string — it flips the CLI's valid flag.
func TestValidateFilePath_UnexpectedTokenFlipsValid(t *testing.T) {
	dir := t.TempDir()
	path := filepath.Join(dir, "prose.ssl")
	if err := os.WriteFile(path, []byte(":DECLARE nCount;\nnCount := 1;\nThis is a bunch of text but it does not evaluate as wrong\nnCount := 2;\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	result := validateFilePath(path, validateFlags{})
	if result.Valid {
		t.Fatalf("prose should invalidate the file, got: %+v", result.Diagnostics)
	}
	found := false
	for _, d := range result.Diagnostics {
		if d.Code == "unexpected_token" && d.Severity == "error" && d.Line == 3 && d.Column == 6 {
			found = true
		}
	}
	if !found {
		t.Errorf("expected an unexpected_token error at 3:6, got: %+v", result.Diagnostics)
	}
}

// [spec diag.script_size_review] `--validate` knows a script of unit tests
// by its file name; stdin has none (issue #425).
func TestValidateFilePath_UnitTestScript(t *testing.T) {
	content := strings.Repeat(":PROCEDURE Step;\n\t:RETURN 1;\n:ENDPROC;\n\n", 13)
	count := func(out DiagnosticOutput) int {
		n := 0
		for _, d := range out.Diagnostics {
			if d.Code == "script_size_review" {
				n++
			}
		}
		return n
	}
	dir := t.TempDir()
	for name, want := range map[string]int{"LevelsTests.ssl": 0, "Levels.ssl": 1} {
		path := filepath.Join(dir, name)
		if err := os.WriteFile(path, []byte(content), 0o644); err != nil {
			t.Fatal(err)
		}
		if got := count(validateFilePath(path, validateFlags{includeInfo: true})); got != want {
			t.Errorf("%s: %d findings, want %d", name, got, want)
		}
	}
	if got := count(validateReader(strings.NewReader(content), validateFlags{includeInfo: true})); got != 1 {
		t.Errorf("stdin: %d findings, want 1", got)
	}
}

// [spec feature.cli_contract/A11] --assignments reports a name assigned and
// declared nowhere and one declared, read and never set, as warnings;
// --strict reports neither, and a file with an :INCLUDE, which the command
// line does not read, gets neither.
func TestValidateAssignmentsFlag(t *testing.T) {
	const body = `:PROCEDURE Total;
:DECLARE nTotal, sGauge;
nTotal := 0;
nTotl := nTotal + 1;
:RETURN sGauge;
:ENDPROC;
`
	both := []string{"undeclared_assignment:4", "variable_never_set:2"}
	for _, tc := range []struct {
		name, content string
		flag          string
		want          []string
	}{
		{"default", body, "", nil},
		{"strict", body, "--strict", nil},
		{"assignments", body, "--assignments", both},
		{"with strict", body, "--strict --assignments", both},
		{"an include", ":INCLUDE Shared.Names;\n" + body, "--assignments", nil},
		{"a data source", body, "--ds --assignments", nil},
	} {
		run := runValidateCLI(t, tc.content, append(strings.Fields(tc.flag), "--stdin")...)
		var got []string
		for _, raw := range decodeResults(t, run.stdout)[0]["diagnostics"].([]any) {
			d := raw.(map[string]any)
			if d["code"] == "undeclared_assignment" || d["code"] == "variable_never_set" {
				if d["severity"] != "warning" {
					t.Errorf("%s: %v is %v, want a warning", tc.name, d["code"], d["severity"])
				}
				got = append(got, fmt.Sprintf("%v:%v", d["code"], d["line"]))
			}
		}
		slices.Sort(got)
		if !slices.Equal(got, tc.want) {
			t.Errorf("%s: %v, want %v", tc.name, got, tc.want)
		}
		if run.code != exitOK && tc.name != "a data source" {
			t.Errorf("%s: exit %d, want 0", tc.name, run.code)
		}
	}
}
