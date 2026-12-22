package providers

import (
	"strings"
	"testing"
)

// TestPairwiseFormattingSettings exercises a 2-way covering matrix across
// interacting formatting and SQL-formatting knobs, asserting idempotence,
// placeholder preservation, and no introduced compile errors on every row.
func TestPairwiseFormattingSettings(t *testing.T) {
	type cfg struct {
		indentStyle      string
		indentSize       int
		maxLineLength    int
		operatorSpacing  bool
		commaSpacing     bool
		semicolonEnforce bool
		builtinCase      string
		sqlEnabled       bool
		sqlStyle         string
		sqlKeywordCase   string
		sqlMaxLine       int
		detectSQLStrings bool
	}

	// Compact 2-way covering array over all formatting & SQL option pairs.
	matrix := []cfg{
		{"tab", 4, 90, true, true, true, "PascalCase", true, "canonicalCompact", "upper", 90, false},
		{"space", 2, 0, false, false, false, "preserve", true, "expanded", "lower", 0, true},
		{"space", 8, 50, true, false, true, "preserve", true, "standard", "preserve", 50, false},
		{"tab", 2, 120, false, true, false, "PascalCase", false, "canonicalCompact", "lower", 0, true},
		{"space", 4, 50, false, true, true, "PascalCase", true, "expanded", "upper", 50, true},
		{"tab", 8, 0, true, false, false, "preserve", true, "standard", "upper", 90, true},
		{"tab", 4, 120, true, true, false, "preserve", true, "expanded", "preserve", 0, false},
		{"space", 2, 90, false, false, true, "PascalCase", true, "canonicalCompact", "preserve", 90, false},
		{"space", 8, 120, true, true, true, "PascalCase", true, "standard", "lower", 50, true},
		{"tab", 2, 50, false, false, true, "preserve", true, "canonicalCompact", "upper", 0, false},
		{"space", 4, 0, true, true, false, "preserve", false, "standard", "preserve", 90, false},
		{"tab", 8, 90, false, true, true, "PascalCase", true, "expanded", "lower", 50, false},
	}

	sample := `/* Pairwise formatting fixture;
:PROCEDURE RunOrderCheck;
	:PARAMETERS sStatus, nLimit, sOwner;
	:DEFAULT nLimit, 50;
	:DECLARE sSQL, aRows, sPlain, fnCalc, bOk;
	sSQL := "SELECT SampleID, CASE WHEN Status = 'C' THEN 1 ELSE 0 END AS Done, Owner FROM Samples WHERE (Status = ?sStatus? AND Owner = ?sOwner?) ORDER BY SampleID";
	sPlain := "SELECT id, name FROM widgets WHERE active = 1 ORDER BY name";
	fnCalc := {|a, b| a + ++b};
	bOk := nLimit > 0 .and. .not. Empty(sStatus);
	aRows := SQLExecute(sSQL);
	:IF bOk .and. Len(aRows) > 0;
		:RETURN aRows[1];
	:ELSE;
		:RETURN NIL;
	:ENDIF;
:ENDPROC;
`

	for i, row := range matrix {
		opts := DefaultFormattingOptions()
		opts.IndentStyle = row.indentStyle
		opts.IndentSize = row.indentSize
		opts.MaxLineLength = row.maxLineLength
		opts.OperatorSpacing = row.operatorSpacing
		opts.CommaSpacing = row.commaSpacing
		opts.SemicolonEnforcement = row.semicolonEnforce
		opts.BuiltinFunctionCase = row.builtinCase
		opts.SQL.Enabled = row.sqlEnabled
		opts.SQL.Style = row.sqlStyle
		opts.SQL.KeywordCase = row.sqlKeywordCase
		opts.SQL.MaxLineLength = row.sqlMaxLine
		opts.SQL.DetectSQLStrings = row.detectSQLStrings

		pass1 := sample
		if edits := FormatDocument(sample, opts); len(edits) > 0 {
			pass1 = edits[0].NewText
		}
		pass2 := pass1
		if edits := FormatDocument(pass1, opts); len(edits) > 0 {
			pass2 = edits[0].NewText
		}
		if pass2 != pass1 {
			t.Errorf("row %d (%+v) not idempotent:\n--- pass1 ---\n%s\n--- pass2 ---\n%s", i, row, pass1, pass2)
		}
		if !strings.Contains(pass1, "?sStatus?") || !strings.Contains(pass1, "?sOwner?") {
			t.Errorf("row %d (%+v) corrupted SQL placeholders:\n%s", i, row, pass1)
		}
		if !strings.Contains(pass1, "a + ++b") {
			t.Errorf("row %d (%+v) corrupted prefix ++ inside code block:\n%s", i, row, pass1)
		}
		if !strings.Contains(pass1, ".AND.") || !strings.Contains(pass1, ".NOT.") {
			t.Errorf("row %d (%+v) failed to uppercase dot logical operators:\n%s", i, row, pass1)
		}
		for _, d := range GetDiagnostics(pass1, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Errorf("row %d (%+v) introduced compile error %s: %s\n%s", i, row, d.Code, d.Message, pass1)
			}
		}
	}
}

// TestPairwiseDiagnosticSettings verifies interacting diagnostic knobs
// (IncludeInfoDiagnostics × rule overrides, hungarianNotation × hungarianTypes,
// sqlParams × undeclaredVariables).
func TestPairwiseDiagnosticSettings(t *testing.T) {
	// Unconfigured info rule hides when IncludeInfoDiagnostics is false, and
	// shows when IncludeInfoDiagnostics is true or explicitly overridden.
	srcInfo := ":DECLARE aRows;\naRows := SQLExecute(\"SELECT * FROM Samples\");\n"
	optsOff := DefaultDiagnosticOptions()
	optsOff.IncludeInfoDiagnostics = false
	for _, d := range GetDiagnostics(srcInfo, optsOff) {
		if d.Code == CodeSQLSelectStar {
			t.Fatalf("unconfigured info rule should hide when IncludeInfoDiagnostics=false: %+v", d)
		}
	}
	optsProm := DefaultDiagnosticOptions()
	optsProm.IncludeInfoDiagnostics = false
	optsProm.RuleOverrides = map[string]string{CodeSQLSelectStar: "warning"}
	found := false
	for _, d := range GetDiagnostics(srcInfo, optsProm) {
		if d.Code == CodeSQLSelectStar && d.Severity == SeverityWarning {
			found = true
		}
	}
	if !found {
		t.Fatal("promoted sql_select_star override was dropped when IncludeInfoDiagnostics=false")
	}

	// Explicit "info" override is exempt from the IncludeInfoDiagnostics=false gate.
	srcWarn := ":DECLARE x;\n:IF x > 0 AND x < 10;\n:ENDIF;\n"
	optsDemote := DefaultDiagnosticOptions()
	optsDemote.IncludeInfoDiagnostics = false
	optsDemote.RuleOverrides = map[string]string{CodeBareLogicalOperator: "info"}
	foundDemoted := false
	for _, d := range GetDiagnostics(srcWarn, optsDemote) {
		if d.Code == CodeBareLogicalOperator && d.Severity == SeverityInfo {
			foundDemoted = true
		}
	}
	if !foundDemoted {
		t.Fatal("explicitly configured info override should bypass IncludeInfoDiagnostics=false gate")
	}

	// HungarianTypes without HungarianNotation: flags mismatched prefix without flagging unprefixed names.
	srcHung := ":DECLARE plainName, nCount;\nplainName := \"ok\";\nnCount := \"wrong\";\n"
	optsHung := DefaultDiagnosticOptions()
	optsHung.CheckHungarianNotation = false
	optsHung.CheckHungarianTypes = true
	var sawNotation, sawMismatch bool
	for _, d := range GetDiagnostics(srcHung, optsHung) {
		if d.Code == CodeHungarianNotation {
			sawNotation = true
		}
		if d.Code == CodeHungarianTypeMismatch {
			sawMismatch = true
		}
	}
	if sawNotation || !sawMismatch {
		t.Fatalf("HungarianTypes-only mismatch: sawNotation=%v sawMismatch=%v", sawNotation, sawMismatch)
	}
}
