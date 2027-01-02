package server

import (
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"testing"
	"time"
)

// missingTargets returns the lines of uri that unknown_script reports.
func missingTargets(c *testClient, uri string) string {
	c.s.mu.Lock()
	defer c.s.mu.Unlock()
	_, _, diagnostics, _, _ := c.s.computeDiagnostics(uri)
	var lines []string
	for _, d := range diagnostics {
		if d.Code == "unknown_script" {
			lines = append(lines, strconv.Itoa(d.Range.Start.Line))
		}
	}
	return strings.Join(lines, " ")
}

// The workspace's part of unknown_script: which targets nothing answers
// to, in both layouts, with the switch off and on, following the files.
// [spec diag.unknown_script] [spec feature.diagnostics_pipeline/A35]
func TestUnknownScript_AcrossTheWorkspace(t *testing.T) {
	old := refreshDelay
	refreshDelay = 10 * time.Millisecond
	t.Cleanup(func() { refreshDelay = old })

	root := t.TempDir()
	write := func(rel, text string) string {
		path := filepath.Join(root, filepath.FromSlash(rel))
		if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(text), 0o644); err != nil {
			t.Fatal(err)
		}
		return pathToURI(path)
	}
	const total = ":PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n"
	write("Server Scripts/Rules/Helpers.srvscr", total)
	write("Data Sources/Lists/Samples.ds", "SELECT 1\n")
	write("Flat/Tools.ssl", total)
	calls := []string{
		`ExecFunction("Rules.Helpers.Total")`, // 1: there
		`ExecFunction("rules.HELPERS")`,       // 2: there
		`ExecFunction("Rules.Helpers.Gone")`,  // 3: the procedure is unknown_procedure's
		`ExecFunction("Helpers.Gone")`,        // 4: a script of that name is there
		`ExecFunction("Rulez.Helpers.Total")`, // 5: no category
		`DoProc("Rules.Helperz.Total")`,       // 6: no script
		`ExecFunction("Rulez.Helpers")`,       // 7: no category, two parts
		`ExecFunction("Rules.Helperz")`,       // 8: no script, two parts
		`ExecFunction("Flat.Tools.Total")`,    // 9: a folder is a category
		`ExecFunction("Flat.Toolz.Total")`,    // 10: no script in the folder
		`ExecFunction("Lists.Samples.Total")`, // 11: a data source is no script
		`ExecFunction("Later")`,               // 12: one part
		`ExecFunction("Rulez." + s)`,          // 13: built
		`ExecFunction("Rules.Later.Total")`,   // 14: until it is written
	}
	use := write("Server Scripts/Rules/Use.srvscr", ":PARAMETERS s, n;\nn := "+strings.Join(calls, ";\nn := ")+";\n")

	for _, on := range []bool{false, true} {
		c := newTestClient(t)
		c.start(root, map[string]any{"ssl": map[string]any{"diagnostics": map[string]any{"unknownScripts": on}}})
		text, _ := readSource(uriToPath(use))
		c.open(use, text)
		c.eventually("the workspace to be read", func() bool { return strings.Contains(c.lastCodes(use), "unknown_procedure") })
		if !on {
			if got := missingTargets(c, use); got != "" {
				t.Errorf("off by default: got lines %s", got)
			}
			continue
		}
		c.eventually("the calls nothing answers to", func() bool { return missingTargets(c, use) == "5 6 7 8 10 11 14" })
		if got := missingTargets(c, use); got != "5 6 7 8 10 11 14" {
			t.Fatalf("lines %s", got)
		}
		later := write("Server Scripts/Rules/Later.srvscr", total)
		c.fileEvent(later, 1)
		c.eventually("the new script to be found and published", func() bool {
			return missingTargets(c, use) == "5 6 7 8 10 11" && strings.Count(c.lastCodes(use), "unknown_script") == 6
		})
	}
}

// Each of the switches turns on its own check and no other.
// [spec diag.undeclared_variable] [spec diag.invalid_sql_param]
// [spec diag.unknown_script] [spec diag.undeclared_assignment]
// [spec diag.variable_never_set]
func TestStrictChecks_HaveSettings(t *testing.T) {
	base := NewSSLServer().settings.Diagnostics
	if base.CheckUndeclaredVars || base.CheckSQLParams || base.CheckUnknownScripts || base.CheckUndeclaredAssignments || base.CheckVariablesNeverSet {
		t.Fatalf("on by default: %+v", base)
	}
	for name, want := range map[string][5]bool{
		"undeclaredVariables": {true, false, false, false, false}, "sqlParams": {false, true, false, false, false},
		"unknownScripts": {false, false, true, false, false}, "undeclaredAssignments": {false, false, false, true, false},
		"neverSetVariables": {false, false, false, false, true},
	} {
		s := NewSSLServer()
		s.applySettings(map[string]any{"ssl": map[string]any{"diagnostics": map[string]any{name: true}}})
		d := s.settings.Diagnostics
		if got := [5]bool{d.CheckUndeclaredVars, d.CheckSQLParams, d.CheckUnknownScripts, d.CheckUndeclaredAssignments, d.CheckVariablesNeverSet}; got != want {
			t.Errorf("%s: %v, want %v", name, got, want)
		}
	}
	s := newTestServerWithDocument(":DECLARE nA;\nnA := nB;\nnA := SQLExecute(\"SELECT 1 FROM T WHERE A = ?nC?\");\n")
	s.applySettings(map[string]any{"ssl": map[string]any{"diagnostics": map[string]any{"undeclaredVariables": true, "sqlParams": true}}})
	var codes []string
	_, _, diagnostics, _, _ := s.computeDiagnostics(testURI)
	for _, d := range diagnostics {
		codes = append(codes, d.Code)
	}
	if got := strings.Join(codes, " "); !strings.Contains(got, "undeclared_variable") || !strings.Contains(got, "invalid_sql_param") {
		t.Errorf("both on: got %q", got)
	}
}
