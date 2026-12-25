package providers

import (
	"strings"
	"testing"
	"time"
)

func newFixCheck(text string) *fixCheck {
	lines := strings.Split(text, "\n")
	return &fixCheck{text: text, lines: lines, lineStarts: computeLineRuneStarts(lines)}
}

// lineFix is an unchecked candidate that writes a whole line anew.
func lineFix(c *fixCheck, line int, text string) fixAllCandidate {
	r := Range{Start: Position{Line: line}, End: Position{Line: line, Character: len([]rune(c.lines[line]))}}
	return fixAllCandidate{diag: Diagnostic{Range: r}, edits: []TextEdit{{Range: r, NewText: text}}, unchecked: true}
}

func linesOf(candidates []fixAllCandidate) (lines []int) {
	for _, cand := range candidates {
		lines = append(lines, cand.diag.Range.Start.Line)
	}
	return lines
}

// [spec feature.code_actions/A21] The fixes of a file are checked together,
// so hundreds of them take a few readings of it, not two for each.
func TestFixCheck_ManyFixesFewReadings(t *testing.T) {
	c := newFixCheck(":DECLARE nA;\n" + strings.Repeat("nA := 1;\n", 200))
	var candidates []fixAllCandidate
	for line := 1; line <= 200; line++ {
		candidates = append(candidates, lineFix(c, line, "nA := 2;"))
	}
	if got := c.passing(candidates); len(got) != 200 || c.readings > 2 {
		t.Errorf("%d of 200 pass in %d readings", len(got), c.readings)
	}
	// One bad fix is found by the line of its error.
	c = newFixCheck(c.text)
	candidates[150] = lineFix(c, 151, "nA := ;")
	if got := c.passing(candidates); len(got) != 199 || c.readings > 5 {
		t.Errorf("%d of 199 pass in %d readings", len(got), c.readings)
	}
	safe, edits := c.largestSafe(candidates)
	if len(safe) != 199 || len(edits) != 199 {
		t.Errorf("%d of 199 are safe, with %d edits", len(safe), len(edits))
	}
}

// [spec feature.code_actions/A13] A fix that brings an error is left out,
// also where another of the same request takes one like it away, and where
// the error shows on a line no fix touches.
func TestFixCheck_LeavesOutWhatBringsAnError(t *testing.T) {
	c := newFixCheck(":DECLARE nA;\nnA := ;\nnA := 1;\nnA := 2;\n")
	if got := linesOf(c.passing([]fixAllCandidate{lineFix(c, 1, "nA := 0;"), lineFix(c, 2, "nA := ;"), lineFix(c, 3, "nA := 3;")})); len(got) != 2 || got[0] != 1 || got[1] != 3 {
		t.Errorf("lines %v pass, want 1 and 3", got)
	}
	c = newFixCheck(":DECLARE nA;\nnA := 1;\n:WHILE nA < 5;\nnA := nA + 1;\n:EXITWHILE;\n:ENDWHILE;\n")
	if got := linesOf(c.passing([]fixAllCandidate{lineFix(c, 1, "nA := 2;"), lineFix(c, 2, "nA := 3;\nnA := 4;"), lineFix(c, 3, "nA := nA + 2;")})); len(got) != 2 || got[0] != 1 || got[1] != 3 {
		t.Errorf("lines %v pass, want 1 and 3", got)
	}
	// A checked candidate is not asked about again, and overlapping ones
	// are asked about one by one.
	c = newFixCheck(":DECLARE nA;\nnA := 1;\n")
	checked := lineFix(c, 1, "nA := ;")
	checked.unchecked = false
	if got := c.passing([]fixAllCandidate{checked}); len(got) != 1 || c.readings != 0 {
		t.Errorf("a checked candidate: %d pass in %d readings", len(got), c.readings)
	}
	if got := c.passing([]fixAllCandidate{lineFix(c, 1, "nA := 2;"), lineFix(c, 1, "nA := ;")}); len(got) != 1 {
		t.Errorf("overlapping: %d pass, want 1", len(got))
	}
}

// [spec feature.code_actions/A21] Moving the cursor in a file with many
// findings asks for the fixes of one line, and gets the file's Fix All.
func TestCodeActions_ManyFindings(t *testing.T) {
	text := ":DECLARE nA, oB;\nnA := 1;\noB := CreateUdObject();\n:WHILE nA < 5;\n" + strings.Repeat("nA := oB.a;\nLOOP;\n", 60) + "LOOP;\n:ENDWHILE;\nLOOP;\n"
	opts := DefaultDiagnosticOptions()
	at := Range{Start: Position{Line: 4}, End: Position{Line: 4}}
	findings := GetDiagnostics(text, opts)
	var actions []CodeAction
	fastest := func(run func()) time.Duration {
		best := time.Hour
		for range 5 {
			start := time.Now()
			run()
			best = min(best, time.Since(start))
		}
		return best
	}
	reading := fastest(func() { GetDiagnostics(text, opts) })
	// Each fix on its own takes 120 readings and more.
	if took := fastest(func() {
		actions = GetCodeActions(text, nil, nil, nil, findings, at, CodeActionContext{}, false)
	}); took > 60*reading {
		t.Errorf("the actions of one line took %v, a reading of the file %v", took, reading)
	}
	all := actions[len(actions)-1]
	if all.Kind != CodeActionKindSourceFixAll || len(all.Diagnostics) != 121 {
		t.Fatalf("got %d fixes under %q, want 121", len(all.Diagnostics), all.Title)
	}
	fixed := applyProviderEdits(t, text, all.Edits)
	if want := strings.ReplaceAll(strings.ReplaceAll(text, "LOOP;", ":LOOP;"), "oB.a", "oB:a"); fixed != strings.TrimSuffix(want, ":LOOP;\n")+"LOOP;\n" {
		t.Errorf("got %q", fixed)
	}
}
