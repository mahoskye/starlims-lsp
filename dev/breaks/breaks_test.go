package main

import (
	"os"
	"path/filepath"
	"slices"
	"testing"
)

// A break's code has to be where the entry says: when it is rewritten, the
// entry is out of date and is looked at again (docs/qa/README.md, rule 3).
// Whether the named test notices the break is `go run ./dev/breaks`.
func TestBreaksStillFitTheCode(t *testing.T) {
	seen := map[string]bool{}
	for i, b := range breaks {
		if !slices.Contains(Tasks, b.Task) {
			t.Errorf("break %d: unknown task %q", i+1, b.Task)
		}
		if b.What == "" || b.Spec == "" || b.Pkg == "" || b.Test == "" {
			t.Errorf("break %d (%s): What, Spec, Pkg and Test are all required", i+1, b.What)
		}
		if seen[b.What] {
			t.Errorf("break %d: %q is listed twice", i+1, b.What)
		}
		seen[b.What] = true
		src, err := os.ReadFile(filepath.Join("..", "..", b.File))
		if err != nil {
			t.Errorf("break %d: %v", i+1, err)
			continue
		}
		broken, err := b.apply(string(src))
		if err != nil {
			t.Errorf("break %d (%s): %v", i+1, b.What, err)
		} else if broken == string(src) {
			t.Errorf("break %d (%s) changes nothing", i+1, b.What)
		}
	}
	for _, task := range Tasks {
		if !slices.ContainsFunc(breaks, func(b Break) bool { return b.Task == task }) {
			t.Errorf("task %q has no break", task)
		}
	}
}
