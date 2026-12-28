// Command breaks proves that the tests hold what they claim
// (docs/qa/README.md). Each entry of breaks.go breaks one thing a
// developer relies on; the test it names has to fail with the break in
// place. The break is made in a copy of the one file, given to `go test`
// as an overlay, so the working tree is never touched.
//
// Usage, from the repository root:
//
//	go run ./dev/breaks                 every break
//	go run ./dev/breaks -task rename    the breaks of one task
//	go run ./dev/breaks -changed v0.35.0  the breaks in files changed since a ref
//	go run ./dev/breaks -discover 12    run the whole suite against break 12
//	                                    and list the tests that notice it
//	go run ./dev/breaks -discover-all   the same for every chosen break
//	                                    (-first and -last choose by number)
//
// The breaks are compiled in a build cache of their own, removed at the end
// and emptied on the way when they add more than -cache-gb (cache.go).
//
// Exit status 1 when a break is missed, does not compile, or its test does
// not pass without it.
package main

import (
	"bufio"
	"bytes"
	"encoding/json"
	"flag"
	"fmt"
	"os"
	"os/exec"
	"path/filepath"
	"runtime"
	"slices"
	"sort"
	"strings"
	"sync"
)

func main() {
	task := flag.String("task", "", "only the breaks of this task")
	changed := flag.String("changed", "", "only the breaks in files changed since this git ref")
	discover := flag.Int("discover", 0, "run every test against break N (1-based) and list those that fail")
	discoverAll := flag.Bool("discover-all", false, "run every test against every chosen break, and list up to five that fail for each")
	first := flag.Int("first", 1, "start at break N (1-based)")
	last := flag.Int("last", 0, "stop after break N; 0 is the last")
	jobs := flag.Int("jobs", max(1, runtime.NumCPU()/4), "breaks to run at once")
	cacheGB := flag.Float64("cache-gb", 10, "empty the run's build cache when the breaks have added this many gigabytes")
	flag.Parse()
	openWork(int64(*cacheGB * (1 << 30)))
	defer work.close()

	if *discover > 0 {
		if *discover > len(breaks) {
			fatal("there are %d breaks", len(breaks))
		}
		b := breaks[*discover-1]
		status, tests := discoverBreak(b)
		fmt.Printf("%s: %s\n%s\n", b.Task, b.What, status)
		for _, t := range tests {
			fmt.Println("  " + t)
		}
		if status != "noticed" {
			exit(1)
		}
		return
	}

	var since map[string]bool
	if *changed != "" {
		out, err := exec.Command("git", "diff", "--name-only", *changed).Output()
		if err != nil {
			fatal("git diff %s: %v", *changed, err)
		}
		since = map[string]bool{}
		for _, f := range strings.Fields(string(out)) {
			since[f] = true
		}
	}
	var chosen []int
	for i, b := range breaks {
		if i+1 < *first || (*last > 0 && i+1 > *last) {
			continue
		}
		if (*task == "" || b.Task == *task) && (since == nil || since[b.File] || since[testFile(b)]) {
			chosen = append(chosen, i)
		}
	}
	if len(chosen) == 0 {
		fmt.Println("no breaks to run")
		return
	}

	if *discoverAll {
		lines := make([]string, len(breaks))
		var wg sync.WaitGroup
		slots := make(chan struct{}, *jobs)
		for _, i := range chosen {
			wg.Add(1)
			go func() {
				defer wg.Done()
				slots <- struct{}{}
				defer func() { <-slots }()
				status, tests := discoverBreak(breaks[i])
				line := fmt.Sprintf("%-8s %3d  %-12s %s (%d tests)\n", status, i+1, breaks[i].Task, breaks[i].What, len(tests))
				for _, t := range tests[:min(5, len(tests))] {
					line += "              " + t + "\n"
				}
				lines[i] = line
				fmt.Print(line)
			}()
		}
		wg.Wait()
		return
	}

	// A test that fails without the break would "notice" anything.
	if failing := unbroken(chosen); len(failing) > 0 {
		for _, f := range failing {
			fmt.Printf("FAILS UNBROKEN  %s\n", f)
		}
		exit(1)
	}
	work.saveBase()

	results := make([]string, len(breaks))
	var wg sync.WaitGroup
	slots := make(chan struct{}, *jobs)
	for _, i := range chosen {
		wg.Add(1)
		go func() {
			defer wg.Done()
			slots <- struct{}{}
			defer func() { <-slots }()
			results[i] = run(breaks[i])
		}()
	}
	wg.Wait()

	bad := 0
	for _, i := range chosen {
		b := breaks[i]
		if results[i] != "noticed" {
			bad++
		}
		fmt.Printf("%-8s %3d  %-12s %s\n", results[i], i+1, b.Task, b.What)
		if results[i] != "noticed" {
			fmt.Printf("              %s %s, by %s in %s\n", b.Spec, b.ID, b.Test, b.Pkg)
		}
	}
	fmt.Printf("%d of %d noticed\n", len(chosen)-bad, len(chosen))
	if bad > 0 {
		exit(1)
	}
}

// testFile is where a break's test is expected to be changed with it; a
// change to any test of the package counts.
func testFile(b Break) string { return strings.TrimPrefix(b.Pkg, "./") }

// unbroken runs the named tests as they are and returns those that fail.
func unbroken(chosen []int) []string {
	byPkg := map[string][]string{}
	for _, i := range chosen {
		b := breaks[i]
		byPkg[b.Pkg] = append(byPkg[b.Pkg], top(b.Test))
	}
	var failing []string
	for pkg, tests := range byPkg {
		sort.Strings(tests)
		if out, err := work.goTest(true, "-count=1", "-run", "^("+strings.Join(dedupe(tests), "|")+")$", pkg); err != nil {
			failing = append(failing, pkg+"\n"+string(out))
		}
	}
	return failing
}

// run makes one break and reports "noticed", "MISSED", "NO TEST" (the
// named test does not exist) or "BROKEN" (the break does not compile).
func run(b Break) string {
	overlay, cleanup := overlayFor(b)
	defer cleanup()
	out, err := work.goTest(true, "-count=1", "-overlay", overlay, "-run", "^"+strings.ReplaceAll(b.Test, "/", "$/^")+"$", b.Pkg)
	switch {
	case bytes.Contains(out, []byte("[build failed]")) || bytes.Contains(out, []byte("[setup failed]")):
		return "BROKEN"
	case bytes.Contains(out, []byte("no tests to run")):
		return "NO TEST"
	case err == nil:
		return "MISSED"
	}
	return "noticed"
}

// overlayFor writes the broken copy of b.File and the overlay that puts it
// in the file's place.
func overlayFor(b Break) (string, func()) {
	src, err := os.ReadFile(b.File)
	if err != nil {
		fatal("%v", err)
	}
	text, err := b.apply(string(src))
	if err != nil {
		fatal("%v", err)
	}
	dir, err := os.MkdirTemp(work.dir, "overlay-")
	if err != nil {
		fatal("%v", err)
	}
	broken := filepath.Join(dir, filepath.Base(b.File))
	if err := os.WriteFile(broken, []byte(text), 0o644); err != nil {
		fatal("%v", err)
	}
	abs, _ := filepath.Abs(b.File)
	data, _ := json.Marshal(map[string]any{"Replace": map[string]string{abs: broken}})
	overlay := filepath.Join(dir, "overlay.json")
	if err := os.WriteFile(overlay, data, 0o644); err != nil {
		fatal("%v", err)
	}
	return overlay, func() { os.RemoveAll(dir) }
}

// discoverBreak runs every test of the module against one break and lists
// the tests that fail: what to name in a new entry, or proof that nothing
// notices.
func discoverBreak(b Break) (string, []string) {
	overlay, cleanup := overlayFor(b)
	defer cleanup()
	out, _ := work.goTest(false, "-json", "-overlay", overlay, "./...")
	type event struct{ Action, Package, Test, Output string }
	failed := map[string]bool{}
	var build []string
	sc := bufio.NewScanner(bytes.NewReader(out))
	sc.Buffer(make([]byte, 1<<20), 1<<26)
	for sc.Scan() {
		var e event
		if json.Unmarshal(sc.Bytes(), &e) != nil {
			continue
		}
		if e.Action == "fail" && e.Test != "" {
			failed["./"+strings.TrimPrefix(e.Package, "starlims-lsp/")+" "+e.Test] = true
		}
		if e.Action == "build-output" {
			build = append(build, strings.TrimSpace(e.Output))
		}
	}
	if len(build) > 0 {
		return "BROKEN", build
	}
	names := make([]string, 0, len(failed))
	for n := range failed {
		names = append(names, n)
	}
	sort.Strings(names)
	// A parent test fails with its subtests; list the most specific.
	var leaves []string
	for _, n := range names {
		if !slices.ContainsFunc(names, func(m string) bool { return strings.HasPrefix(m, n+"/") }) {
			leaves = append(leaves, n)
		}
	}
	if len(leaves) == 0 {
		return "MISSED", nil
	}
	return "noticed", leaves
}

func top(test string) string {
	name, _, _ := strings.Cut(test, "/")
	return name
}

func dedupe(sorted []string) []string {
	var out []string
	for i, s := range sorted {
		if i == 0 || s != sorted[i-1] {
			out = append(out, s)
		}
	}
	return out
}

func fatal(format string, args ...any) {
	fmt.Fprintf(os.Stderr, format+"\n", args...)
	exit(2)
}
