package server

import (
	"os"
	"path/filepath"
	"runtime"
	"sync"
	"testing"
	"time"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

const testSSLContent = `:DECLARE sName;

:PROCEDURE GetName;
:PARAMETERS sInput;
:DECLARE sResult;
sResult := sInput;
:RETURN sResult;
:ENDPROC;

:PROCEDURE SetValue;
:PARAMETERS sKey, sVal;
:ENDPROC;
`

const testClassContent = `:CLASS MyClass;
:INHERIT BaseClass;
:DECLARE sField;

:PROCEDURE GetField;
:RETURN Me:sField;
:ENDPROC;

:PROCEDURE Constructor;
Me:sField := "";
:ENDPROC;
`

func writeTestFile(t *testing.T, dir, name, content string) string {
	t.Helper()
	path := filepath.Join(dir, name)
	if err := os.WriteFile(path, []byte(content), 0644); err != nil {
		t.Fatal(err)
	}
	return path
}

func TestWorkspaceIndex_IndexFile(t *testing.T) {
	dir := t.TempDir()
	path := writeTestFile(t, dir, "test.srvscr", testSSLContent)
	uri := pathToURI(path)

	wi := NewWorkspaceIndex(nil)
	close(wi.doneCh) // no background indexing

	if err := wi.IndexFile(uri); err != nil {
		t.Fatal(err)
	}

	if wi.FileCount() != 1 {
		t.Fatalf("expected 1 file, got %d", wi.FileCount())
	}

	wi.mu.RLock()
	fs := wi.files[uri]
	wi.mu.RUnlock()

	if fs == nil {
		t.Fatal("expected file symbols to be stored")
	}

	if len(fs.Procedures) != 2 {
		t.Fatalf("expected 2 procedures, got %d", len(fs.Procedures))
	}

	if fs.Procedures[0].Name != "GetName" {
		t.Errorf("expected first procedure 'GetName', got %q", fs.Procedures[0].Name)
	}
	if fs.Procedures[1].Name != "SetValue" {
		t.Errorf("expected second procedure 'SetValue', got %q", fs.Procedures[1].Name)
	}

	if len(fs.Procedures[0].Parameters) != 1 || fs.Procedures[0].Parameters[0] != "sInput" {
		t.Errorf("expected GetName params [sInput], got %v", fs.Procedures[0].Parameters)
	}

	if fs.IsClass {
		t.Error("expected IsClass to be false for non-class file")
	}
}

func TestWorkspaceIndex_IndexFile_Class(t *testing.T) {
	dir := t.TempDir()
	path := writeTestFile(t, dir, "myclass.srvscr", testClassContent)
	uri := pathToURI(path)

	wi := NewWorkspaceIndex(nil)
	close(wi.doneCh)

	if err := wi.IndexFile(uri); err != nil {
		t.Fatal(err)
	}

	wi.mu.RLock()
	fs := wi.files[uri]
	wi.mu.RUnlock()

	if !fs.IsClass {
		t.Error("expected IsClass to be true for class file")
	}

	if len(fs.Procedures) != 2 {
		t.Fatalf("expected 2 procedures, got %d", len(fs.Procedures))
	}
}

// [spec feature.workspace_symbols/A5] — a query matching nothing returns an
// empty result without error (also pins case-insensitive substring match
// and empty-query-returns-all over the index).
func TestWorkspaceIndex_SearchSymbols(t *testing.T) {
	dir := t.TempDir()

	path1 := writeTestFile(t, dir, "script1.srvscr", testSSLContent)
	path2 := writeTestFile(t, dir, "script2.srvscr", `:PROCEDURE FindItems;
:ENDPROC;

:PROCEDURE DeleteItem;
:ENDPROC;
`)

	wi := NewWorkspaceIndex(nil)
	close(wi.doneCh)

	wi.IndexFile(pathToURI(path1))
	wi.IndexFile(pathToURI(path2))

	// Search for all
	results := wi.SearchSymbols("", nil)
	if len(results) != 4 {
		t.Fatalf("expected 4 results for empty query, got %d", len(results))
	}

	// Search with filter
	results = wi.SearchSymbols("Get", nil)
	if len(results) != 1 {
		t.Fatalf("expected 1 result for 'Get', got %d", len(results))
	}
	if results[0].Name != "GetName" {
		t.Errorf("expected 'GetName', got %q", results[0].Name)
	}

	// Case insensitive
	results = wi.SearchSymbols("getname", nil)
	if len(results) != 1 {
		t.Fatalf("expected 1 result for case-insensitive search, got %d", len(results))
	}

	// No match
	results = wi.SearchSymbols("NonExistent", nil)
	if len(results) != 0 {
		t.Fatalf("expected 0 results, got %d", len(results))
	}

	// Search for "Item" should match FindItems and DeleteItem
	results = wi.SearchSymbols("Item", nil)
	if len(results) != 2 {
		t.Fatalf("expected 2 results for 'Item', got %d", len(results))
	}
}

// [spec feature.workspace_symbols/A3] — the index never contributes results
// for URIs that are open; open documents stay authoritative and duplicates
// are impossible.
func TestWorkspaceIndex_SearchSkipsOpenURIs(t *testing.T) {
	dir := t.TempDir()

	path1 := writeTestFile(t, dir, "open.srvscr", testSSLContent)
	path2 := writeTestFile(t, dir, "closed.srvscr", `:PROCEDURE Helper;
:ENDPROC;
`)

	uri1 := pathToURI(path1)
	uri2 := pathToURI(path2)

	wi := NewWorkspaceIndex(nil)
	close(wi.doneCh)

	wi.IndexFile(uri1)
	wi.IndexFile(uri2)

	// With open URI set, skip open file
	openURIs := map[string]struct{}{uri1: {}}
	results := wi.SearchSymbols("", openURIs)

	// Should only get results from closed.srvscr (1 procedure)
	if len(results) != 1 {
		t.Fatalf("expected 1 result (open file skipped), got %d", len(results))
	}
	if results[0].Name != "Helper" {
		t.Errorf("expected 'Helper', got %q", results[0].Name)
	}
}

// [spec feature.workspace_symbols/A6] — removed files drop out of search
// results (the didChangeWatchedFiles delete path calls RemoveFile).
func TestWorkspaceIndex_RemoveFile(t *testing.T) {
	dir := t.TempDir()
	path := writeTestFile(t, dir, "test.srvscr", testSSLContent)
	uri := pathToURI(path)

	wi := NewWorkspaceIndex(nil)
	close(wi.doneCh)

	wi.IndexFile(uri)
	if wi.FileCount() != 1 {
		t.Fatalf("expected 1 file, got %d", wi.FileCount())
	}

	wi.RemoveFile(uri)
	if wi.FileCount() != 0 {
		t.Fatalf("expected 0 files after removal, got %d", wi.FileCount())
	}

	results := wi.SearchSymbols("", nil)
	if len(results) != 0 {
		t.Fatalf("expected 0 results after removal, got %d", len(results))
	}
}

// [spec feature.workspace_symbols/A2] — on-disk files (not open anywhere)
// are indexed in the background and searchable; non-SSL files are ignored.
func TestWorkspaceIndex_BackgroundIndex(t *testing.T) {
	dir := t.TempDir()

	// Create subdirectories mimicking a STARLIMS workspace
	subdir := filepath.Join(dir, "Server Scripts", "TEST_CATEGORY")
	if err := os.MkdirAll(subdir, 0755); err != nil {
		t.Fatal(err)
	}

	writeTestFile(t, subdir, "SCRIPT1.srvscr", testSSLContent)
	writeTestFile(t, subdir, "SCRIPT2.srvscr", `:PROCEDURE RunTest;
:ENDPROC;
`)
	// Non-SSL file should be ignored
	writeTestFile(t, subdir, "notes.txt", "not an SSL file")

	wi := NewWorkspaceIndex([]string{pathToURI(dir)})
	wi.StartBackgroundIndex()

	// Wait for indexing to complete (with timeout)
	select {
	case <-wi.doneCh:
	case <-time.After(10 * time.Second):
		t.Fatal("background indexing timed out")
	}

	if wi.IsIndexing() {
		t.Error("expected indexing to be complete")
	}

	if wi.FileCount() != 2 {
		t.Fatalf("expected 2 indexed files, got %d", wi.FileCount())
	}

	results := wi.SearchSymbols("", nil)
	if len(results) != 3 { // GetName, SetValue, RunTest
		t.Fatalf("expected 3 procedures across 2 files, got %d", len(results))
	}
}

// [spec feature.workspace_symbols/A2] — all five SSL extensions are indexed.
func TestWorkspaceIndex_BackgroundIndex_MultipleExtensions(t *testing.T) {
	dir := t.TempDir()

	writeTestFile(t, dir, "a.srvscr", `:PROCEDURE ProcA; :ENDPROC;`)
	writeTestFile(t, dir, "b.ssl", `:PROCEDURE ProcB; :ENDPROC;`)
	writeTestFile(t, dir, "c.ssl.txt", `:PROCEDURE ProcC; :ENDPROC;`)
	writeTestFile(t, dir, "d.ds", `:PROCEDURE ProcD; :ENDPROC;`)
	writeTestFile(t, dir, "e.ds.txt", `:PROCEDURE ProcE; :ENDPROC;`)
	writeTestFile(t, dir, "f.go", `package main`) // should be ignored

	wi := NewWorkspaceIndex([]string{pathToURI(dir)})
	wi.StartBackgroundIndex()

	select {
	case <-wi.doneCh:
	case <-time.After(10 * time.Second):
		t.Fatal("background indexing timed out")
	}

	if wi.FileCount() != 5 {
		t.Fatalf("expected 5 indexed files (all SSL extensions), got %d", wi.FileCount())
	}
}

func TestWorkspaceIndex_ConcurrentAccess(t *testing.T) {
	dir := t.TempDir()

	// Create several files
	for i := 0; i < 10; i++ {
		name := filepath.Join(dir, "script"+string(rune('A'+i))+".srvscr")
		os.WriteFile(name, []byte(`:PROCEDURE Proc`+string(rune('A'+i))+`;
:ENDPROC;
`), 0644)
	}

	wi := NewWorkspaceIndex(nil)
	close(wi.doneCh)

	var wg sync.WaitGroup

	// Concurrent indexing
	for i := 0; i < 10; i++ {
		wg.Add(1)
		go func(idx int) {
			defer wg.Done()
			name := filepath.Join(dir, "script"+string(rune('A'+idx))+".srvscr")
			wi.IndexFile(pathToURI(name))
		}(i)
	}

	// Concurrent searching while indexing
	for i := 0; i < 5; i++ {
		wg.Add(1)
		go func() {
			defer wg.Done()
			wi.SearchSymbols("Proc", nil)
		}()
	}

	wg.Wait()

	if wi.FileCount() != 10 {
		t.Fatalf("expected 10 files after concurrent indexing, got %d", wi.FileCount())
	}
}

// [spec feature.workspace_symbols/A4] — indexed :CLASS files report their
// procedures as Method (6), scripts as Function (12).
func TestWorkspaceIndex_ClassSymbolKind(t *testing.T) {
	dir := t.TempDir()

	writeTestFile(t, dir, "script.srvscr", testSSLContent)
	writeTestFile(t, dir, "class.srvscr", testClassContent)

	wi := NewWorkspaceIndex(nil)
	close(wi.doneCh)

	wi.IndexFile(pathToURI(filepath.Join(dir, "script.srvscr")))
	wi.IndexFile(pathToURI(filepath.Join(dir, "class.srvscr")))

	results := wi.SearchSymbols("", nil)

	functionCount := 0
	methodCount := 0
	for _, r := range results {
		switch r.Kind {
		case 12: // SymbolKindFunction
			functionCount++
		case 6: // SymbolKindMethod
			methodCount++
		}
	}

	if functionCount != 2 {
		t.Errorf("expected 2 functions, got %d", functionCount)
	}
	if methodCount != 2 {
		t.Errorf("expected 2 methods (from class file), got %d", methodCount)
	}
}

func TestURIPathConversion(t *testing.T) {
	if runtime.GOOS == "windows" {
		t.Skip("Unix paths; the Windows cases are in uri_test.go")
	}
	tests := []struct {
		path string
	}{
		{"/home/user/project/test.srvscr"},
		{"/tmp/Server Scripts/CATEGORY/SCRIPT.srvscr"},
	}

	for _, tt := range tests {
		uri := pathToURI(tt.path)
		if !isValidFileURI(uri) {
			t.Errorf("pathToURI(%q) = %q, not a valid file URI", tt.path, uri)
		}

		roundTripped := uriToPath(uri)
		if roundTripped != tt.path {
			t.Errorf("round-trip failed: %q -> %q -> %q", tt.path, uri, roundTripped)
		}
	}
}

func TestURIToPath_NonFileURI(t *testing.T) {
	// Plain path should be returned as-is
	path := uriToPath("/some/path")
	if path != "/some/path" {
		t.Errorf("expected plain path returned as-is, got %q", path)
	}
}

func isValidFileURI(uri string) bool {
	return len(uri) > 7 && uri[:7] == "file://"
}

func TestIsSSLFile(t *testing.T) {
	tests := []struct {
		path string
		want bool
	}{
		{"test.srvscr", true},
		{"test.ssl", true},
		{"test.ssl.txt", true},
		{"test.ds", true},
		{"test.ds.txt", true},
		{"test.go", false},
		{"test.txt", false},
		{"TEST.SRVSCR", true}, // case-insensitive
		{"test.SSL", true},
	}

	for _, tt := range tests {
		if got := isSSLFile(tt.path); got != tt.want {
			t.Errorf("isSSLFile(%q) = %v, want %v", tt.path, got, tt.want)
		}
	}
}

// [spec feature.cross_file_resolution/A20]
func TestWorkspaceIndex_DispatchResolvesToClassOnly(t *testing.T) {
	// diag.execfunction_class_target (issue #143): true only when the
	// target has candidates and every candidate is a class file.
	dir := t.TempDir()
	scriptURI := pathToURI(writeTestFile(t, dir, "test.srvscr", testSSLContent))
	classURI := pathToURI(writeTestFile(t, dir, "myclass.srvscr", testClassContent))

	wi := NewWorkspaceIndex(nil)
	close(wi.doneCh)
	for _, uri := range []string{scriptURI, classURI} {
		if err := wi.IndexFile(uri); err != nil {
			t.Fatal(err)
		}
	}

	cases := []struct {
		target string
		want   bool
	}{
		// flat Script.Proc form landing in the class file
		{"myclass.GetField", true},
		// same form landing in an ordinary script
		{"test.GetName", false},
		// no candidates at all
		{"nosuch.Thing", false},
		// unique-procedure fallback into the class file: Cat.Sub may be a
		// script outside the workspace (the SSL runner runs it there)
		{"Cat.Sub.GetField", false},
		// the same fallback from two parts that name no class: Other may be
		// a script outside the workspace
		{"Other.GetField", false},
		// unique-procedure fallback into the ordinary script
		{"Cat.Sub.GetName", false},
	}
	for _, tc := range cases {
		if got := wi.DispatchResolvesToClassOnly(tc.target); got != tc.want {
			t.Errorf("DispatchResolvesToClassOnly(%q) = %v, want %v", tc.target, got, tc.want)
		}
	}
}

// [spec feature.workspace_symbols/A8] — copies of scripts under
// dot-directories below a root (.git, .history, .claude worktrees) are
// neither walked nor indexed from watcher events, so a procedure is never
// listed twice (issue #255).
func TestWorkspaceIndex_SkipsHiddenDirectories(t *testing.T) {
	dir := t.TempDir()
	writeTestFile(t, dir, "Main.ssl", ":PROCEDURE RunMain;\n:ENDPROC;\n")
	for _, hidden := range []string{".history", ".claude/worktrees/copy", ".git"} {
		sub := filepath.Join(dir, filepath.FromSlash(hidden))
		if err := os.MkdirAll(sub, 0o755); err != nil {
			t.Fatal(err)
		}
		writeTestFile(t, sub, "Main.ssl", ":PROCEDURE RunMain;\n:ENDPROC;\n")
	}

	wi := NewWorkspaceIndex([]string{pathToURI(dir)})
	wi.StartBackgroundIndex()
	select {
	case <-wi.doneCh:
	case <-time.After(10 * time.Second):
		t.Fatal("background indexing timed out")
	}

	if got := wi.FileCount(); got != 1 {
		t.Fatalf("expected only the root file to be indexed, got %d files", got)
	}
	if got := len(wi.SearchSymbols("RunMain", nil)); got != 1 {
		t.Fatalf("expected RunMain exactly once, got %d", got)
	}

	// Watcher events for a hidden copy are ignored.
	s := NewSSLServer()
	s.workspaceIndex = wi
	hiddenURI := pathToURI(filepath.Join(dir, ".history", "Main.ssl"))
	if !wi.InHiddenDir(hiddenURI) {
		t.Fatal("expected the .history copy to be recognized as hidden")
	}
	if wi.InHiddenDir(pathToURI(filepath.Join(dir, "Main.ssl"))) {
		t.Fatal("a root-level file is not hidden")
	}
	if err := s.handleDidChangeWatchedFiles(nil, &protocol.DidChangeWatchedFilesParams{
		Changes: []protocol.FileEvent{{URI: hiddenURI, Type: protocol.FileChangeTypeCreated}},
	}); err != nil {
		t.Fatal(err)
	}
	if got := wi.FileCount(); got != 1 {
		t.Fatalf("watcher event for a hidden copy must not index it, got %d files", got)
	}
}

// [spec feature.workspace_symbols/A5] — the request answers a query
// matching nothing with an empty list, not null.
func TestHandleWorkspaceSymbol_NoMatchIsAnEmptyList(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Core/A.srvscr", ":PROCEDURE Find;\n:ENDPROC;\n")
	got, err := s.handleWorkspaceSymbol(nopContext, &protocol.WorkspaceSymbolParams{Query: "zzzz"})
	if err != nil || got == nil || len(got) != 0 {
		t.Errorf("got %v, %v; want an empty list", got, err)
	}
}

// prefixAgrees, which builds no string, answers as the joined form did,
// for every short pair over a, b and '.'.
func TestPrefixAgrees_AsTheJoinedForm(t *testing.T) {
	var all []string
	var grow func(s string)
	grow = func(s string) {
		all = append(all, s)
		if len(s) < 4 {
			for _, c := range "ab." {
				grow(s + string(c))
			}
		}
	}
	grow("")
	joined := func(p, name string) bool {
		return len(p) <= len(name)+1 && (name + ".")[:len(p)] == p || len(p) > len(name) && p[:len(name)+1] == name+"."
	}
	for _, p := range all {
		for _, name := range all {
			if got, want := prefixAgrees(p, name), joined(p, name); got != want {
				t.Fatalf("prefixAgrees(%q, %q) = %v, want %v", p, name, got, want)
			}
		}
	}
}
