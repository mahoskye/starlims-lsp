package server

import (
	"bytes"
	"encoding/json"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"sync"
	"testing"
	"time"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// testClient drives a server through WrapperHandler, as glsp does, and
// collects the diagnostics it publishes.
type testClient struct {
	t         *testing.T
	s         *SSLServer
	w         *WrapperHandler
	mu        sync.Mutex
	published map[string][][]string // URI -> codes of each publish
	messages  []string              // window/showMessage notifications
	calls     chan string
	// settingsOf answers workspace/configuration, by scopeUri; nil when
	// the client does not announce it. asked lists the scopes asked for.
	settingsOf func(scope string) any
	asked      []string
}

// answer fills result as a client answers the server's request method.
func (c *testClient) answer(method string, params, result any) {
	p, ok := params.(protocol.ConfigurationParams)
	if !ok || method != string(protocol.ServerWorkspaceConfiguration) {
		return
	}
	c.mu.Lock()
	defer c.mu.Unlock()
	var answers []any
	for _, item := range p.Items {
		if item.Section == nil || *item.Section != "ssl" {
			c.t.Errorf("asked for section %v, want ssl", item.Section)
		}
		c.asked = append(c.asked, *item.ScopeURI)
		answers = append(answers, c.settingsOf(*item.ScopeURI))
	}
	raw, _ := json.Marshal(answers)
	if err := json.Unmarshal(raw, result); err != nil {
		c.t.Error(err)
	}
}

func newTestClient(t *testing.T) *testClient {
	t.Helper()
	s := NewSSLServer()
	c := &testClient{t: t, s: s, w: NewWrapperHandler(&s.handler, s), published: map[string][][]string{}, calls: make(chan string, 32)}
	t.Cleanup(func() { c.send("shutdown", nil) })
	return c
}

func (c *testClient) send(method string, params any) (any, error) {
	c.t.Helper()
	raw, err := json.Marshal(params)
	if err != nil {
		c.t.Fatal(err)
	}
	r, _, _, err := c.w.Handle(&glsp.Context{
		Method: method,
		Params: raw,
		Call: func(method string, params, result any) {
			c.answer(method, params, result)
			select {
			case c.calls <- method:
			default:
			}
		},
		Notify: func(notifyMethod string, params any) {
			c.mu.Lock()
			defer c.mu.Unlock()
			switch p := params.(type) {
			case protocol.PublishDiagnosticsParams:
				codes := []string{}
				for _, d := range p.Diagnostics {
					if d.Code != nil {
						if s, ok := d.Code.Value.(string); ok {
							codes = append(codes, s)
						}
					}
				}
				c.published[p.URI] = append(c.published[p.URI], codes)
			case protocol.ShowMessageParams:
				c.messages = append(c.messages, p.Message)
			default:
				_ = notifyMethod
			}
		},
	})
	return r, err
}

func (c *testClient) start(root string, options any) {
	c.t.Helper()
	params := map[string]any{"capabilities": map[string]any{}, "initializationOptions": options}
	if root != "" {
		params["rootUri"] = pathToURI(root)
	}
	if _, err := c.send("initialize", params); err != nil {
		c.t.Fatal(err)
	}
	if _, err := c.send("initialized", map[string]any{}); err != nil {
		c.t.Fatal(err)
	}
	if c.s.workspaceIndex != nil {
		<-c.s.workspaceIndex.doneCh
	}
}

func (c *testClient) open(uri, text string) {
	c.t.Helper()
	c.send("textDocument/didOpen", map[string]any{"textDocument": map[string]any{"uri": uri, "languageId": "ssl", "version": 1, "text": text}})
}

func (c *testClient) fileEvent(uri string, kind int) {
	c.t.Helper()
	c.send("workspace/didChangeWatchedFiles", map[string]any{"changes": []any{map[string]any{"uri": uri, "type": kind}}})
}

func (c *testClient) publishes(uri string) [][]string {
	c.mu.Lock()
	defer c.mu.Unlock()
	return append([][]string(nil), c.published[uri]...)
}

// lastCodes returns the codes of the last publish for uri, comma-joined.
func (c *testClient) lastCodes(uri string) string {
	all := c.publishes(uri)
	if len(all) == 0 {
		return "(never published)"
	}
	return strings.Join(all[len(all)-1], ",")
}

func (c *testClient) eventually(what string, ok func() bool) {
	c.t.Helper()
	for deadline := time.Now().Add(5 * time.Second); time.Now().Before(deadline); time.Sleep(5 * time.Millisecond) {
		if ok() {
			return
		}
	}
	c.t.Fatalf("timed out waiting: %s", what)
}

func captureServerLog(t *testing.T) *bytes.Buffer {
	t.Helper()
	old, buf := serverLog, &bytes.Buffer{}
	serverLog = buf
	t.Cleanup(func() { serverLog = old })
	return buf
}

func scriptDir(t *testing.T, root string) string {
	t.Helper()
	dir := filepath.Join(root, "Server Scripts", "Cat")
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatal(err)
	}
	return dir
}

func TestSettings_OneBadValueKeepsTheRest(t *testing.T) {
	// [spec feature.diagnostics_pipeline/A36]
	log := captureServerLog(t)
	s := NewSSLServer()
	s.applySettings(map[string]any{"ssl": map[string]any{
		"format":     map[string]any{"indentSize": "8", "maxLineLength": 2.5, "indentStyle": "space"},
		"inlayHints": "off",
		"diagnostics": map[string]any{
			"unusedVariables": true,
			"globals":         nil,
			"rules":           map[string]any{"prefer_exitcase": false, "keyword_uppercase": "error"},
		},
	}})

	defaults := DefaultSettings()
	if got := s.settings.Formatting; got.IndentSize != defaults.Formatting.IndentSize || got.MaxLineLength != defaults.Formatting.MaxLineLength || got.IndentStyle != "space" {
		t.Errorf("format settings = %+v, want the two bad values ignored and indentStyle applied", got)
	}
	if !s.settings.Diagnostics.CheckUnusedVars {
		t.Error("unusedVariables was discarded with the bad values")
	}
	if got := s.settings.Diagnostics.RuleOverrides; len(got) != 1 || got["keyword_uppercase"] != "error" {
		t.Errorf("rules = %v, want only the valid entry", got)
	}
	for _, want := range []string{
		`ssl.format.indentSize: expected a whole number, got "8"`,
		"ssl.format.maxLineLength: expected a whole number, got 2.5",
		`ssl.inlayHints: expected an object, got "off"`,
		"ssl.diagnostics.rules.prefer_exitcase: expected a string, got false",
	} {
		if !strings.Contains(log.String(), want) {
			t.Errorf("log lacks %q:\n%s", want, log)
		}
	}
}

func TestSettings_CountsOutsideTheirRangeAreIgnored(t *testing.T) {
	// [spec feature.diagnostics_pipeline/A36] — each count has the range
	// CONFIGURATION.md gives it; an indent of 0 spaces flattened every block.
	for _, format := range []map[string]any{
		{"indentStyle": "space", "indentSize": -2, "blankLinesBetweenProcs": -1, "maxLineLength": -5,
			"sql": map[string]any{"indentSize": -4, "maxLineLength": -1}},
		{"indentStyle": "space", "indentSize": 0, "blankLinesBetweenProcs": 50, "maxLineLength": 500,
			"sql": map[string]any{"indentSize": 9, "maxLineLength": 201}},
	} {
		log := captureServerLog(t)
		s := NewSSLServer()
		s.applySettings(map[string]any{"ssl": map[string]any{"format": format,
			"inlayHints": map[string]any{"minParameterCount": 0}}})
		want := DefaultSettings()
		got := s.settings
		if got.Formatting.IndentSize != want.Formatting.IndentSize ||
			got.Formatting.BlankLinesBetweenProcs != want.Formatting.BlankLinesBetweenProcs ||
			got.Formatting.MaxLineLength != want.Formatting.MaxLineLength ||
			got.Formatting.SQL.IndentSize != want.Formatting.SQL.IndentSize ||
			got.Formatting.SQL.MaxLineLength != want.Formatting.SQL.MaxLineLength ||
			got.InlayHints.MinParameterCount != want.InlayHints.MinParameterCount {
			t.Errorf("%v: values outside their range were applied: %+v", format, got.Formatting)
		}
		if n := strings.Count(log.String(), "setting ignored"); n != 6 {
			t.Errorf("%v: want 6 log lines, got %d:\n%s", format, n, log)
		}
		if format["indentStyle"] != got.Formatting.IndentStyle {
			t.Errorf("indentStyle beside them was dropped: %q", got.Formatting.IndentStyle)
		}
	}
}

// A count with no upper bound is refused when it is negative, and taken
// when it is 0 (the check off) or more; a negative one turned the check
// off without a word.
func TestSettings_NegativeOpenEndedCountsAreIgnored(t *testing.T) {
	names := []string{"maxBlockDepth", "maxProcedureCodeLines", "maxScriptCodeLines", "maxScriptProcedures", "maxScriptBytes"}
	read := func(s *SSLServer) []int {
		d := s.settings.Diagnostics
		return []int{d.MaxBlockDepth, d.MaxProcedureCodeLines, d.MaxScriptCodeLines, d.MaxScriptProcedures, d.MaxScriptBytes,
			s.settings.Formatting.MaxConsecutiveBlankLines}
	}
	settings := func(v int) map[string]any {
		diag := map[string]any{}
		for _, n := range names {
			diag[n] = v
		}
		return map[string]any{"ssl": map[string]any{"diagnostics": diag,
			"format": map[string]any{"maxConsecutiveBlankLines": v}}}
	}

	log := captureServerLog(t)
	s := NewSSLServer()
	want := read(s)
	s.applySettings(settings(-1))
	if got := read(s); !slices.Equal(got, want) {
		t.Errorf("negative counts were applied: %v, want %v", got, want)
	}
	if n := strings.Count(log.String(), "expected 0 or more, got -1"); n != 6 {
		t.Errorf("want 6 log lines, got %d:\n%s", n, log)
	}
	for _, v := range []int{0, 7} {
		s.applySettings(settings(v))
		if got := read(s); !slices.Equal(got, []int{v, v, v, v, v, v}) {
			t.Errorf("%d was not taken: %v", v, got)
		}
	}
}

func TestDidClose_ClearsDiagnostics(t *testing.T) {
	// [spec feature.diagnostics_pipeline/A37]
	c := newTestClient(t)
	c.start("", nil)
	const uri = "file:///a.ssl"
	c.open(uri, ":IF bReady;\n")
	if got := c.lastCodes(uri); !strings.Contains(got, "unclosed_block") {
		t.Fatalf("expected an unclosed_block on open, got %q", got)
	}
	c.send("textDocument/didClose", map[string]any{"textDocument": map[string]any{"uri": uri}})
	if got := c.lastCodes(uri); got != "" {
		t.Errorf("diagnostics after close = %q, want none", got)
	}
}

func TestDiagnostics_FollowTheWorkspace(t *testing.T) {
	// [spec feature.diagnostics_pipeline/A35]
	old := refreshDelay
	refreshDelay = 10 * time.Millisecond
	t.Cleanup(func() { refreshDelay = old })

	root := t.TempDir()
	dir := scriptDir(t, root)
	target := pathToURI(filepath.Join(dir, "Target.srvscr"))
	writeTestFile(t, dir, "Target.srvscr", ":CLASS Target;\n:PROCEDURE Go;\n:ENDPROC;\n")
	caller := pathToURI(filepath.Join(dir, "Caller.srvscr"))
	other := pathToURI(filepath.Join(dir, "Other.srvscr"))

	// The document is open before the index exists.
	release := make(chan struct{})
	var closeOnce sync.Once
	releaseNow := func() { closeOnce.Do(func() { close(release) }) }
	indexFileHook = func(string) { <-release }
	t.Cleanup(func() { indexFileHook = nil })

	c := newTestClient(t)
	// Register AFTER newTestClient(t) so LIFO t.Cleanup unblocks the
	// background index goroutine BEFORE shutdown waits for it.
	t.Cleanup(releaseNow)
	params := map[string]any{"capabilities": map[string]any{}, "rootUri": pathToURI(root)}
	c.send("initialize", params)
	c.send("initialized", map[string]any{})
	c.open(caller, "vResult := ExecFunction(\"Cat.Target.Go\", {});\n")
	c.open(other, "nTotal := 1;\n")
	if got := c.lastCodes(caller); got != "" {
		t.Fatalf("diagnostics before indexing = %q, want none", got)
	}

	releaseNow()
	c.eventually("the class target to be reported once indexed", func() bool {
		return c.lastCodes(caller) == "execfunction_class_target"
	})

	// The class becomes a script on disk: the report goes away.
	writeTestFile(t, dir, "Target.srvscr", ":PROCEDURE Go;\n:ENDPROC;\n")
	c.fileEvent(target, 2)
	c.eventually("the report to be withdrawn", func() bool { return c.lastCodes(caller) == "" })

	if got := len(c.publishes(other)); got != 1 {
		t.Errorf("a document no change concerns was published %d times, want 1", got)
	}
}

func TestWorkspaceIndex_SymlinkedRoot(t *testing.T) {
	// [spec feature.workspace_symbols/A10]
	root := t.TempDir()
	writeTestFile(t, scriptDir(t, root), "Lib.srvscr", ":PROCEDURE Calc;\n:ENDPROC;\n")
	if err := os.MkdirAll(filepath.Join(root, ".history"), 0o755); err != nil {
		t.Fatal(err)
	}
	writeTestFile(t, filepath.Join(root, ".history"), "Lib.srvscr", ":PROCEDURE Calc;\n:ENDPROC;\n")
	link := filepath.Join(t.TempDir(), "link")
	if err := os.Symlink(root, link); err != nil {
		t.Skipf("symbolic links unavailable: %v", err)
	}

	for _, rootURI := range []string{pathToURI(link), pathToURI(link) + "/", pathToURI(root)} {
		wi := NewWorkspaceIndex([]string{rootURI})
		wi.StartBackgroundIndex()
		<-wi.doneCh
		got := wi.SearchSymbols("Calc", nil)
		if len(got) != 1 {
			t.Errorf("root %s: %d symbols, want 1", rootURI, len(got))
			continue
		}
		if prefix := strings.TrimSuffix(rootURI, "/") + "/"; !strings.HasPrefix(got[0].URI, prefix) {
			t.Errorf("symbol URI %s is not below the root the client named, %s", got[0].URI, prefix)
		}
	}
}

func TestDeletedDirectory_RemovesItsFiles(t *testing.T) {
	// [spec feature.workspace_symbols/A11]
	root := t.TempDir()
	dir := scriptDir(t, root)
	writeTestFile(t, dir, "Lib.srvscr", ":PROCEDURE CalcLib;\n:ENDPROC;\n")
	beside := filepath.Join(root, "Server Scripts", "Cat2")
	if err := os.MkdirAll(beside, 0o755); err != nil {
		t.Fatal(err)
	}
	writeTestFile(t, beside, "Keep.srvscr", ":PROCEDURE CalcKeep;\n:ENDPROC;\n")

	c := newTestClient(t)
	c.start(root, nil)
	if got := c.s.workspaceIndex.FileCount(); got != 2 {
		t.Fatalf("indexed %d files, want 2", got)
	}
	c.fileEvent(pathToURI(dir), 3)
	got := c.s.workspaceIndex.SearchSymbols("Calc", nil)
	if len(got) != 1 || got[0].Name != "CalcKeep" {
		t.Errorf("symbols after deleting Cat = %+v, want only CalcKeep", got)
	}
}

func TestRename_ClosedFileWithByteOrderMark(t *testing.T) {
	// [spec feature.rename/A32] [spec feature.references/A25]
	root := t.TempDir()
	dir := scriptDir(t, root)
	writeTestFile(t, dir, "Lib.srvscr", "\uFEFF:PROCEDURE Calc;\n:RETURN 1;\n:ENDPROC;\n")
	writeTestFile(t, dir, "Second.srvscr", "\uFEFFvX := ExecFunction(\"Cat.Lib.Calc\", {1});\n")
	lib, second := pathToURI(filepath.Join(dir, "Lib.srvscr")), pathToURI(filepath.Join(dir, "Second.srvscr"))
	main := pathToURI(filepath.Join(dir, "Main.srvscr"))

	c := newTestClient(t)
	c.start(root, nil)
	c.open(main, "vX := ExecFunction(\"Cat.Lib.Calc\", {1});\n")
	at := map[string]any{"textDocument": map[string]any{"uri": main}, "position": map[string]any{"line": 0, "character": 30}}

	at["newName"] = "CalcTax"
	r, err := c.send("textDocument/rename", at)
	if err != nil {
		t.Fatal(err)
	}
	edit := r.(*protocol.WorkspaceEdit)
	want := map[string][2]uint32{lib: {11, 15}, second: {28, 32}, main: {28, 32}}
	for uri, span := range want {
		edits := edit.Changes[uri]
		if len(edits) != 1 || edits[0].Range.Start.Character != span[0] || edits[0].Range.End.Character != span[1] {
			t.Errorf("%s: edits %+v, want one at %v", uri, edits, span)
		}
	}

	at["context"] = map[string]any{"includeDeclaration": true}
	r, err = c.send("textDocument/references", at)
	if err != nil {
		t.Fatal(err)
	}
	// A dispatch site is reported as its whole target string.
	starts := map[string]uint32{lib: 11, second: 20, main: 20}
	locations := r.([]protocol.Location)
	if len(locations) != len(starts) {
		t.Errorf("%d references, want %d: %+v", len(locations), len(starts), locations)
	}
	for _, loc := range locations {
		if loc.Range.Start.Character != starts[loc.URI] {
			t.Errorf("reference in %s at %d, want %d", loc.URI, loc.Range.Start.Character, starts[loc.URI])
		}
	}
}

func TestDidChange_SameVersionIsParsedAgain(t *testing.T) {
	c := newTestClient(t)
	c.start("", nil)
	const uri = "file:///a.ssl"
	c.open(uri, ":IF bReady;\n")
	c.send("textDocument/didChange", map[string]any{
		"textDocument":   map[string]any{"uri": uri, "version": 1},
		"contentChanges": []any{map[string]any{"text": "nTotal := 1;\n"}},
	})
	if got := c.lastCodes(uri); got != "" {
		t.Errorf("diagnostics = %q, want those of the new text (none)", got)
	}
}

func TestPositionOffset_PastTheEndOfACRLFLine(t *testing.T) {
	const content = "a := 1;\r\nb := 2;\r\n"
	if got := positionOffset(content, 0, 99); got != 7 {
		t.Errorf("offset = %d, want 7: before the line ending, not inside it", got)
	}
	if got := positionOffset(content, 1, 2); got != 11 {
		t.Errorf("offset on line 2 = %d, want 11", got)
	}
}

func TestColonCompletion_AtLineStart(t *testing.T) {
	items := keywordCompletionsForColonTrigger(protocol.Position{Line: 3})
	if len(items) == 0 {
		t.Fatal("no items")
	}
	r := items[0].TextEdit.(protocol.TextEdit).Range
	if r.Start != (protocol.Position{Line: 3}) || r.End != r.Start {
		t.Errorf("range = %+v, want empty at the cursor", r)
	}
}

func TestLifecycle(t *testing.T) {
	c := newTestClient(t)
	for _, method := range []string{MethodTextDocumentInlayHint, MethodLexicalTokens, MethodSyntaxTree, MethodCallGraph, MethodWorkspaceDiagnostics} {
		if _, err := c.send(method, map[string]any{}); err == nil {
			t.Errorf("%s was answered before initialize", method)
		}
	}

	// No watcher for a client that does not say it accepts one.
	c.start(t.TempDir(), nil)
	select {
	case method := <-c.calls:
		t.Errorf("unexpected %s", method)
	case <-time.After(50 * time.Millisecond):
	}

	early := newTestClient(t)
	early.start("", nil)
	early.send("exit", nil)
	if !early.s.exitedEarly {
		t.Error("exit without shutdown was not recorded")
	}
	c.send("shutdown", nil)
	c.send("exit", nil)
	if c.s.exitedEarly {
		t.Error("exit after shutdown was taken for an early exit")
	}
}
