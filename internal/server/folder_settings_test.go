package server

import (
	"slices"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

const twoStyles = ":DECLARE sA;\nsA:=\"x\";\nsA := nB;\n"

// startFolders starts a client that answers workspace/configuration over
// the folders, with an undeclared-variable check in initializationOptions.
func startFolders(t *testing.T, options any, folders ...string) *testClient {
	c := newTestClient(t)
	var list []any
	for _, f := range folders {
		list = append(list, map[string]any{"uri": f, "name": f})
	}
	c.settingsOf = func(string) any { return nil }
	if _, err := c.send("initialize", map[string]any{
		"capabilities":          map[string]any{"workspace": map[string]any{"configuration": true, "inlayHint": map[string]any{"refreshSupport": true}}},
		"workspaceFolders":      list,
		"initializationOptions": options,
	}); err != nil {
		t.Fatal(err)
	}
	return c
}

// answers replaces what the client says from now on.
func (c *testClient) answers(of func(scope string) any) {
	c.mu.Lock()
	defer c.mu.Unlock()
	c.settingsOf = of
}

func (c *testClient) askedFor(scope string) bool {
	c.mu.Lock()
	defer c.mu.Unlock()
	return slices.Contains(c.asked, scope)
}

func undeclared(on bool) map[string]any {
	return map[string]any{"diagnostics": map[string]any{"undeclaredVariables": on}}
}

// [spec feature.diagnostics_pipeline/A50] [spec feature.diagnostics_pipeline/A51]
// [spec feature.diagnostics_pipeline/A52] Each folder's documents are
// checked and formatted by that folder's settings; a folder answered with
// null keeps the ones of initializationOptions; a change is asked for again.
func TestFolderSettings_EachDocumentGoesByItsFolder(t *testing.T) {
	captureServerLog(t)
	on, off, null := pathToURI(t.TempDir()), pathToURI(t.TempDir()), pathToURI(t.TempDir())
	c := startFolders(t, map[string]any{"ssl": map[string]any{"diagnostics": map[string]any{"undeclaredVariables": true}, "format": map[string]any{"operatorSpacing": false}}}, on, off, null)
	c.answers(func(scope string) any {
		switch scope {
		case on:
			return map[string]any{"diagnostics": map[string]any{"undeclaredVariables": true}, "format": map[string]any{"operatorSpacing": true}}
		case off:
			return undeclared(false)
		}
		return nil
	})
	if _, err := c.send("initialized", map[string]any{}); err != nil {
		t.Fatal(err)
	}
	for _, folder := range []string{on, off, null} {
		c.open(folder+"/A.ssl", twoStyles)
	}
	has := func(folder string) bool { return strings.Contains(c.lastCodes(folder+"/A.ssl"), "undeclared_variable") }
	c.eventually("each folder's own check", func() bool { return has(on) && !has(off) && has(null) })

	formatted := func(folder string) string {
		r, err := c.send("textDocument/formatting", map[string]any{"textDocument": map[string]any{"uri": folder + "/A.ssl"}, "options": map[string]any{"tabSize": 4, "insertSpaces": false}})
		if err != nil {
			t.Fatal(err)
		}
		edits, _ := r.([]protocol.TextEdit)
		return applyProtocolEdits(twoStyles, edits)
	}
	if got := formatted(on); !strings.Contains(got, `sA := "x"`) {
		t.Errorf("a folder with operator spacing: %q", got)
	}
	if got := formatted(null); !strings.Contains(got, `sA:="x"`) {
		t.Errorf("a folder answered with null goes by initializationOptions: %q", got)
	}

	// The settings changed: the notification need not carry them.
	c.answers(func(scope string) any { return undeclared(scope == off) })
	c.send("workspace/didChangeConfiguration", map[string]any{"settings": nil})
	c.eventually("the settings asked for again", func() bool { return !has(on) && has(off) && !has(null) })
}

// [spec feature.diagnostics_pipeline/A52] A folder added is asked for, and
// one removed leaves its documents to be asked for by themselves.
func TestFolderSettings_AFolderAddedAndRemoved(t *testing.T) {
	first, second := pathToURI(t.TempDir()), pathToURI(t.TempDir())
	doc := second + "/A.ssl"
	c := startFolders(t, nil, first)
	c.send("initialized", map[string]any{})
	c.answers(func(scope string) any { return undeclared(scope == second) })
	c.open(doc, twoStyles)
	c.eventually("a document outside every folder is asked for", func() bool { return c.askedFor(doc) })
	has := func() bool { return strings.Contains(c.lastCodes(doc), "undeclared_variable") }

	change := func(added, removed []any) {
		c.send("workspace/didChangeWorkspaceFolders", map[string]any{"event": map[string]any{"added": added, "removed": removed}})
	}
	folder := []any{map[string]any{"uri": second, "name": "second"}}
	change(folder, []any{})
	c.eventually("the added folder's settings", has)
	change([]any{}, folder)
	c.eventually("the removed folder's settings gone", func() bool { return !has() })
}

// [spec feature.diagnostics_pipeline/A50] The innermost folder counts, and a
// folder whose name another's begins is not that one.
func TestFolderSettings_TheInnermostFolder(t *testing.T) {
	s := NewSSLServer()
	s.rootURIs = []string{"file:///w/app", "file:///w/app/sub", "file:///w/application"}
	for uri, want := range map[string]string{
		"file:///w/app/A.ssl":         "file:///w/app",
		"file:///w/app/sub/A.ssl":     "file:///w/app/sub",
		"file:///w/application/A.ssl": "file:///w/application",
		"file:///w/apple/A.ssl":       "file:///w/apple/A.ssl",
	} {
		if got := s.settingsScope(uri); got != want {
			t.Errorf("%s: scope %s, want %s", uri, got, want)
		}
	}
}

// [spec feature.diagnostics_pipeline/A52] An answer that comes after a later
// question was asked is out of date, and one the client refused, or gave
// to other questions than were asked, changes nothing.
func TestFolderSettings_LateAndMissingAnswers(t *testing.T) {
	s := NewSSLServer()
	s.folders.ask, s.rootURIs = true, []string{"file:///w"}
	doc := "file:///w/A.ssl"
	s.folders.asked["file:///w"] = 2
	s.takeSettings(nopContext, 2, []string{"file:///w"}, []any{undeclared(true)})
	s.takeSettings(nopContext, 1, []string{"file:///w"}, []any{undeclared(false)})
	s.takeSettings(nopContext, 2, []string{"file:///w"}, nil)
	if !s.settingsFor(doc).Diagnostics.CheckUndeclaredVars || s.settings.Diagnostics.CheckUndeclaredVars {
		t.Error("want the second answer in force for the folder, and the session's settings as they were")
	}
}

// [spec feature.diagnostics_pipeline/A53] A client that does not announce
// workspace.configuration is never asked.
func TestFolderSettings_NotAskedWithoutTheCapability(t *testing.T) {
	root := t.TempDir()
	c := newTestClient(t)
	c.settingsOf = func(string) any { return undeclared(true) }
	c.start(root, map[string]any{"ssl": undeclared(false)})
	doc := pathToURI(root) + "/A.ssl"
	c.open(doc, twoStyles)
	c.send("workspace/didChangeConfiguration", map[string]any{"settings": map[string]any{"ssl": undeclared(true)}})
	// A question leaves on a goroutine of its own, so the client may not
	// have it yet; the server counts it before the handler returns.
	c.s.mu.Lock()
	count := c.s.folders.count
	c.s.mu.Unlock()
	if count != 0 {
		t.Errorf("asked for settings %d times, want none", count)
	}
	if !strings.Contains(c.lastCodes(doc), "undeclared_variable") {
		t.Errorf("the settings sent hold for every document, got %s", c.lastCodes(doc))
	}
}
