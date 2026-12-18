package server

import (
	"encoding/json"
	"os"
	"path/filepath"
	"strings"
	"sync"
	"testing"
	"time"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// A client need not spell a file's address as the server does, and it
// knows its documents by its own spelling: an answer that names an open
// document under another one names, to that client, a file it does not
// have. The tests here speak to the server as such a client does, through
// the wrapper every message passes.

// spellingClient is a client that leaves parentheses unescaped and writes
// its escapes in lower case.
type spellingClient struct {
	t *testing.T
	w *WrapperHandler
	// notes holds the params of every notification received, as JSON.
	mu    sync.Mutex
	notes []string
}

func (c *spellingClient) received() []string {
	c.mu.Lock()
	defer c.mu.Unlock()
	return append([]string(nil), c.notes...)
}

func (c *spellingClient) send(method string, params any) string {
	c.t.Helper()
	raw, err := json.Marshal(params)
	if err != nil {
		c.t.Fatal(err)
	}
	r, validMethod, validParams, err := c.w.Handle(&glsp.Context{
		Method: method,
		Params: raw,
		Call:   func(string, any, any) {},
		Notify: func(_ string, params any) {
			encoded, err := json.Marshal(params)
			if err != nil {
				c.t.Fatal(err)
			}
			c.mu.Lock()
			defer c.mu.Unlock()
			c.notes = append(c.notes, string(encoded))
		},
	})
	if err != nil || !validMethod || !validParams {
		c.t.Fatalf("%s: (%v, %v, %v)", method, validMethod, validParams, err)
	}
	encoded, err := json.Marshal(r)
	if err != nil {
		c.t.Fatal(err)
	}
	return string(encoded)
}

func (c *spellingClient) open(uri, text string) {
	c.t.Helper()
	c.send("textDocument/didOpen", map[string]any{"textDocument": map[string]any{"uri": uri, "languageId": "ssl", "version": 1, "text": text}})
}

func at(uri string, line, character int) map[string]any {
	return map[string]any{
		"textDocument": map[string]any{"uri": uri},
		"position":     map[string]any{"line": line, "character": character},
	}
}

const spellingHelpers = ":PROCEDURE Total;\n:PARAMETERS nA, nB;\n:RETURN nA + nB;\n:ENDPROC;\n"

const spellingCaller = ":DECLARE nR;\nnR := ExecFunction(\"Helpers.Total\", {1, 2});\nnR := nR AND 1;\n:RETURN DoProc(\"Gone\");\n"

// spellingWorkspace writes two scripts into a folder whose name holds a
// space, an accent and parentheses, starts a server on it, and returns the
// client with its own spelling and the server's spelling of each file.
func spellingWorkspace(t *testing.T) (c *spellingClient, callerOwn, helpersOwn, callerServer, helpersServer string) {
	t.Helper()
	root := t.TempDir()
	dir := filepath.Join(root, "Ordres été (1)")
	if err := os.MkdirAll(dir, 0o755); err != nil {
		t.Fatal(err)
	}
	for name, text := range map[string]string{"Caller.ssl": spellingCaller, "Helpers.ssl": spellingHelpers} {
		if err := os.WriteFile(filepath.Join(dir, name), []byte(text), 0o644); err != nil {
			t.Fatal(err)
		}
	}
	callerServer = pathToURI(filepath.Join(dir, "Caller.ssl"))
	helpersServer = pathToURI(filepath.Join(dir, "Helpers.ssl"))
	own := func(server string) string {
		spelled := strings.NewReplacer("%28", "(", "%29", ")", "%C3%A9", "%c3%a9").Replace(server)
		if spelled == server || canonicalURI(spelled) != server {
			t.Fatalf("the client's spelling %q must differ from %q and name the same file", spelled, server)
		}
		return spelled
	}
	callerOwn, helpersOwn = own(callerServer), own(helpersServer)

	s := NewSSLServer()
	c = &spellingClient{t: t, w: NewWrapperHandler(&s.handler, s)}
	t.Cleanup(func() { c.send("shutdown", nil) })
	c.send("initialize", map[string]any{"capabilities": map[string]any{}, "rootUri": pathToURI(root)})
	c.send("initialized", map[string]any{})
	<-s.workspaceIndex.doneCh
	return c, callerOwn, helpersOwn, callerServer, helpersServer
}

// wantSpelling fails when answer names the file under the wrong spelling,
// or does not name it at all.
func wantSpelling(t *testing.T, what, answer, want, never string) {
	t.Helper()
	if strings.Contains(answer, never) {
		t.Errorf("%s names the file as %s:\n%s", what, never, answer)
	}
	if !strings.Contains(answer, want) {
		t.Errorf("%s does not name %s:\n%s", what, want, answer)
	}
}

func TestClientSpelling_AnOpenDocumentKeepsTheClientsOwn(t *testing.T) {
	// [spec feature.cross_file_resolution/A31]
	c, callerOwn, helpersOwn, callerServer, helpersServer := spellingWorkspace(t)
	c.open(callerOwn, spellingCaller)
	c.open(helpersOwn, spellingHelpers)

	// The problems of each document are published under the address the
	// client opened it with.
	notes := c.received()
	if len(notes) != 2 {
		t.Fatalf("want one publish per opened document, got %v", notes)
	}
	wantSpelling(t, "publishDiagnostics", notes[0], `"uri":"`+callerOwn+`"`, callerServer)
	wantSpelling(t, "publishDiagnostics", notes[1], `"uri":"`+helpersOwn+`"`, helpersServer)

	for what, answer := range map[string]string{
		"definition":      c.send("textDocument/definition", at(callerOwn, 1, 30)),
		"references":      c.send("textDocument/references", map[string]any{"textDocument": map[string]any{"uri": helpersOwn}, "position": map[string]any{"line": 0, "character": 12}, "context": map[string]any{"includeDeclaration": true}}),
		"workspaceSymbol": c.send("workspace/symbol", map[string]any{"query": "Total"}),
		"callGraph":       c.send(MethodCallGraph, map[string]any{}),
		"lexicalTokens":   c.send(MethodLexicalTokens, map[string]any{"textDocument": map[string]any{"uri": helpersOwn}}),
		"syntaxTree":      c.send(MethodSyntaxTree, map[string]any{"textDocument": map[string]any{"uri": helpersOwn}}),
	} {
		wantSpelling(t, what, answer, helpersOwn, helpersServer)
	}

	// An edit is keyed by the client's spelling: the key is how the client
	// finds the buffer to change.
	var rename struct {
		Changes map[string][]any `json:"changes"`
	}
	answer := c.send("textDocument/rename", map[string]any{"textDocument": map[string]any{"uri": helpersOwn}, "position": map[string]any{"line": 0, "character": 12}, "newName": "Sum"})
	if err := json.Unmarshal([]byte(answer), &rename); err != nil {
		t.Fatal(err)
	}
	if len(rename.Changes) != 2 || len(rename.Changes[helpersOwn]) != 1 || len(rename.Changes[callerOwn]) != 1 {
		t.Errorf("rename must edit both documents under the client's spelling:\n%s", answer)
	}
	fixes := c.send("textDocument/codeAction", map[string]any{
		"textDocument": map[string]any{"uri": callerOwn},
		"range":        map[string]any{"start": map[string]any{"line": 2, "character": 0}, "end": map[string]any{"line": 2, "character": 14}},
		"context":      map[string]any{"diagnostics": []any{}},
	})
	wantSpelling(t, "codeAction", fixes, `"changes":{"`+callerOwn+`"`, callerServer)

	// The graph's ids are built from the address: the file's own, a
	// procedure's, and a missing procedure's of that file.
	var graph CallGraphResult
	if err := json.Unmarshal([]byte(c.send(MethodCallGraph, map[string]any{"textDocument": map[string]any{"uri": callerOwn}})), &graph); err != nil {
		t.Fatal(err)
	}
	for _, id := range []string{callerOwn, helpersOwn, helpersOwn + "#total", "unresolved:" + callerOwn + "#gone"} {
		if nodeByID(graph.Nodes, id) == nil {
			t.Errorf("no node %s in %+v", id, graph.Nodes)
		}
	}
	for _, e := range graph.Edges {
		if e.From != callerOwn || e.Location.URI != callerOwn || (e.To != helpersOwn+"#total" && e.To != "unresolved:"+callerOwn+"#gone") {
			t.Errorf("edge not in the client's spelling: %+v", e)
		}
	}

	// Closing ends it with the problems cleared under the same address.
	c.send("textDocument/didClose", map[string]any{"textDocument": map[string]any{"uri": callerOwn}})
	notes = c.received()
	if len(notes) != 3 {
		t.Fatalf("want one publish on close, got %v", notes[2:])
	}
	wantSpelling(t, "publishDiagnostics on close", notes[2], `"uri":"`+callerOwn+`"`, callerServer)
}

func TestClientSpelling_AFileTheClientNeverNamedKeepsTheServers(t *testing.T) {
	// [spec feature.cross_file_resolution/A31]
	c, callerOwn, helpersOwn, callerServer, helpersServer := spellingWorkspace(t)
	c.open(callerOwn, spellingCaller)

	// Helpers is not open: the client has no spelling for it.
	wantSpelling(t, "definition", c.send("textDocument/definition", at(callerOwn, 1, 30)), helpersServer, helpersOwn)
	wantSpelling(t, "workspaceSymbol", c.send("workspace/symbol", map[string]any{"query": "Total"}), helpersServer, helpersOwn)

	// Once closed, a document is a file like any other again.
	c.send("textDocument/didClose", map[string]any{"textDocument": map[string]any{"uri": callerOwn}})
	wantSpelling(t, "callGraph after close", c.send(MethodCallGraph, map[string]any{}), callerServer, callerOwn)
}

func TestClientSpelling_TextThatHoldsTheAddressIsNotTheAddress(t *testing.T) {
	// [spec feature.cross_file_resolution/A31]
	c, callerOwn, _, callerServer, _ := spellingWorkspace(t)
	// The document's own address, in the server's spelling, as its text:
	// a string of the code, and what a format puts back.
	text := "sPath:=\"" + callerServer + "\";\n"
	c.open(callerOwn, text)

	var edits []protocol.TextEdit
	answer := c.send("textDocument/formatting", map[string]any{"textDocument": map[string]any{"uri": callerOwn}, "options": map[string]any{"tabSize": 4, "insertSpaces": false}})
	if err := json.Unmarshal([]byte(answer), &edits); err != nil {
		t.Fatal(err)
	}
	if got := applyProtocolEdits(text, edits); len(edits) == 0 || !strings.Contains(got, "sPath := \""+callerServer+"\";") {
		t.Errorf("formatting changed the text of the code:\n%s", got)
	}
	var tokens LexicalTokensResult
	if err := json.Unmarshal([]byte(c.send(MethodLexicalTokens, map[string]any{"textDocument": map[string]any{"uri": callerOwn}})), &tokens); err != nil {
		t.Fatal(err)
	}
	if tokens.URI != callerOwn {
		t.Errorf("lexicalTokens uri = %s, want %s", tokens.URI, callerOwn)
	}
}

func TestClientSpelling_DriveLetterAsTheClientWritesIt(t *testing.T) {
	// [spec feature.cross_file_resolution/A31]
	// A Windows address with the drive in upper case and its colon as it
	// is: neither is the server's spelling, on any system.
	const own = "file:///C:/Server%20Scripts/Orders%20(old).ssl"
	if canonicalURI(own) == own {
		t.Fatalf("%s must not be the canonical spelling", own)
	}
	s := NewSSLServer()
	c := &spellingClient{t: t, w: NewWrapperHandler(&s.handler, s)}
	c.send("initialize", map[string]any{"capabilities": map[string]any{}})
	c.send("initialized", map[string]any{})
	c.open(own, ":PROCEDURE Run;\n:RETURN DoProc(\"Run\") AND 1;\n:ENDPROC;\n")

	notes := c.received()
	if len(notes) != 1 || !strings.Contains(notes[0], `"uri":"`+own+`"`) {
		t.Errorf("problems published as %v, want under %s", notes, own)
	}
	for what, answer := range map[string]string{
		"definition": c.send("textDocument/definition", at(own, 1, 16)),
		"references": c.send("textDocument/references", map[string]any{"textDocument": map[string]any{"uri": own}, "position": map[string]any{"line": 0, "character": 12}, "context": map[string]any{"includeDeclaration": true}}),
		"rename":     c.send("textDocument/rename", map[string]any{"textDocument": map[string]any{"uri": own}, "position": map[string]any{"line": 0, "character": 12}, "newName": "Go"}),
	} {
		wantSpelling(t, what, answer, `"`+own+`"`, canonicalURI(own))
	}
}

func TestClientSpelling_ProblemsPublishedLaterKeepIt(t *testing.T) {
	// [spec feature.cross_file_resolution/A31]
	// The problems that follow a change in another file are sent with no
	// request under way, and name the document as the client does too.
	old := refreshDelay
	refreshDelay = 10 * time.Millisecond
	t.Cleanup(func() { refreshDelay = old })

	c, callerOwn, _, callerServer, _ := spellingWorkspace(t)
	root := filepath.Dir(filepath.Dir(uriToPath(callerServer)))
	dir := scriptDir(t, root)
	target := pathToURI(filepath.Join(dir, "Target.srvscr"))
	writeTestFile(t, dir, "Target.srvscr", ":PROCEDURE Go;\n:ENDPROC;\n")
	c.send("workspace/didChangeWatchedFiles", map[string]any{"changes": []any{map[string]any{"uri": target, "type": 1}}})
	c.open(callerOwn, "vResult := ExecFunction(\"Cat.Target.Go\", {});\n")

	// The script becomes a class on disk: the open document gets a report.
	writeTestFile(t, dir, "Target.srvscr", ":CLASS Target;\n:PROCEDURE Go;\n:ENDPROC;\n")
	c.send("workspace/didChangeWatchedFiles", map[string]any{"changes": []any{map[string]any{"uri": target, "type": 2}}})
	var report string
	for deadline := time.Now().Add(5 * time.Second); report == "" && time.Now().Before(deadline); time.Sleep(5 * time.Millisecond) {
		for _, note := range c.received() {
			if strings.Contains(note, "execfunction_class_target") {
				report = note
			}
		}
	}
	if report == "" {
		t.Fatalf("no report after the target became a class: %v", c.received())
	}
	wantSpelling(t, "the later publish", report, `"uri":"`+callerOwn+`"`, callerServer)
}

func TestClientSpelling_OnlyAnAddressIsRespelled(t *testing.T) {
	// [spec feature.cross_file_resolution/A31]
	const canonical, own = "file:///x/a%28b%29.ssl", "file:///x/a(b).ssl"
	s := NewSSLServer()
	s.rememberSpelling(canonical, own)

	in := map[string]any{
		"uri":     canonical,
		"changes": map[string]any{canonical: []any{map[string]any{"newText": canonical}}},
		"id":      canonical + "#run",
		"to":      "unresolved:" + canonical + "#gone",
		"label":   "see " + canonical,
		"other":   "file:///x/other.ssl",
		"target":  "unresolved:" + canonical,
	}
	encoded, err := json.Marshal(s.inClientSpelling(in))
	if err != nil {
		t.Fatal(err)
	}
	want, _ := json.Marshal(map[string]any{
		"uri":     own,
		"changes": map[string]any{own: []any{map[string]any{"newText": canonical}}},
		"id":      own + "#run",
		"to":      "unresolved:" + own + "#gone",
		"label":   "see " + canonical,
		"other":   "file:///x/other.ssl",
		"target":  "unresolved:" + canonical,
	})
	if string(encoded) != string(want) {
		t.Errorf("respelled:\n%s\nwant:\n%s", encoded, want)
	}

	// A document opened under the server's own spelling records nothing,
	// and an answer then goes out as the value the handler returned.
	s.rememberSpelling(canonical, canonical)
	if out, same := s.inClientSpelling(in).(map[string]any); !same || out["uri"] != canonical {
		t.Errorf("with nothing to respell the answer changed: %#v", s.inClientSpelling(in))
	}
}
