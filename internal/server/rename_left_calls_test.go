package server

import (
	"fmt"
	"sort"
	"strings"
	"testing"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// messages collects what the server shows the developer.
type messages struct{ shown []protocol.ShowMessageParams }

func (m *messages) context() *glsp.Context {
	return &glsp.Context{Notify: func(method string, params any) {
		if method == protocol.ServerWindowShowMessage {
			m.shown = append(m.shown, params.(protocol.ShowMessageParams))
		}
	}}
}

// editedFiles lists, sorted, each file of an edit with the text it has
// after the edit, the workspace folder cut from its name.
func editedFiles(t *testing.T, dir string, texts map[string]string, edit *protocol.WorkspaceEdit) []string {
	t.Helper()
	var out []string
	for uri, edits := range edit.Changes {
		text, ok := texts[uri]
		if !ok {
			t.Fatalf("an edit to %s, which the test does not know", uri)
		}
		out = append(out, fmt.Sprintf("%s: %q", strings.TrimPrefix(uri, pathToURI(dir)+"/"), applyProtocolEdits(text, edits)))
	}
	sort.Strings(out)
	return out
}

const totalScript = ":PROCEDURE Total;\n:PARAMETERS nA;\n:RETURN nA;\n:ENDPROC;\n"

// [spec feature.rename/A40] [spec feature.rename/A11]
// [spec feature.cross_file_resolution/A33] Outside the canonical
// layout a target that names its folder is told apart by it: of
// `Orders/Helpers.ssl` and `Lab/Helpers.ssl`, `Orders.Helpers.Total` is the
// first and is renamed with it. A call that names no folder could be either
// and is left, and the developer is told how many and where.
func TestHandleRename_FolderTellsTwoScriptsApartAndTheRestIsReported(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	texts := map[string]string{}
	write := func(rel, text string) string {
		uri := writeAndIndex(t, wi, dir, rel, text)
		texts[uri] = text
		return uri
	}
	ordersURI := write("Orders/Helpers.ssl", totalScript)
	labURI := write("Lab/Helpers.ssl", totalScript)
	const callers = "nA := ExecFunction(\"Orders.Helpers.Total\", {1});\n" +
		"nB := ExecFunction(\"Lab.Helpers.Total\", {1});\n" +
		"nC := ExecFunction(\"Helpers.Total\", {1});\n" +
		"nD := DoProc(\"orders.helpers.total\", {1});\n" +
		"nE := DoProc(\"Helpers.Total\", {1});\n"
	mainURI := write("Main.ssl", callers)
	write("Reports/Monthly.ssl", "nF := ExecFunction(\"Helpers.Total\", {1});\n")
	openDocument(s, ordersURI, totalScript)

	// The folder is read by definition and references too, so the three
	// agree on what the call means.
	openDocument(s, mainURI, callers)
	for target, want := range map[string]string{"Orders.Helpers.Total": ordersURI, "Lab.Helpers.Total": labURI, "orders.helpers.total": ordersURI} {
		def, _ := s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: placeOf(mainURI, callers, strings.Index(callers, target)+len(target)-1)})
		if loc, ok := def.(protocol.Location); !ok || loc.URI != want {
			t.Errorf("definition of %q: want %s alone, got %+v", target, want, def)
		}
	}
	refs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{TextDocumentPositionParams: placeOf(ordersURI, totalScript, len(":PROCEDURE T")), Context: protocol.ReferenceContext{IncludeDeclaration: false}})
	var lines []int
	for _, r := range refs {
		if r.URI == mainURI {
			lines = append(lines, int(r.Range.Start.Line))
		}
	}
	sort.Ints(lines)
	// The two that name the folder, and the two that could be either.
	if fmt.Sprint(lines) != "[0 2 3 4]" {
		t.Errorf("references of Orders' Total in Main.ssl: on lines %v, want [0 2 3 4]: not the call of Lab's", lines)
	}

	var told messages
	edit, err := s.handleRename(told.context(), &protocol.RenameParams{TextDocumentPositionParams: placeOf(ordersURI, totalScript, len(":PROCEDURE T")), NewName: "Sum"})
	if err != nil || edit == nil {
		t.Fatalf("rename: got %+v, err %v", edit, err)
	}
	want := []string{
		"Main.ssl: " + fmt.Sprintf("%q", strings.NewReplacer("Orders.Helpers.Total", "Orders.Helpers.Sum", "orders.helpers.total", "orders.helpers.Sum").Replace(callers)),
		"Orders/Helpers.ssl: " + fmt.Sprintf("%q", strings.Replace(totalScript, "Total", "Sum", 1)),
	}
	if got := editedFiles(t, dir, texts, edit); strings.Join(got, "\n") != strings.Join(want, "\n") {
		t.Errorf("rename edits:\n got %s\nwant %s", strings.Join(got, "\n"), strings.Join(want, "\n"))
	}

	// Three calls name no folder: two in Main.ssl, one in Monthly.ssl.
	if len(told.shown) != 1 {
		t.Fatalf("want one message about the calls left, got %+v", told.shown)
	}
	msg := told.shown[0]
	if msg.Type != protocol.MessageTypeWarning {
		t.Errorf("the message is of type %v, want a warning", msg.Type)
	}
	for _, part := range []string{"3 calls", "Total", "Main.ssl (2)", "Reports/Monthly.ssl (1)"} {
		if !strings.Contains(msg.Message, part) {
			t.Errorf("the message does not say %q: %q", part, msg.Message)
		}
	}
	if strings.Contains(msg.Message, dir) {
		t.Errorf("the message names files by their full path: %q", msg.Message)
	}

	// Started from a caller the same calls are left, and the same is said.
	var again messages
	edit, err = s.handleRename(again.context(), &protocol.RenameParams{TextDocumentPositionParams: placeOf(mainURI, callers, strings.Index(callers, "Total")+1), NewName: "Sum"})
	if err != nil || edit == nil || len(edit.Changes[mainURI]) != 2 || len(again.shown) != 1 || again.shown[0].Message != msg.Message {
		t.Errorf("rename from the caller: got %+v, err %v, messages %+v", edit, err, again.shown)
	}
}

// [spec feature.rename/A40] Nothing is said when nothing is left: no call
// could mean another procedure.
func TestHandleRename_NoMessageWhenEveryCallIsRenamed(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	ordersURI := writeAndIndex(t, wi, dir, "Orders/Helpers.ssl", totalScript)
	writeAndIndex(t, wi, dir, "Lab/Helpers.ssl", strings.ReplaceAll(totalScript, "Total", "Other"))
	callerURI := writeAndIndex(t, wi, dir, "Main.ssl", "nA := ExecFunction(\"Orders.Helpers.Total\", {1});\nnC := ExecFunction(\"Helpers.Total\", {1});\nnD := ExecFunction(\"Lab.Helpers.Total\", {1});\n")
	openDocument(s, ordersURI, totalScript)

	var told messages
	edit, err := s.handleRename(told.context(), &protocol.RenameParams{TextDocumentPositionParams: placeOf(ordersURI, totalScript, len(":PROCEDURE T")), NewName: "Sum"})
	if err != nil || edit == nil || len(edit.Changes[callerURI]) != 2 {
		t.Fatalf("rename: want the two calls of Orders' Total edited, got %+v, err %v", edit, err)
	}
	if len(told.shown) != 0 {
		t.Errorf("want no message, got %+v", told.shown)
	}
}

// [spec feature.rename/A40] [spec feature.cross_file_resolution/A33] What
// cannot be told apart is still left: two
// folders of one name, a folder nothing is in, and scripts in the canonical
// layout, whose category the target has to name.
func TestHandleRename_WhatTheFolderDoesNotSettleIsLeft(t *testing.T) {
	for name, c := range map[string]struct {
		files  []string // each holds a Total; the first is renamed
		call   string
		edited bool
	}{
		"two folders of one name":            {[]string{"a/Orders/Helpers.ssl", "b/Orders/Helpers.ssl"}, "Orders.Helpers.Total", false},
		"a folder nothing is in":             {[]string{"Orders/Helpers.ssl", "Lab/Helpers.ssl"}, "Stock.Helpers.Total", false},
		"a folder further up":                {[]string{"src/Orders/Helpers.ssl", "src/Lab/Helpers.ssl"}, "src.Helpers.Total", false},
		"the canonical layout, its category": {[]string{"Server Scripts/Orders/Helpers.srvscr", "Server Scripts/Lab/Helpers.srvscr"}, "Orders.Helpers.Total", true},
		"the canonical layout, no category":  {[]string{"Server Scripts/Orders/Helpers.srvscr", "Server Scripts/Lab/Helpers.srvscr"}, "Helpers.Total", false},
		"one canonical and one in a folder":  {[]string{"Server Scripts/Orders/Helpers.srvscr", "Orders/Helpers.ssl"}, "Orders.Helpers.Total", true},
		"the one in the folder of those two": {[]string{"Orders/Helpers.ssl", "Server Scripts/Orders/Helpers.srvscr"}, "Orders.Helpers.Total", false},
		"one script only":                    {[]string{"Orders/Helpers.ssl"}, "Stock.Helpers.Total", true},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		var uris []string
		for _, rel := range c.files {
			uris = append(uris, writeAndIndex(t, wi, dir, rel, totalScript))
		}
		caller := "nA := ExecFunction(\"" + c.call + "\", {1});\n"
		callerURI := writeAndIndex(t, wi, dir, "Main.ssl", caller)
		openDocument(s, uris[0], totalScript)

		var told messages
		edit, err := s.handleRename(told.context(), &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[0], totalScript, len(":PROCEDURE T")), NewName: "Sum"})
		if err != nil || edit == nil {
			t.Errorf("%s: rename: got %+v, err %v", name, edit, err)
			continue
		}
		if got := len(edit.Changes[callerURI]) == 1; got != c.edited {
			t.Errorf("%s: the call %q edited: %v, want %v (%+v)", name, c.call, got, c.edited, edit.Changes)
		}
		// A call that is left and could mean the renamed procedure is
		// reported; one that means another script alone is not a call of it.
		wantMessage := !c.edited && name != "the one in the folder of those two"
		if got := len(told.shown) == 1; got != wantMessage {
			t.Errorf("%s: a message shown: %v, want %v (%+v)", name, got, wantMessage, told.shown)
		}
	}
}
