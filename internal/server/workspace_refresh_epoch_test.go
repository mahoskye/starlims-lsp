package server

import (
	"testing"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// The refresh after a change does not work out again the inputs of a
// document checked since that change: the document just edited, or the
// only one open. A document checked before the latest change is worked
// out again, and published when its inputs moved.
func TestRefresh_SkipsADocumentCheckedSinceTheLastChange(t *testing.T) {
	s := newTestServerWithDocument(":PROCEDURE Demo;\n:ENDPROC;\n")
	published := 0
	s.notify = func(method string, params any) {
		if method == "textDocument/publishDiagnostics" {
			published++
		}
	}
	ctx := &glsp.Context{Notify: s.notify}

	s.inputsEpoch.Add(1) // a change, then the check of the document
	s.validateDocument(ctx, testURI)
	// Inputs that are not the document's: a refresh that worked them out
	// again would publish.
	in := s.checkedInputs[testURI]
	in.includesResolved = !in.includesResolved
	s.checkedInputs[testURI] = in

	published = 0
	s.refreshOpenDocuments()
	if published != 0 {
		t.Errorf("a document checked since the last change was published %d times", published)
	}

	s.inputsEpoch.Add(1) // a later change
	s.refreshOpenDocuments()
	if published != 1 {
		t.Errorf("a document checked before the last change was published %d times, want 1", published)
	}
}

// A keystroke that changes nothing other documents read from this one (a
// line inside a procedure's body) does not have them worked out again; a
// procedure that appears, goes or is renamed does.
func TestRefresh_OnlyWhenAChangeMovesWhatOthersRead(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Lib.srvscr", ":PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n")
	openDocument(s, uri, ":PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n")
	ctx := &glsp.Context{Notify: func(string, any) {}}
	version := 1
	change := func(text string) bool {
		version++
		s.refreshPending.Store(false)
		s.handleDidChange(ctx, &protocol.DidChangeTextDocumentParams{
			TextDocument:   protocol.VersionedTextDocumentIdentifier{TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: uri}, Version: protocol.Integer(version)},
			ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: text}},
		})
		return s.refreshPending.Load()
	}
	if !change(":PROCEDURE Total;\n:RETURN 2;\n:ENDPROC;\n") {
		t.Error("the first change since the document was opened: want a refresh")
	}
	if change(":PROCEDURE Total;\n:RETURN 3;\n:ENDPROC;\n") {
		t.Error("a change inside the body: want no refresh")
	}
	if !change(":PROCEDURE Sum;\n:RETURN 3;\n:ENDPROC;\n") {
		t.Error("a renamed procedure: want a refresh")
	}
}

// A save publishes again; when neither the text nor what the document
// takes from other files changed, the findings sent last are sent as they
// are, not worked out again.
func TestHandleDidSave_SendsTheLastFindingsWhenNothingMoved(t *testing.T) {
	s := newTestServerWithDocument(":PROCEDURE Demo;\n:DECLARE sName;\nsName := \"x\"\n:ENDPROC;\n")
	rec := &publishRecorder{}
	s.validateDocument(rec.context(), testURI)
	save := func() protocol.PublishDiagnosticsParams {
		s.handleDidSave(rec.context(), &protocol.DidSaveTextDocumentParams{TextDocument: protocol.TextDocumentIdentifier{URI: testURI}})
		all := rec.all()
		return all[len(all)-1]
	}
	last := s.published[testURI].diagnostics
	got := save()
	if len(got.Diagnostics) == 0 || &got.Diagnostics[0] != &last[0] {
		t.Error("a save with nothing changed: want the last findings sent again, not worked out again")
	}
	s.documents.SetDocument(testURI, ":PROCEDURE Demo;\n:DECLARE sName;\nsName := \"x\";\n:ENDPROC;\n", 1)
	if got := save(); len(got.Diagnostics) != 0 {
		t.Errorf("a save after the text changed under its version: want it checked again, got %v", got.Diagnostics)
	}
}
