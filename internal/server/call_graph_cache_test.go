package server

import (
	"testing"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// The call graph is built once for a state of the workspace and its open
// documents, and again after a change: also one a client sends under the
// version it had.
func TestCallGraph_BuiltAgainAfterAChange(t *testing.T) {
	s := newTestServerWithDocument(":PROCEDURE One;\n:ENDPROC;\n")
	nodes := func() int {
		r, err := s.handleCallGraph(&CallGraphParams{})
		if err != nil {
			t.Fatal(err)
		}
		return len(r.Nodes)
	}
	first := nodes()
	built := s.lastGraph.g
	if nodes() != first || s.lastGraph.g != built {
		t.Fatal("a second request with nothing changed built the graph again")
	}

	ctx := &glsp.Context{Notify: func(string, any) {}}
	err := s.handleDidChange(ctx, &protocol.DidChangeTextDocumentParams{
		TextDocument: protocol.VersionedTextDocumentIdentifier{
			TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: testURI},
			Version:                1, // the version it had
		},
		ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{
			Text: ":PROCEDURE One;\n:ENDPROC;\n:PROCEDURE Two;\n:ENDPROC;\n",
		}},
	})
	if err != nil {
		t.Fatal(err)
	}
	if got := nodes(); got != first+1 {
		t.Errorf("after adding a procedure the graph has %d nodes, want %d", got, first+1)
	}
}
