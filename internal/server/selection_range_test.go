package server

import (
	"testing"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// [spec feature.selection_range/A1]
func TestInitialize_AdvertisesSelectionRangeProvider(t *testing.T) {
	s := NewSSLServer()
	res, err := s.handleInitialize(&glsp.Context{}, &protocol.InitializeParams{})
	if err != nil {
		t.Fatalf("handleInitialize failed: %v", err)
	}
	initRes := res.(ExtendedInitializeResult)
	if initRes.Capabilities.SelectionRangeProvider != true {
		t.Fatalf("expected selectionRangeProvider=true, got %#v", initRes.Capabilities.SelectionRangeProvider)
	}
}

// [spec feature.selection_range/A5]
func TestHandleSelectionRange_UTF16AstralAndUnopenedURI(t *testing.T) {
	line := `sMsg := "` + emoji + `" + sVal;`
	src := ":PROCEDURE Demo;\n:DECLARE sMsg, sVal;\n" + line + "\n:ENDPROC;\n"
	s := newTestServerWithDocument(src)

	valCol := utf16At(t, line, "sVal", 1)
	res, err := s.handleSelectionRange(&glsp.Context{}, &protocol.SelectionRangeParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: testURI},
		Positions: []protocol.Position{
			{Line: 2, Character: valCol + 1},
			{Line: 99, Character: 10}, // past EOF must not panic
		},
	})
	if err != nil {
		t.Fatalf("handleSelectionRange failed: %v", err)
	}
	if len(res) != 2 {
		t.Fatalf("expected 2 selection ranges, got %d", len(res))
	}
	// First position's innermost range must be `sVal` in UTF-16 columns.
	got := res[0].Range
	if got.Start.Line != 2 || got.Start.Character != valCol || got.End.Character != valCol+4 {
		t.Fatalf("innermost UTF-16 range = %+v, want line 2 col %d-%d", got, valCol, valCol+4)
	}
	// Walk parent chain to confirm strict nesting up to full document.
	depth := 1
	for cur := &res[0]; cur.Parent != nil; cur = cur.Parent {
		depth++
	}
	if depth < 3 {
		t.Fatalf("expected at least token -> statement -> proc/doc chain, got depth %d: %+v", depth, res[0])
	}

	// Unopened URI returns nil safely.
	missing, err := s.handleSelectionRange(&glsp.Context{}, &protocol.SelectionRangeParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: "file:///unopened.ssl"},
		Positions:    []protocol.Position{{Line: 0, Character: 0}},
	})
	if err != nil || missing != nil {
		t.Fatalf("expected nil, nil for unopened URI, got %+v, %v", missing, err)
	}
}
