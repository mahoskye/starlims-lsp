package server

import (
	"testing"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// [spec feature.document_highlight/A1]
func TestInitialize_AdvertisesDocumentHighlightProvider(t *testing.T) {
	s := NewSSLServer()
	res, err := s.handleInitialize(&glsp.Context{}, &protocol.InitializeParams{})
	if err != nil {
		t.Fatalf("handleInitialize failed: %v", err)
	}
	initRes := res.(ExtendedInitializeResult)
	if initRes.Capabilities.DocumentHighlightProvider != true {
		t.Fatalf("expected documentHighlightProvider=true, got %#v", initRes.Capabilities.DocumentHighlightProvider)
	}
}

// [spec feature.document_highlight/A6]
func TestHandleDocumentHighlight_UTF16AstralAndUnopenedURI(t *testing.T) {
	line := `sMsg := "` + emoji + `" + sVal; sVal := "ok";`
	src := ":DECLARE sMsg, sVal;\n" + line + "\n"
	s := newTestServerWithDocument(src)

	firstCol := utf16At(t, line, "sVal", 1)
	secondCol := utf16At(t, line, "sVal", 2)

	hs, err := s.handleDocumentHighlight(&glsp.Context{}, &protocol.DocumentHighlightParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: testURI},
			Position:     protocol.Position{Line: 1, Character: firstCol + 1},
		},
	})
	if err != nil {
		t.Fatalf("handleDocumentHighlight failed: %v", err)
	}
	if len(hs) != 3 {
		t.Fatalf("expected 3 highlights for sVal (declare + read + write), got %d: %+v", len(hs), hs)
	}
	if hs[0].Range.Start.Line != 0 || hs[0].Kind == nil || *hs[0].Kind != protocol.DocumentHighlightKindWrite {
		t.Errorf("hs[0] = %+v, want line 0 Write", hs[0])
	}
	if hs[1].Range.Start.Line != 1 || hs[1].Range.Start.Character != firstCol || hs[1].Range.End.Character != firstCol+4 ||
		hs[1].Kind == nil || *hs[1].Kind != protocol.DocumentHighlightKindRead {
		t.Errorf("hs[1] = %+v, want line 1 col %d-%d Read", hs[1], firstCol, firstCol+4)
	}
	if hs[2].Range.Start.Line != 1 || hs[2].Range.Start.Character != secondCol || hs[2].Range.End.Character != secondCol+4 ||
		hs[2].Kind == nil || *hs[2].Kind != protocol.DocumentHighlightKindWrite {
		t.Errorf("hs[2] = %+v, want line 1 col %d-%d Write", hs[2], secondCol, secondCol+4)
	}

	// Unopened URI returns nil safely.
	missing, err := s.handleDocumentHighlight(&glsp.Context{}, &protocol.DocumentHighlightParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: "file:///unopened.ssl"},
			Position:     protocol.Position{Line: 0, Character: 0},
		},
	})
	if err != nil || missing != nil {
		t.Fatalf("expected nil, nil for unopened URI, got %+v, %v", missing, err)
	}

	// Plain SQL data source (.ds) returns nil safely.
	const dsURI = "file:///project/plain.ds"
	s.documents.SetDocument(dsURI, "SELECT status FROM orders WHERE status = 'A'\n", 1)
	s.documentVersion[dsURI] = 1
	dsHs, err := s.handleDocumentHighlight(&glsp.Context{}, &protocol.DocumentHighlightParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: dsURI},
			Position:     protocol.Position{Line: 0, Character: 8},
		},
	})
	if err != nil || dsHs != nil {
		t.Fatalf("expected nil, nil for plain SQL .ds, got %+v, %v", dsHs, err)
	}

	// Hybrid SQL-mode data source (.ds): SQL body stays silent and header
	// highlights never leak into SQL columns or `--` SQL comments.
	const hybridURI = "file:///project/hybrid.ds"
	hybridSrc := ":DSN := \"LIMS\";\n:PARAMETERS sID;\n-- sID comment\nSELECT sID FROM Orders WHERE ID = @sID\n"
	s.documents.SetDocument(hybridURI, hybridSrc, 1)
	s.documentVersion[hybridURI] = 1

	// Cursor in SQL body (line 3: `SELECT sID ...`) returns nil.
	sqlBodyHs, err := s.handleDocumentHighlight(&glsp.Context{}, &protocol.DocumentHighlightParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: hybridURI},
			Position:     protocol.Position{Line: 3, Character: 8},
		},
	})
	if err != nil || sqlBodyHs != nil {
		t.Fatalf("expected nil for cursor in hybrid .ds SQL body, got %+v, %v", sqlBodyHs, err)
	}

	// Cursor on sID in :PARAMETERS (line 1, col 13) highlights its
	// declaration (Write) and its `@sID` placeholder (Read), as references
	// list them, and never the comment on line 2 or the column on line 3.
	headerHs, err := s.handleDocumentHighlight(&glsp.Context{}, &protocol.DocumentHighlightParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: hybridURI},
			Position:     protocol.Position{Line: 1, Character: 13},
		},
	})
	if err != nil {
		t.Fatalf("handleDocumentHighlight on hybrid .ds header failed: %v", err)
	}
	if len(headerHs) != 2 || headerHs[0].Range.Start != (protocol.Position{Line: 1, Character: 12}) || *headerHs[0].Kind != protocol.DocumentHighlightKindWrite ||
		headerHs[1].Range.Start != (protocol.Position{Line: 3, Character: 35}) || *headerHs[1].Kind != protocol.DocumentHighlightKindRead {
		t.Fatalf("expected the declaration (Write) and the @sID placeholder (Read) without a leak into the comment or the column, got %+v", headerHs)
	}

	// Header-only .ds without trailing newline must still highlight the final/only line.
	for _, tc := range []struct {
		uri  string
		src  string
		line uint32
	}{
		{"file:///project/one_line_no_nl.ds", ":parameters sID;", 0},
		{"file:///project/banner_no_nl.ds", "/* Banner */\n:parameters sID;", 1},
	} {
		s.documents.SetDocument(tc.uri, tc.src, 1)
		s.documentVersion[tc.uri] = 1
		hsNoNL, err := s.handleDocumentHighlight(&glsp.Context{}, &protocol.DocumentHighlightParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: tc.uri},
				Position:     protocol.Position{Line: tc.line, Character: 13},
			},
		})
		if err != nil {
			t.Fatalf("handleDocumentHighlight(%s) failed: %v", tc.uri, err)
		}
		if len(hsNoNL) != 1 || hsNoNL[0].Range.Start.Line != tc.line || hsNoNL[0].Kind == nil || *hsNoNL[0].Kind != protocol.DocumentHighlightKindWrite {
			t.Fatalf("expected header Write highlight for %s without trailing newline, got %+v", tc.uri, hsNoNL)
		}
	}
}
