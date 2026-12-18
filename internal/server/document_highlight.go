package server

import (
	"starlims-lsp/internal/providers"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// handleDocumentHighlight handles textDocument/documentHighlight requests (feature.document_highlight).
func (s *SSLServer) handleDocumentHighlight(context *glsp.Context, params *protocol.DocumentHighlightParams) ([]protocol.DocumentHighlight, error) {
	uri := canonicalURI(params.TextDocument.URI)
	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	line, column := s.positionIn(uri, content, params.Position)
	var highlights []providers.DocumentHighlight

	// A SQL data source is read as references read it: its header and the
	// `@name` placeholders of its SQL, so highlight marks what references
	// list. A word of the SQL has no highlight.
	text, cache, _ := s.symbolView(uri, s.documentVersion[uri], content)
	highlights = providers.GetDocumentHighlights(
		text,
		line,
		column,
		uri,
		cache.Tokens,
		cache.Procedures,
		cache.Variables,
	)
	if len(highlights) == 0 {
		return nil, nil
	}

	m := s.mapperFor(uri, content)
	out := make([]protocol.DocumentHighlight, 0, len(highlights))
	for _, h := range highlights {
		kind := protocol.DocumentHighlightKind(h.Kind)
		out = append(out, protocol.DocumentHighlight{
			Range: m.rng(h.Range),
			Kind:  &kind,
		})
	}
	return out, nil
}
