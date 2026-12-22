package server

import (
	"starlims-lsp/internal/providers"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// handleSelectionRange handles textDocument/selectionRange requests (feature.selection_range).
func (s *SSLServer) handleSelectionRange(context *glsp.Context, params *protocol.SelectionRangeParams) ([]protocol.SelectionRange, error) {
	uri := canonicalURI(params.TextDocument.URI)
	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	version := s.documentVersion[uri]
	cache := s.documents.ParseDocument(uri, version)

	positions := make([]providers.Position, len(params.Positions))
	for i, p := range params.Positions {
		line, col := s.positionIn(uri, content, p)
		positions[i] = providers.Position{Line: line - 1, Character: col - 1}
	}

	ranges := providers.GetSelectionRanges(content, cache.Tokens, cache.AST, positions)
	m := s.mapperFor(uri, content)
	out := make([]protocol.SelectionRange, len(ranges))
	for i, r := range ranges {
		out[i] = toProtocolSelectionRange(m, r)
	}
	return out, nil
}

func toProtocolSelectionRange(m *utf16Mapper, sr providers.SelectionRange) protocol.SelectionRange {
	out := protocol.SelectionRange{
		Range: m.rng(sr.Range),
	}
	if sr.Parent != nil {
		parent := toProtocolSelectionRange(m, *sr.Parent)
		// The whole document starts after a byte-order mark the client
		// keeps, where its first statement starts too: a step that would
		// select nothing more is left out.
		if parent.Range == out.Range {
			out.Parent = parent.Parent
		} else {
			out.Parent = &parent
		}
	}
	return out
}
