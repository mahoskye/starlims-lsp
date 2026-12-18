package server

import (
	"starlims-lsp/internal/lexer"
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
	text, cache, _, column := s.symbolView(uri, s.documentVersion[uri], content, line, column)

	// A class site and the name on :CLASS mark what references list of
	// the method, the field or the class in this file
	// (feature.document_highlight, "Classes"). Only this file is read.
	nav := s.classNav()
	if sym := nav.symbolAt(uri, line, column, false); sym != nil {
		highlights = providers.HighlightsOf(text, cache.Tokens, rangesOf(nav.references(sym, true, uri)))
	} else {
		highlights = providers.GetDocumentHighlights(
			text,
			line,
			column,
			uri,
			cache.Tokens,
			cache.Procedures,
			cache.Variables,
		)
		// A procedure or a class field named where it is declared: the
		// member sites of this file that reach it are marked with it.
		if word := lexer.GetWordAtPosition(text, line, column); word != "" && len(highlights) > 0 {
			var reached *classSymbol
			if procName, ok := procedureSubjectAt(cache, text, word, line, column); ok {
				reached = &classSymbol{kind: symbolMethod, uri: uri, name: procName}
			} else if providers.RenamesClassField(text, line, column, cache.Procedures, cache.Variables) {
				reached = &classSymbol{kind: symbolField, uri: uri, name: word}
			}
			if reached != nil {
				highlights = append(highlights, providers.HighlightsOf(text, cache.Tokens, rangesOf(nav.sites(reached, uri)))...)
			}
		}
	}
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

// rangesOf returns the ranges of locations.
func rangesOf(locations []providers.Location) []providers.Range {
	ranges := make([]providers.Range, 0, len(locations))
	for _, loc := range locations {
		ranges = append(ranges, loc.Range)
	}
	return ranges
}
