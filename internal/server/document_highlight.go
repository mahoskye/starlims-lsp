package server

import (
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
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

	line, column := toInternalPosition(content, params.Position)
	var highlights []providers.DocumentHighlight

	if isDataSourceURI(uri) {
		header, body := providers.SplitDataSourceHeader(content)
		if providers.IsSQLModeDataSourceSplit(content, header, body) {
			if strings.TrimSpace(header) == "" {
				return nil, nil
			}
			// Hybrid SQL-mode data source: cursors in the SQL body stay silent,
			// and header highlights run only against the masked SSL header so
			// SQL columns and SQL `--` comments are never matched as SSL symbols.
			if strings.HasSuffix(header, "\n") && line > strings.Count(header, "\n") {
				return nil, nil
			}
			hTokens := lexer.NewLexer(header).Tokenize()
			p := parser.NewParser(hTokens)
			hAST := p.Parse()
			highlights = providers.GetDocumentHighlights(
				header,
				line,
				column,
				uri,
				hTokens,
				p.ExtractProcedures(hAST),
				p.ExtractVariables(),
			)
		}
	}

	if highlights == nil && (!isDataSourceURI(uri) || !isSQLModeDS(content)) {
		version := s.documentVersion[uri]
		cache := s.documents.ParseDocument(uri, version)
		highlights = providers.GetDocumentHighlights(
			content,
			line,
			column,
			uri,
			cache.Tokens,
			cache.Procedures,
			cache.Variables,
		)
	}
	if len(highlights) == 0 {
		return nil, nil
	}

	m := newUTF16Mapper(content)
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

func isSQLModeDS(content string) bool {
	header, body := providers.SplitDataSourceHeader(content)
	return providers.IsSQLModeDataSourceSplit(content, header, body)
}
