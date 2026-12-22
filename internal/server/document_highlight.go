package server

import (
	"strings"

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
	s.syncLiveProcedures()
	nav := s.classNav()
	if sym := nav.symbolAt(uri, line, column, false); sym != nil {
		highlights = providers.HighlightsOf(text, cache.Tokens, rangesOf(nav.references(sym, true, uri)))
	} else if defURI, procName, ok := s.dottedSubjectAt(cache.Tokens, line, column); ok {
		// A dotted dispatch string: the calls of this file that reach the
		// same procedure, and its uses when it is defined here, as
		// references lists them.
		if defURI == uri {
			if l, c := procedureNamePosition(text, cache.Procedures, procName); l > 0 {
				highlights = providers.GetDocumentHighlights(text, l, c, uri, cache.Tokens, cache.Procedures, cache.Variables)
			}
		}
		highlights = append(highlights, providers.HighlightsOf(text, cache.Tokens, s.dottedSitesIn(cache.Tokens, defURI, procName))...)
	} else if s.dottedResolvesCrossFile(cache.Tokens, line, column) {
		// Cross-file entry point or ambiguous cross-file target takes precedence
		// over any same-file dotted :PROCEDURE A.B;.
		return nil, nil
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
		if s.workspaceIndex != nil && len(highlights) > 0 {
			filtered := highlights[:0]
			for _, h := range highlights {
				if s.dottedResolvesCrossFile(cache.Tokens, h.Range.Start.Line+1, h.Range.Start.Character+1) {
					continue
				}
				filtered = append(filtered, h)
			}
			highlights = filtered
		}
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
				if reached.kind == symbolMethod {
					highlights = append(highlights, providers.HighlightsOf(text, cache.Tokens, s.dottedSitesIn(cache.Tokens, uri, reached.name))...)
				}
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

// dottedSubjectAt returns the procedure a dotted dispatch string at the
// position reaches, when it reaches exactly one.
func (s *SSLServer) dottedSubjectAt(tokens []lexer.Token, line, column int) (defURI, procName string, ok bool) {
	if s.workspaceIndex == nil {
		return "", "", false
	}
	dt := providers.DispatchTargetAt(tokens, line, column)
	if dt == nil || len(dt.Parts) < 2 {
		return "", "", false
	}
	res := (liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(dt.Raw))
	if len(res) != 1 || res[0].IsEntry {
		return "", "", false
	}
	return res[0].URI, res[0].ProcName, true
}

// dottedResolvesCrossFile reports whether a 2+ part dispatch string at
// (line, column) resolves to at least one workspace target.
func (s *SSLServer) dottedResolvesCrossFile(tokens []lexer.Token, line, column int) bool {
	if s.workspaceIndex == nil {
		return false
	}
	dt := providers.DispatchTargetAt(tokens, line, column)
	if dt == nil || len(dt.Parts) < 2 {
		return false
	}
	return len((liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(dt.Raw))) > 0
}

// dottedSitesIn returns the dotted dispatch strings of tokens that reach
// the procedure procName of defURI.
func (s *SSLServer) dottedSitesIn(tokens []lexer.Token, defURI, procName string) []providers.Range {
	if s.workspaceIndex == nil {
		return nil
	}
	var out []providers.Range
	for _, site := range providers.ExtractCallSites(tokens) {
		parts := strings.Split(site.Raw, ".")
		if site.Kind != providers.CallDispatch || len(parts) < 2 || !strings.EqualFold(parts[len(parts)-1], procName) {
			continue
		}
		if matched, _ := (liveResolver{s}).siteTargetsDefinition(site.Raw, defURI, procName); matched {
			out = append(out, site.Range)
		}
	}
	return out
}
