package server

import (
	"strings"

	"starlims-lsp/internal/providers"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// handleCodeAction handles textDocument/codeAction requests (feature.code_actions).
func (s *SSLServer) handleCodeAction(context *glsp.Context, params *protocol.CodeActionParams) (any, error) {
	uri := canonicalURI(params.TextDocument.URI)
	content, cache, diagnostics, isDataSource, ok := s.computeDiagnostics(uri)
	if !ok {
		return nil, nil
	}

	startLine, startCol := s.positionIn(uri, content, params.Range.Start)
	endLine, endCol := s.positionIn(uri, content, params.Range.End)
	reqRange := providers.Range{
		Start: providers.Position{Line: startLine - 1, Character: startCol - 1},
		End:   providers.Position{Line: endLine - 1, Character: endCol - 1},
	}

	only := make([]string, 0, len(params.Context.Only))
	for _, k := range params.Context.Only {
		only = append(only, string(k))
	}

	var isClassOnly func(string) bool
	if !isDataSource && s.workspaceIndex != nil {
		isClassOnly = s.workspaceIndex.DispatchResolvesToClassOnly
	}
	providerActions := providers.GetCodeActions(
		content,
		cache.Tokens,
		cache.AST,
		cache.Procedures,
		diagnostics,
		reqRange,
		providers.CodeActionContext{Only: only, IsClassOnlyTarget: isClassOnly},
		isDataSource,
	)
	if len(providerActions) == 0 {
		return []protocol.CodeAction{}, nil
	}

	m := s.mapperFor(uri, content)
	bareCR := s.documents.HasBareCR(uri)
	out := make([]protocol.CodeAction, 0, len(providerActions))
	for _, a := range providerActions {
		kind := protocol.CodeActionKind(a.Kind)
		pa := protocol.CodeAction{
			Title: a.Title,
			Kind:  &kind,
		}
		if a.IsPreferred {
			pa.IsPreferred = ptrTo(true)
		}
		if len(a.Diagnostics) > 0 {
			pa.Diagnostics = make([]protocol.Diagnostic, 0, len(a.Diagnostics))
			for _, d := range a.Diagnostics {
				pa.Diagnostics = append(pa.Diagnostics, toProtocolDiagnostic(m, d))
			}
		}
		if len(a.Edits) > 0 {
			edits := a.Edits
			if bareCR {
				// Preserve bare-CR line endings in non-formatting code actions
				// (feature.diagnostics_pipeline A48).
				crEdits := make([]providers.TextEdit, len(edits))
				for i, e := range edits {
					e.NewText = strings.ReplaceAll(e.NewText, "\n", "\r")
					crEdits[i] = e
				}
				edits = crEdits
			}
			pa.Edit = &protocol.WorkspaceEdit{
				Changes: map[protocol.DocumentUri][]protocol.TextEdit{
					uri: m.textEdits(edits),
				},
			}
		}
		out = append(out, pa)
	}
	return out, nil
}
