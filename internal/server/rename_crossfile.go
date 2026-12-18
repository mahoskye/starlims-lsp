package server

import (
	"fmt"
	"sort"
	"strings"
	"unicode/utf8"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/providers"
)

// Cross-file rename orchestration (issue #125 Phase B, feature.rename
// A9-A15). The write side is conservative where references are liberal:
// only unambiguously-resolving sites are edited (D1), class-file
// procedures refuse the cross-file path entirely (D8), and every edit is
// computed from the file's CURRENT content — open buffers from the live
// parse, closed files re-read and re-extracted from disk at request time —
// never from indexed positions (stale-index safety).

// crossFileRename renames the procedure procName defined in defURI to
// newName across the workspace. Returns nil when the rename is refused
// (invalid name, class-file definition, unresolvable declaration). left
// counts, by file, the calls that may mean this procedure and were not
// edited because they may as well mean another.
func (s *SSLServer) crossFileRename(defURI, procName, newName string) (changes map[string][]providers.TextEdit, left map[string]int) {
	if !providers.IsValidNewName(newName) {
		return nil, nil
	}
	// D8: procedures in class files are callable cross-file through
	// obj:Method()/Base:Method() bare identifiers this design cannot see —
	// a workspace rename would silently break them. Refused; the caller
	// may still fall back to the same-file path for in-file subjects.
	if s.isClassFile(defURI) {
		return nil, nil
	}

	content, procs, vars, ok := s.definitionFileSymbols(defURI)
	if !ok {
		return nil, nil
	}
	declLine, declCol := procedureNamePosition(content, procs, procName)
	if declLine == 0 {
		return nil, nil
	}

	// Definition-file edits: declaration, identifier uses, and 1-part
	// dispatch strings, via the existing scope-aware provider.
	result := providers.Rename(content, declLine, declCol, newName, defURI, procs, vars)
	if result == nil {
		return nil, nil
	}
	changes = result.Changes

	// Dispatch-site edits: dotted sites everywhere (including dotted
	// self-sites in the definition file, which the provider's whole-content
	// match cannot see), last segment only, unambiguous resolutions only.
	siteEdits, left := s.dispatchSiteEdits(defURI, procName, newName)
	for uri, edits := range siteEdits {
		changes[uri] = append(changes[uri], edits...)
	}
	return changes, left
}

// callsLeftMessage is what the developer is told about the calls a rename
// did not edit: how many, of which procedure, and in which files. Without
// it the rename looks complete, and the calls fail when they run.
func (s *SSLServer) callsLeftMessage(procName string, left map[string]int) string {
	total := 0
	files := make([]string, 0, len(left))
	for uri, n := range left {
		total += n
		files = append(files, fmt.Sprintf("%s (%d)", s.workspaceIndex.RelativePath(uri), n))
	}
	sort.Strings(files)
	calls, they := "1 call", "it"
	if total > 1 {
		calls, they = fmt.Sprintf("%d calls", total), "each"
	}
	return fmt.Sprintf("Rename left %s of %s as written: %s may also mean a procedure of that name in another script. Check: %s",
		calls, procName, they, strings.Join(files, ", "))
}

// tellCallsLeft shows callsLeftMessage when a rename left calls. The edit
// is the answer either way: the calls that are certain are renamed.
func (s *SSLServer) tellCallsLeft(context *glsp.Context, procName string, left map[string]int) {
	if len(left) == 0 || context == nil || context.Notify == nil {
		return
	}
	context.Notify(protocol.ServerWindowShowMessage, protocol.ShowMessageParams{
		Type:    protocol.MessageTypeWarning,
		Message: s.callsLeftMessage(procName, left),
	})
}

// dispatchSiteEdits computes last-segment rename edits for every dispatch
// site across the workspace that unambiguously resolves to (defURI,
// procName). Sites are re-extracted from current content per file. left
// counts, by file, the sites that have the definition among their
// candidates and are not edited.
func (s *SSLServer) dispatchSiteEdits(defURI, procName, newName string) (edits map[string][]providers.TextEdit, left map[string]int) {
	if s.workspaceIndex == nil {
		return nil, nil
	}
	resolver := liveResolver{s}

	// Candidate files: every open document plus every indexed file holding
	// a candidate site. The index only nominates files — the sites
	// themselves are re-extracted fresh below.
	openURIs := s.documents.OpenURIs()
	candidates := make(map[string]struct{}, len(openURIs)+4)
	for uri := range openURIs {
		candidates[uri] = struct{}{}
	}
	for _, cand := range s.workspaceIndex.CallSitesFor(procName, openURIs) {
		candidates[cand.URI] = struct{}{}
	}

	uris := make([]string, 0, len(candidates))
	for uri := range candidates {
		uris = append(uris, uri)
	}
	sort.Strings(uris)

	edits = make(map[string][]providers.TextEdit)
	left = make(map[string]int)
	for _, uri := range uris {
		var tokens []lexer.Token
		if _, open := openURIs[uri]; open {
			tokens = s.documents.ParseDocument(uri, s.documentVersion[uri]).Tokens
		} else {
			path := uriToPath(uri)
			if path == "" {
				continue
			}
			content, err := readSource(path)
			if err != nil {
				continue
			}
			tokens = lexer.NewLexer(content).Tokenize()
		}

		for _, site := range providers.ExtractCallSites(tokens) {
			if site.Kind != providers.CallDispatch {
				continue
			}
			parts := strings.Split(site.Raw, ".")
			if len(parts) < 2 || !strings.EqualFold(parts[len(parts)-1], procName) {
				continue
			}
			// D1: the write side edits only sites whose resolution is a
			// single candidate equal to the renamed definition — under
			// both the live overlay and the disk/index view (F4).
			if !resolver.siteUnambiguousForWrite(site.Raw, defURI, procName) {
				if resolver.siteMayTargetDefinition(site.Raw, defURI, procName) {
					left[uri]++
				}
				continue
			}
			lastSeg := parts[len(parts)-1]
			segStart := site.Range.End.Character - utf8.RuneCountInString(lastSeg)
			edits[uri] = append(edits[uri], providers.TextEdit{
				Range: providers.Range{
					Start: providers.Position{Line: site.Range.Start.Line, Character: segStart},
					End:   providers.Position{Line: site.Range.Start.Line, Character: site.Range.End.Character},
				},
				NewText: newName,
			})
		}
	}
	return edits, left
}

// isClassFile reports whether defURI is a :CLASS script — from the live
// tokens for open documents, the index otherwise.
func (s *SSLServer) isClassFile(defURI string) bool {
	if _, open := s.documents.OpenURIs()[defURI]; open {
		cache := s.documents.ParseDocument(defURI, s.documentVersion[defURI])
		return isClassFileFromTokens(cache.Tokens)
	}
	if s.workspaceIndex != nil {
		if fs, ok := s.workspaceIndex.FileSymbolsFor(defURI); ok {
			return fs.IsClass
		}
	}
	return false
}
