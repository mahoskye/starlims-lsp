package server

import (
	"slices"
	"strings"

	"starlims-lsp/internal/parser"
)

// targetParameters returns the parameters of the one procedure, or of the
// one script, that a dotted dispatch target names as written, and nil when
// none or several answer to it. A hint is read as a fact about the call, so
// a script found by its last name alone is not taken, as the call graph
// does not take it. A class file is no target of a dispatch
// (diag.execfunction_class_target). An open file is read from its buffer.
func (r liveResolver) targetParameters(target string) []string {
	wi := r.s.workspaceIndex
	if wi == nil {
		return nil
	}
	resolved := r.overlayResolutions(wi.resolveDispatch(target, true))
	if len(resolved) != 1 {
		return nil
	}
	fs, ok := wi.FileSymbolsFor(resolved[0].URI)
	if !ok || fs.IsClass {
		return nil
	}
	if resolved[0].IsEntry {
		return r.liveEntryParameters(fs)
	}
	named := func(name string) bool { return strings.EqualFold(name, resolved[0].ProcName) }
	if r.s.documents.IsOpen(fs.URI) {
		procedures := r.s.documents.ParseDocument(fs.URI, r.s.documentVersion[fs.URI]).Procedures
		if i := slices.IndexFunc(procedures, func(p parser.ProcedureInfo) bool { return named(p.Name) }); i >= 0 {
			return procedures[i].Parameters
		}
		return nil
	}
	if i := slices.IndexFunc(fs.Procedures, func(p IndexedProcedure) bool { return named(p.Name) }); i >= 0 {
		return fs.Procedures[i].Parameters
	}
	return nil
}

// hintTarget returns targetParameters for the hints of the document at uri,
// which remembers each answer: refreshHints asks again when a file changes.
func (s *SSLServer) hintTarget(uri string) func(string) []string {
	s.syncLiveProcedures()
	if s.shownHints == nil {
		s.shownHints = map[string]map[string][]string{}
	}
	shown := map[string][]string{}
	s.shownHints[uri] = shown
	return func(target string) []string {
		key := strings.ToLower(target)
		if names, ok := shown[key]; ok {
			return names
		}
		shown[key] = liveResolver{s}.targetParameters(target)
		return shown[key]
	}
}

// refreshHints asks the editor to fetch its inlay hints again when a target
// they name has other parameters than it was shown with: another file
// changed, or the index was not complete yet. Nothing in the document
// itself changed to make the editor ask.
func (s *SSLServer) refreshHints() {
	if s.hintsAreStale() {
		// Not under s.mu: the client answers through the connection, and
		// may ask for the hints first.
		s.call(MethodWorkspaceInlayHintRefresh, nil, nil)
	}
}

func (s *SSLServer) hintsAreStale() bool {
	s.mu.Lock()
	defer s.mu.Unlock()
	if !s.inlayHintRefresh || s.call == nil || s.shutdown {
		return false
	}
	s.syncLiveProcedures()
	stale := false
	for uri, shown := range s.shownHints {
		if !s.documents.IsOpen(uri) {
			delete(s.shownHints, uri)
			continue
		}
		for target, names := range shown {
			// Kept as now known, so that one change asks once.
			if now := (liveResolver{s}).targetParameters(target); !slices.Equal(now, names) {
				shown[target], stale = now, true
			}
		}
	}
	return stale
}
