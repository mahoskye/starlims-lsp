package server

import (
	"slices"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/providers"
)

// A 1-part DoProc runs a procedure of its own script, and :INCLUDE puts
// the included script's text into it: `DoProc("MaxDays")` runs the
// MaxDays of a script it includes. Definition, hover, references and the
// call graph follow such a call by the rule rename has (certainIncluders):
// at any level, through includes that name one file each, and only from a
// script with no procedure of the name itself.

// certainIncludes returns the scripts the one at uri includes, at any
// level, through includes each of which names that one file only, nearest
// first. It is certainIncluders read from the other end. A class file is
// left out, with what it includes: its procedures are methods, which no
// DoProc runs. With exact, an include leads only to a script it names as
// written (resolveDispatch).
func (s *SSLServer) certainIncludes(uri string, exact bool) []string {
	if s.workspaceIndex == nil {
		return nil
	}
	seen := map[string]bool{uri: true}
	var out []string
	for queue := []string{uri}; len(queue) > 0; queue = queue[1:] {
		f, ok := s.fileProceduresOf(queue[0])
		if !ok {
			continue
		}
		var single []string
		unsure := map[string]bool{}
		for _, target := range f.includes {
			res := s.workspaceIndex.resolveInclude(target, exact)
			for _, r := range res {
				if len(res) == 1 {
					single = append(single, r.URI)
				} else {
					unsure[r.URI] = true
				}
			}
		}
		for _, u := range single {
			if !seen[u] && !unsure[u] && !s.isClassFile(u) {
				seen[u] = true
				out = append(out, u)
				queue = append(queue, u)
			}
		}
	}
	return out
}

// includedProcedure returns the procedures a 1-part DoProc of name in the
// script at uri reaches through :INCLUDE: none when the script has one of
// that name itself, and one in a script that compiles.
func (n *classNav) includedProcedure(uri, name string) []*classSymbol {
	if own := n.file(uri); own == nil || own.proc(name) != nil {
		return nil
	}
	var out []*classSymbol
	for _, u := range n.s.certainIncludes(uri, false) {
		if f := n.file(u); f != nil {
			if p := f.proc(name); p != nil {
				out = append(out, &classSymbol{kind: symbolMethod, uri: u, name: p.Name, class: u})
			}
		}
	}
	return out
}

// includedProcedureAt is includedProcedure for the 1-part DoProc target
// under the 1-based line and column, or nil when there is none there.
func (n *classNav) includedProcedureAt(uri string, tokens []lexer.Token, line, column int) []*classSymbol {
	dt := providers.DispatchTargetAt(tokens, line, column)
	if dt == nil || !dt.IsDoProc || len(dt.Parts) != 1 {
		return nil
	}
	return n.includedProcedure(uri, dt.Raw)
}

// includedCallers returns the scripts whose 1-part DoProc of procName is
// a call of the one defURI defines.
func (s *SSLServer) includedCallers(defURI, procName string) map[string]bool {
	if s.workspaceIndex == nil || s.isClassFile(defURI) {
		return nil
	}
	out := s.certainIncluders(defURI)
	for u := range out {
		if s.definesProcedure(u, procName) {
			delete(out, u)
		}
	}
	return out
}

// callsIncluded reports whether a dispatch target written raw in the
// script at uri is a 1-part DoProc of procName in one of callers.
func callsIncluded(callers map[string]bool, uri, raw string, isDoProc bool, procName string) bool {
	return isDoProc && callers[uri] && !strings.Contains(raw, ".") && strings.EqualFold(raw, procName)
}

// graphIncluded returns the node ids a 1-part DoProc of name in f reaches
// through :INCLUDE. The includes of a file are worked out once.
func (g *callGraph) graphIncluded(f graphFile, name string) []string {
	uris, ok := g.includes[f.uri]
	if !ok {
		uris = g.s.certainIncludes(f.uri, true)
		if g.includes == nil {
			g.includes = map[string][]string{}
		}
		g.includes[f.uri] = uris
	}
	var ids []string
	for _, u := range uris {
		file := g.files[u]
		if file == nil {
			continue
		}
		if i := slices.IndexFunc(file.procedures, func(p graphProcedure) bool { return strings.EqualFold(p.name, name) }); i >= 0 {
			ids = append(ids, procedureID(u, file.procedures[i].name))
		}
	}
	return ids
}
