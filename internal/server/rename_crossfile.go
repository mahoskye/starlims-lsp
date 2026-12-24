package server

import (
	"fmt"
	"maps"
	"slices"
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
// only unambiguously-resolving sites are edited (D1), a class file's
// procedures are edited at the method calls that reach them and at no
// dispatch site (D8), and every edit is computed from the file's CURRENT content — open buffers from the live
// parse, closed files re-read and re-extracted from disk at request time —
// never from indexed positions (stale-index safety).

// crossFileRename renames the procedure procName defined in defURI to
// newName across the workspace. Returns nil when the rename is refused
// (invalid name, unresolvable declaration). left
// counts, by file, the calls that may mean this procedure and were not
// edited because they may as well mean another.
func (s *SSLServer) crossFileRename(defURI, procName, newName string) (changes map[string][]providers.TextEdit, left map[string]int) {
	if !providers.IsValidNewName(newName) {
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
	left = map[string]int{}
	take := func(edits map[string][]providers.TextEdit, uncertain map[string]int) {
		for uri, list := range edits {
			changes[uri] = append(changes[uri], list...)
		}
		for uri, n := range uncertain {
			left[uri] += n
		}
	}
	if s.isClassFile(defURI) {
		// No dispatch string runs a class's method (D8,
		// diag.execfunction_class_target): one that names it is not made
		// right by a new name. It is counted.
		for _, at := range s.dispatchSiteReferences(defURI, procName, nil) {
			left[at.URI]++
		}
	} else {
		take(s.dispatchSiteEdits(defURI, procName, newName))
	}
	// The calls on objects: of a class's method, and of a procedure of a
	// script a class includes, which is a method of that class (the SSL
	// runner: "Method not found: Total" for a call left behind).
	take(s.methodSiteEdits(defURI, procName, newName))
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
		name := uri
		if s.workspaceIndex != nil {
			name = s.workspaceIndex.RelativePath(uri)
		}
		files = append(files, fmt.Sprintf("%s (%d)", name, n))
	}
	sort.Strings(files)
	calls, they := "1 call", "it"
	if total > 1 {
		calls, they = fmt.Sprintf("%d calls", total), "each"
	}
	return fmt.Sprintf("Rename left %s of %s as written: %s may also mean a procedure of that name in another script, names it in more than one string or in text built where it runs, or calls it on an object whose class is not settled there. Check: %s",
		calls, procName, they, strings.Join(files, ", "))
}

// tellCallsLeft shows callsLeftMessage when a rename left calls, and
// overridesNote when it parted a method from one that overrides it. The
// edit is the answer either way: the calls that are certain are renamed.
func (s *SSLServer) tellCallsLeft(context *glsp.Context, defURI, procName, newName string, left map[string]int) {
	if context == nil || context.Notify == nil {
		return
	}
	var say []string
	if len(left) > 0 {
		say = append(say, s.callsLeftMessage(procName, left))
	}
	if note := s.overridesNote(defURI, procName, newName); note != "" {
		say = append(say, note)
	}
	for _, message := range say {
		context.Notify(protocol.ServerWindowShowMessage, protocol.ShowMessageParams{
			Type:    protocol.MessageTypeWarning,
			Message: message,
		})
	}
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
	// A target the procedure's dotted name begins (`t := "App.Lib."; t +=
	// "Get"`), and code that runs a script by a name this server cannot
	// read in a file whose strings may name the procedure (`AAdd(t,
	// "App.Lib.Get")`), may call it.
	full := ""
	if fs, ok := s.workspaceIndex.FileSymbolsFor(defURI); ok {
		full = strings.ToLower(scriptDisplayName(fs) + "." + procName)
	}
	begins := func(l providers.LooseTarget) bool {
		return full != "" && l.Prefix && l.Kind == providers.CallDispatch && strings.HasPrefix(full, strings.ToLower(l.Name))
	}
	lower := strings.ToLower(procName)
	for _, f := range s.workspaceIndex.Files() {
		if slices.ContainsFunc(f.LooseTargets, func(l providers.LooseTarget) bool { return looseNames(l, procName) || begins(l) }) ||
			len(f.UnnamedRuns) > 0 && f.StringNames.MayName(lower) {
			candidates[f.URI] = struct{}{}
		}
	}
	// A 1-part call (`DoProc("Total")`) reaches a procedure of a script
	// joined to its own by :INCLUDE (the SSL runner: 3 before, "Invalid
	// method: Total" after a rename that left it).
	joined := s.runsWith(defURI)
	for _, u := range joined {
		candidates[u] = struct{}{}
	}
	certain := s.certainIncluders(defURI)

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
			if !strings.EqualFold(parts[len(parts)-1], procName) {
				continue
			}
			if len(parts) < 2 {
				// A one-part ExecFunction name is a script's, never a
				// procedure's (the SSL runner).
				if !site.IsDoProc {
					continue
				}
				// In a script that includes the definition's, through
				// includes that name one file each and with no procedure
				// of the name of its own, the call is the procedure's;
				// in another joined script it may be, and is said.
				if uri == defURI || !slices.Contains(joined, uri) {
					continue
				}
				if !certain[uri] || s.definesProcedure(uri, procName) {
					left[uri]++
					continue
				}
			}
			// D1: the write side edits only sites whose resolution is a
			// single candidate equal to the renamed definition — under
			// both the live overlay and the disk/index view (F4).
			if len(parts) > 1 && !resolver.siteUnambiguousForWrite(site.Raw, defURI, procName) {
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
		// A target made of more than one string that names the procedure
		// is a call no edit can rename (`IIf(b, "Lib.Inner", "Lib.Other")`,
		// `"Core.Lib." + "Inner"`): left, and said.
		// Each such call once, by its line.
		lines := map[int]bool{}
		if providers.StringsMayName(tokens, lower) {
			for _, l := range providers.UnnamedRuns(tokens) {
				lines[l] = true
			}
		}
		for _, l := range providers.ExtractLooseTargets(tokens) {
			if begins(l) {
				lines[l.Line] = true
				continue
			}
			if !looseNames(l, procName) {
				continue
			}
			if !strings.Contains(l.Name, ".") && (uri == defURI || slices.Contains(joined, uri)) || strings.Contains(l.Name, ".") && resolver.siteMayTargetDefinition(l.Name, defURI, procName) {
				left[uri]++
			}
		}
		left[uri] += len(lines)
	}
	maps.DeleteFunc(left, func(_ string, n int) bool { return n == 0 })
	return edits, left
}

// certainIncluders returns the scripts that include the one at defURI,
// at any level, through includes each of which names that one file only and
// none of which is of a class file.
func (s *SSLServer) certainIncluders(defURI string) map[string]bool {
	rev := s.includers()
	out := map[string]bool{}
	for up := []string{defURI}; len(up) > 0; up = up[1:] {
		for _, u := range rev[up[0]] {
			f, ok := s.fileProceduresOf(u)
			if out[u] || u == defURI || !ok {
				continue
			}
			sure := true
			for _, target := range f.includes {
				res := s.workspaceIndex.ResolveIncludeTarget(target)
				if len(res) > 1 && slices.ContainsFunc(res, func(r IndexResolution) bool { return r.URI == up[0] }) {
					sure = false
				}
			}
			if sure {
				out[u] = true
				if !f.isClass {
					up = append(up, u)
				}
			}
		}
	}
	return out
}

// definesProcedure reports whether the script at uri has a procedure of
// the name; one that cannot be read counts as having it.
func (s *SSLServer) definesProcedure(uri, name string) bool {
	f, ok := s.fileProceduresOf(uri)
	return !ok || slices.ContainsFunc(f.procedures, func(n string) bool { return strings.EqualFold(n, name) })
}

// looseNames reports whether a loose dispatch target names the procedure
// as its last part. A one-part ExecFunction name is a script's (the SSL
// runner runs the script `Total` for `ExecFunction(("Total"))`).
func looseNames(l providers.LooseTarget, procName string) bool {
	dotted := strings.Contains(l.Name, ".")
	return l.Kind == providers.CallDispatch && !l.Prefix && (dotted || l.IsDoProc) && strings.EqualFold(l.Name[strings.LastIndex(l.Name, ".")+1:], procName)
}

// isClassFile reports whether defURI is a :CLASS script — from the live
// tokens for open documents, the index otherwise.
func (s *SSLServer) isClassFile(defURI string) bool {
	if s.documents.IsOpen(defURI) {
		cache := s.documents.ParseDocument(defURI, s.documentVersion[defURI])
		return providers.IsClassFile(cache.Tokens)
	}
	if s.workspaceIndex != nil {
		if fs, ok := s.workspaceIndex.FileSymbolsFor(defURI); ok {
			return fs.IsClass
		}
	}
	return false
}
