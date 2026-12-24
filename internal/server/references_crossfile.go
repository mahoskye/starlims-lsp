package server

import (
	"maps"
	"slices"
	"sort"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
	"starlims-lsp/internal/providers"
)

// Cross-file references orchestration (issue #125, feature.references
// A10-A14). The index discovers candidate files; open documents are scanned
// from their live parse. Reference subjects are procedures reachable through
// string dispatch — the v1 scope, in parity with go-to-definition.

// maxCrossFileReferences caps the cross-file location count per request.
const maxCrossFileReferences = 500

// crossFileProcedureReferences returns all references to the procedure
// procName defined in defURI: the definition file's own references
// (declaration handling per includeDeclaration, dotted self-sites included)
// plus every matching dispatch site across the workspace, and every method
// call that reaches the procedure (feature.references, "Classes").
func (s *SSLServer) crossFileProcedureReferences(defURI, procName string, includeDeclaration bool) []providers.Location {
	content, procs, vars, ok := s.definitionFileSymbols(defURI)
	if !ok {
		return nil
	}

	// Position the same-file pass on the declaration name.
	declLine, declCol := procedureNamePosition(content, procs, procName)
	if declLine == 0 {
		return nil
	}
	locations := providers.FindReferencesWithScope(
		content, declLine, declCol, defURI, includeDeclaration, procs, vars)

	locations = append(locations, s.dispatchSiteReferences(defURI, procName, locations)...)
	return append(locations, s.methodSiteReferences(defURI, procName)...)
}

// methodSiteReferences returns the method calls across the workspace that
// reach the procedure procName of defURI: `Me:` and `Base:` calls in the
// class and the classes that inherit it, and calls on a variable whose
// class is settled. The procedure is a class's method, or a procedure of a
// script a class includes.
func (s *SSLServer) methodSiteReferences(defURI, procName string) []providers.Location {
	return s.classNav().sites(&classSymbol{kind: symbolMethod, uri: defURI, name: procName}, "")
}

// dispatchSiteReferences returns the 1-part DoProc sites of the scripts
// that bring defURI in with :INCLUDE (includedCallers) and the dotted
// dispatch sites across the workspace (including dotted self-sites in the definition file, which the
// same-file whole-content match cannot see) that resolve to (defURI,
// procName). existing is used to dedupe against already-collected
// locations in defURI.
func (s *SSLServer) dispatchSiteReferences(defURI, procName string, existing []providers.Location) []providers.Location {
	if s.workspaceIndex == nil {
		return nil
	}
	resolver := liveResolver{s}

	type locKey struct {
		uri        string
		line, char int
	}
	seen := make(map[locKey]struct{}, len(existing))
	for _, loc := range existing {
		seen[locKey{loc.URI, loc.Range.Start.Line, loc.Range.Start.Character}] = struct{}{}
	}

	var out []providers.Location
	add := func(uri string, line, startChar, endChar int) {
		if len(out) >= maxCrossFileReferences {
			return
		}
		k := locKey{uri, line, startChar}
		if _, dup := seen[k]; dup {
			return
		}
		seen[k] = struct{}{}
		out = append(out, providers.Location{
			URI: uri,
			Range: providers.Range{
				Start: providers.Position{Line: line, Character: startChar},
				End:   providers.Position{Line: line, Character: endChar},
			},
		})
	}

	callers := s.includedCallers(defURI, procName)
	matches := func(uri, raw string, isDoProc bool) bool {
		if callsIncluded(callers, uri, raw, isDoProc, procName) {
			return true
		}
		parts := strings.Split(raw, ".")
		if len(parts) < 2 || !strings.EqualFold(parts[len(parts)-1], procName) {
			return false
		}
		matched, _ := resolver.siteTargetsDefinition(raw, defURI, procName)
		return matched
	}

	// Phase 1: open documents from the live parse (deterministic order).
	openURIs := s.documents.OpenURIs()
	openList := make([]string, 0, len(openURIs))
	for uri := range openURIs {
		openList = append(openList, uri)
	}
	sort.Strings(openList)
	for _, uri := range openList {
		if content, ok := s.documents.GetDocument(uri); ok && isDataSourceURI(uri) && providers.IsSQLModeDataSource(content) {
			continue
		}
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		for _, site := range providers.ExtractCallSites(cache.Tokens) {
			if site.Kind != providers.CallDispatch || !matches(uri, site.Raw, site.IsDoProc) {
				continue
			}
			add(uri, site.Range.Start.Line, site.Range.Start.Character, site.Range.End.Character)
		}
	}

	// Phase 2: indexed files, skipping open URIs.
	for _, cand := range s.workspaceIndex.CallSitesFor(procName, openURIs) {
		if !matches(cand.URI, cand.Site.Raw, false) {
			continue
		}
		add(cand.URI, cand.Site.Line, cand.Site.StartChar, cand.Site.EndChar)
	}
	for _, uri := range slices.Sorted(maps.Keys(callers)) {
		fs, ok := s.workspaceIndex.FileSymbolsFor(uri)
		if _, open := openURIs[uri]; open || !ok {
			continue
		}
		for _, site := range fs.CallSites {
			if site.Kind == providers.CallDispatch && callsIncluded(callers, uri, site.Raw, site.IsDoProc, procName) {
				add(uri, site.Line, site.StartChar, site.EndChar)
			}
		}
	}

	return out
}

// definitionFileSymbols returns the definition file's current content and
// parsed symbols — the live buffer for open documents, disk otherwise.
func (s *SSLServer) definitionFileSymbols(defURI string) (string, []parser.ProcedureInfo, []parser.VariableInfo, bool) {
	if content, open := s.documents.GetDocument(defURI); open {
		cache := s.documents.ParseDocument(defURI, s.documentVersion[defURI])
		return content, providers.NonInlineProcedures(cache.Tokens, cache.Procedures), providers.NonInlineVariables(cache.Tokens, cache.Variables), true
	}
	path := uriToPath(defURI)
	if path == "" {
		return "", nil, nil, false
	}
	content, err := readSource(path)
	if err != nil {
		return "", nil, nil, false
	}
	tokens := lexer.NewLexer(content).Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	return content, providers.NonInlineProcedures(tokens, p.ExtractProcedures(ast)), providers.NonInlineVariables(tokens, p.ExtractVariables()), true
}

// procedureSubjectAt reports whether the word at the cursor line genuinely
// names a procedure subject of this document — and not a local variable or
// parameter that shadows the procedure's name inside the cursor's enclosing
// procedure (v0.14.0 review F3: a shadowed cursor must keep the scope-aware
// single-file path, or a local-variable rename silently mutates other
// files). The declaration line itself is always the procedure.
//
// The identifier's role decides first (issue #255): a member access
// (`oRec:CalcTotal`) or a variable spelled like a procedure is a different
// symbol, so it never takes the procedure's cross-file path. Only a
// procedure header, a call callee, or an unclassified position qualifies.
func procedureSubjectAt(cache *DocumentCache, content, word string, line, column int) (string, bool) {
	if !providers.CursorMayNameProcedure(content, line, column) {
		return "", false
	}
	inline := providers.InlineBodyAt(cache.Tokens)
	var subject string
	declLine := 0
	for _, proc := range cache.Procedures {
		if strings.EqualFold(proc.Name, word) && !inline(providers.ProcedureNameRange(cache.Tokens, proc).Start) {
			subject = proc.Name
			declLine = proc.StartLine
			break
		}
	}
	if subject == "" {
		return "", false
	}
	if line == declLine {
		return subject, true
	}
	// Inside a 1-part DoProc("Name") string, the target is unambiguously the
	// procedure — never a local variable of the same spelling.
	if dt := providers.DispatchTargetAt(cache.Tokens, line, column); dt != nil && dt.IsDoProc && len(dt.Parts) == 1 && strings.EqualFold(dt.Raw, subject) {
		return subject, true
	}
	if cursorProc := parser.FindProcedureAtLine(cache.Procedures, line); cursorProc != nil {
		for _, v := range cache.Variables {
			if strings.EqualFold(v.Name, word) &&
				(v.Scope == parser.ScopeLocal || v.Scope == parser.ScopeParameter) &&
				v.Line >= cursorProc.StartLine && v.Line <= cursorProc.EndLine {
				return "", false
			}
		}
	}
	return subject, true
}

// procedureNamePosition locates the (1-based) line and column of the
// procedure's name: the first word after its :PROCEDURE keyword, read from
// the tokens, so the keyword itself ("Proc" in PROCEDURE, v0.14.0 review
// F1), a comment that holds the name (`:PROCEDURE /* twice; Twice;`) and
// a line break before it (A10 of document_symbols) are all passed over.
// (0, 0) when not found.
func procedureNamePosition(content string, procs []parser.ProcedureInfo, procName string) (int, int) {
	tokens := lexer.NewLexer(content).Tokenize()
	inline := providers.InlineBodyAt(tokens)
	for _, proc := range procs {
		if !strings.EqualFold(proc.Name, procName) {
			continue
		}
		if inline(providers.ProcedureNameRange(tokens, proc).Start) {
			continue
		}
		for i, tok := range tokens {
			if tok.Line != proc.StartLine || tok.Type != lexer.TokenKeyword ||
				!strings.EqualFold(tok.Text, ":PROCEDURE") ||
				inline(providers.Position{Line: tok.Line - 1, Character: tok.Column - 1}) {
				continue
			}
			j := i + 1
			for j < len(tokens) && (tokens[j].Type == lexer.TokenWhitespace || tokens[j].Type == lexer.TokenComment) {
				j++
			}
			if j < len(tokens) && tokens[j].Type == lexer.TokenIdentifier && strings.EqualFold(tokens[j].Text, proc.Name) {
				return tokens[j].Line, tokens[j].Column
			}
		}
		return proc.StartLine, 1
	}
	return 0, 0
}
